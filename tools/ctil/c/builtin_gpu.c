/* Builtin functions on plans, prices and GPUs.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "lisp.h"
#include "engine.h"
#include "gpudisp.h"
#include "value.h"
#include "builtin.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>

static L plist_u64(L pl, const char *key, uint64_t v)
{
	return cons(intern(key), cons(mk_int(iv_from_u64(v)), pl));
}

static uint64_t lp_sat_mul(uint64_t a, uint64_t b)
{
	if (a == 0 || b == 0)
		return 0;
	return a > UINT64_MAX / b ? UINT64_MAX : a * b;
}

static uint64_t lp_sat_add(uint64_t a, uint64_t b) { return a + b < a ? UINT64_MAX : a + b; }

static uint64_t lp_fs_to_mc(uint64_t fs, uint64_t cy)
{
	uint64_t q, r;
	if (cy == 0)
		cy = UINT64_C(200000);
	q = fs / cy;
	r = fs % cy;
	return lp_sat_add(lp_sat_mul(q, UINT64_C(1000)), lp_sat_mul(r, UINT64_C(1000)) / cy);
}

/* (%loop-prices "FN") -> the passplan table of the independent loop of function FN of an engine
 * (engine.h's ctil_loop_prices): (:step S :fixed-in B :item-in B :item-out B :domains ((:avail :mem :kind :slot
 * :launch :per :lat) ...) :xfer-kib (K ...)), each price in the build CPU model's thousandths of a cycle.
 * When the engine carries machine-independent loop facts (lp->step == 0, Phase 1.5 ruling 2(b)), merges the
 * CPU domains with those of a --gpu-cal file (ctil_gpu_rt_domains). A slot that this run probes is not among them: a
 * loop's count follows from this table, and the table is in the names of the kept searches (PASSPLAN-COUNT-NAME), so with
 * a run's own timings no later run would find them. ctil_passplan_pick still takes such a slot, dispatch by dispatch. */
DEF(p_loop_prices)
{
	const char *fn = str_arg(A0, form);
	const struct ctil_loop_prices *best = NULL;
	int i, k;
	for (i = 0; ctil_engines[i]; i++)
		for (k = 0; k < ctil_engines[i]->nloops; k++) {
			const struct ctil_loop_prices *lp = &ctil_engines[i]->loops[k];
			if (strcmp(lp->fn, fn))
				continue;
			/* prefer the final converged GPU-eligible / highest-work loop of FN */
			if (!best || (lp->gpu_eligible > best->gpu_eligible) ||
			    (lp->gpu_eligible == best->gpu_eligible && lp->ops_per_item >= best->ops_per_item))
				best = lp;
		}
	if (!best)
		return NIL;
	{
		const struct ctil_loop_prices *lp = best;
		L doms = NIL, kib = NIL, pl = NIL;
		uint32_t d;
		if (lp->step != 0) {
			/* legacy build-time --gpu-cal static table */
			for (d = lp->ndom; d-- > 0;) {
				L dp = NIL;
				dp = plist_u64(dp, ":LAT", lp->lat[d]);
				dp = plist_u64(dp, ":PER", lp->per[d]);
				dp = plist_u64(dp, ":LAUNCH", lp->launch[d]);
				dp = plist_u64(dp, ":SLOT", lp->slot[d]);
				dp = plist_u64(dp, ":KIND", lp->kind[d]);
				dp = plist_u64(dp, ":MEM", lp->mem[d]);
				dp = plist_u64(dp, ":AVAIL", lp->avail[d]);
				doms = cons(dp, doms);
			}
			for (d = CTIL_LOOP_DOMS; d-- > 0;)
				kib = cons(mk_int(iv_from_u64(lp->xfer_kib[d])), kib);
			pl = cons(intern(":XFER-KIB"), cons(kib, pl));
			pl = cons(intern(":DOMAINS"), cons(doms, pl));
			pl = plist_u64(pl, ":ITEM-OUT", lp->item_out);
			pl = plist_u64(pl, ":ITEM-IN", lp->item_in);
			pl = plist_u64(pl, ":FIXED-IN", lp->fixed_in);
			pl = plist_u64(pl, ":STEP", lp->step);
			return pl;
		}
		/* Runtime passplan table (2(b)): CPU domains from machine-independent engine facts + a calibration file's
		 * GPU/accelerator domains converted via its cpu_cycle_fs. */
		{
			struct ctil_rt_domain rtd[CTIL_LOOP_DOMS];
			uint64_t cy = 0, step_fs = 0, step_mc;
			uint64_t xfer_kib[CTIL_LOOP_DOMS];
			uint32_t cpu_nd = lp->ndom > 2u ? 2u : lp->ndom;
			uint32_t ng = 0, max_g = CTIL_LOOP_DOMS > cpu_nd ? CTIL_LOOP_DOMS - cpu_nd : 0u;
			uint64_t ops = lp->ops_per_item ? lp->ops_per_item : UINT64_C(1);
			memset(xfer_kib, 0, sizeof xfer_kib);
			ng = ctil_gpu_rt_domains(lp->kernel_key, 0, &cy, &step_fs, rtd,
			                         lp->gpu_eligible ? max_g : 0u);
			step_mc = step_fs > 0 ? lp_fs_to_mc(step_fs, cy) : UINT64_C(250000000);
			if (step_mc == 0)
				step_mc = 1u;
			for (d = ng; d-- > 0;) {
				const struct ctil_rt_domain *rd = &rtd[d];
				uint32_t mem = 1u + d;
				uint32_t avail = (!lp->needs_int64 || rd->int64_ok) ? 1u : 0u;
				uint64_t launch_mc = lp_fs_to_mc(rd->launch_fs, cy);
				uint64_t per_fs = rd->kper_fs ? rd->kper_fs : lp_sat_mul(ops, rd->op_fs);
				uint64_t lat_fs = rd->klat_fs ? rd->klat_fs : lp_sat_mul(ops, rd->lane_fs);
				uint64_t per_mc = lp_fs_to_mc(per_fs, cy);
				uint64_t lat_mc = lp_fs_to_mc(lat_fs, cy);
				uint64_t pk_fs = rd->mbps > 0 ? (UINT64_C(1024) * UINT64_C(1000000000)) / rd->mbps : 0;
				L dp = NIL;
				if (per_mc == 0)
					per_mc = 1u;
				if (mem < CTIL_LOOP_DOMS)
					xfer_kib[mem] = lp_fs_to_mc(pk_fs, cy);
				dp = plist_u64(dp, ":LAT", lat_mc);
				dp = plist_u64(dp, ":PER", per_mc);
				dp = plist_u64(dp, ":LAUNCH", launch_mc);
				dp = plist_u64(dp, ":SLOT", rd->slot);
				dp = plist_u64(dp, ":KIND", 2u);
				dp = plist_u64(dp, ":MEM", mem);
				dp = plist_u64(dp, ":AVAIL", avail);
				doms = cons(dp, doms);
			}
			for (d = cpu_nd; d-- > 0;) {
				L dp = NIL;
				dp = plist_u64(dp, ":LAT", lp->lat[d]);
				dp = plist_u64(dp, ":PER", lp->per[d]);
				dp = plist_u64(dp, ":LAUNCH", lp->launch[d]);
				dp = plist_u64(dp, ":SLOT", lp->slot[d]);
				dp = plist_u64(dp, ":KIND", lp->kind[d]);
				dp = plist_u64(dp, ":MEM", lp->mem[d]);
				dp = plist_u64(dp, ":AVAIL", lp->avail[d]);
				doms = cons(dp, doms);
			}
			for (d = CTIL_LOOP_DOMS; d-- > 0;)
				kib = cons(mk_int(iv_from_u64(xfer_kib[d])), kib);
			pl = cons(intern(":XFER-KIB"), cons(kib, pl));
			pl = cons(intern(":DOMAINS"), cons(doms, pl));
			pl = plist_u64(pl, ":ITEM-OUT", lp->item_out);
			pl = plist_u64(pl, ":ITEM-IN", lp->item_in);
			pl = plist_u64(pl, ":FIXED-IN", lp->fixed_in);
			pl = plist_u64(pl, ":STEP", step_mc);
			return pl;
		}
	}
}

/* (%plan-debug [TEXT]) -> T under ctil --plan-debug, and TEXT on stderr as "ctil: TEXT": a plan the Lisp makes says
 * there what it picked and why (the C's plans say it as lower.c's --plan-debug does) */
DEF(p_plan_debug)
{
	if (ctil_opt.plan_debug && args != NIL && A0 != NIL)
		fprintf(stderr, "ctil: %s\n", str_arg(A0, form));
	return ctil_opt.plan_debug ? T : NIL;
}

static L gpu_tier_sym(uint8_t tier)
{
	switch (tier) {
	case CTIL_GPU_TIER_RAW:
		return intern(":RAW");
	case CTIL_GPU_TIER_NATIVE:
		return intern(":NATIVE");
	case CTIL_GPU_TIER_WRAPPER:
		return intern(":WRAPPER");
	default:
		return intern(":SOFTWARE");
	}
}

/* (%gpu-slots) -> list of discovered GPU slot plists (pure data for core:gpuslot) */
DEF(p_gpu_slots)
{
	struct ctil_gpu_slot slots[CTIL_GPU_SLOTS_MAX];
	uint32_t n = ctil_gpu_discover(slots, CTIL_GPU_SLOTS_MAX), i;
	L res = NIL;
	for (i = n; i-- > 0;) {
		const struct ctil_gpu_slot *s = &slots[i];
		L pl = NIL;
		pl = cons(intern(":NAME"), cons(mk_str(s->name, strlen(s->name)), pl));
		pl = cons(intern(":BAN-SREM"), cons(s->ban_opsrem ? T : NIL, pl));
		pl = cons(intern(":INT64"), cons(s->int64_ok ? T : NIL, pl));
		pl = cons(intern(":VRAM-MIB"), cons(mk_int64((int64_t)s->vram_mib), pl));
		pl = cons(intern(":MAX-WG"), cons(mk_int64((int64_t)s->max_wg_invocations), pl));
		pl = cons(intern(":SUBGROUP-SIZE"), cons(mk_int64((int64_t)s->subgroup_size), pl));
		pl = cons(intern(":WG-SIZE"), cons(mk_int64((int64_t)s->wg_size), pl));
		pl = cons(intern(":SHARED-BYTES"), cons(mk_int64((int64_t)s->shared_mem_bytes), pl));
		pl = cons(intern(":COMPUTE-QUEUES"), cons(mk_int64((int64_t)s->compute_queues), pl));
		pl = cons(intern(":UMA"), cons(s->uma ? T : NIL, pl));
		pl = cons(intern(":DISCRETE"), cons(s->discrete ? T : NIL, pl));
		pl = cons(intern(":SHADOWED"), cons(s->shadowed ? T : NIL, pl));
		pl = cons(intern(":TIER"), cons(gpu_tier_sym(s->tier), pl));
		pl = cons(intern(":DRIVER-VERSION"), cons(mk_int64((int64_t)s->driver_version), pl));
		pl = cons(intern(":DRIVER"), cons(mk_int64((int64_t)s->driver_id), pl));
		pl = cons(intern(":DEVICE"), cons(mk_int64((int64_t)s->device_id), pl));
		pl = cons(intern(":VENDOR"), cons(mk_int64((int64_t)s->vendor_id), pl));
		pl = cons(intern(":HOST"), cons(s->backend && strcmp(s->backend, "vk") == 0 ? intern(":VK") : NIL, pl));
		pl = cons(intern(":INDEX"), cons(mk_int64((int64_t)s->index), pl));
		res = cons(pl, res);
	}
	return res;
}

static L gpu_probe_plist(const struct ctil_gpu_probe *p)
{
	L pl = NIL;
	pl = cons(intern(":WG-SIZE"), cons(mk_int(iv_from_u64(p->wg_size)), pl));
	pl = cons(intern(":COST-FS"), cons(mk_int(iv_from_u64(p->cost_fs)), pl));
	pl = cons(intern(":COPY-MBPS"), cons(mk_int(iv_from_u64(p->copy_mbps)), pl));
	pl = cons(intern(":LANE-FS"), cons(mk_int(iv_from_u64(p->lane_fs)), pl));
	pl = cons(intern(":OP-FS"), cons(mk_int(iv_from_u64(p->op_fs)), pl));
	pl = cons(intern(":WG-FS"), cons(mk_int(iv_from_u64(p->wg_fs)), pl));
	pl = cons(intern(":LAUNCH-FS"), cons(mk_int(iv_from_u64(p->launch_fs)), pl));
	pl = cons(intern(":TIMESTAMP"), cons(p->used_timestamp ? T : NIL, pl));
	pl = cons(intern(":OK"), cons(p->ok ? T : NIL, pl));
	pl = cons(intern(":INDEX"), cons(mk_int(iv_from_u64(p->index)), pl));
	return pl;
}

/* (%gpu-probe [index]) -> runtime compute calibration probe plist (for index) or list of plists */
DEF(p_gpu_probe)
{
	struct ctil_gpu_probe probes[CTIL_GPU_SLOTS_MAX];
	uint32_t target = UINT32_MAX, n, i;
	int single = 0;
	if (args != NIL && A0 != NIL) {
		int idx = small_int(A0, form);
		if (idx < 0)
			return NIL;
		target = (uint32_t)idx;
		single = 1;
	}
	n = ctil_gpu_probe(target, probes, CTIL_GPU_SLOTS_MAX);
	if (single)
		return n > 0 ? gpu_probe_plist(&probes[0]) : NIL;
	{
		L res = NIL;
		for (i = n; i-- > 0;)
			res = cons(gpu_probe_plist(&probes[i]), res);
		return res;
	}
}

/* (%cpu-probe) -> runtime CPU reference calibration probe plist */
DEF(p_cpu_probe)
{
	struct ctil_cpu_probe p;
	L pl = NIL;
	(void)args;
	(void)form;
	ctil_cpu_probe(&p);
	pl = cons(intern(":CYCLE-FS"), cons(mk_int(iv_from_u64(p.cycle_fs)), pl));
	pl = cons(intern(":ITEM-FS"), cons(mk_int(iv_from_u64(p.item_fs)), pl));
	pl = cons(intern(":OP-FS"), cons(mk_int(iv_from_u64(p.op_fs)), pl));
	pl = cons(intern(":OK"), cons(p.ok ? T : NIL, pl));
	return pl;
}

/* (%gpu-dispatch slot-index spv-words spv-n u0-words u0-n buf-words buf-n groups-x) -> T on GPU run, NIL on fallback */
DEF(p_gpu_dispatch)
{
	L av[8], p;
	int i;
	int slot_idx, spv_n, u0_n, buf_n, groups_x;
	struct ctil_gpu_dispatch_desc desc;

	for (i = 0, p = args; i < 8 && CONSP(p); i++, p = CDR(p))
		av[i] = CAR(p);
	slot_idx = small_int(av[0], form);
	spv_n = small_int(av[2], form);
	u0_n = small_int(av[4], form);
	buf_n = small_int(av[6], form);
	groups_x = small_int(av[7], form);

	if (KIND(av[1]) != K_PVEC || PVEC_TYPE(av[1]) != 32)
		type_err(av[1], "a (simple-array (unsigned-byte 32) (*))", form);
	if (spv_n < 0 || (size_t)spv_n > PVEC_N(av[1]))
		ctil_error(form, "%%GPU-DISPATCH: spv-n %d out of range [0, %llu]", spv_n,
			   (unsigned long long)PVEC_N(av[1]));

	if (av[3] != NIL) {
		if (KIND(av[3]) != K_PVEC || PVEC_TYPE(av[3]) != 32)
			type_err(av[3], "nil or a (simple-array (unsigned-byte 32) (*))", form);
		if (u0_n < 0 || (size_t)u0_n > PVEC_N(av[3]))
			ctil_error(form, "%%GPU-DISPATCH: u0-n %d out of range [0, %llu]", u0_n,
				   (unsigned long long)PVEC_N(av[3]));
	} else {
		u0_n = 0;
	}

	if (KIND(av[5]) != K_PVEC || PVEC_TYPE(av[5]) != 32)
		type_err(av[5], "a (simple-array (unsigned-byte 32) (*))", form);
	if (buf_n < 0 || (size_t)buf_n > PVEC_N(av[5]))
		ctil_error(form, "%%GPU-DISPATCH: buf-n %d out of range [0, %llu]", buf_n,
			   (unsigned long long)PVEC_N(av[5]));

	if (slot_idx < 0 || spv_n == 0 || buf_n == 0 || groups_x <= 0)
		return NIL;

	memset(&desc, 0, sizeof desc);
	desc.slot_index = (uint32_t)slot_idx;
	desc.code = PVEC_P(av[1]);
	desc.code_bytes = (uint32_t)spv_n * (uint32_t)sizeof(uint32_t);
	desc.u0_words = av[3] != NIL ? (const uint32_t *)PVEC_P(av[3]) : NULL;
	desc.u0_word_count = (uint32_t)u0_n;
	desc.buf_words = (uint32_t *)PVEC_P(av[5]);
	desc.buf_word_count = (uint32_t)buf_n;
	desc.groups_x = (uint32_t)groups_x;
	desc.groups_y = 1u;
	desc.groups_z = 1u;
	PVEC_DIRTY(av[5]) = 1;
	return ctil_gpu_dispatch(&desc) ? T : NIL;
}

void builtin_gpu_init(void)
{
	defprim("%GPU-SLOTS", p_gpu_slots, 0, 0);
	defprim("%GPU-PROBE", p_gpu_probe, 0, 1);
	defprim("%LOOP-PRICES", p_loop_prices, 1, 1);
	defprim("%PLAN-DEBUG", p_plan_debug, 0, 1);
	defprim("%CPU-PROBE", p_cpu_probe, 0, 0);
	defprim("%GPU-DISPATCH", p_gpu_dispatch, 8, 8);
}
