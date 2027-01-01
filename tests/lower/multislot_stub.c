/* multislot_stub.c - C99 synthetic host_vkp_slot_* stubs for lower_multislot (tests/lower/multislot.lisp).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "multislot_stub.h"

#define MSLOT_MAX 8u
#define MSLOT_SPV_MAX 4096u
#define MSLOT_PARAMS_MAX 64u
#define MSLOT_DATA_MAX 65536u

static uint8_t st_open[MSLOT_MAX];
static uint8_t st_fail_wait[MSLOT_MAX];
static uint64_t st_probe_ns[MSLOT_MAX];
static uint64_t st_last_ns[MSLOT_MAX];

int32_t CTIL_N(host_vkp_slot_open)(uint32_t slot, uint32_t has_bdf,
	uint32_t pci_domain, uint32_t pci_bus, uint32_t pci_dev, uint32_t pci_fn)
{
	if (slot >= MSLOT_MAX)
		return -1;
	if (has_bdf && (pci_domain > 0xFFFFu || pci_bus > 0xFFu || pci_dev >= 32u || pci_fn >= 8u))
		return -1;
	st_open[slot] = 1u;
	st_fail_wait[slot] = 0u;
	st_probe_ns[slot] = slot == 1u ? 20u : 10u;
	st_last_ns[slot] = slot == 1u ? 84u : 42u;
	return 0;
}

uint64_t CTIL_N(host_vkp_slot_device)(uint32_t slot)
{
	if (slot >= MSLOT_MAX || !st_open[slot])
		return 0u;
	return 0x51070000ull + (uint64_t)slot;
}

int32_t CTIL_N(host_vkp_slot_dispatch)(uint32_t slot, const uint32_t *spv, uint32_t spv_n,
	const uint32_t *params, uint32_t params_n, uint32_t *data, uint32_t data_off, uint32_t data_n,
	uint32_t gx, uint32_t gy, uint32_t gz)
{
	uint32_t k;
	if (slot >= MSLOT_MAX || !st_open[slot] || !spv || spv_n == 0u || spv_n > MSLOT_SPV_MAX ||
	    params_n > MSLOT_PARAMS_MAX || (params_n > 0u && !params) ||
	    (data_n > 0u && !data) || data_off > MSLOT_DATA_MAX || data_n > MSLOT_DATA_MAX - data_off ||
	    gx == 0u || gy == 0u || gz == 0u)
		return -1;
	if (params_n >= 3u && params[2] == slot) {
		st_fail_wait[slot] = 1u;
		return 0;
	}
	for (k = 0u; k < data_n; k++) {
		uint32_t v = data[data_off + k];
		data[data_off + k] = v * 3u + 7u;
	}
	return 0;
}

int32_t CTIL_N(host_vkp_slot_wait)(uint32_t slot)
{
	if (slot >= MSLOT_MAX || !st_open[slot])
		return -1;
	if (st_fail_wait[slot]) {
		st_fail_wait[slot] = 0u;
		return -1;
	}
	return 0;
}

uint64_t CTIL_N(host_vkp_slot_probe_ns)(uint32_t slot)
{
	return (slot < MSLOT_MAX && st_open[slot]) ? st_probe_ns[slot] : 0u;
}

uint64_t CTIL_N(host_vkp_slot_last_ns)(uint32_t slot)
{
	return (slot < MSLOT_MAX && st_open[slot]) ? st_last_ns[slot] : 0u;
}

void CTIL_N(host_vkp_slot_close)(uint32_t slot)
{
	if (slot < MSLOT_MAX) {
		st_open[slot] = 0u;
		st_fail_wait[slot] = 0u;
	}
}
