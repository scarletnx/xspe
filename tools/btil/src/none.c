/* none.c - what btil does without: the parts of ctil its C calls that the bootstrap has none of (tools/ctil/c has
 * them). Each does nothing here: no bytecode, no natives, no engine run as C, no kept answer, no profile, no --time.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "engine.h"
#include "gpudisp.h"
#include "lisp.h"

#include <string.h>

/* bc.inc */
void bc_mark_proto(uint32_t id) { (void)id; }
void bc_post_gc(void) {}

/* natives.c: the prelude's (%native-eval 'name) leaves NAME its Lisp definition */
native_fn native_of(L fn, int *values)
{
	(void)fn, (void)values;
	return NULL;
}
void native_ht_clear(void) {}
static L p_native_eval(L args, L form)
{
	(void)form;
	return car(args);
}
void builtin_natives_init(void) { defprim("%NATIVE-EVAL", p_native_eval, 1, 1); }

/* engine.c: (%engine 'name) says where the entries of NAME are (engfile.c), and they run as Lisp */
const struct ctil_engine *const ctil_engines[] = {0};
static L p_engine(L args, L form)
{
	engine_note_file(car(args), form);
	return NIL;
}
void engine_init(void) { defprim("%ENGINE", p_engine, 1, 1); }

/* digest.c, runcache.c: nothing is kept, so no input is noted */
void ctil_note_load(const char *path, const void *bytes, size_t n) { (void)path, (void)bytes, (void)n; }
void ctil_note_file(const char *path) { (void)path; }
void ctil_note_setting(const char *name, const char *value) { (void)name, (void)value; }
void ctil_note_pkg_file(const char *path, const void *bytes, size_t n, const void *struct_bytes, size_t sn)
{
	(void)path, (void)bytes, (void)n, (void)struct_bytes, (void)sn;
}
void ctil_note_pkg_lookup(const char *pkg_name, const char *sym_name, const char *home_name, int status)
{
	(void)pkg_name, (void)sym_name, (void)home_name, (void)status;
}
void ctil_read_form_begin(void) {}
void ctil_read_pkg_save(ctil_read_pkg_state *st) { memset(st, 0, sizeof *st); }
void ctil_read_pkg_restore(const ctil_read_pkg_state *st) { (void)st; }
long ctil_form_seg(void) { return -1; }
void ctil_form_file_start(long seg, const void *buf) { (void)seg, (void)buf; }
void ctil_form_file_end(long seg) { (void)seg; }
long ctil_form_begin(long seg, const void *bytes, size_t n)
{
	(void)seg, (void)bytes, (void)n;
	return -1;
}
void ctil_form_end(long prev) { (void)prev; }
void ctil_form_def(L sym) { (void)sym; }
void runcache_wrote(const char *path) { (void)path; }

/* worker.c, prof.c, timing.c */
void worker_fail(const char *msg) { (void)msg; }
int prof_on;
volatile int prof_n;
L prof_stack[PROF_DEPTH];
int ctil_time_on;
void ctil_time_note(const char *step, const char *what, uint64_t us) { (void)step, (void)what, (void)us; }

/* gpudisp.c */
uint32_t ctil_gpu_discover(struct ctil_gpu_slot *out, uint32_t max_slots) { (void)out, (void)max_slots; return 0; }
uint32_t ctil_gpu_probe(uint32_t slot_index, struct ctil_gpu_probe *out, uint32_t max_slots)
{
	(void)slot_index, (void)out, (void)max_slots;
	return 0;
}
void ctil_cpu_probe(struct ctil_cpu_probe *out) { memset(out, 0, sizeof *out); }
uint64_t ctil_gpu_kernel_key(const uint32_t *words, uint32_t nwords) { (void)words, (void)nwords; return 0; }
