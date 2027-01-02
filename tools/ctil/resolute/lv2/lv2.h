/* lv2.h - the lv2 resolute: the host interfaces on the PS3's GameOS, called with no SDK.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The interface is the one every resolute gives, the declarations of ../unix/unix.h, so a machine needs no change.
 * Guest memory is a window (CTIL_MEM_WINDOW) with RAM behind the parts the machine uses (CTIL_LV2_PARTS), as
 * cmake/lv2plat.cmake says. lv2sc.h has LV2's calls.
 */
#ifndef CTIL_LV2_H
#define CTIL_LV2_H

#include <stdint.h>

/* the software table of 4 KiB pages (unix.h) is off: a guest's aliased pages are refused by name, not looked for at
 * every access */
#if defined(CTIL_FORCE_SOFT_ALIAS) && CTIL_FORCE_SOFT_ALIAS
#error "the lv2 resolute has no software page table: CTIL_FORCE_SOFT_ALIAS is not for it"
#endif
#undef CTIL_SOFT_ALIAS
#define CTIL_SOFT_ALIAS 0
/* the guest's wide space has no range of addresses here: each page of it has memory from its first touch on (conwide.h) */
#define CTIL_WMEM_DEMAND 1

/* the sound's frames are stored in the port's own blocks (unix.h has the stubs of a build that has none) */
#ifdef CTIL_AUDIO_LV2_AUDIO
#define CTIL_AUDIO_STORE 1
#include "audlv2.h"
#endif

/* cmake/lv2plat.cmake defines CTIL_TLS= so ctil_tls (~200 KiB) stays out of liblv2's 256 KiB PT_TLS pool;
 * tell src/rec/ that translator scratch buffers are shared across PPU threads and must serialize under rec-lock. */
#ifndef CTIL_TLS_SHARED
#define CTIL_TLS_SHARED 1
#endif

#include "unix.h"

#include "lv2sc.h"
#include "../window/window.h"
#include "lv2math.h"

#ifdef CTIL_LV2_LISP_HOST
/* the barrier between this thread's memory accesses and an SPU's (src/os/lv2/host.lisp) */
static inline void CTIL_N(host_lv2_sync)(void)
{
	__asm__ __volatile__("sync" : : : "memory");
}
/* the host functions in Lisp (src/os/lv2/host.lisp) make LV2's calls by this one */
static inline int64_t CTIL_N(host_lv2_sc)(uint32_t nr, uint64_t a, uint64_t b, uint64_t c, uint64_t d, uint64_t e,
					  uint64_t f, uint64_t g, uint64_t h)
{
	return lv2_sc(nr, a, b, c, d, e, f, g, h);
}
int64_t CTIL_N(host_lv2_answer)(const char *call, uint32_t nr, const char *what, uint32_t expected, int64_t r);
uint32_t CTIL_N(host_lv2_file_path)(uint32_t name, uint32_t len);
int64_t CTIL_N(host_lv2_file_answer)(const char *call, uint32_t nr, uint32_t expected, int64_t r);
int32_t CTIL_N(host_lv2_start)(uint32_t path, uint64_t argv);
void CTIL_N(host_lv2_spu_group)(uint32_t id);
#endif

#ifdef CTIL_LV2_SPU_GRV
int32_t CTIL_N(host_spu_grv_open)(uint32_t *rt_code, uint32_t rt_words, uint32_t rt_at, uint32_t max_spus);
void CTIL_N(host_spu_grv_close)(void);
uint32_t CTIL_N(host_spu_grv_store_pipe)(uint32_t handle, uint32_t *code, uint32_t words);
uint32_t CTIL_N(host_spu_grv_dispatch)(uint32_t *b0, uint32_t *b2, uint32_t *b3, uint32_t *meta);
#endif

/* the kit's machine, which main (lv2.c) runs */
void CTIL_N(main)(void);

#endif
