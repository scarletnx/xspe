/* mscr.h - prototypes for the Lisp menu's shared-screen bridge (tools/gui/src/mscr.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef GUI_MSCR_H
#define GUI_MSCR_H

#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#if defined(__APPLE__) && !defined(_DARWIN_C_SOURCE)
#define _DARWIN_C_SOURCE
#endif
#if defined(__FreeBSD__) && !defined(__BSD_VISIBLE)
#define __BSD_VISIBLE 1
#endif
#ifndef _FILE_OFFSET_BITS
#define _FILE_OFFSET_BITS 64
#endif

#include <stdint.h>

#ifndef CTIL_PREFIX
#define CTIL_PREFIX kit
#endif
#define XSPE_MSCR_CAT_(a, b) a##_##b
#define XSPE_MSCR_CAT(a, b) XSPE_MSCR_CAT_(a, b)
#define XSPE_MSCR_N(name) XSPE_MSCR_CAT(CTIL_PREFIX, name)

int32_t XSPE_MSCR_N(host_mscr_open)(uint32_t w, uint32_t h, uint32_t refresh_mhz, uint32_t dpi, uint32_t side,
				    uint32_t msg_ea, uint32_t msg_max);
int32_t XSPE_MSCR_N(host_mscr_start)(uint32_t ea, uint32_t len);
int32_t XSPE_MSCR_N(host_mscr_read)(uint32_t ea, uint32_t max);
int32_t XSPE_MSCR_N(host_mscr_end)(void);
void XSPE_MSCR_N(host_mscr_stop)(void);
uint32_t XSPE_MSCR_N(host_mscr_shown)(void);
int32_t XSPE_MSCR_N(host_mscr_take)(uint32_t dst_ea, uint32_t dst_w, uint32_t dst_h, uint32_t msg_ea, uint32_t msg_max);
void XSPE_MSCR_N(host_mscr_sync)(uint32_t w, uint32_t h, uint32_t refresh_mhz, uint32_t front, uint32_t bg, uint32_t pause);
void XSPE_MSCR_N(host_mscr_pad)(uint32_t slot, uint32_t connected, uint32_t buttons, int32_t lx, int32_t ly, int32_t rx,
				int32_t ry, int32_t lt, int32_t rt);
void XSPE_MSCR_N(host_mscr_event)(uint32_t kind, uint32_t a, int32_t x, int32_t y);
void XSPE_MSCR_N(host_mscr_release)(void);
void XSPE_MSCR_N(host_mscr_sound)(void);
void XSPE_MSCR_N(host_mscr_close)(void);

#endif
