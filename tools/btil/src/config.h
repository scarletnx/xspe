/* ctil's bounds and its value word: build options, one place.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Every container of objects has a fixed upper bound, a macro here that CMake may set (-DCTIL_MAX_CONS=...):
 * reaching it is an error naming the kind, the macro, its value and the count asked for. The value word's
 * tag and immediate range are here too, so that a change of range is this file alone (value.h's encode and
 * decode follow the macros; their round trip is proved by ucas, see value.h).
 */
#ifndef CTIL_CONFIG_H
#define CTIL_CONFIG_H

#include <stdint.h>

/* ---- the value word: uint32_t, its top bit a tag (Liz) ---- */
#define CTIL_IMM_BIT 0x80000000u   /* 1: an integer immediate, the low 31 bits; 0: a handle */
#define CTIL_HANDLE_MASK 0x7FFFFFFFu /* a handle: 31 bits, the word 0 NIL and the invalid handle */
#define CTIL_IMM_MIN 0LL
#define CTIL_IMM_MAX 0x7FFFFFFFLL   /* 2^31 - 1; a negative integer and one from 2^31 are bignums */

/* ---- a collection runs only where a call returns (apply_lisp), once this many objects were made since the
 * last one (Liz, 2026-12-04, option (a)), or once a container used half the room the last one left it:
 * a container is full only if one call, between two returns, takes the other half ---- */
#ifndef CTIL_PHASE_OBJECTS
#define CTIL_PHASE_OBJECTS (1u << 25)
#endif

/* ---- the hosts that reserve the containers as address space and touch it only as used ---- */
#if defined(_WIN32) && defined(__xspe_cc__)
#if defined(__has_include)
#if __has_include(<windows.h>)
#define CTIL_XCC_WIN32 1
#endif
#endif
#endif

#if defined(CTIL_CELL_PPE) || defined(__CELLOS_LV2__)
#define CTIL_LV2_VALLOC 1
#elif defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
#define CTIL_WIN32_VALLOC 1
#endif

#if !defined(_WIN32) && !defined(CTIL_LV2_VALLOC) && (defined(__unix__) || defined(__APPLE__) || defined(__ANDROID__)) && \
    !defined(__DJGPP__) && !defined(__MSDOS__)
#if !defined(__xspe_cc__)
#define CTIL_POSIX_MMAP 1
#elif defined(__has_include)
#if __has_include(<sys/mman.h>)
#define CTIL_POSIX_MMAP 1
#endif
#endif
#endif

#if defined(CTIL_LV2_VALLOC) || defined(CTIL_WIN32_VALLOC) || defined(CTIL_POSIX_MMAP)
#define CTIL_VALLOC_OBJS 1
#endif

/* ---- the containers' bounds: the objects of each kind alive at once (between two collections, what
 * was alive at the last one and what was made since); the evaluator's stack is CTIL_MAX_FRAME_SLOTS of
 * the conses. Each sizes an array of lisp.h's struct ctil_objs. Where that is reserved address space
 * (CTIL_VALLOC_OBJS) of 64 bits, a bound costs no memory until it is used, and the conses, which a large kit
 * needs most (nx hle keeps 48 million), get what the struct has room for under 2 GiB: one object's largest
 * size with some compilers, and an x86-64 displacement's reach. Elsewhere it is about 1 GiB ---- */
#ifndef CTIL_MAX_CONS
#if defined(CTIL_LV2_VALLOC) || defined(CTIL_PAGES_ON_FAULT)
/* On Cell LV2 (32-bit user VA of 1280 MiB in 256 MiB sys_mmapper areas despite LP64 pointers),
 * keep struct ctil_objs within three 256 MiB areas (<= 768 MiB) so at least two 256 MiB areas
 * (512 MiB) stay free for bitmaps, bc_vm, engine arenas, pos_tab, guest window, and RSX screen:
 * ~474 MiB non-cons + 128 MiB cons = ~602 MiB <= 768 MiB (whereas 3 << 25 is ~1242 MiB). */
#define CTIL_MAX_CONS (1u << 24)
#elif defined(CTIL_VALLOC_OBJS) && UINTPTR_MAX > 0xFFFFFFFFu
#define CTIL_MAX_CONS (3u << 25)
#else
#define CTIL_MAX_CONS (3u << 24)
#endif
#endif
#ifndef CTIL_MAX_FRAME_SLOTS
#define CTIL_MAX_FRAME_SLOTS (1u << 21)
#endif
/* nx lle with two recompilers (a64 of the a57, a32) keeps over 2 million, most of them GENSYMs */
#ifndef CTIL_MAX_SYMBOLS
#define CTIL_MAX_SYMBOLS (1u << 22)
#endif
#ifndef CTIL_MAX_BIGNUMS
#define CTIL_MAX_BIGNUMS (1u << 20)
#endif
#ifndef CTIL_MAX_FLOATS
#define CTIL_MAX_FLOATS (1u << 20)
#endif
/* a machine's descriptions keep over 1.1 million strings (nx lle): with 2^21 they were over half, and every
 * collection was for the strings alone, sweeping 22M live conses while conses were under half their room */
#ifndef CTIL_MAX_STRINGS
#define CTIL_MAX_STRINGS (1u << 22)
#endif
#ifndef CTIL_MAX_CHARS
#define CTIL_MAX_CHARS (1u << 20)
#endif
#ifndef CTIL_MAX_PRIMS
#define CTIL_MAX_PRIMS (1u << 12)
#endif
#ifndef CTIL_MAX_CLOSURES
#define CTIL_MAX_CLOSURES (1u << 21)
#endif
#ifndef CTIL_MAX_VECTORS
#define CTIL_MAX_VECTORS (1u << 20)
#endif
#ifndef CTIL_MAX_PVECS
#define CTIL_MAX_PVECS (1u << 16)
#endif
#ifndef CTIL_MAX_STRUCTS
#define CTIL_MAX_STRUCTS (1u << 18)
#endif
#ifndef CTIL_MAX_HASHES
#define CTIL_MAX_HASHES (1u << 19)
#endif
#ifndef CTIL_MAX_STREAMS
#define CTIL_MAX_STREAMS (1u << 17)
#endif
#ifndef CTIL_MAX_PACKAGES
#define CTIL_MAX_PACKAGES (1u << 10)
#endif

/* ---- lowering's type store (lower.c): one entry per (specialisation, form, variable), all the
 * specialisations' in one arena that is never collected; entry 0 is none. Its index has twice as many
 * slots, a power of two, so that it is never more than half full. An nx lle kit with two recompilers has more than
 * 2^20 ---- */
#ifndef CTIL_MAX_TYPE_ENTRIES
#define CTIL_MAX_TYPE_ENTRIES (1u << 21)
#endif

#endif
