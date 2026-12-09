/* mali.h - the mali resolute's functions (mali.c): src/isa/mali/kmd.lisp's defhosts.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * What kbase (Arm's Mali kernel driver, /dev/mali0) and the DRM drivers panthor and panfrost (a render
 * node) take beyond core's kernel-device layer (unix.c's
 * host_dev_*: the argument block, whose ioctls these use): an open that wants a char device, an ioctl
 * whose value is kept (GET_GPUPROPS answers a size), maps with a protection (the JM tracking page
 * PROT_NONE, the CSF user register page read-only), 64-bit map access (a ring's words, INSERT), the
 * barrier before a doorbell, and read() of the fd's event records.
 */
#ifndef CTIL_MALI_H
#define CTIL_MALI_H

/* mali.c's O_CLOEXEC under c99: glibc shows it with _GNU_SOURCE defined before the first system header, which
   is this one's where a lowered program includes mali.h before mali.c */
#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif

#include <stdint.h>

#include "ctilrt.h"

/* open PATH (followed by N in decimal when N >= 0: a render node) read-write, non-blocking, close-on-exec;
 * a char device or -ENODEV: an fd, or -errno */
int32_t CTIL_N(host_mali_open)(const char *path, int32_t n);
void CTIL_N(host_mali_close)(int32_t fd);
/* ioctl(FD, REQUEST, the argument block): its value (>= 0), or -errno (EINTR retried) */
int32_t CTIL_N(host_mali_ioctl)(int32_t fd, uint64_t request);
/* mmap(FD, OFFSET, SIZE), shared, PROT 0 none, 1 read, 3 read-write: a map number from 1, 0 when it fails */
uint32_t CTIL_N(host_mali_map)(int32_t fd, uint64_t offset, uint64_t size, uint32_t prot);
void CTIL_N(host_mali_unmap)(uint32_t map);
/* the address of the map plus OFF (a SAME_VA map's is its GPU address too) */
uint64_t CTIL_N(host_mali_map_addr)(uint32_t map, uint64_t off);
void CTIL_N(host_mali_map_write32)(uint32_t map, uint64_t off, uint32_t v);
uint32_t CTIL_N(host_mali_map_read32)(uint32_t map, uint64_t off);
void CTIL_N(host_mali_map_write64)(uint32_t map, uint64_t off, uint64_t v);
uint64_t CTIL_N(host_mali_map_read64)(uint32_t map, uint64_t off);
/* the writes before it seen by the GPU before the writes after it (arm64: dsb sy) */
void CTIL_N(host_mali_barrier)(void);
/* one record of N bytes read from FD into the block at OFF, waiting MS at most: N, 0 when none came, -errno */
int32_t CTIL_N(host_mali_read)(int32_t fd, uint32_t off, uint32_t n, int32_t ms);
/* the last failure's errno */
int32_t CTIL_N(host_mali_errno)(void);

#endif
