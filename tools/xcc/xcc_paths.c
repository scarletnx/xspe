/* xcc_paths.c - build-tree default paths for xcc (libc-dir, cbcaot, cbcaot-a64, cbcaot-mop), compiled separately
 * from xcc.c so xcc.c and its object are identical across worktrees and shared with xcc_nodirs.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdint.h>
#include <string.h>
#include "ctilrt.h"
#include "xcc_paths.h"

#ifndef XCC_LIBC_DIR
#define XCC_LIBC_DIR ""
#endif
#ifndef XCC_CBCAOT
#define XCC_CBCAOT ""
#endif
#ifndef XCC_CBCAOT_A64
#define XCC_CBCAOT_A64 ""
#endif
#ifndef XCC_CBCAOT_MOP
#define XCC_CBCAOT_MOP ""
#endif

int CTIL_N(host_xcc_path_byte)(unsigned int which, unsigned int k)
{
	static const char *const paths[4] = {XCC_LIBC_DIR, XCC_CBCAOT, XCC_CBCAOT_A64, XCC_CBCAOT_MOP};
	const char *p;
	size_t n;
	if (which >= 4u)
		return -1;
	p = paths[which];
	n = strlen(p);
	return k < n ? (int)(unsigned char)p[k] : -1;
}

#if defined(__aarch64__) && (defined(__linux__) || defined(__ANDROID__)) && !defined(__xspe_cc__)
#include "../../cmake/hostcpu-a64.h"
#endif

int CTIL_N(host_xcc_cpu)(void)
{
#if defined(__aarch64__) && (defined(__linux__) || defined(__ANDROID__)) && !defined(__xspe_cc__)
	return hostcpu_a64() == 0;
#else
	return 0;
#endif
}
