/* xcc_paths.c - build-tree default paths for xcc (libc-dir, cbcaot, cbcaot-a64, cbcaot-mop), compiled separately
 * from xcc.c so xcc.c and its object are identical across worktrees and shared with xcc_nodirs.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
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

/* byte K of a variable that the compilers of a host share, and its build systems set (GCC's manual, "Environment
 * Variables"); -1 past its end, and for one that is not set */
int CTIL_N(host_xcc_env_byte)(unsigned int which, unsigned int k)
{
	const char *v;
	switch (which) {
	case 0: v = getenv("CPATH"); break;
	case 1: v = getenv("C_INCLUDE_PATH"); break;
	case 2: v = getenv("CPLUS_INCLUDE_PATH"); break;
	case 3: v = getenv("LIBRARY_PATH"); break;
	default: v = NULL; break;
	}
	return v != NULL && k < strlen(v) ? (int)(unsigned char)v[k] : -1;
}

/* byte K of the date of this run as C's __DATE__ and __TIME__ write it, "Mmm dd yyyyhh:mm:ss": the local time, or
 * SOURCE_DATE_EPOCH's seconds since 1970 in UTC (reproducible-builds.org's specification); -1 past its end, and
 * when SOURCE_DATE_EPOCH is no number */
int CTIL_N(host_xcc_date_byte)(unsigned int k)
{
	static const char months[] = "JanFebMarAprMayJunJulAugSepOctNovDec";
	static char text[64];
	static int made;
	if (!made) {
		const char *epoch = getenv("SOURCE_DATE_EPOCH");
		time_t now = time(NULL);
		struct tm *tm;
		made = 1;
		if (epoch != NULL) {
			char *end;
			now = (time_t)strtoll(epoch, &end, 10);
			if (*epoch < '0' || *epoch > '9' || *end != '\0')
				return -1;
		}
		tm = epoch != NULL ? gmtime(&now) : localtime(&now);
		if (tm == NULL || tm->tm_year < 0 || tm->tm_year > 8099)
			return -1;
		snprintf(text, sizeof text, "%.3s %2d %04d%02d:%02d:%02d", months + 3 * tm->tm_mon, tm->tm_mday,
			 tm->tm_year + 1900, tm->tm_hour, tm->tm_min, tm->tm_sec);
	}
	return k < strlen(text) ? (int)(unsigned char)text[k] : -1;
}

int CTIL_N(host_xcc_stdin_byte)(void)
{
	return getchar();
}
