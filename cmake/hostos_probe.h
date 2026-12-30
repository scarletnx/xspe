/* hostos_probe.h - the records that cmake/hostos.cmake reads from an object file (hostos_probe.c, hostos_waitprobe.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Copyright 2026 the ScarletNX contributors */
#ifndef XSPE_HOSTOS_PROBE_H
#define XSPE_HOSTOS_PROBE_H

#define XH(n) ((char)(((n) < 10U) ? ('0' + (n)) : ('A' + ((n) - 10U))))
#define XHEX16(u) \
	XH(((u) >> 60) & 15U), XH(((u) >> 56) & 15U), XH(((u) >> 52) & 15U), XH(((u) >> 48) & 15U), \
	XH(((u) >> 44) & 15U), XH(((u) >> 40) & 15U), XH(((u) >> 36) & 15U), XH(((u) >> 32) & 15U), \
	XH(((u) >> 28) & 15U), XH(((u) >> 24) & 15U), XH(((u) >> 20) & 15U), XH(((u) >> 16) & 15U), \
	XH(((u) >> 12) & 15U), XH(((u) >>  8) & 15U), XH(((u) >>  4) & 15U), XH(((u) >>  0) & 15U)

#if defined(__has_attribute)
#  if __has_attribute(nonstring)
#    define XNONSTRING __attribute__((nonstring))
#  else
#    define XNONSTRING
#  endif
#else
#  define XNONSTRING
#endif

/* a linked probe (XSPE_PROBE_MAIN) keeps the records though nothing reads them */
#if defined(XSPE_PROBE_MAIN)
#  define XUSED __attribute__((used))
#else
#  define XUSED
#endif

#define XABIU(id, name, val) \
	struct { \
		char head[sizeof("@XABI:" name ":") - 1] XNONSTRING; \
		char body[19]; \
	} xspe_u_##id XUSED = { \
		"@XABI:" name ":", \
		{ 'P', XHEX16((unsigned long long)(val)), '!', '\0' } \
	}

#define XABIS(id, name, val) \
	struct { \
		char head[sizeof("@XABI:" name ":") - 1] XNONSTRING; \
		char body[19]; \
	} xspe_s_##id XUSED = { \
		"@XABI:" name ":", \
		{ ((long long)(val) < 0 ? 'M' : 'P'), \
		  XHEX16((long long)(val) < 0 ? (0ULL - (unsigned long long)(long long)(val)) : (unsigned long long)(long long)(val)), \
		  '!', '\0' } \
	}

#endif
