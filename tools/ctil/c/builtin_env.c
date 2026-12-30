/* Builtin functions about the machine, the system and the user.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#define _DEFAULT_SOURCE /* glibc: clock_gettime under -std=c99 */
#include "lisp.h"
#include "value.h"
#include "builtin.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#endif


DEF(p_get_universal_time)
{
	time_t t = time(NULL);
	return mk_int(iv_from_u64((t > 0 ? (uint64_t)t : UINT64_C(0)) + UINT64_C(2208988800)));
}

static L mk_cstr(const char *s) { return mk_str(s, strlen(s)); }

DEF(p_machine_type)
{
#if defined(XSPE_MACHINE_TYPE)
	return mk_cstr(XSPE_MACHINE_TYPE);
#elif defined(__x86_64__) || defined(_M_X64)
	return mk_cstr("x86-64");
#elif defined(__aarch64__) || defined(_M_ARM64)
	return mk_cstr("aarch64");
#elif defined(__powerpc64__) || defined(__ppc64__)
	return mk_cstr("ppc64");
#elif defined(__i386__) || defined(_M_IX86)
	return mk_cstr("i386");
#elif defined(__arm__) || defined(_M_ARM)
	return mk_cstr("arm");
#elif defined(__riscv)
	return mk_cstr("riscv");
#else
	return mk_cstr("unknown");
#endif
}

DEF(p_machine_version)
{
#ifdef XSPE_CPU_MODEL
	return mk_cstr(XSPE_CPU_MODEL);
#else
	return p_machine_type(args, form);
#endif
}

DEF(p_software_type)
{
#if defined(XSPE_SOFTWARE_TYPE)
	return mk_cstr(XSPE_SOFTWARE_TYPE);
#elif defined(_WIN32)
	return mk_cstr("Windows");
#elif defined(__APPLE__)
	return mk_cstr("macOS");
#elif defined(__linux__)
	return mk_cstr("Linux");
#elif defined(__FreeBSD__)
	return mk_cstr("FreeBSD");
#elif defined(__OpenBSD__)
	return mk_cstr("OpenBSD");
#elif defined(__NetBSD__)
	return mk_cstr("NetBSD");
#elif defined(__DJGPP__)
	return mk_cstr("DOS");
#else
	return mk_cstr("unknown");
#endif
}

DEF(p_software_version)
{
#ifdef XSPE_COMMIT
	return mk_cstr(XSPE_COMMIT);
#else
	return mk_cstr("unknown");
#endif
}

DEF(p_lisp_impl_type) { return mk_cstr("ctil"); }

DEF(p_lisp_impl_version) { return p_software_version(args, form); }

DEF(p_user_homedir_pathname)
{
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
	wchar_t wbuf[4096];
	char buf[4096];
	DWORD wn = GetEnvironmentVariableW(L"HOME", wbuf, (DWORD)(sizeof wbuf / sizeof wbuf[0]));
	if (wn == 0 || wn >= (DWORD)(sizeof wbuf / sizeof wbuf[0]))
		wn = GetEnvironmentVariableW(L"USERPROFILE", wbuf, (DWORD)(sizeof wbuf / sizeof wbuf[0]));
	if (wn == 0 || wn >= (DWORD)(sizeof wbuf / sizeof wbuf[0])) {
		wchar_t wdrv[64], wpath[3968];
		DWORD dn = GetEnvironmentVariableW(L"HOMEDRIVE", wdrv, (DWORD)(sizeof wdrv / sizeof wdrv[0]));
		DWORD pn = GetEnvironmentVariableW(L"HOMEPATH", wpath, (DWORD)(sizeof wpath / sizeof wpath[0]));
		if (dn > 0 && dn < (DWORD)(sizeof wdrv / sizeof wdrv[0]) && pn > 0 &&
		    pn < (DWORD)(sizeof wpath / sizeof wpath[0]) && dn + pn < (DWORD)(sizeof wbuf / sizeof wbuf[0])) {
			memcpy(wbuf, wdrv, (size_t)dn * sizeof(wchar_t));
			memcpy(wbuf + dn, wpath, (size_t)(pn + 1) * sizeof(wchar_t));
			wn = dn + pn;
		}
	}
	if (wn > 0 && wn < (DWORD)(sizeof wbuf / sizeof wbuf[0])) {
		int n = WideCharToMultiByte(CP_UTF8, 0, wbuf, -1, buf, (int)sizeof buf, NULL, NULL);
		if (n > 1)
			return mk_cstr(buf);
	}
	return mk_cstr("C:\\");
#else
	const char *h = getenv("HOME");
	return mk_cstr((h && h[0]) ? h : "/");
#endif
}

DEF(p_namestring)
{
	if (!STRP(A0))
		type_err(A0, "a pathname or string", form);
	return A0;
}

void builtin_env_init(void)
{
	defprim("GET-UNIVERSAL-TIME", p_get_universal_time, 0, 0);
	defprim("MACHINE-TYPE", p_machine_type, 0, 0);
	defprim("MACHINE-VERSION", p_machine_version, 0, 0);
	defprim("SOFTWARE-TYPE", p_software_type, 0, 0);
	defprim("SOFTWARE-VERSION", p_software_version, 0, 0);
	defprim("LISP-IMPLEMENTATION-TYPE", p_lisp_impl_type, 0, 0);
	defprim("LISP-IMPLEMENTATION-VERSION", p_lisp_impl_version, 0, 0);
	defprim("USER-HOMEDIR-PATHNAME", p_user_homedir_pathname, 0, 0);
	defprim("NAMESTRING", p_namestring, 1, 1);
}
