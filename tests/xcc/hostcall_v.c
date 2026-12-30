/* SPDX-License-Identifier: GPL-3.0-or-later */
/* A host function with variable arguments (hostcall.cmake): each argument list has its own signature, including
 * a double (-DFLT) or a second call with fewer integer arguments (-DTWO). */
long host_sys(long nr, ...);

int
main(void)
{
	char c = 1;
	long r = host_sys(3, c, "hi", 5ull);
#ifdef FLT
	r += host_sys(3, 1.0);
#endif
#ifdef TWO
	r += host_sys(3, 1);
#endif
	return (int)r;
}
