/* SPDX-License-Identifier: GPL-3.0-or-later */
/* tools/xcc warnings (tests/xcc/warn.cmake): unused objects, bit-losing
 * conversions / constant overflow, and missing returns, plus clean cases that
 * must not warn */
#include <stdint.h>

#ifdef CASE_ALIGN
int local_align(void)
{
	_Alignas(8) int small[2];
	_Alignas(16) int exact[4];
	_Alignas(32) int wide[8];
	int line[16] __attribute__((aligned(64)));
	static _Alignas(64) int shared;
	return sizeof(small) + sizeof(exact) + sizeof(wide) + sizeof(line) + shared;
}
#endif

#ifdef CASE_CLEAN
extern int ext_var;
int pub_var = 1;
static inline int helper_inline(int x) { return x + 1; }
static int __attribute__((unused)) helper_attr(void) { return 0; }
static __attribute__((noreturn)) void die(void) { for (;;) {} }

int clean_fn(int a, int b __attribute__((unused)), int c, int *p, uint32_t u, double d)
{
	int used = a + ext_var + pub_var;
	int sized;
	int __attribute__((unused)) kept = 0;
	volatile int reg = 0;
	uint8_t ok_const = 42;
	uint8_t ok_mask = u & 0xffu;
	uint8_t ok_shift = u >> 24;
	uint8_t ok_cast = (uint8_t)u;
	float ok_flt = (float)d;
	int ok_f2i = (int)d;
	int ok_zero = 0.0;
	float ok_exact_i = 16777216;
	_Bool ok_bool = u;

	(void)c;
	*p = used + (int)sizeof(sized) + ok_const + ok_mask + ok_shift +
	    ok_cast + ok_f2i + ok_zero + (int)ok_flt + (int)ok_exact_i + ok_bool;
	if (a > 0)
		return *p + reg;
	else if (a == 0)
		die();
	else {
		switch (a) {
		case -1:
			return 1;
		default:
			return 2;
		}
	}
}

int clean_loop(void)
{
	for (;;)
		;
}

int main(void)
{
}
#endif

#ifdef CASE_UNUSED
static int unused_static_var = 1;
static int unused_static_fn(void) { return 7; }

int fn_unused(int used_p, int unused_p)
{
	int unused_local = 2;
	int only_set;

	only_set = used_p + 1;
	return used_p;
}
#endif

#ifdef CASE_CONV
static void take_u16(uint16_t v) { (void)v; }

int16_t fn_conv(int64_t big, double d, int i)
{
	uint8_t ovf_u8 = 300;
	int8_t ovf_s8 = 200;
	int32_t narrow_i32 = big;
	int i_from_d = d;
	float f_from_d = d;
	float f_from_i = i;

	take_u16(big);
	return narrow_i32 + ovf_u8 + ovf_s8 + i_from_d + (int)f_from_d + (int)f_from_i;
}
#endif

#ifdef CASE_RET
int missing_ret(int x)
{
	if (x)
		return 1;
}

int empty_ret(int x)
{
	if (x)
		return;
	return 0;
}

void val_ret(int x)
{
	return x;
}
#endif
