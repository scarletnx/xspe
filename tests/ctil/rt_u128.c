/* rt_u128.c - dual-branch unit test for ctilrt.h 128-bit helpers (checked and CTIL_UNCHECKED)
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <setjmp.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "ctilrt.h"

static jmp_buf trap_env;
static volatile int trap_hit;
static const char *volatile trap_what;

void kit_trap(const char *what, const char *where)
{
	trap_hit = 1;
	trap_what = what;
	(void)where;
	longjmp(trap_env, 1);
}

/* Poison a stack frame so uninitialized locals in unchecked paths show up reliably. */
static void poison_stack(void)
{
	volatile uint64_t junk[32];
	for (size_t i = 0; i < 32; i++)
		junk[i] = UINT64_C(0xDEADBEEFCAFEBABE) ^ (i * UINT64_C(0x0101010101010101));
}

static kit_u128 dyn128(uint64_t hi, uint64_t lo)
{
	volatile uint64_t vh = hi;
	volatile uint64_t vl = lo;
	return kit_mk128(vh, vl);
}

static uint64_t dyn64(uint64_t v)
{
	volatile uint64_t vv = v;
	return vv;
}

static int fail_count;

static void check_eq128(const char *name, kit_u128 got, uint64_t ehi, uint64_t elo)
{
	if (got.hi != ehi || got.lo != elo) {
		fprintf(stderr, "FAIL %s: got (%016llx, %016llx), expected (%016llx, %016llx)\n",
			name, (unsigned long long)got.hi, (unsigned long long)got.lo,
			(unsigned long long)ehi, (unsigned long long)elo);
		fail_count++;
	}
}

static void check_int(const char *name, int got, int exp)
{
	if (got != exp) {
		fprintf(stderr, "FAIL %s: got %d, expected %d\n", name, got, exp);
		fail_count++;
	}
}

enum op128_kind { OP_ADDS, OP_SUBS, OP_ADDU, OP_SHL_CHK, OP_SHLS_CHK };

static void test_checked_or_unchecked(const char *name, enum op128_kind kind,
				      uint64_t ahi, uint64_t alo, uint64_t bhi, uint64_t blo,
				      int expect_ovf, uint64_t ehi, uint64_t elo)
{
	kit_u128 a = dyn128(ahi, alo);
	kit_u128 b = dyn128(bhi, blo);
	kit_u128 r = kit_mk128(UINT64_C(0x5555555555555555), UINT64_C(0xAAAAAAAAAAAAAAAA));
	trap_hit = 0;
	trap_what = NULL;
	poison_stack();
	if (setjmp(trap_env) == 0) {
		switch (kind) {
		case OP_ADDS:
			r = kit_adds128(a, b, name);
			break;
		case OP_SUBS:
			r = kit_subs128(a, b, name);
			break;
		case OP_ADDU:
			r = kit_addu128(a, b, name);
			break;
		case OP_SHL_CHK:
			r = kit_shl128_chk(a, dyn64(blo), 128u, name);
			break;
		case OP_SHLS_CHK:
			r = kit_shl128s_chk(a, dyn64(blo), name);
			break;
		}
	}
#ifdef CTIL_UNCHECKED
	(void)expect_ovf;
	if (trap_hit) {
		fprintf(stderr, "FAIL %s [unchecked]: unexpected trap (%s)\n", name, trap_what ? trap_what : "?");
		fail_count++;
		return;
	}
	check_eq128(name, r, ehi, elo);
#else
	if (expect_ovf) {
		if (!trap_hit) {
			fprintf(stderr, "FAIL %s [checked]: expected overflow trap, got (%016llx, %016llx)\n",
				name, (unsigned long long)r.hi, (unsigned long long)r.lo);
			fail_count++;
		}
	} else {
		if (trap_hit) {
			fprintf(stderr, "FAIL %s [checked]: unexpected trap (%s)\n", name, trap_what ? trap_what : "?");
			fail_count++;
			return;
		}
		check_eq128(name, r, ehi, elo);
	}
#endif
}

int main(void)
{
	const uint64_t U64MAX = UINT64_MAX;
	const uint64_t S128_MAX_HI = UINT64_C(0x7FFFFFFFFFFFFFFF);
	const uint64_t S128_MIN_HI = UINT64_C(0x8000000000000000);

	/* adds128: exact cases (including 64-bit carry and sign crossing) and signed overflows */
	test_checked_or_unchecked("adds128_zero", OP_ADDS, 0, 0, 0, 0, 0, 0, 0);
	test_checked_or_unchecked("adds128_carry_lo", OP_ADDS, 0, U64MAX, 0, 1, 0, 1, 0);
	test_checked_or_unchecked("adds128_carry_both", OP_ADDS, 41, U64MAX, 1, 1, 0, 43, 0);
	test_checked_or_unchecked("adds128_neg1_plus_1", OP_ADDS, U64MAX, U64MAX, 0, 1, 0, 0, 0);
	test_checked_or_unchecked("adds128_neg_exact_min", OP_ADDS, UINT64_C(0xC000000000000000), 0,
				  UINT64_C(0xC000000000000000), 0, 0, S128_MIN_HI, 0);
	test_checked_or_unchecked("adds128_max_plus_0", OP_ADDS, S128_MAX_HI, U64MAX, 0, 0, 0, S128_MAX_HI, U64MAX);
	test_checked_or_unchecked("adds128_pos_ovf", OP_ADDS, S128_MAX_HI, U64MAX, 0, 1, 1, S128_MIN_HI, 0);
	test_checked_or_unchecked("adds128_neg_ovf", OP_ADDS, S128_MIN_HI, 0, U64MAX, U64MAX, 1, S128_MAX_HI, U64MAX);
	test_checked_or_unchecked("adds128_min_plus_min", OP_ADDS, S128_MIN_HI, 0, S128_MIN_HI, 0, 1, 0, 0);

	/* subs128: exact cases (including 64-bit borrow) and signed overflows */
	test_checked_or_unchecked("subs128_zero", OP_SUBS, 0, 0, 0, 0, 0, 0, 0);
	test_checked_or_unchecked("subs128_borrow_lo", OP_SUBS, 1, 0, 0, 1, 0, 0, U64MAX);
	test_checked_or_unchecked("subs128_0_minus_1", OP_SUBS, 0, 0, 0, 1, 0, U64MAX, U64MAX);
	test_checked_or_unchecked("subs128_neg_max", OP_SUBS, 0, 0, S128_MAX_HI, U64MAX, 0, S128_MIN_HI, 1);
	test_checked_or_unchecked("subs128_min_minus_0", OP_SUBS, S128_MIN_HI, 0, 0, 0, 0, S128_MIN_HI, 0);
	test_checked_or_unchecked("subs128_0_minus_min", OP_SUBS, 0, 0, S128_MIN_HI, 0, 1, S128_MIN_HI, 0);
	test_checked_or_unchecked("subs128_min_minus_1", OP_SUBS, S128_MIN_HI, 0, 0, 1, 1, S128_MAX_HI, U64MAX);
	test_checked_or_unchecked("subs128_max_minus_neg1", OP_SUBS, S128_MAX_HI, U64MAX, U64MAX, U64MAX, 1, S128_MIN_HI, 0);
	test_checked_or_unchecked("subs128_pos_minus_neg_borrow_ovf", OP_SUBS,
				  UINT64_C(0x4000000000000000), 0, UINT64_C(0xBFFFFFFFFFFFFFFF), U64MAX,
				  1, S128_MIN_HI, 1);

	/* addu128: exact cases (including bit-127 carry which is valid unsigned) and unsigned overflows */
	test_checked_or_unchecked("addu128_zero", OP_ADDU, 0, 0, 0, 0, 0, 0, 0);
	test_checked_or_unchecked("addu128_carry_lo", OP_ADDU, 0, U64MAX, 0, 1, 0, 1, 0);
	test_checked_or_unchecked("addu128_into_bit127", OP_ADDU, S128_MAX_HI, U64MAX, 0, 1, 0, S128_MIN_HI, 0);
	test_checked_or_unchecked("addu128_max_plus_0", OP_ADDU, U64MAX, U64MAX, 0, 0, 0, U64MAX, U64MAX);
	test_checked_or_unchecked("addu128_max_plus_1", OP_ADDU, U64MAX, U64MAX, 0, 1, 1, 0, 0);
	test_checked_or_unchecked("addu128_max_plus_max", OP_ADDU, U64MAX, U64MAX, U64MAX, U64MAX, 1, U64MAX, U64MAX - 1);
	test_checked_or_unchecked("addu128_hi_ovf_with_lo", OP_ADDU, S128_MIN_HI, 5, S128_MIN_HI, 7, 1, 0, 12);

	/* shl128_chk & shl128s_chk: boundary shifts 0, 1, 63, 64, 65, 127, 128 */
	test_checked_or_unchecked("shl128_chk_zero_shift", OP_SHL_CHK, U64MAX, U64MAX, 0, 0, 0, U64MAX, U64MAX);
	test_checked_or_unchecked("shl128_chk_zero_val_128", OP_SHL_CHK, 0, 0, 0, 128, 0, 0, 0);
	test_checked_or_unchecked("shl128_chk_64_ok", OP_SHL_CHK, 0, UINT64_C(0x123456789ABCDEF0), 0, 64,
				  0, UINT64_C(0x123456789ABCDEF0), 0);
	test_checked_or_unchecked("shl128_chk_64_ovf", OP_SHL_CHK, 1, 0, 0, 64, 1, 0, 0);
	test_checked_or_unchecked("shl128_chk_127_ok", OP_SHL_CHK, 0, 1, 0, 127, 0, S128_MIN_HI, 0);
	test_checked_or_unchecked("shl128_chk_128_ovf", OP_SHL_CHK, 0, 1, 0, 128, 1, 0, 0);
	test_checked_or_unchecked("shl128s_chk_neg1_127_ok", OP_SHLS_CHK, U64MAX, U64MAX, 0, 127, 0, S128_MIN_HI, 0);
	test_checked_or_unchecked("shl128s_chk_pos1_127_ovf", OP_SHLS_CHK, 0, 1, 0, 127, 1, S128_MIN_HI, 0);
	test_checked_or_unchecked("shl128s_chk_neg1_128_ovf", OP_SHLS_CHK, U64MAX, U64MAX, 0, 128, 1, 0, 0);

	/* Unchecked bitwise/shift/compare helpers */
	check_eq128("shl128_63", kit_shl128(dyn128(0, 1), dyn64(63)), 0, S128_MIN_HI);
	check_eq128("shl128_64", kit_shl128(dyn128(0, 1), dyn64(64)), 1, 0);
	check_eq128("shl128_128", kit_shl128(dyn128(U64MAX, U64MAX), dyn64(128)), 0, 0);
	check_eq128("shr128_64", kit_shr128(dyn128(UINT64_C(0xFEDCBA9876543210), 1), dyn64(64)), 0, UINT64_C(0xFEDCBA9876543210));
	check_eq128("shr128_128", kit_shr128(dyn128(U64MAX, U64MAX), dyn64(128)), 0, 0);
	check_eq128("sar128_neg_64", kit_sar128(dyn128(S128_MIN_HI, 0), dyn64(64)), U64MAX, S128_MIN_HI);
	check_eq128("sar128_neg_128", kit_sar128(dyn128(S128_MIN_HI, 0), dyn64(128)), U64MAX, U64MAX);
	check_eq128("sar128_pos_128", kit_sar128(dyn128(S128_MAX_HI, U64MAX), dyn64(128)), 0, 0);
	check_eq128("low128_0", kit_low128(dyn128(U64MAX, U64MAX), 0), 0, 0);
	check_eq128("low128_64", kit_low128(dyn128(U64MAX, UINT64_C(0x1234)), 64), 0, UINT64_C(0x1234));
	check_eq128("low128_65", kit_low128(dyn128(U64MAX, UINT64_C(0x1234)), 65), 1, UINT64_C(0x1234));
	check_eq128("low128_128", kit_low128(dyn128(U64MAX, UINT64_C(0x1234)), 128), U64MAX, UINT64_C(0x1234));
	check_int("eq128_true", kit_eq128(dyn128(5, 7), dyn128(5, 7)), 1);
	check_int("eq128_false", kit_eq128(dyn128(5, 7), dyn128(5, 8)), 0);
	check_int("lt128_unsigned", kit_lt128(dyn128(S128_MAX_HI, U64MAX), dyn128(S128_MIN_HI, 0)), 1);
	check_int("lts128_signed", kit_lts128(dyn128(S128_MIN_HI, 0), dyn128(S128_MAX_HI, U64MAX)), 1);

	if (fail_count) {
		fprintf(stderr, "rt_u128: %d failures\n", fail_count);
		return 1;
	}
	return 0;
}
