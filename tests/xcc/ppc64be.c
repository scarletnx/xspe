/* SPDX-License-Identifier: GPL-3.0-or-later */
/* End-to-end big-endian C program for cbcaot_ppc64 execution on isa.ppc:ppu-step:
 * exercises big-endian global/stack scalars (8/16/32/64-bit), union narrowing loads,
 * unaligned 64-bit struct fields (DS-form displacement fallback), bit-fields,
 * acquire/release loads/stores (lda/stl), native big-endian 1/2/4/8-byte atomics,
 * and indirect calls through a big-endian function pointer table in .data.
 * Returns 0 on full pass, or a non-zero step code identifying the first failure. */
#include <stdint.h>

static uint16_t g_u16 = 0x1234u;
static uint32_t g_u32 = 0x12345678u;
static uint64_t g_u64 = 0x0123456789ABCDEFull;

struct __attribute__((packed)) unaligned_s {
	uint16_t tag;
	uint64_t val;
	uint16_t tail;
};

static struct unaligned_s g_packed = { 0xCAFEu, 0x1122334455667788ull, 0xBEEFu };

struct bf_s {
	unsigned a : 4;
	unsigned b : 12;
	unsigned c : 16;
};

static struct bf_s g_bf = { 0xAu, 0xBCDu, 0xEF01u };

union narrow_u {
	uint32_t w;
	uint16_t h[2];
	uint8_t b[4];
};

static uint8_t  g_a8  = 0x10u;
static uint16_t g_a16 = 0x1234u;
static uint32_t g_a32 = 0x11223344u;
static uint64_t g_a64 = 0x0102030405060708ull;

static int fn_add(int x) { return x + 7; }
static int fn_mul(int x) { return x * 3; }

typedef int (*fn_t)(int);
static fn_t g_fntab[2] = { fn_add, fn_mul };

static int check_union_narrow(uint32_t v)
{
	volatile union narrow_u u;
	u.w = v;
	if (u.b[0] != 0x11u || u.b[1] != 0x22u || u.b[2] != 0x33u || u.b[3] != 0x44u)
		return 10;
	if (u.h[0] != 0x1122u || u.h[1] != 0x3344u)
		return 11;
	/* Non-volatile local union: exercises aot-opt-value & aot-mem2reg-fn BE narrowing guard */
	union narrow_u loc;
	loc.w = v;
	if (loc.b[0] != 0x11u || loc.h[0] != 0x1122u)
		return 12;
	return 0;
}

int main(void)
{
	/* 1. Big-endian global initialisers (both typed loads and raw MSB byte order) */
	if (g_u16 != 0x1234u) return 1;
	if (((const uint8_t *)&g_u16)[0] != 0x12u || ((const uint8_t *)&g_u16)[1] != 0x34u) return 2;
	if (g_u32 != 0x12345678u) return 3;
	if (((const uint8_t *)&g_u32)[0] != 0x12u || ((const uint8_t *)&g_u32)[3] != 0x78u) return 4;
	if (g_u64 != 0x0123456789ABCDEFull) return 5;
	if (((const uint8_t *)&g_u64)[0] != 0x01u || ((const uint8_t *)&g_u64)[7] != 0xEFu) return 6;

	/* 2. Packed unaligned 64-bit struct field (offset +2: tests DS-form alignment handling) */
	if (g_packed.tag != 0xCAFEu || g_packed.val != 0x1122334455667788ull || g_packed.tail != 0xBEEFu)
		return 7;
	g_packed.val = 0x8877665544332211ull;
	if (g_packed.val != 0x8877665544332211ull) return 8;
	if (((const uint8_t *)&g_packed)[2] != 0x88u || ((const uint8_t *)&g_packed)[9] != 0x11u) return 9;

	/* 3. Union narrowing loads (volatile and local mem2reg/opt guarded) */
	int ur = check_union_narrow(0x11223344u);
	if (ur != 0) return ur;

	/* 4. Big-endian bit-fields */
	if (g_bf.a != 0xAu || g_bf.b != 0xBCDu || g_bf.c != 0xEF01u) return 13;
	if (((const uint8_t *)&g_bf)[0] != 0xABu || ((const uint8_t *)&g_bf)[1] != 0xCDu) return 14;

	/* 5. Acquire/release loads and stores (32-bit and 64-bit lda #x22, stl #x23) + signed narrow loads */
	__atomic_store_n(&g_u32, 0xA1B2C3D4u, __ATOMIC_RELEASE);
	if (__atomic_load_n(&g_u32, __ATOMIC_ACQUIRE) != 0xA1B2C3D4u) return 15;
	if (((const uint8_t *)&g_u32)[0] != 0xA1u) return 16;
	__atomic_store_n(&g_u64, 0x8090A0B0C0D0E0F0ull, __ATOMIC_RELEASE);
	if (__atomic_load_n(&g_u64, __ATOMIC_ACQUIRE) != 0x8090A0B0C0D0E0F0ull) return 17;
	if (*(const volatile int8_t *)&g_u32 != (int8_t)-95) return 18;
	if (*(const volatile int16_t *)&g_u32 != (int16_t)-24142) return 19;

	/* 6. Native big-endian 1/2/4/8-byte atomics (CAS, fetch_add, fetch_and/or/xor, exchange) */
	uint8_t e8 = 0x10u;
	if (!__atomic_compare_exchange_n(&g_a8, &e8, 0x20u, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)) return 20;
	if (__atomic_fetch_add(&g_a8, 0x05u, __ATOMIC_SEQ_CST) != 0x20u || g_a8 != 0x25u) return 21;

	uint16_t e16 = 0x1234u;
	if (!__atomic_compare_exchange_n(&g_a16, &e16, 0x20FEu, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)) return 22;
	if (__atomic_fetch_add(&g_a16, 0x0003u, __ATOMIC_SEQ_CST) != 0x20FEu) return 23;
	if (g_a16 != 0x2101u || ((const uint8_t *)&g_a16)[0] != 0x21u || ((const uint8_t *)&g_a16)[1] != 0x01u)
		return 24;
	if (__atomic_fetch_or(&g_a16, 0x00F0u, __ATOMIC_SEQ_CST) != 0x2101u || g_a16 != 0x21F1u) return 25;
	if (__atomic_fetch_and(&g_a16, 0xFF0Fu, __ATOMIC_SEQ_CST) != 0x21F1u || g_a16 != 0x2101u) return 26;
	if (__atomic_fetch_xor(&g_a16, 0x0101u, __ATOMIC_SEQ_CST) != 0x2101u || g_a16 != 0x2000u) return 27;
	if (__atomic_exchange_n(&g_a16, 0x3456u, __ATOMIC_SEQ_CST) != 0x2000u || g_a16 != 0x3456u) return 28;

	uint32_t e32 = 0x11223344u;
	if (!__atomic_compare_exchange_n(&g_a32, &e32, 0x0000FFFFu, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)) return 30;
	if (__atomic_fetch_add(&g_a32, 2u, __ATOMIC_SEQ_CST) != 0x0000FFFFu) return 31;
	if (g_a32 != 0x00010001u || ((const uint8_t *)&g_a32)[1] != 0x01u || ((const uint8_t *)&g_a32)[3] != 0x01u)
		return 32;
	/* Mismatching CAS must leave memory untouched and update expected */
	uint32_t bad32 = 0xDEADu;
	if (__atomic_compare_exchange_n(&g_a32, &bad32, 0xBEEFu, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)) return 33;
	if (bad32 != 0x00010001u || g_a32 != 0x00010001u) return 34;

	uint64_t e64 = 0x0102030405060708ull;
	if (!__atomic_compare_exchange_n(&g_a64, &e64, 0x00000000FFFFFFFFull, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST))
		return 40;
	if (__atomic_fetch_add(&g_a64, 1ull, __ATOMIC_SEQ_CST) != 0x00000000FFFFFFFFull) return 41;
	if (g_a64 != 0x0000000100000000ull || ((const uint8_t *)&g_a64)[3] != 0x01u || ((const uint8_t *)&g_a64)[4] != 0x00u)
		return 42;

	/* 7. Indirect call through a big-endian function pointer table in .data */
	volatile int idx = 0;
	int r0 = g_fntab[idx](10);
	idx = 1;
	int r1 = g_fntab[idx](r0);
	if (r0 != 17 || r1 != 51) return 50;

	return 0;
}

int __xcc_start(void)
{
	return main();
}
