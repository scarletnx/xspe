/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Regression test for AArch64 cbcaot constant folding (winpass.lisp + fpreg.lisp),
 * b.cond-over-b branch inversion, and redundant ubfx 0,32 elimination. */
#include <stdint.h>

#if defined(A64OPT_XCC_SYS)
#include <xcc/sys.h>
#else
#include <stdio.h>
#endif

static uint64_t
mix64(uint64_t h, uint64_t v)
{
	h ^= v;
	h *= 1099511628211ULL;
	return h;
}

__attribute__((noinline))
static uint32_t
const_alu32(uint32_t x, uint32_t y)
{
	uint32_t r = x;

	r = (r + 1u) ^ (y + 4095u);
	r = (r + 4096u) - 4095u;
	r = (r - 4096u) + 0x80000000u;
	r = (r + 0x12345678u) ^ (r - 1u);
	r = (r & 0xFFu) + ((x & 0x55555555u) | 0xFFFFFF00u);
	r = (r ^ 0xFFFFFFFFu) ^ (y ^ 0x0F0F0F0Fu);
	r += (x * 8u) + (y * 5u) + (x * 9u) + (y * 0xFFFFFFFFu) + (x * 0x80000000u) + (y * 7u);
	r += (x << 3) ^ (y >> 2) ^ (uint32_t)((int32_t)x >> 5);
	r += (x << 17) ^ (y >> 31) ^ (uint32_t)((int32_t)y >> 31);
	r += (0u - x) ^ (y & 0x12345678u);
	return r;
}

__attribute__((noinline))
static uint64_t
const_alu64(uint64_t x, uint64_t y)
{
	uint64_t r = x;

	r = (r + 1ULL) ^ (y + 4095ULL);
	r = (r + 4096ULL) - 4095ULL;
	r = (r - 4096ULL) + 0x12345678ULL;
	r = (r & 0xFFULL) + ((x & 0x55555555ULL) | 0xFFFFFF00ULL);
	r = (r ^ 0xFFFFFFFFFFFFFFFFULL) ^ (y ^ 0x0F0F0F0FULL);
	r += (x * 16ULL) + (y * 9ULL) + (x * 33ULL) + (y * (uint64_t)-1LL) + (y * 7ULL);
	r += (x << 7) ^ (y >> 33) ^ (uint64_t)((int64_t)x >> 13);
	r += (0ULL - x) ^ (y & 0x12345678ULL);
	return r;
}

__attribute__((noinline))
static uint32_t
cross_block_loop(const uint32_t *a, uint32_t *out, int n, int mode)
{
	uint32_t acc = 0;
	uint32_t k_big = 0x12345678u;
	int i;

	for (i = 0; i < n; i++) {
		uint32_t v = a[i];

		if (v == 0u) {
			out[i] = 0u;
			acc += k_big;
		} else if ((v & 0xFFu) == 7u) {
			uint32_t t = (v << 3) ^ k_big;
			out[i] = t;
			acc += t;
		} else if (v < 100u) {
			uint32_t t = (v + 17u) ^ 0x55555555u;
			out[i] = t;
			acc -= t;
		} else if ((int32_t)v < -5) {
			uint32_t t = (uint32_t)((int32_t)v >> 2) - 3u;
			out[i] = t;
			acc += t ^ k_big;
		} else {
			uint32_t t = (v >> 2) + 4096u;
			out[i] = (mode & 1) ? 0u : t;
			acc += t;
		}
	}
	return acc;
}

__attribute__((noinline))
static uint64_t
cmp_edges32(int32_t s, uint32_t u)
{
	uint64_t r = 0;

	/* Materialized 0/1 compares (signed & unsigned, positive & negative immediates, both operand orders) */
	r = (r << 1) | (uint64_t)(s == 0);
	r = (r << 1) | (uint64_t)(s != 0);
	r = (r << 1) | (uint64_t)(s < -1);
	r = (r << 1) | (uint64_t)(s <= -1);
	r = (r << 1) | (uint64_t)(s < -4095);
	r = (r << 1) | (uint64_t)(s <= -4096);
	r = (r << 1) | (uint64_t)(s < 4095);
	r = (r << 1) | (uint64_t)(s <= 4096);
	r = (r << 1) | (uint64_t)(-5 < s);
	r = (r << 1) | (uint64_t)(-5 <= s);
	r = (r << 1) | (uint64_t)(17 < s);
	r = (r << 1) | (uint64_t)(17 <= s);
	/* Unsigned compares against negative sign-extended 32-bit immediates (cmn carry flag check!) */
	r = (r << 1) | (uint64_t)(u == 0xFFFFFFFFu);
	r = (r << 1) | (uint64_t)(u < 0xFFFFFFFFu);
	r = (r << 1) | (uint64_t)(u <= 0xFFFFFFFFu);
	r = (r << 1) | (uint64_t)(u < 0xFFFFFFFBu);
	r = (r << 1) | (uint64_t)(u <= 0xFFFFFFFBu);
	r = (r << 1) | (uint64_t)(u < 0xFFFFF001u);
	r = (r << 1) | (uint64_t)(u <= 0xFFFFF000u);
	r = (r << 1) | (uint64_t)(0xFFFFFFFBu < u);
	r = (r << 1) | (uint64_t)(0xFFFFFFFBu <= u);
	r = (r << 1) | (uint64_t)(u < 0x80000000u);
	r = (r << 1) | (uint64_t)(s < (-2147483647 - 1));
	r = (r << 1) | (uint64_t)(s <= (-2147483647 - 1));

	/* Branch-fused compares */
	if (u == 0u) r ^= 0x100ULL;
	if (u != 0u) r ^= 0x200ULL;
	if (s < -1) r ^= 0x400ULL;
	if (s >= -4096) r ^= 0x800ULL;
	if (u < 0xFFFFFFFBu) r ^= 0x1000ULL;
	if (u >= 0xFFFFF000u) r ^= 0x2000ULL;
	if (4095 < s) r ^= 0x4000ULL;
	if (0xFFFFF001u <= u) r ^= 0x8000ULL;
	return r;
}

__attribute__((noinline))
static uint64_t
cmp_edges64(int64_t s, uint64_t u)
{
	uint64_t r = 0;

	r = (r << 1) | (uint64_t)(s == 0);
	r = (r << 1) | (uint64_t)(s != 0);
	r = (r << 1) | (uint64_t)(s < -1);
	r = (r << 1) | (uint64_t)(s <= -4096);
	r = (r << 1) | (uint64_t)(-5 < s);
	r = (r << 1) | (uint64_t)(u < (uint64_t)-1LL);
	r = (r << 1) | (uint64_t)(u <= (uint64_t)-5LL);
	r = (r << 1) | (uint64_t)((uint64_t)-4095LL < u);
	r = (r << 1) | (uint64_t)(u < 4096ULL);

	if (u == 0ULL) r ^= 0x100ULL;
	if (u != 0ULL) r ^= 0x200ULL;
	if (s < -4095) r ^= 0x400ULL;
	if (u >= (uint64_t)-5LL) r ^= 0x800ULL;
	if (u < (uint64_t)-4096LL) r ^= 0x1000ULL;
	return r;
}

__attribute__((noinline))
static uint32_t
fp_branch_edges(double a, double b, float fa, float fb)
{
	uint32_t r = 0;

	if (a == b) r |= 1u << 0;
	if (a != b) r |= 1u << 1;
	if (a < b)  r |= 1u << 2;
	if (a <= b) r |= 1u << 3;
	if (a > b)  r |= 1u << 4;
	if (a >= b) r |= 1u << 5;
	if (!(a < b)) r |= 1u << 6;
	if (!(a <= b)) r |= 1u << 7;
	if (fa == fb) r |= 1u << 8;
	if (fa != fb) r |= 1u << 9;
	if (fa < fb)  r |= 1u << 10;
	if (fa <= fb) r |= 1u << 11;
	if (fa > fb)  r |= 1u << 12;
	if (fa >= fb) r |= 1u << 13;
	return r;
}

__attribute__((noinline))
static void
zero_stores(uint8_t *b8, uint16_t *b16, uint32_t *b32, uint64_t *b64, int n)
{
	int i;

	b8[0] = 0;
	b16[1] = 0;
	b32[2] = 0;
	b64[3] = 0;
	for (i = 0; i < n; i++) {
		b8[i] = 0;
		b16[i] = 0;
		b32[i] = 0;
		b64[i] = 0;
	}
}

__attribute__((noinline))
static uint64_t
ops32_and_ubfx(uint32_t a, uint32_t b, uint32_t s, uint64_t big, const float *fp)
{
	uint32_t c = a + b;
	uint32_t m = c * b;
	uint32_t l = m << (s & 31u);
	uint32_t ar = (uint32_t)((int32_t)l >> (s & 31u));
	uint32_t lr = ar >> (s & 31u);
	uint64_t z_red = (uint64_t)lr + (uint64_t)m;
	/* Upper 32 bits of sum64 are non-zero; zext32 MUST clear bits 32..63 even
	 * when an FP 32-bit load (LDR S<n>, V=1) executes between add64 and zext32. */
	uint64_t sum64 = big + 0x123456789ABCDEF0ULL;
	float fv = fp[0] + fp[1];
	uint64_t z_req = (uint64_t)(uint32_t)sum64;
	uint32_t fi = (uint32_t)(int32_t)(fv * 16.0f);

	return (z_red << 1) ^ z_req ^ (z_req >> 32) ^ (uint64_t)fi;
}

static uint32_t g_in[12] = {
	0u, 7u, 0x107u, 50u, 99u, 100u, 0xFFFFFFF0u, 0xFFFFFFFBu,
	0x80000000u, 0x7FFFFFFFu, 0x12345678u, 0xFFFFFFFFu
};
static uint32_t g_out[12];
static uint8_t g_b8[8];
static uint16_t g_b16[8];
static uint32_t g_b32[8];
static uint64_t g_b64[8];
static float g_flts[4] = { 1.25f, 2.5f, -3.75f, 4.5f };

static uint64_t
run_all(void)
{
	static const uint32_t v32[] = {
		0u, 1u, 7u, 4095u, 4096u, 0x7FFFFFFFu, 0x80000000u,
		0xFFFFF000u, 0xFFFFF001u, 0xFFFFFFFBu, 0xFFFFFFFFu, 0x12345678u
	};
	static const uint64_t v64[] = {
		0ULL, 1ULL, 4095ULL, 4096ULL, 0x7FFFFFFFULL, 0x80000000ULL,
		0xFFFFFFFFFFFFF000ULL, 0xFFFFFFFFFFFFF001ULL, 0xFFFFFFFFFFFFFFFBULL,
		0xFFFFFFFFFFFFFFFFULL, 0x123456789ABCDEF0ULL
	};
	uint64_t h = 14695981039346656037ULL;
	int i, j;

	for (i = 0; i < 12; i++) {
		j = i + 5;
		if (j >= 12) j -= 12;
		h = mix64(h, const_alu32(v32[i], v32[j]));
	}
	for (i = 0; i < 11; i++) {
		j = i + 3;
		if (j >= 11) j -= 11;
		h = mix64(h, const_alu64(v64[i], v64[j]));
	}

	h = mix64(h, cross_block_loop(g_in, g_out, 12, 0));
	for (i = 0; i < 12; i++)
		h = mix64(h, g_out[i]);
	h = mix64(h, cross_block_loop(g_in, g_out, 12, 1));
	for (i = 0; i < 12; i++)
		h = mix64(h, g_out[i]);

	for (i = 0; i < 12; i++)
		h = mix64(h, cmp_edges32((int32_t)v32[i], v32[i]));
	for (i = 0; i < 11; i++)
		h = mix64(h, cmp_edges64((int64_t)v64[i], v64[i]));

	{
		double z = 0.0;
		double nan_d = z / z;
		double dvals[6] = { -2.5, -0.0, 0.0, 1.5, 1.0 / z, nan_d };
		float zf = 0.0f;
		float nan_f = zf / zf;
		float fvals[6] = { -2.5f, -0.0f, 0.0f, 1.5f, 1.0f / zf, nan_f };

		for (i = 0; i < 6; i++)
			for (j = 0; j < 6; j++)
				h = mix64(h, fp_branch_edges(dvals[i], dvals[j], fvals[i], fvals[j]));
	}

	for (i = 0; i < 8; i++) {
		g_b8[i] = 0xAAu;
		g_b16[i] = 0xBEEFu;
		g_b32[i] = 0xDEADBEEFu;
		g_b64[i] = 0xCAFEBABE12345678ULL;
	}
	zero_stores(g_b8, g_b16, g_b32, g_b64, 6);
	for (i = 0; i < 8; i++) {
		h = mix64(h, g_b8[i]);
		h = mix64(h, g_b16[i]);
		h = mix64(h, g_b32[i]);
		h = mix64(h, g_b64[i]);
	}

	for (i = 0; i < 12; i++) {
		int k = i + 7;
		if (k >= 12) k -= 12;
		j = i >= 11 ? i - 11 : i;
		h = mix64(h, ops32_and_ubfx(v32[i], v32[k], (uint32_t)(i * 3), v64[j], &g_flts[i & 2]));
	}

	return h;
}

#if defined(A64OPT_XCC_SYS)
void __xcc_start(void)
{
	static const char hex[] = "0123456789abcdef";
	char buf[17];
	uint64_t h = run_all();
	int i;

	for (i = 0; i < 16; i++)
		buf[i] = hex[(h >> ((15 - i) * 4)) & 15u];
	buf[16] = '\n';
	__xcc_sys(XCC_SYS_WRITE, 1, (long long)(uintptr_t)buf, 17, 0, 0, 0);
	__xcc_sys(XCC_SYS_EXIT, 0, 0, 0, 0, 0, 0);
}
#else
int
main(void)
{
	uint64_t h = run_all();
	printf("%016llx\n", (unsigned long long)h);
	return 0;
}
#endif
