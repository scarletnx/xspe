/* SPDX-License-Identifier: GPL-3.0-or-later */
/* tools/xcc's addresses with an offset and its folded constants (lower.c, addr_off and gen): a member's
 * offset and a constant index taken by the load or store itself, below and above the address and past 16
 * bits; members of members, of arrays and through pointers, assigned, compound-assigned and incremented; an
 * aggregate member's address; integer constant expressions of every operator, signed and unsigned, wide and
 * narrow; and masks of the low 8, 16 and 32 bits on wider and as wide types. check(k) is one answer each
 * (driver.c). */
#include <stdint.h>

struct inner {
	uint8_t tag;
	int16_t half;
	uint32_t word;
};

struct outer {
	uint64_t head;
	struct inner in[3];
	int32_t tail[4];
};

struct far {
	char pad[40000];
	int32_t at;
};

static struct outer g_o = {7, {{1, -2, 3}, {4, -5, 6}, {7, -8, 9}}, {10, 20, 30, 40}};
static struct far g_far;
static int64_t g_arr[8] = {1, 2, 3, 4, 5, 6, 7, 8};

/* through a pointer to the middle: negative and positive constant indexes */
static int64_t
around(const int64_t *p)
{
	return p[-3] * 1000 + p[-1] * 100 + p[0] * 10 + p[2];
}

static int32_t
members(struct outer *o)
{
	o->in[1].half = -300;
	o->in[2].word += 5;
	o->tail[3]++;
	--o->in[0].tag;
	return o->in[1].half + (int32_t)o->in[2].word + o->tail[3] + o->in[0].tag;
}

static uint32_t
by_value(struct outer o)
{
	return o.in[2].word * 10 + (uint32_t)o.tail[1];
}

/* an aggregate member: its address, not a load */
static int32_t
middle(struct outer *o)
{
	struct inner *m = &o->in[1];
	int32_t *t = o->tail;

	return m->half + t[2];
}

static uint64_t
masks(uint64_t x, uint32_t y, int32_t s)
{
	uint64_t a = x & 0xff, b = 0xffff & x, c = x & 0xffffffffu;
	uint32_t d = y & 0xff, e = y & 0xffffffffu;
	int32_t f = s & 0xff;

	return (a ^ b ^ c) + d + e + (uint64_t)(uint32_t)f;
}

const int ncheck = 12;

uint64_t
check(int k)
{
	struct outer o = g_o;
	int64_t *p = &g_arr[4];

	switch (k) {
	case 0: return (uint64_t)around(p);
	case 1: return (uint64_t)members(&o) * 100000 + (uint64_t)(uint32_t)o.in[0].tag;
	case 2: return by_value(g_o);
	case 3: return (uint64_t)middle(&o);
	case 4:
		g_far.at = 123456;
		return (uint64_t)g_far.at + (uint64_t)((struct far *)&g_far)->pad[39999];
	case 5:
		g_arr[7] = -9;
		g_arr[0] += g_arr[7];
		return (uint64_t)g_arr[0];
	case 6: return (uint64_t)(-1 + (int64_t)~0u + (3 << 4) + (100 / 7) + (-100 % 7) + (1 ? 2 : 3));
	case 7: return (uint64_t)(unsigned char)300 + (uint64_t)(signed char)200 * 1000 + (uint64_t)(uint16_t)-1;
	case 8: return (uint64_t)((5 > 3) + (2 >= 9) * 10 + (0u - 1 > 1) * 100 + (-1 < 0u) * 1000 + !7 + (4 && 0) + (0 || 3));
	case 9: return (uint64_t)((int64_t)-8 >> 1) ^ (0xffffffffffffffffull >> 60) ^ (uint64_t)(-8 >> 1);
	case 10: return masks(0x1234567890abcdefull, 0xdeadbeefu, -5);
	case 11: return masks(0xffffffffffffffffull, 0xffffffffu, -1);
	}
	return 0;
}
