/* SPDX-License-Identifier: GPL-3.0-or-later
 * An object that a loop uses at every turn is in a register, though some arms of the loop call (tools/xcc/src/irreg.lisp):
 * w, i and n are read at each turn, and each of a to f in some arms of the switch alone. */
typedef unsigned long long u64;
typedef unsigned int u32;
__attribute__((noinline)) u64 far(u64 v, u32 k)
{
	return (v << k | v >> (64 - k - 1) ) * 0x9E3779B97F4A7C15ull;
}
u64 turns(const u32 *w, u32 n, u64 a, u64 b, u64 c, u64 d, u64 e, u64 f)
{
	for (u32 i = 0; i < n; i++) {
		u32 v = w[i];
		switch (v & 15) {
		case 0: a = far(a, 0); break;
		case 1: b = far(b, 1); break;
		case 2: c = far(c, 2); break;
		case 3: d = far(d, 3); break;
		case 4: e = far(e, 4); break;
		case 5: f = far(f, 5); break;
		case 6: a = far(b, 6); break;
		case 7: b = far(c, 7); break;
		default: a += v ^ f; b += a * 3; c ^= b; d += c; e ^= d; f += e; break;
		}
	}
	return a ^ b ^ c ^ d ^ e ^ f;
}
