/* SPDX-License-Identifier: GPL-3.0-or-later
 * A static function with one direct call is lowered there, whatever its size (tools/xcc/src/linl.lisp, SPLICE): its
 * parameters and objects become the caller's. Each group is a way the two bodies could get into each other: names of
 * labels, a return in a loop, values of the caller's expression, structs, the order of the arguments. The names in_*
 * have to be gone from the listing and the names own_* to be there (onlycall.cmake). check(0) is the sum of all answers
 * (driver.c). */
#include <setjmp.h>

typedef unsigned u32;
typedef unsigned long long u64;
typedef struct { int a, b, c; } trio;
typedef struct { u64 v[9]; } wide;

#define NOINLINE __attribute__((noinline))
static u64 h = 0xcbf29ce484222325ull;
NOINLINE void say(u64 v) { h = (h ^ v) * 0x100000001b3ull; h ^= h >> 29; }
/* called in the middle of an expression, whose order is the compiler's choice: nothing but its result */
static volatile int three = 3;
NOINLINE int ask(int x) { return x * three + 1; }

/* a loop, and returns out of it, in a loop of the caller's with the same names of labels */
static int in_find(const int *p, int n, int want)
{
    int i = 0;
again:
    if (i == n) goto out;
    if (p[i] == want) return i;
    i++;
    goto again;
out:
    return -1;
}
NOINLINE int labels(const int *p, int n)
{
    int k = 0, sum = 0;
again:
    if (k == 6) goto out;
    sum = sum * 7 + in_find(p, n, k);
    k++;
    goto again;
out:
    return sum;
}

/* the caller's values wait while the body, which calls, runs */
static int in_mid(int x, int y)
{
    int s = 0;
    for (int i = x; i < y; i++) s += ask(i) ^ s;
    return s;
}
NOINLINE int waits(int a, int b, int c)
{
    return (a * 3 + c) ^ ((b - a) * (ask(a) + in_mid(a, b) * 5) - (c << 2)) + ask(c);
}

/* the arguments in their order, and a parameter that holds its value over the next ones' calls */
static int in_order(int a, int b, int c, int d)
{
    a += b; b ^= c; c -= d; d *= 3;
    while (a > 0) { a -= 11; b += c; if (b & 1) continue; if (d++ > 90) break; }
    return a + 2 * b + 4 * c + 8 * d;
}
NOINLINE int order(int x) { return in_order(ask(x), ask(x + 1), x, ask(x + 2)); }

/* more parameters than registers */
static u64 in_many(u32 a, unsigned char b, short c, u64 d, int e, float f, double g, signed char i, u32 j, u64 k, int l, int m)
{
    return a + b * 3 + (u64)(long long)c * 5 + d * 7 + (u64)(long long)e * 11 + (u64)(f * 4) + (u64)(g * 8) + (u64)(long long)i * 13
           + j * 17u + k * 19 + (u64)(long long)l * 23 + (u64)(long long)m * 29;
}
NOINLINE u64 many(int x) { return in_many(x, x * 77, x * 30011, x, -x, x / 2.0f, x / 4.0, x * 51, ~x, 1ull << x, x - 9, x * x); }

/* a struct parameter is a copy, and a struct result the body's own */
static trio in_turn(trio t, int by)
{
    t.a += by; t.b -= by;
    say((u64)(t.a * t.b));
    trio r = { t.b, t.c, t.a };
    t.c = 99;
    return r;
}
NOINLINE int turn(trio *p)
{
    trio keep = *p, r = in_turn(keep, p->a);
    return keep.a * 1000 + keep.b * 100 + keep.c * 10 + r.a + r.b * 3 + r.c * 5;
}
NOINLINE trio make(int x) { trio t = { x, x + 1, x * x }; return t; }
static int in_sum(trio t) { t.a += t.c; return t.a * 2 + t.b; }
NOINLINE int made(int x) { return in_sum(make(x)) + x; }
static wide in_wide(wide w, int i) { w.v[i] += 5; w.v[(i + 1) % 9] ^= w.v[i]; return w; }
NOINLINE u64 wides(const wide *w, int n)
{
    wide t = *w;
    u64 s = 0;
    for (int i = 0; i < n; i++) { wide r = in_wide(t, i % 9); s = s * 31 + r.v[i % 9] + t.v[(i + 1) % 9]; t.v[i % 9] = r.v[(i + 1) % 9]; }
    return s;
}

/* one in the other, and a switch and its breaks in the caller's loop and switch */
static int in_deepest(int x) { switch (x & 3) { case 0: return 5; case 1: x += 2; break; case 2: x *= 3; default: x--; } return x; }
static int in_deeper(int x) { int s = 0; for (int i = 0; i < 4; i++) { if (i == x) break; s += in_deepest(x + i); } return s; }
static int in_deep(int x) { int s = in_deeper(x) + 1; return s > 20 ? s - 20 : ask(s); }
NOINLINE int deep(int n)
{
    int s = 0;
    for (int i = 0; i < n; i++)
        switch (i % 3) {
        case 0: s += i; break;
        case 1: s ^= in_deep(i); break;
        default: if (i > 6) goto end; s *= 3;
        }
end:
    return s;
}

/* recursion: the body of the one inside the other, the other still a function that calls itself */
static NOINLINE int own_even(int n, int *count);
static int in_odd(int n, int *count) { int here = n * 7; ++*count; return n == 0 ? 0 : own_even(n - 1, count) + (here & 1); }
static NOINLINE int own_even(int n, int *count) { int mine = n ^ 5; ++*count; return n == 0 ? 1 : in_odd(n - 1, count) + (mine & 2); }
NOINLINE int even(int n) { int c = 0; int r = own_even(n, &c) * 100 + c; return r + own_even(n / 2, &c); }

/* recursion and arrays: a body that is no part of the ring stays a function, or each turn would hold its array; one that is
 * part of it has the array in each turn either way */
NOINLINE void blur(int *p, int n) { for (int i = 1; i < n; i++) p[i] = p[i - 1] * 3 + (p[i] ^ i); }
static int own_heavy(int x) { int room[40]; for (int i = 0; i < 40; i++) room[i] = x + i; blur(room, 40); return room[39] ^ room[x & 31]; }
static NOINLINE int own_tree(int n) { if (n < 2) return n + 3; int l = own_tree(n - 1), r = own_tree(n - 2); return l * 5 - r + own_heavy(n); }
static NOINLINE int own_path(int n);
static int in_step(int n) { int room[24]; for (int i = 0; i < 24; i++) room[i] = n * i; blur(room, 24); return own_path(n - 1) + room[n & 15]; }
static NOINLINE int own_path(int n) { return n <= 0 ? 1 : in_step(n) * 3; }
NOINLINE int rings(int x) { return own_tree(x) ^ own_path(x); }

/* a function that is copied to its own two calls: what it calls stays one */
static int own_held(int x) { int s = 0; for (int i = x; i > 0; i -= 3) { s += ask(i) * (i & 7); if (s > 4000) s -= ask(s & 63) * 9; else s ^= (i << 3) + (x % 5) * (s >> 4) - (i ^ x) + ask(s & 7); } return s; }
static int copied(int x) { return own_held(x) ^ x; }
NOINLINE int copies(int x) { return copied(x) * 3 + copied(x + 1); }

/* an object of the body with no first value in each turn, one whose address goes out, a static one */
NOINLINE void fill(int *p, int v) { *p = v; }
static int in_slots(int v)
{
    static int calls;
    int first, later;
    fill(&first, v);
    if (v & 1) later = first * 2; else later = -first;
    return later + ++calls * 100;
}
NOINLINE int slots(int n) { int s = 0; while (n-- > 0) s = s * 5 + in_slots(n); return s; }

/* so deep in an expression that the values wait in the frame */
static int in_far(int a, int b) { int c = (a + (b * (a - (b + (a * (b - (a ^ (b | (a & (b + 3)))))))))); return c ^ ask(c & 15); }
#define D(x, e) (v[x] * 3 + (v[(x) + 1] ^ (v[(x) + 2] - (v[(x) + 3] * 5 + (v[(x) + 2] ^ (e))))))
NOINLINE int far_in(const int *v) { return D(0, D(1, D(2, D(3, D(4, D(5, D(6, D(7, in_far(v[2], v[3]))))))))); }

/* a conditional's arm, an && and a call that gives nothing */
static void in_void(int *p, int n) { for (; n > 0; n--) { if (*p > 1000) return; *p += n * n; } *p ^= 1; }
static int in_cond(int x) { return x > 3 && ask(x) > 12; }
NOINLINE int arms(int x) { int v = x; if (x & 1 ? in_cond(x) : x > 4) in_void(&v, x); return v; }

/* what stays a function: two calls, its address, a cleanup, setjmp, noinline, no way back, a variable array */
static int own_twice(int x) { int s = x; for (int i = 0; i < 9; i++) s = s * 31 + (s >> 3) + ask(i) * (s & 7) - (x ^ i) + (s % 11) * (x + 2) - (i * 5 + (s & 15)) + (x | i) * 3; return s + (s >> 7) - (x & 3) * 5; }
static int own_table(int x) { return x - 5; }
static int (*const table[1])(int) = { own_table };
static void own_clean(int *p) { say((u64)*p + 1); }
static jmp_buf env;
static int own_jumps(int x) { if (setjmp(env)) return 7; if (x > 2) longjmp(env, 1); return x; }
static NOINLINE int own_never(int x) { return x ^ 0x55; }
static __attribute__((noreturn)) void own_gone(void) { say(1); longjmp(env, 2); }
static int in_or_gone(int x) { if (x == 77) own_gone(); return x + 1; }
NOINLINE int stays(int x)
{
    int s = own_twice(x) + own_twice(x + 1) + table[0](x) + own_table(x) + own_jumps(x) + own_never(x) + in_or_gone(x);
    { __attribute__((cleanup(own_clean))) int c = s; own_clean(&x); c++; }
    return s;
}

const int ncheck = 1;
u64 check(int k)
{
    static const int p[7] = { 5, 3, 0, 4, 1, 9, 2 };
    static const int v[16] = { 3, -7, 12, 5, 99, -41, 6, 28, -3, 17, 1, 8, -64, 33, 2, 11 };
    wide w;
    trio t = { 4, 9, -2 };
    for (int i = 0; i < 9; i++) w.v[i] = (u64)i * 0x9e3779b97f4a7c15ull;
    say(labels(p, 7));
    for (int i = 0; i < 9; i++) {
        say(waits(i, i + 4, 20 - i)); say(order(i)); say(many(i)); say(made(i)); say(deep(i * 3)); say(even(i)); say(slots(i)); say(arms(i)); say(copies(i)); say(stays(i)); say(rings(i));
    }
    say(turn(&t)); say(wides(&w, 25)); say(far_in(v));
    return h + (u64)k;
}
