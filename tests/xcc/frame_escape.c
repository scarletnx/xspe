/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Objects of the frame of which an address goes out (src/rec/aot.lisp, aot-mem2reg-all): who has it reaches all of the
 * object, the bytes below the address as well as those above. One function for each case, as another object's address
 * lower in the same frame would hide the fault. frame_escape.cmake runs this and reads the code of slots_go and
 * slots_stay. */
#include <setjmp.h>
#include <stdio.h>

#define NI __attribute__((noinline))

struct two { int *p; int *q; };
struct three { long a, b, c; };
struct mixed { char c; short s; int i; long l; };

NI static int *two_first(int **q) { return ((struct two *)(q - 1))->p; }
NI static long three_sum(long *c) { return ((struct three *)(c - 2))->a * 10 + ((struct three *)(c - 2))->b; }
NI static long before(long *x) { return x[-1]; }
NI static void set_before(long *x) { x[-1] += 5; }
NI static long mixed_low(long *l)
{
	struct mixed *m = (struct mixed *)((char *)l - __builtin_offsetof(struct mixed, l));
	return m->c * 10000 + m->s * 100 + m->i;
}

/* two pointers, the second's address out */
NI static long two_pointers(void)
{
	struct two f;
	int i = 1, j = 2;
	f.p = &i;
	f.q = &j;
	return *two_first(&f.q);
}

/* the last of three */
NI static long last_of_three(void)
{
	struct three s;
	s.a = 1;
	s.b = 2;
	s.c = 3;
	return three_sum(&s.c);
}

/* the member whose address goes out is never named otherwise: the address lies past every slot that is stored */
NI static long only_its_address(void)
{
	struct three s;
	s.a = 4;
	s.b = 5;
	return three_sum(&s.c);
}

/* a later element of an array */
NI static long later_element(long v)
{
	long a[4];
	a[0] = v;
	a[1] = v + 1;
	a[2] = v + 2;
	return before(&a[2]) * 10 + before(&a[1]);
}

/* members of each width */
NI static long widths(int v)
{
	struct mixed m;
	m.c = (char)v;
	m.s = (short)(v + 1);
	m.i = v + 2;
	m.l = 0;
	return mixed_low(&m.l);
}

/* stored, changed by who has the address, read again */
NI static long changed(long v)
{
	long a[2];
	a[0] = v;
	a[1] = 0;
	set_before(&a[1]);
	return a[0];
}

/* no call: the address goes through a volatile object */
NI static long through_volatile(long v)
{
	long a[2];
	long *volatile where = &a[1];
	a[0] = v;
	where[-1] = v + 1;
	return a[0];
}

/* a pointer in the frame, written by an atomic store through its own address and read by a plain load */
NI static long pointer_by_atomic(void)
{
	int x = 1, y = 2;
	int *p = &x, **pp = &p;
	__atomic_store_n(pp, &y, __ATOMIC_RELEASE);
	return *p;
}

/* the first store is read by an acquiring load before the second */
NI static long read_by_acquire(void)
{
	long x, r;
	long *volatile where = &x;
	long *q = where;
	x = 1;
	r = __atomic_load_n(q, __ATOMIC_ACQUIRE);
	x = 2;
	return r * 10 + *q;
}

NI static void jump_back(jmp_buf b, volatile long *clobber) { *clobber = 0; longjmp(b, 1); }

/* what is kept over a setjmp in this frame */
NI static long over_setjmp(long v)
{
	jmp_buf b;
	struct three s;
	volatile long clobber = 1;
	s.a = v;
	s.b = v * 2;
	if (setjmp(b) == 0)
		jump_back(b, &clobber);
	return s.a * 100 + s.b * 10 + clobber;
}

/* no address goes out: at -O0 too, no word of it is left in memory */
NI long slots_go(long v)
{
	struct three s;
	s.c = v;
	s.a = v + 1;
	s.b = s.a * 3;
	return s.b;
}

NI long slots_stay(long v)
{
	struct three s;
	s.a = v + 1;
	s.b = v + 2;
	s.c = v + 3;
	return three_sum(&s.c);
}

int
main(void)
{
	printf("two_pointers %ld\n", two_pointers());
	printf("last_of_three %ld\n", last_of_three());
	printf("only_its_address %ld\n", only_its_address());
	printf("later_element %ld\n", later_element(3));
	printf("widths %ld\n", widths(6));
	printf("changed %ld\n", changed(7));
	printf("through_volatile %ld\n", through_volatile(8));
	printf("pointer_by_atomic %ld\n", pointer_by_atomic());
	printf("read_by_acquire %ld\n", read_by_acquire());
	printf("over_setjmp %ld\n", over_setjmp(3));
	printf("slots %ld %ld\n", slots_go(4), slots_stay(5));
	return 0;
}
