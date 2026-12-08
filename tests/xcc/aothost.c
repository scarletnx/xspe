/* SPDX-License-Identifier: GPL-3.0-or-later */
/* The host side of xcc_aotlib (aotlib.cmake): the functions and the object aotlib.c's image calls and reads,
 * built by the system's C compiler; it calls the image's functions back through their thunks, from within a
 * call of its own and from a second thread, and through the addresses the image gives it. */
#include <pthread.h>
#include <stdio.h>

int host_counter = 10;

/* what a kit with a recompiler defines (the ps1 kit's kit_rec_step and kit_state): the runtime's own C takes
 * another prefix, so the two link together; never called here */
int kit_rec_step(void *cpu, unsigned long long insn) { (void)cpu; (void)insn; return 0; }
void kit_state(void) {}

int aot_square(int x);
double aot_mix(double a, float b, int c);
unsigned char aot_byte(unsigned v);
int aot_tls_bump(void);
void aot_count(int n, int bit);
extern int aot_shared[4];
extern long aot_zeroed;

int host_twice(int x) { return 2 * x; }

/* the image's objects by name: the sum of what it wrote, then writes of the host's own */
long
host_shared(void)
{
	long sum = aot_shared[0] + aot_shared[1] + aot_shared[2] + aot_shared[3];

	aot_shared[0] = 100;
	aot_zeroed += 7;
	return sum;
}
double host_scale(double x, float f) { return x * f + aot_mix(0.5, 2.0f, 1); }
int host_call_back(int x) { return aot_square(x) + aot_byte(255); }
void host_say(const char *s, long v) { printf("%s %ld\n", s, v); }

long host_apply(long (*f)(long), long x) { return f(x) + 1; }
double host_apply_fp(double (*f)(double, float), double a, float b) { return f(a, b); }
long host_apply7(long (*f)(long, long, long, long, long, long, long)) { return f(1, 2, 3, 4, 5, 6, 7); }
unsigned long host_apply_div(unsigned long (*f)(unsigned long, unsigned long), unsigned long n, unsigned long d)
{
	return f(n, d);
}
long host_same(long (*f)(long), long (*g)(long)) { return f == g; }

long
host_call_void(void (*f)(void))
{
	f();
	f();
	return 2;
}

static long (*kept)(long);

void host_keep(long (*f)(long)) { kept = f; }
long (*host_kept(void))(long) { return kept; }

static void *
kept_main(void *p)
{
	*(long *)p = kept(*(long *)p);
	return NULL;
}

/* the kept function from a thread of the host's that has not run bitcode yet */
long
host_kept_in_thread(long x)
{
	pthread_t t;

	pthread_create(&t, NULL, kept_main, &x);
	pthread_join(t, NULL);
	return x;
}

static void *
thread_main(void *p)
{
	int a = aot_tls_bump(), b = aot_tls_bump();

	(void)p;
	printf("thread tls %d %d\n", a, b);
	return NULL;
}

/* four threads at once on the image's atomics */
static void *
racer(void *p)
{
	aot_count(100000, (int)(long)p);
	return NULL;
}

void
host_race(void)
{
	pthread_t t[4];
	long i;

	for (i = 0; i < 4; i++)
		pthread_create(&t[i], NULL, racer, (void *)i);
	for (i = 0; i < 4; i++)
		pthread_join(t[i], NULL);
}

void
host_threads(void)
{
	pthread_t t;

	pthread_create(&t, NULL, thread_main, NULL);
	pthread_join(t, NULL);
}
