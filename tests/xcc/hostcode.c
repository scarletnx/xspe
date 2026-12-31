/* hostcode.c - a program calls code that it wrote into memory itself, as a recompiler's kit does, and comes back.
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Each part is a few instructions of the machine, called through a function pointer: a result, the same place written
 * again (the instruction cache has to see it), the same call as a function's last, a call back into the program, words
 * past the registers, and floats. */
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/mman.h>

#if defined(__aarch64__)
static const uint32_t ret42[] = {0x52800540, 0xD65F03C0}; /* movz w0,#42; ret */
static const uint32_t ret43[] = {0x52800560, 0xD65F03C0};
/* stp x29,x30,[sp,#-16]!; ldr x9,[x0]; movz w0,#5; blr x9; ldp x29,x30,[sp],#16; ret */
static const uint32_t back[] = {0xA9BF7BFD, 0xF9400009, 0x528000A0, 0xD63F0120, 0xA8C17BFD, 0xD65F03C0};
/* ldr w9,[sp]; ldr w10,[sp,#8]; movz w11,#10; madd w0,w10,w11,w9; ret */
static const uint32_t ten[] = {0xB94003E9, 0xB9400BEA, 0x5280014B, 0x1B0B2540, 0xD65F03C0};
static const uint32_t fsum[] = {0x1E22C021, 0x1E612800, 0xD65F03C0}; /* fcvt d1,s1; fadd d0,d0,d1; ret */
#elif defined(__x86_64__)
static const uint8_t ret42[] = {0xB8, 42, 0, 0, 0, 0xC3};
static const uint8_t ret43[] = {0xB8, 43, 0, 0, 0, 0xC3};
static const uint8_t back[] = {0x48, 0x83, 0xEC, 0x08, 0x48, 0x8B, 0x07, 0xBF, 5,    0,
			       0,    0,    0xFF, 0xD0, 0x48, 0x83, 0xC4, 0x08, 0xC3};
static const uint8_t ten[] = {0x8B, 0x44, 0x24, 0x20, 0x6B, 0xC0, 0x0A, 0x03, 0x44, 0x24, 0x18, 0xC3};
static const uint8_t fsum[] = {0xF3, 0x0F, 0x5A, 0xC9, 0xF2, 0x0F, 0x58, 0xC1, 0xC3};
#else
#error "no code of this machine here"
#endif

typedef uint32_t (*block_fn)(void *cpu, uint8_t *mem);
typedef uint32_t (*ten_fn)(int, int, int, int, int, int, int, int, int, int);
typedef double (*fsum_fn)(double, float);

static int times7(int x)
{
	return x * 7;
}

/* the call is the last thing this function does */
__attribute__((noinline)) static uint32_t last(block_fn f)
{
	return f(0, 0);
}

static void *put(uint8_t *page, const void *code, size_t n)
{
	memcpy(page, code, n);
	__builtin___clear_cache((char *)page, (char *)page + n);
	return page;
}

int main(void)
{
	uint8_t *page = mmap(0, 4096, PROT_READ | PROT_WRITE | PROT_EXEC, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
	if (page == MAP_FAILED) {
		puts("no executable page");
		return 1;
	}
	block_fn f;
	void *p = put(page, ret42, sizeof ret42);
	memcpy(&f, &p, sizeof f);
	uint32_t a = f(0, 0);
	put(page, ret43, sizeof ret43);
	uint32_t b = f(0, 0);
	uint32_t e = last(f);
	int (*cb)(int) = times7;
	put(page, back, sizeof back);
	uint32_t c = f(&cb, 0);
	ten_fn t;
	p = put(page, ten, sizeof ten);
	memcpy(&t, &p, sizeof t);
	uint32_t d = t(1, 2, 3, 4, 5, 6, 7, 8, 9, 10);
	fsum_fn s;
	p = put(page, fsum, sizeof fsum);
	memcpy(&s, &p, sizeof s);
	printf("%u %u %u %u %u %.2f\n", a, b, e, c, d, s(1.5, 0.25f));
	return 0;
}
