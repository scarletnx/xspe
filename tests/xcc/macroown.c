/* SPDX-License-Identifier: GPL-3.0-or-later */
/* a macro's name in that macro's own expansion is no macro any more, also
 * where the expansion is an argument and is expanded again with the rest
 * ([C23] 6.10.5.4) */
#include <stdint.h>

#define TEXT(x) #x
#define SPELL(...) TEXT(__VA_ARGS__)
#define SAME(x) (x)
#define PICK(c) SAME((c) ? 10 : 20)
#define PASTE(a, b) a##b
#define JOIN(a, b) PASTE(a, b)

/* a member that is a macro, as a header's struct sigaction has */
#define member u.member
struct one {
	struct {
		int member_;
	} u;
};
#define member_ member_

/* a function with a macro of its name over it */
static int
twice(int x)
{
	return 2 * x;
}
#define twice(x) (1 + twice(x))

#define LEFT RIGHT + 1
#define RIGHT LEFT + 2
#define ab 5
#define a a
#define b b

uint64_t check(int k);
const int ncheck = 9;

static uint64_t
hash(const char *s)
{
	uint64_t h = 0xCBF29CE484222325u;

	for (; *s != 0; s++)
		if (*s != ' ')
			h = (h ^ (unsigned char)*s) * 0x100000001B3u;
	return h;
}

uint64_t
check(int k)
{
	struct one w = {{3}};

	switch (k) {
	case 0:
		return (uint64_t)SAME(w.u.member_);
	case 1:
		return (uint64_t)PICK(w.u.member_ == 3);
	case 2:
		return hash(SPELL(SAME(SAME(p->member))));
	case 3:
		return (uint64_t)twice(5);
	case 4:
		return (uint64_t)SAME(SAME(twice(5)));
	case 5:
		return (uint64_t)twice(twice(5)); /* the inner call is an argument: a macro again */
	case 6:
		return hash(SPELL(LEFT; RIGHT; SAME(LEFT)));
	case 7:
		return (uint64_t)JOIN(a, b); /* a and b are names that stay; what they make together is a new one */
	default:
		return hash(SPELL(member twice twice(1) (twice)(2)));
	}
}
