/* SPDX-License-Identifier: GPL-3.0-or-later
 * What the options of the ABI make of a program (opts.cmake): each -D says what the option beside it gives. */
enum small { SMALL_A, SMALL_B = 200 };
enum negative { NEGATIVE = -100 };
enum wide { WIDE = 70000 };
struct mixed {
	char c;
	int i;
};

#ifdef CHAR
_Static_assert((int)(char)0xff == CHAR, "the sign of char");
#endif
#ifdef ENUMS
_Static_assert(sizeof(enum small) == ENUMS, "an enumeration of 0 to 200");
_Static_assert(sizeof(enum negative) == ENUMS, "an enumeration of -100");
_Static_assert(sizeof(enum wide) == 4, "an enumeration that needs an int");
#endif
#ifdef PACK
_Static_assert(sizeof(struct mixed) == PACK, "a char and an int");
#endif

int main(void)
{
	return 0;
}
