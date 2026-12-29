/* shared.c - the window's state between two threads (window.h): the one that asks and the one that pumps.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * window.c alone, no window system: its pump applies what is asked at once. One thread asks for a size and, while the
 * pump takes it, for the next: the last one asked for is the window's in the end. It gives titles of one letter each,
 * as long as the letter says: every one the pump takes is whole, and the last is taken. It turns the cursor's flags
 * while the pump turns the focus: neither undoes the other's. Then the same orders one after another on one thread.
 * Prints what went wrong and "shared: PASS".
 */
#include <pthread.h>
#include <sched.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "window.h"

enum { ROUNDS = 200000, TITLES = 20000, TURNS = 400000 };

uint64_t CTIL_N(host_real_usec)(void) { return 1; }
void CTIL_N(trap)(const char *what, const char *where) { fprintf(stderr, "trap: %s %s\n", what, where); exit(1); }

static uint32_t stop;
static int fails;

static void wrong(const char *what, uint32_t got, uint32_t want)
{
	printf("%s: %u, not %u\n", what, got, want);
	fails++;
}

static uint32_t pixels(void)
{
	return CTIL_N(host_win_get)(0, CTIL_WIN_GET_PIXELS);
}

/* ---- the sizes ---- */
static uint32_t pumps;

static void *pumping(void *u)
{
	(void)u;
	while (!__atomic_load_n(&stop, __ATOMIC_ACQUIRE)) {
		CTIL_N(win_pump)();
		__atomic_add_fetch(&pumps, 1, __ATOMIC_ACQ_REL);
	}
	return NULL;
}

static void sizes(void)
{
	pthread_t t;
	uint32_t r, k, lost = 0;
	stop = 0;
	pthread_create(&t, NULL, pumping, NULL);
	for (r = 1; r <= ROUNDS && !lost; r++) {
		uint32_t last = 0, at;
		for (k = 0; k < 4; k++) {
			last = ((r & 0x3FFF) + 1 + k) | (k + 1) << 16;
			CTIL_N(host_win_want)(0, CTIL_WIN_WANT_FIT, last);
		}
		/* two whole pumps after the last order it is done, or it was lost */
		at = __atomic_load_n(&pumps, __ATOMIC_ACQUIRE);
		while (__atomic_load_n(&pumps, __ATOMIC_ACQUIRE) - at < 2)
			sched_yield();
		if (pixels() != last) {
			wrong("a size asked for while the one before was taken", pixels(), last);
			lost = 1;
		}
	}
	__atomic_store_n(&stop, 1, __ATOMIC_RELEASE);
	pthread_join(t, NULL);
}

/* ---- the titles ---- */
static uint32_t len_of(char c)
{
	return (uint32_t)(c - 'A') * 14 + 7;
}

static uint32_t taken, torn;
static char last_taken;

static void *taking(void *u)
{
	uint32_t end;
	(void)u;
	do {
		end = __atomic_load_n(&stop, __ATOMIC_ACQUIRE);
		CTIL_N(win_pump)();
		if (CTIL_N(win).title_applied[0] != taken) {
			const char *t = CTIL_N(win).title[0];
			uint32_t n = (uint32_t)strlen(t), k;
			taken = CTIL_N(win).title_applied[0];
			for (k = 1; k < n && t[k] == t[0]; k++)
				;
			torn += !n || k != n || n != len_of(t[0]);
			last_taken = t[0];
		}
	} while (!end);
	return NULL;
}

static void titles(void)
{
	pthread_t t;
	uint32_t r, k;
	char c = 'A';
	stop = 0;
	pthread_create(&t, NULL, taking, NULL);
	for (r = 0; r < TITLES; r++) {
		c = (char)('A' + r * 7 % 26);
		for (k = 0; k < len_of(c); k++)
			CTIL_N(host_win_title)(0, (uint32_t)c);
		CTIL_N(host_win_title)(0, 0);
	}
	__atomic_store_n(&stop, 1, __ATOMIC_RELEASE);
	pthread_join(t, NULL);
	if (torn)
		wrong("titles that were not whole", torn, 0);
	if (last_taken != c)
		wrong("the last title", (uint32_t)last_taken, (uint32_t)c);
}

/* ---- the flags ---- */
static void *focusing(void *u)
{
	uint32_t r;
	(void)u;
	for (r = 0; r < TURNS; r++) {
		CTIL_N(win_note)(0, CTIL_WIN_EV_FOCUS, r & 1, r + 1);
		if (!!(CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS) & CTIL_WIN_FOCUS) != (r & 1)) {
			wrong("the focus noted in turn", r, r & 1);
			break;
		}
	}
	return NULL;
}

static void flags(void)
{
	const uint32_t both = CTIL_WIN_CURSOR_HIDDEN | CTIL_WIN_CURSOR_CAPTURED;
	pthread_t t;
	uint32_t r;
	pthread_create(&t, NULL, focusing, NULL);
	for (r = 0; r < TURNS; r++) {
		uint32_t set = r & 1 ? CTIL_WIN_CURSOR_HIDDEN : CTIL_WIN_CURSOR_CAPTURED;
		CTIL_N(win_flags)(0, both, set);
		if ((CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS) & both) != set) {
			wrong("the cursor's flags in turn", r, set);
			break;
		}
	}
	pthread_join(t, NULL);
}

/* ---- one after another ---- */
static void orders(void)
{
	uint32_t serial = 0;
	char t[CTIL_WIN_TITLE];
	/* the same size again is an order again, one taken is none any more */
	CTIL_N(win_pump)();
	CTIL_N(host_win_want)(0, CTIL_WIN_WANT_FIT, 640 | 480 << 16);
	CTIL_N(win_pump)();
	CTIL_N(win_note)(0, CTIL_WIN_EV_RESIZE, 100 | 100 << 16, 1);
	CTIL_N(host_win_want)(0, CTIL_WIN_WANT_CURSOR, 0);
	CTIL_N(host_win_want)(0, CTIL_WIN_WANT_CURSOR, 1);
	CTIL_N(win_pump)();
	if (pixels() != (100 | 100 << 16))
		wrong("a size already taken", pixels(), 100 | 100 << 16);
	CTIL_N(host_win_want)(0, CTIL_WIN_WANT_FIT, 640 | 480 << 16);
	CTIL_N(win_pump)();
	if (pixels() != (640 | 480 << 16))
		wrong("the same size asked for again", pixels(), 640 | 480 << 16);
	/* one asked for in full screen waits for the window */
	CTIL_N(host_win_want)(0, CTIL_WIN_WANT_MODE, CTIL_WIN_BORDERLESS);
	CTIL_N(win_pump)();
	CTIL_N(host_win_want)(0, CTIL_WIN_WANT_FIT, 320 | 200 << 16);
	CTIL_N(win_pump)();
	CTIL_N(host_win_want)(0, CTIL_WIN_WANT_MODE, CTIL_WIN_WINDOWED);
	CTIL_N(win_pump)();
	if (pixels() != (320 | 200 << 16))
		wrong("a size asked for in full screen", pixels(), 320 | 200 << 16);
	/* a title is told once, one that is being written not at all, and neither is one that changed meanwhile */
	CTIL_N(host_win_title)(0, 'x');
	CTIL_N(host_win_title)(0, 0);
	if (!CTIL_N(win_title_copy)(0, &serial, t) || strcmp(t, "x"))
		wrong("a title given", (uint32_t)t[0], 'x');
	if (CTIL_N(win_title_copy)(0, &serial, t))
		wrong("a title told twice", 1, 0);
	CTIL_N(win).title_serial[0]++;
	if (CTIL_N(win_title_copy)(0, &serial, t))
		wrong("a title half written", 1, 0);
	CTIL_N(win).title_serial[0]++;
	if (!CTIL_N(win_title_copy)(0, &serial, t))
		wrong("the title once written", 0, 1);
}

int main(void)
{
	CTIL_N(win_note)(0, CTIL_WIN_EV_RESIZE, 640 | 480 << 16, 1);
	sizes();
	titles();
	flags();
	orders();
	puts(fails ? "shared: FAIL" : "shared: PASS");
	return fails != 0;
}
