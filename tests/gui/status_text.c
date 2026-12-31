/* SPDX-License-Identifier: GPL-3.0-or-later
   A child's status said whole: Windows' exception codes in hex, not their low byte. */
#include <stdio.h>
#include <string.h>

#include "proc.h"

int main(void)
{
	static const struct {
		int st, win;
		const char *want;
	} cases[] = {
		{(int)0xC0000005u, 1, "ended with 0xC0000005"},
		{(int)0xC00000FDu, 1, "ended with 0xC00000FD"},
		{256, 1, "ended with 0x00000100"},
		{5, 1, "failed (exit 5)"},
		{139, 1, "failed (exit 139)"},
		{5, 0, "failed (exit 5)"},
		{139, 0, "ended by signal 11"},
		{-1, 0, "failed (exit -1)"},
	};
	int bad = 0;
	for (size_t i = 0; i < sizeof cases / sizeof cases[0]; i++) {
		char buf[40];
		if (strcmp(proc_status_text(cases[i].st, cases[i].win, buf, sizeof buf), cases[i].want)) {
			printf("status %d win %d: \"%s\", expected \"%s\"\n", cases[i].st, cases[i].win, buf, cases[i].want);
			bad = 1;
		}
	}
	return bad;
}
