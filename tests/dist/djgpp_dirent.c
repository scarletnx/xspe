/* Link and exercise the directory probe used by xcc's SDK search.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "ctilrt.h"
#include "unix.h"

static void check(int ok, const char *what)
{
	if (!ok) {
		fprintf(stderr, "djgpp dirent: %s\n", what);
		exit(1);
	}
}

void CTIL_N(main)(void)
{
	uint8_t *mem = CTIL_N(mem);
	memcpy(mem, "sdk/include", 11);
	memset(mem + 32, '!', 16);
	check(CTIL_N(host_file_dirent)(0, 3, 0, 32, 3) == 0x10003, "truncated directory");
	check(!memcmp(mem + 32, "inc!", 4), "bounded name without terminator");
	check(CTIL_N(host_file_dirent)(0, 4, 1, 32, 16) == 7, "regular file with trailing slash on parent");
	check(!memcmp(mem + 32, "version!", 8), "byte order");
	check(CTIL_N(host_file_dirent)(0, 3, 2, 32, 16) == -1, "end of listing");
	check(CTIL_N(host_file_dirent)(0, 11, 0, 32, 16) == -1, "empty directory");
	check(CTIL_N(host_file_dirent)(0, 3, 0, CTIL_MEM_TOP, 7) < 0, "short output buffer");
	check(CTIL_N(host_file_dirent)(CTIL_MEM_TOP, 3, 0, 32, 16) < 0, "short input buffer");
}
