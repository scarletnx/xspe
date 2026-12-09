/* SPDX-License-Identifier: GPL-3.0-or-later */
/* tools/xcc/libc/malloc.c at its slab table's limit, built with XCC_MALLOC_SLABS=8: blocks of 100,000 bytes, a
 * slab index each, until one is refused (ENOMEM, and a line on stderr with the bytes asked and the limit); a
 * block of a class whose slab has room is still given (the program's start took a slab for the 16-byte class);
 * a freed large block is kept and taken again; and a freed block past the kept 16 MiB gives its index back. */
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>

int
main(void)
{
	void *big = malloc(20 << 20), *p, *last = NULL;

	if (big == NULL) {
		printf("20 MiB with the table empty: NULL\n");
		return 1;
	}
	errno = 0;
	while ((p = malloc(100000)) != NULL)
		last = p;
	printf("100000 bytes with every index in use: NULL, %s\n", errno == ENOMEM ? "ENOMEM" : "not ENOMEM");
	printf("16 bytes, from the 16-byte class's slab: %s\n", malloc(16) != NULL ? "a block" : "NULL");
	free(last);
	printf("100000 bytes, one of them freed: %s\n", malloc(100000) == last ? "the kept block" : "another");
	free(big);
	printf("100000 bytes, the 20 MiB block freed: %s\n", malloc(100000) != NULL ? "a block" : "NULL");
	return 0;
}
