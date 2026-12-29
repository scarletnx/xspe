/* filerd.c - the file host's reads (tools/ctil/resolute/unix/filerd.h) in the form that the build gives it
 * (CTIL_FILE_PREAD, CTIL_FILE_MMAP, CTIL_FILE_IO_URING_RAW), on a file of its own.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Each check is a line, "ok" or "FAIL", and the program exits 1 when one failed. It checks a batch of one piece
 * and of many (a piece a page, as a guest memory mapped page by page gives them), a batch that the file ends in,
 * a piece past the end, the bytes of each, more than one handle, a file that grows after a read (its write drops a
 * map: filerd_forget), and an empty file. Last, a destination that can be written only while a call says that it writes there
 * (FILERD_LET to FILERD_DONE), as guest memory whose writes are watched. Its argument is a folder for its files.
 */
#if defined(__FreeBSD__)
#define __BSD_VISIBLE 1 /* _XOPEN_SOURCE alone hides MAP_ANON */
#endif
#define _XOPEN_SOURCE 700
#define _DEFAULT_SOURCE
#include <fcntl.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

/* the pages at GUARDED can be written while a call is open that writes there */
static uint8_t *guarded;
static size_t guarded_bytes;
static int calls_open;

struct call { const uint8_t *at; uint64_t len; };

static void let(struct call *c, const uint8_t *at, uint64_t len)
{
	c->at = at;
	c->len = len;
	if (guarded && at >= guarded && at + len <= guarded + guarded_bytes && calls_open++ == 0)
		mprotect(guarded, guarded_bytes, PROT_READ | PROT_WRITE);
}

static void over(struct call *c)
{
	if (guarded && c->at >= guarded && c->at + c->len <= guarded + guarded_bytes && --calls_open == 0)
		mprotect(guarded, guarded_bytes, PROT_READ);
}

#define FILERD_CALL struct call
#define FILERD_LET(call, at, len) let((call), (at), (len))
#define FILERD_DONE(call) over(call)
#define FILERD_MAPPED(dst, len) ((void)0)
#define HOST_FILE_MAX 4
#include "filerd.h"

#define SIZE (3u * 4096u + 100u)

static int failed;

static void check(const char *what, long long got, long long want)
{
	printf("%s %s: %lld", got == want ? "ok" : "FAIL", what, got);
	if (got != want)
		printf(" (wanted %lld)", want);
	printf("\n");
	if (got != want)
		failed = 1;
}

static uint8_t byte_at(uint64_t off) { return (uint8_t)(off * 7u + (off >> 8) + 1u); }

/* the bytes of DST against the file's from OFF -> the first that differs, or -1 */
static long long differs(const uint8_t *dst, uint64_t off, uint64_t n)
{
	for (uint64_t i = 0; i < n; i++)
		if (dst[i] != byte_at(off + i))
			return (long long)i;
	return -1;
}

static int make(const char *dir, const char *name, uint32_t size, char *path, size_t max)
{
	uint8_t *b = malloc(size ? size : 1);
	int fd;
	snprintf(path, max, "%s/%s", dir, name);
	for (uint32_t i = 0; i < size; i++)
		b[i] = byte_at(i);
	fd = open(path, O_RDWR | O_CREAT | O_TRUNC, 0644);
	if (fd < 0 || write(fd, b, size) != (ssize_t)size) {
		perror(path);
		exit(2);
	}
	free(b);
	return fd;
}

int main(int argc, char **argv)
{
	static uint8_t mem[8 * 4096];
	struct filerd_piece p[FILERD_BATCH];
	char path_a[4096], path_b[4096], path_e[4096];
	int a, b, e;
	if (argc != 2) {
		fprintf(stderr, "usage: filerd FOLDER\n");
		return 2;
	}
	a = make(argv[1], "filerd_a.bin", SIZE, path_a, sizeof path_a);
	b = make(argv[1], "filerd_b.bin", 4096, path_b, sizeof path_b);
	e = make(argv[1], "filerd_e.bin", 0, path_e, sizeof path_e);

	/* one piece, the whole file and more */
	memset(mem, 0, sizeof mem);
	p[0] = (struct filerd_piece){mem, 0, 4 * 4096};
	check("one piece of 16384: the file's 12388", filerd_batch(0, a, p, 1), SIZE);
	check("its bytes", differs(mem, 0, SIZE), -1);

	/* a piece a page, from offset 100: pages of guest memory that are not next to each other */
	memset(mem, 0, sizeof mem);
	for (unsigned i = 0; i < 3; i++)
		p[i] = (struct filerd_piece){mem + (2 * i + 1) * 4096, 100 + 4096u * i, 4096};
	check("3 pieces of 4096 from 100: to the end", filerd_batch(0, a, p, 3), SIZE - 100);
	check("the first page's bytes", differs(mem + 4096, 100, 4096), -1);
	check("the second's", differs(mem + 3 * 4096, 100 + 4096, 4096), -1);
	check("the third's, cut at the end", differs(mem + 5 * 4096, 100 + 2 * 4096, SIZE - 100 - 2 * 4096), -1);
	check("past the end, nothing written", mem[5 * 4096 + (SIZE - 100 - 2 * 4096)], 0);

	/* small pieces in the middle */
	memset(mem, 0, sizeof mem);
	p[0] = (struct filerd_piece){mem, 5000, 50};
	p[1] = (struct filerd_piece){mem + 50, 5050, 60};
	check("pieces of 50 and 60 at 5000", filerd_batch(0, a, p, 2), 110);
	check("their bytes", differs(mem, 5000, 110), -1);

	/* a piece past the end */
	p[0] = (struct filerd_piece){mem, SIZE + 10, 64};
	check("a piece past the end", filerd_batch(0, a, p, 1), 0);
	p[0] = (struct filerd_piece){mem, SIZE, 64};
	check("a piece at the end", filerd_batch(0, a, p, 1), 0);

	/* a second handle */
	memset(mem, 0, sizeof mem);
	p[0] = (struct filerd_piece){mem, 0, 8192};
	check("file B by its own handle", filerd_batch(1, b, p, 1), 4096);
	check("its bytes", differs(mem, 0, 4096), -1);

	/* file B grows after its read: its write drops a map, and the read sees the new end */
	{
		uint8_t more[100];
		for (unsigned i = 0; i < sizeof more; i++)
			more[i] = byte_at(4096 + i);
		check("100 bytes written at B's end", pwrite(b, more, sizeof more, 4096), 100);
		filerd_forget(1);
		memset(mem, 0, sizeof mem);
		p[0] = (struct filerd_piece){mem, 4000, 4096};
		check("B read again, past its old end", filerd_batch(1, b, p, 1), 196);
		check("its bytes", differs(mem, 4000, 196), -1);
	}

	/* an empty file */
	p[0] = (struct filerd_piece){mem, 0, 4096};
	check("an empty file", filerd_batch(2, e, p, 1), 0);

	/* a destination that is shut but for the calls' time. (A map's bytes are stored by this thread, not by a system call.) */
	guarded_bytes = (SIZE / (size_t)sysconf(_SC_PAGESIZE) + 2) * (size_t)sysconf(_SC_PAGESIZE);
	guarded = mmap(NULL, guarded_bytes, PROT_READ, MAP_PRIVATE | MAP_ANON, -1, 0);
	if (guarded == MAP_FAILED) {
		perror("mmap");
		return 2;
	}
	check("shut memory: a read without a word is refused", pread(a, guarded, 100, 0), -1);
#if !defined(CTIL_FILE_MMAP)
	p[0] = (struct filerd_piece){guarded, 0, 5000};
	p[1] = (struct filerd_piece){guarded + 5000, 5000, 5000};
	check("2 pieces of 5000 into it", filerd_batch(0, a, p, 2), 10000);
	check("their bytes", differs(guarded, 0, 10000), -1);
#endif
	check("where the file stands: at 7", lseek(a, 7, SEEK_SET), 7);
	check("200 bytes from there into it", filerd_read(a, guarded + 100, 200, FILERD_HERE), 200);
	check("their bytes", differs(guarded + 100, 7, 200), -1);
	check("calls that are still open", calls_open, 0);
	munmap(guarded, guarded_bytes);
	guarded = NULL;

	filerd_forget(0);
	filerd_forget(1);
	filerd_forget(2);
	close(a);
	close(b);
	close(e);
	unlink(path_a);
	unlink(path_b);
	unlink(path_e);
	return failed;
}
