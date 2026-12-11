/* mfxcs.c - the i915 MFX back end's command streams alone: no GPU, no FFmpeg. The back end runs with its buffers
 * in host memory at the addresses a device would have (medmfx_record); each picture's batch, already passed by
 * the back end's batch check, is written one command a line (its name from the check's table, its dwords) and
 * held to a golden file. A golden file is no proof of the decode (media_mfx is, on the GPU): it shows each change
 * to the commands in a review.
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Usage: media_mfxcs DATA-DIR [-w]   (tests/media/data/mfx; -w writes the golden file cs.txt again)
 */
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "unix.h"

#include "../media/media.h"
#include "mfxcmd.h"

uint8_t *CTIL_N(mem);
#if CTIL_SOFT_ALIAS
uint8_t **CTIL_N(fmem_soft);
#endif

int32_t CTIL_N(medmfx_flush)(uint32_t h);
int CTIL_N(medmfx_fail)(void);
void CTIL_N(medmfx_record)(void (*record)(const uint32_t *batch, uint32_t dwords));

/* the streams and their first pictures: B pictures with weights and spatial direct (CABAC), and scaling
 * matrices */
static const struct { const char *name; int pictures; } streams[] = {{"b_cabac.h264", 5}, {"cqm.h264", 2}};

static char *out;
static size_t out_n, out_cap;
static int batches, limit;

static void put(const char *fmt, ...)
{
	va_list ap;
	int n;
	va_start(ap, fmt);
	n = vsnprintf(NULL, 0, fmt, ap);
	va_end(ap);
	if (out_n + (size_t)n + 1 > out_cap) {
		out_cap = (out_cap + (size_t)n + 1) * 2;
		out = realloc(out, out_cap);
		if (!out)
			exit(2);
	}
	va_start(ap, fmt);
	vsnprintf(out + out_n, (size_t)n + 1, fmt, ap);
	va_end(ap);
	out_n += (size_t)n;
}

static void record(const uint32_t *p, uint32_t n)
{
	uint32_t at = 0, i, k;
	if (batches++ >= limit)
		return;
	put("batch %d: %lu dwords\n", batches, (unsigned long)n);
	while (at < n) {
		const struct mfxc_allowed *c = NULL;
		for (k = 0; k < MFXC_ALLOWED; k++)
			if ((p[at] & mfxc_allowed[k].mask) == mfxc_allowed[k].opcode)
				c = &mfxc_allowed[k];
		put("%s", c ? c->name : "?");
		for (i = 0; i < (c ? c->dwords : 1u) && at + i < n; i++)
			put(" %08lx", (unsigned long)p[at + i]);
		put("\n");
		at += c ? c->dwords : 1u;
	}
}

int main(int argc, char **argv)
{
	char path[1024];
	unsigned k;
	FILE *fp;
	if (argc < 2) {
		fprintf(stderr, "usage: media_mfxcs DATA-DIR [-w]\n");
		return 2;
	}
	CTIL_N(medmfx_record)(record);
	for (k = 0; k < sizeof streams / sizeof *streams; k++) {
		uint8_t *in;
		long n;
		int r;
		snprintf(path, sizeof path, "%s/%s", argv[1], streams[k].name);
		fp = fopen(path, "rb");
		if (!fp || fseek(fp, 0, SEEK_END) != 0 || (n = ftell(fp)) <= 0) {
			printf("FAIL %s: not read\n", path);
			return 1;
		}
		rewind(fp);
		if (CTIL_N(mediab_open)(0, CTIL_MEDIA_H264, NULL, 0, 0, 0, 0) != 0 || !(in = CTIL_N(mediab_room)(0, (uint32_t)n)) ||
		    fread(in, 1, (size_t)n, fp) != (size_t)n) {
			printf("FAIL %s: open\n", path);
			return 1;
		}
		fclose(fp);
		memset(in + n, 0, CTIL_MEDIA_PAD);
		put("stream %s\n", streams[k].name);
		batches = 0;
		limit = streams[k].pictures;
		/* the whole stream one packet: the back end ends a picture at the next one's first slice */
		r = CTIL_N(mediab_decode)(0, (uint32_t)n);
		while (r > 0)
			r = CTIL_N(medmfx_flush)(0);
		CTIL_N(mediab_close)(0);
		if (r < 0 || batches < limit) {
			printf("FAIL %s: %d batches, answer %d (medmfx.c:%d)\n", streams[k].name, batches, r, CTIL_N(medmfx_fail)());
			return 1;
		}
	}
	snprintf(path, sizeof path, "%s/cs.txt", argv[1]);
	if (argc > 2 && strcmp(argv[2], "-w") == 0) {
		fp = fopen(path, "wb");
		if (!fp || fwrite(out, 1, out_n, fp) != out_n)
			return 1;
		fclose(fp);
		printf("wrote %s (%zu bytes)\n", path, out_n);
		return 0;
	}
	{
		size_t i, line = 1;
		char *g;
		long gn;
		fp = fopen(path, "rb");
		if (!fp || fseek(fp, 0, SEEK_END) != 0 || (gn = ftell(fp)) < 0) {
			printf("FAIL %s: no golden file\n", path);
			return 1;
		}
		rewind(fp);
		g = malloc((size_t)gn + 1);
		if (!g || fread(g, 1, (size_t)gn, fp) != (size_t)gn)
			return 1;
		fclose(fp);
		for (i = 0; i < out_n && i < (size_t)gn && out[i] == g[i]; i++)
			line += out[i] == '\n';
		if (i != out_n || (size_t)gn != out_n) {
			printf("FAIL: the command streams differ from %s at line %zu\n", path, line);
			return 1;
		}
		printf("ok: %d streams' command streams as %s\n", (int)(sizeof streams / sizeof *streams), path);
		free(g);
	}
	return 0;
}
