/* h264lisp.c - verify pure-Lisp H.264 decoder 0-LSB bit-exact against FFmpeg across all 14 streams.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <libavcodec/avcodec.h>
#include "h264lisp.h"
#include "mfmt.h"

#define MAX_FRAMES 64
#define MAX_AUS    64
#define MAX_Y_SIZE (1920u * 1088u)
#define MAX_C_SIZE (960u * 544u)

struct ref_frame {
	uint32_t w, h;
	uint8_t *y, *u, *v;
};

static struct ref_frame g_ref[MAX_FRAMES];
static int g_nref = 0, g_cur_ref = 0;

static uint8_t *g_stream = NULL;
static size_t   g_au_off[MAX_AUS], g_au_len[MAX_AUS];
static int      g_nau = 0, g_cur_au = 0;

static uint8_t  g_got_y[MAX_Y_SIZE];
static uint8_t  g_got_u[MAX_C_SIZE];
static uint8_t  g_got_v[MAX_C_SIZE];

int32_t H264L_N(host_h264_next_au)(void)
{
	if (g_cur_au >= g_nau)
		return 0;
	return (int32_t)g_au_len[g_cur_au++];
}

uint32_t H264L_N(host_h264_get_byte)(uint32_t idx)
{
	int a = g_cur_au - 1;
	if (a < 0 || idx >= g_au_len[a])
		return 0;
	return g_stream[g_au_off[a] + idx];
}

void H264L_N(host_h264_put_y)(uint32_t idx, uint32_t v)
{
	if (idx < MAX_Y_SIZE)
		g_got_y[idx] = (uint8_t)v;
}

void H264L_N(host_h264_put_u)(uint32_t idx, uint32_t v)
{
	if (idx < MAX_C_SIZE)
		g_got_u[idx] = (uint8_t)v;
}

void H264L_N(host_h264_put_v)(uint32_t idx, uint32_t v)
{
	if (idx < MAX_C_SIZE)
		g_got_v[idx] = (uint8_t)v;
}

int32_t H264L_N(host_h264_check_frame)(uint32_t w, uint32_t h, uint32_t pad)
{
	(void)pad;
	if (g_cur_ref >= g_nref) {
		fprintf(stderr, "extra output frame %d (expected %d)\n", g_cur_ref, g_nref);
		return -1;
	}
	const struct ref_frame *r = &g_ref[g_cur_ref++];
	if (r->w != w || r->h != h) {
		fprintf(stderr, "frame %d size mismatch: got %ux%u want %ux%u\n",
		        g_cur_ref - 1, w, h, r->w, r->h);
		return -1;
	}
	uint32_t cw = (w + 1u) >> 1, ch = (h + 1u) >> 1;
	if (memcmp(g_got_y, r->y, (size_t)w * h) != 0) {
		fprintf(stderr, "frame %d Y plane mismatch\n", g_cur_ref - 1);
		return -1;
	}
	if (memcmp(g_got_u, r->u, (size_t)cw * ch) != 0) {
		fprintf(stderr, "frame %d U plane mismatch\n", g_cur_ref - 1);
		return -1;
	}
	if (memcmp(g_got_v, r->v, (size_t)cw * ch) != 0) {
		fprintf(stderr, "frame %d V plane mismatch\n", g_cur_ref - 1);
		return -1;
	}
	return 0;
}

static void free_refs(void)
{
	for (int i = 0; i < g_nref; i++) {
		free(g_ref[i].y);
		free(g_ref[i].u);
		free(g_ref[i].v);
	}
	g_nref = 0;
	g_cur_ref = 0;
}

static int decode_ref(const uint8_t *buf, size_t n)
{
	const AVCodec *codec = avcodec_find_decoder(AV_CODEC_ID_H264);
	if (!codec)
		return -1;
	AVCodecContext *ctx = avcodec_alloc_context3(codec);
	if (!ctx)
		return -1;
	ctx->thread_count = 1;
	if (avcodec_open2(ctx, codec, NULL) < 0) {
		avcodec_free_context(&ctx);
		return -1;
	}
	AVPacket *pkt = av_packet_alloc();
	AVFrame  *fr  = av_frame_alloc();
	if (!pkt || !fr) {
		av_frame_free(&fr);
		av_packet_free(&pkt);
		avcodec_free_context(&ctx);
		return -1;
	}
	for (int a = 0; a <= g_nau; a++) {
		if (a < g_nau) {
			pkt->data = (uint8_t *)(buf + g_au_off[a]);
			pkt->size = (int)g_au_len[a];
			avcodec_send_packet(ctx, pkt);
		} else {
			avcodec_send_packet(ctx, NULL);
		}
		while (avcodec_receive_frame(ctx, fr) == 0 && g_nref < MAX_FRAMES) {
			uint32_t w = (uint32_t)fr->width, h = (uint32_t)fr->height;
			uint32_t cw = (w + 1u) >> 1, ch = (h + 1u) >> 1;
			struct ref_frame *r = &g_ref[g_nref++];
			r->w = w;
			r->h = h;
			r->y = (uint8_t *)malloc((size_t)w * h);
			r->u = (uint8_t *)malloc((size_t)cw * ch);
			r->v = (uint8_t *)malloc((size_t)cw * ch);
			for (uint32_t y = 0; y < h; y++)
				memcpy(r->y + (size_t)y * w, fr->data[0] + (size_t)y * (size_t)fr->linesize[0], w);
			for (uint32_t y = 0; y < ch; y++) {
				memcpy(r->u + (size_t)y * cw, fr->data[1] + (size_t)y * (size_t)fr->linesize[1], cw);
				memcpy(r->v + (size_t)y * cw, fr->data[2] + (size_t)y * (size_t)fr->linesize[2], cw);
			}
		}
	}
	(void)n;
	av_frame_free(&fr);
	av_packet_free(&pkt);
	avcodec_free_context(&ctx);
	return g_nref > 0 ? 0 : -1;
}

static int split_aus(const uint8_t *buf, size_t n)
{
	g_nau = 0;
	g_cur_au = 0;
	uint32_t at = 0, off = 0, len = 0;
	size_t au_start = 0;
	int have_au = 0, saw_vcl = 0;
	while (mfmt_h264_annexb_next(buf, (uint32_t)n, &at, &off, &len)) {
		if (len == 0)
			continue;
		size_t sc_start = off;
		if (sc_start >= 4 && buf[sc_start - 4] == 0 && buf[sc_start - 3] == 0 &&
		    buf[sc_start - 2] == 0 && buf[sc_start - 1] == 1)
			sc_start -= 4;
		else if (sc_start >= 3 && buf[sc_start - 3] == 0 && buf[sc_start - 2] == 0 &&
		         buf[sc_start - 1] == 1)
			sc_start -= 3;
		int nt = buf[off] & 0x1F;
		int is_vcl = (nt == 1 || nt == 5);
		int new_au = 0;
		if (saw_vcl) {
			if (nt == 7 || nt == 8 || nt == 9) {
				new_au = 1;
			} else if (is_vcl) {
				/* first_mb_in_slice == 0 (first bit == 1 in ue(v)) starts a new picture */
				if (len > 1 && (buf[off + 1] & 0x80u) != 0)
					new_au = 1;
			}
		}
		if (new_au && g_nau < MAX_AUS) {
			g_au_off[g_nau] = au_start;
			g_au_len[g_nau] = sc_start - au_start;
			g_nau++;
			au_start = sc_start;
			saw_vcl = 0;
		}
		if (!have_au) {
			au_start = sc_start;
			have_au = 1;
		}
		if (is_vcl)
			saw_vcl = 1;
	}
	if (have_au && saw_vcl && g_nau < MAX_AUS) {
		g_au_off[g_nau] = au_start;
		g_au_len[g_nau] = n - au_start;
		g_nau++;
	}
	return g_nau;
}

static int check_stream(const char *dir, const char *rel)
{
	char path[1024];
	snprintf(path, sizeof path, "%s/%s", dir, rel);
	FILE *fp = fopen(path, "rb");
	if (!fp) {
		fprintf(stderr, "open failed: %s\n", path);
		return 1;
	}
	fseek(fp, 0, SEEK_END);
	long sz = ftell(fp);
	rewind(fp);
	if (sz <= 0) {
		fclose(fp);
		return 1;
	}
	g_stream = (uint8_t *)malloc((size_t)sz);
	if (!g_stream || fread(g_stream, 1, (size_t)sz, fp) != (size_t)sz) {
		fclose(fp);
		free(g_stream);
		return 1;
	}
	fclose(fp);

	free_refs();
	if (split_aus(g_stream, (size_t)sz) <= 0 || decode_ref(g_stream, (size_t)sz) != 0) {
		fprintf(stderr, "reference decode failed: %s\n", rel);
		free(g_stream);
		return 1;
	}
	int32_t rc = H264L_N(h264_lisp_run_stream)();
	int fail = (rc != 0 || g_cur_ref != g_nref);
	if (fail) {
		fprintf(stderr, "FAIL %s: rc=%d frames=%d/%d\n", rel, rc, g_cur_ref, g_nref);
	} else {
		printf("OK %-22s %ux%u frames=%d diff=0\n", rel, g_ref[0].w, g_ref[0].h, g_nref);
	}
	free_refs();
	free(g_stream);
	g_stream = NULL;
	return fail;
}

int main(int argc, char **argv)
{
	const char *dir = argc > 1 ? argv[1] : "tests/media/data";
	static const char *const streams[] = {
		"mfx/i_cavlc.h264",
		"mfx/i_cabac.h264",
		"mfx/p_cavlc.h264",
		"mfx/p_cabac.h264",
		"mfx/b_cabac.h264",
		"mfx/b_tempo.h264",
		"mfx/odd_98.h264",
		"mfx/odd_250.h264",
		"mfx/cqm.h264",
		"mfx/cqm_own.h264",
		"mfx/slices.h264",
		"mfx/hd720.h264",
		"qcif.h264",
		"slices.h264",
	};
	int fails = 0;
	for (size_t i = 0; i < sizeof streams / sizeof streams[0]; i++)
		fails += check_stream(dir, streams[i]);
	return fails ? 1 : 0;
}
