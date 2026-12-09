/* target.c - pictures put into the guest's target (host_media_target; docs/media.md, "Decoding into guest
 * memory"), built twice: media_target (XSPE_MEDIA_UNSAFE_DECODE off: intra codecs only) and media_target_unsafe
 * (CTIL_MEDIA_UNSAFE_DECODE: every codec). Each picture's planes, read back from guest memory where
 * host_media_plane says, are held byte for byte to libavcodec's own decode of the same packets; the copies are
 * counted by path (decoded into the target, or decoded into a slot and its planes copied). The unsafe build also
 * shows its risk: a guest that writes over a target the decoder still predicts from changes later pictures.
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Usage: media_target DATA-DIR (tests/media/data)
 */
#define _ISOC11_SOURCE /* glibc: aligned_alloc under -std=c99 */
#include "medtest.h"
#include <libavutil/pixdesc.h>

#include "unix.h"

#include "../media/media.h"

uint8_t *CTIL_N(mem);
#if CTIL_SOFT_ALIAS
uint8_t **CTIL_N(fmem_soft);
#endif

enum {
	GUEST = 64u << 20,      /* the guest memory */
	STREAM = 0x100000,      /* the stream's bytes */
	TARGETS = 0x1000000,    /* the targets, TARGET_BYTES apart */
	TARGET_BYTES = 0x40000,
	NTARGETS = 24,
	MAXF = 64
};

static int threads; /* the last run's decoder threads */

/* libavcodec's own pictures: each output's planes, packed (rows of the width) */
static uint8_t *want[MAXF][3];
static int want_w[3], want_h[3], nwant;

static void reference(const char *codec, const struct medtest_file *f, const struct medtest_pkt *u, int n)
{
	AVCodecContext *ctx = medtest_open(codec, NULL, 0, 0);
	AVPacket *pkt = av_packet_alloc();
	AVFrame *fr = av_frame_alloc();
	AVBufferRef *buf = medtest_buf(f);
	int i, p, y;
	nwant = 0;
	for (i = 0; i < n && nwant < MAXF; i++)
		if (medtest_decode(ctx, pkt, fr, buf, f->p + u[i].at, u[i].n) == 1) {
			const AVPixFmtDescriptor *d = av_pix_fmt_desc_get((enum AVPixelFormat)fr->format);
			for (p = 0; p < 3; p++) {
				want_w[p] = p ? AV_CEIL_RSHIFT(fr->width, d->log2_chroma_w) : fr->width;
				want_h[p] = p ? AV_CEIL_RSHIFT(fr->height, d->log2_chroma_h) : fr->height;
				want[nwant][p] = malloc((size_t)want_w[p] * want_h[p]);
				for (y = 0; y < want_h[p]; y++)
					memcpy(want[nwant][p] + (size_t)y * want_w[p], fr->data[p] + (size_t)y * fr->linesize[p],
					       (size_t)want_w[p]);
			}
			nwant++;
		}
	av_buffer_unref(&buf);
	av_frame_free(&fr);
	av_packet_free(&pkt);
	avcodec_free_context(&ctx);
}

/* the stream through the media state, the target chosen by MODE (0 the same one, 1 a new one each packet of
 * NTARGETS in turn), SCRIBBLE: after the first picture, the guest writes over target 0 -> pictures unlike
 * libavcodec's, or -1 */
static int run(const char *what, uint32_t codec, const struct medtest_file *f, const struct medtest_pkt *u, int n,
	       int mode, int scribble, int *direct, int *copied)
{
	int32_t h = CTIL_N(host_media_open)(codec);
	int i, k = 0, bad = 0, p, y, differs;
	if (h < 0)
		return -1;
	memcpy(CTIL_N(mem) + STREAM, f->p, f->n);
	for (i = 0; i < n; i++) {
		uint32_t t = TARGETS + (mode ? (uint32_t)(i % NTARGETS) : 0u) * TARGET_BYTES;
		int32_t r;
		if (CTIL_N(host_media_target)((uint32_t)h, t, TARGET_BYTES) != 0)
			return -1;
		if (CTIL_N(host_media_input)((uint32_t)h, STREAM + u[i].at, u[i].n) != (int32_t)u[i].n)
			return -1;
		r = CTIL_N(host_media_decode)((uint32_t)h, u[i].n);
		if (r < 0)
			return -1;
		if (scribble && i == 0)
			memset(CTIL_N(mem) + TARGETS, 0x80, TARGET_BYTES);
		if (r != 1)
			continue;
		if (k >= nwant)
			return -1;
		differs = 0;
		for (p = 0; p < 3; p++) {
			uint32_t ea = CTIL_N(host_media_plane)((uint32_t)h, (uint32_t)p);
			uint32_t pitch = CTIL_N(host_media_pitch)((uint32_t)h, (uint32_t)p);
			if (ea < TARGETS || ea >= TARGETS + NTARGETS * TARGET_BYTES || pitch < (uint32_t)want_w[p]) {
				printf("FAIL %s picture %d plane %d: at %#x, pitch %u: not in a target\n", what, k, p, ea, pitch);
				return -1;
			}
			for (y = 0; y < want_h[p]; y++)
				if (memcmp(CTIL_N(mem) + ea + (size_t)y * pitch, want[k][p] + (size_t)y * want_w[p],
					   (size_t)want_w[p])) {
					differs = 1;
					break;
				}
		}
		bad += differs;
		k++;
	}
	threads = CTIL_N(media).threads[h];
	*direct = (int)CTIL_N(media).copies[CTIL_MEDIA_COPY_DIRECT][h];
	*copied = (int)CTIL_N(media).copies[CTIL_MEDIA_COPY_PLANES][h];
	CTIL_N(host_media_close)((uint32_t)h);
	if (k != nwant) {
		printf("FAIL %s: %d pictures, libavcodec's %d\n", what, k, nwant);
		return -1;
	}
	return bad;
}

int main(int argc, char **argv)
{
	static struct medtest_pkt u[256];
	struct medtest_file h264, jpg;
	int n, bad = 0, r, direct, copied, mode;
	if (argc < 2)
		return 2;
	CTIL_N(mem) = aligned_alloc(4096, GUEST);
	if (!CTIL_N(mem))
		return 1;
	memset(CTIL_N(mem), 0, GUEST);
	av_log_set_level(AV_LOG_ERROR);

	/* JPEG, intra: into the target in either build */
	jpg = medtest_read(argv[1], "test.jpg");
	u[0].at = 0;
	u[0].n = jpg.n;
	reference("mjpeg", &jpg, u, 1);
	r = run("JPEG", CTIL_MEDIA_JPEG, &jpg, u, 1, 0, 0, &direct, &copied);
	if (r != 0 || direct != 1 || copied != 0) {
		printf("FAIL JPEG: %d pictures unlike libavcodec's, %d decoded into the target, %d copied\n", r, direct,
		       copied);
		bad++;
	} else
		printf("ok JPEG: decoded straight into the guest's target, as libavcodec decodes it\n");

	/* H.264, with references: into the target only with CTIL_MEDIA_UNSAFE_DECODE, else a slot and a copy */
	h264 = medtest_read(argv[1], "qcif.h264");
	n = medtest_h264_units(&h264, u, 256);
	reference("h264", &h264, u, n);
	for (mode = CTIL_MEDIA_UNSAFE_DECODE; mode < 2; mode++) {
		const char *how = mode ? "a target a packet" : "one target";
		r = run("H.264", CTIL_MEDIA_H264, &h264, u, n, mode, 0, &direct, &copied);
		if (r != 0 || (CTIL_MEDIA_UNSAFE_DECODE ? direct != n || copied : direct || copied != nwant)) {
			printf("FAIL H.264, %s: %d pictures unlike libavcodec's, %d decoded into a target, %d copied\n", how, r,
			       direct, copied);
			bad++;
		} else
			printf("ok H.264, %s: %d pictures as libavcodec's; %d decoded into a target, %d copied (%s)\n", how,
			       nwant, direct, copied,
			       CTIL_MEDIA_UNSAFE_DECODE ? "every picture in a target of its own" : "references never in guest memory");
	}
#if CTIL_MEDIA_UNSAFE_DECODE
	/* the risk, as a guest takes it that reuses one picture buffer (as it may with the console's own decoder,
	 * which keeps its references in its own memory): the next picture written where the decoder predicts from */
	r = run("H.264 one target", CTIL_MEDIA_H264, &h264, u, n, 0, 0, &direct, &copied);
	if (r <= 0) {
		printf("FAIL H.264, one target: %d pictures unlike libavcodec's\n", r);
		bad++;
	} else
		printf("ok H.264, one target, the risk: %d of %d pictures unlike libavcodec's (%d decoded into it, %d "
		       "copied over a reference)\n", r, nwant, direct, copied);
	/* the risk: the first picture (the IDR every other predicts from) written over in guest memory */
	r = run("H.264 scribbled", CTIL_MEDIA_H264, &h264, u, n, 1, 1, &direct, &copied);
	if (r <= 0) {
		printf("FAIL H.264 scribbled: %d pictures unlike libavcodec's: the guest's write did not reach the "
		       "decoder's reference\n", r);
		bad++;
	} else
		printf("ok H.264, the risk: the guest wrote over the IDR in its target and %d of %d pictures came out "
		       "unlike libavcodec's\n", r, nwant);
#else
	/* the same scribble changes nothing: the references are the decoder's own */
	r = run("H.264 scribbled", CTIL_MEDIA_H264, &h264, u, n, 1, 1, &direct, &copied);
	if (r != 0) {
		printf("FAIL H.264 scribbled: %d pictures unlike libavcodec's\n", r);
		bad++;
	} else
		printf("ok H.264: the guest's write over a target changes no later picture\n");
#endif
	/* four slices a picture: decoded on slice threads (CTIL_MEDIA_SLICE_THREADS 4 here), bit-exact with
	 * libavcodec's one thread; one slice: one thread */
	{
		struct medtest_file sl = medtest_read(argv[1], "slices.h264");
		n = medtest_h264_units(&sl, u, 256);
		reference("h264", &sl, u, n);
		r = run("H.264 slices", CTIL_MEDIA_H264, &sl, u, n, 1, 0, &direct, &copied);
		if (r != 0 || threads != 4) {
			printf("FAIL H.264, 4 slices a picture: %d pictures unlike libavcodec's, %d threads\n", r, threads);
			bad++;
		} else
			printf("ok H.264, 4 slices a picture: %d pictures on %d slice threads, as libavcodec's on one\n", nwant,
			       threads);
		reference("h264", &h264, u, medtest_h264_units(&h264, u, 256));
		r = run("H.264", CTIL_MEDIA_H264, &h264, u, medtest_h264_units(&h264, u, 256), 1, 0, &direct, &copied);
		if (r != 0 || threads != 1) {
			printf("FAIL H.264, a slice a picture: %d threads\n", threads);
			bad++;
		} else
			printf("ok H.264, a slice a picture: one thread\n");
	}
	return bad != 0;
}
