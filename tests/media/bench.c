/* bench.c - FFmpeg's decoders timed per codec and per stage on tests/media/data's streams: the baseline the
 * solver's derived decoders are held to (docs/media.md, "The benchmark"), and the measured costs of the ffmpeg
 * back end's commands (src/hostisa/media/ffmpeg.lisp).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * bench DATA-DIR [SECONDS]. Not a test of anything: ctest label bench, left out of the default runs
 * (ctest -L bench runs it). For each of H.264, JPEG, MP3 and AAC:
 *   - send_packet and receive_frame timed one by one, the whole stream again and again (one thread, as the
 *     media state opens them): median and p99 a packet, ns;
 *   - stages by subtraction where libavcodec can skip one: parse (skip_frame ALL: the headers, parameter sets,
 *     slice headers and no picture), H.264's loop filter (skip_loop_filter ALL);
 *   - stages by where the time goes: SIGPROF samples (8128 Hz on FreeBSD) attributed to libavcodec's
 *     functions, classed by name as parse, entropy decoding, transform (IDCT, IMDCT, synthesis), prediction
 *     and motion compensation, loop filter, other;
 *   - the colour conversion (libswscale to RGBA as the media state asks it) a picture;
 *   - the header parsers derived from src/lib/mediafmt (gen/mfmt.h) against FFmpeg's own on the same bytes:
 *     H.264's SPS and PPS (FFmpeg's: a packet of the two through the decoder), JPEG's headers to the scan
 *     (skip_frame ALL), MP3's frame header (avpriv_mpegaudio_decode_header), ADTS's (ff_adts_header_parse_buf).
 * Lines "cost CODEC CMD MEDIAN P99" are the hostisa table's; "derived" columns are for the solver's decoders,
 * '-' until they exist.
 */
#define _POSIX_C_SOURCE 200809L
#define _XOPEN_SOURCE 700
#define _DEFAULT_SOURCE
#define _GNU_SOURCE /* glibc: REG_RIP in <sys/ucontext.h> */
#define __BSD_VISIBLE 1
#include <signal.h>
#include <sys/time.h>
#include <time.h>
#include <ucontext.h>

#include "medtest.h"

#include <libavcodec/adts_header.h>
#include <libavcodec/mpegaudiodecheader.h>
#include <libavutil/avutil.h>
#include <libswscale/swscale.h>

static double seconds = 1.0;

static uint64_t now_ns(void)
{
	struct timespec t;
	clock_gettime(CLOCK_MONOTONIC, &t);
	return (uint64_t)t.tv_sec * 1000000000u + (uint64_t)t.tv_nsec;
}

static int cmp_u64(const void *a, const void *b)
{
	uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
	return x < y ? -1 : x > y;
}

/* the median and p99 of N times (sorted in place) */
static void stats(uint64_t *t, size_t n, uint64_t *med, uint64_t *p99)
{
	qsort(t, n, sizeof *t, cmp_u64);
	*med = n ? t[n / 2] : 0;
	*p99 = n ? t[(n * 99) / 100 < n ? (n * 99) / 100 : n - 1] : 0;
}

/* ---- SIGPROF samples, by function */

#define SAMPLES (1u << 20)
static uintptr_t sample_pc[SAMPLES];
static volatile size_t sample_n;
static volatile int sampling;

static void on_prof(int sig, siginfo_t *si, void *uc)
{
	ucontext_t *u = uc;
	uintptr_t pc;
	(void)sig;
	(void)si;
#if defined(__FreeBSD__) && defined(__x86_64__)
	pc = (uintptr_t)u->uc_mcontext.mc_rip;
#elif defined(__linux__) && defined(__x86_64__)
	pc = (uintptr_t)u->uc_mcontext.gregs[REG_RIP];
#elif defined(__linux__) && defined(__aarch64__)
	pc = (uintptr_t)u->uc_mcontext.pc;
#else
	pc = 0;
	(void)u;
#endif
	if (sampling && sample_n < SAMPLES)
		sample_pc[sample_n++] = pc;
}

struct sym {
	uintptr_t at;
	char name[64];
};
static struct sym *syms;
static size_t nsyms;

/* this program's functions, from nm -n, moved to where they were loaded (the distance of main's) */
static void load_syms(const char *self)
{
	char cmd[1200], line[256];
	FILE *p;
	uintptr_t main_nm = 0;
	size_t cap = 0, i;
	snprintf(cmd, sizeof cmd, "nm -n '%s' 2>/dev/null", self);
	p = popen(cmd, "r");
	if (!p)
		return;
	while (fgets(line, sizeof line, p)) {
		unsigned long long a;
		char type, name[200];
		if (sscanf(line, "%llx %c %199s", &a, &type, name) != 3 || (type != 'T' && type != 't'))
			continue;
		if (nsyms == cap) {
			cap = cap ? cap * 2 : 4096;
			syms = realloc(syms, cap * sizeof *syms);
		}
		syms[nsyms].at = (uintptr_t)a;
		snprintf(syms[nsyms].name, sizeof syms[nsyms].name, "%s", name);
		if (!strcmp(name, "main"))
			main_nm = (uintptr_t)a;
		nsyms++;
	}
	pclose(p);
	if (main_nm) {
		/* a function pointer of main's, to its integer, through an object pointer's width */
		int (*m)(int, char **);
		extern int main(int, char **);
		uintptr_t at;
		m = main;
		memcpy(&at, &m, sizeof at);
		for (i = 0; i < nsyms; i++)
			syms[i].at += at - main_nm;
	}
}

static const char *sym_of(uintptr_t pc)
{
	size_t lo = 0, hi = nsyms;
	while (hi - lo > 1) {
		size_t mid = (lo + hi) / 2;
		if (syms[mid].at <= pc)
			lo = mid;
		else
			hi = mid;
	}
	return nsyms && syms[lo].at <= pc ? syms[lo].name : "?";
}

enum { ST_PARSE, ST_ENTROPY, ST_TRANSFORM, ST_PRED, ST_FILTER, ST_CONVERT, ST_OTHER, ST_N };
static const char *const stage_names[ST_N] = {"parse", "entropy", "transform", "pred+mc", "filter", "convert",
					       "other"};

static int has(const char *s, const char *const *list)
{
	for (; *list; list++)
		if (strstr(s, *list))
			return 1;
	return 0;
}

/* a function's stage, by its name in libavcodec 9.0 (and its x86 assembly's) */
static int stage_of(const char *s)
{
	static const char *const filter[] = {"loop_filter", "filter_mb", "deblock", "h264_v_loop", "h264_h_loop",
					     "_lf_", NULL};
	static const char *const entropy[] = {"cabac", "cavlc", "decode_residual", "decode_mb", "decode_block",
					      "decode_dc", "get_vlc", "decode_scan", "huffman_decode", "spectral",
					      "decode_spectrum", "scalefactor", "band_types", "decode_ics", "exponents",
					      "vlc", "get_bits", "unpack", "decode_channel_unit", "decode_coeff", "mp_decode", NULL};
	static const char *const transform[] = {"idct", "imdct", "mdct", "dct32", "dct", "apply_window", "synth",
						"_tx_", "fft", "add_pixels", "windowing", "qmf", "ipqf", "imlt", NULL};
	static const char *const pred[] = {"qpel", "chroma_mc", "pixels", "_mc", "pred", "weight", "hl_motion",
					   "mc_dir", "emulated_edge", NULL};
	static const char *const parse[] = {"nal", "slice_header", "_ps", "parse", "sei", "header", "dht", "dqt",
					    "sof", "find_marker", "h2645", NULL};
	static const char *const convert[] = {"sws", "yuv2", "rgb", "swscale", "hscale", "vscale", NULL};
	if (has(s, filter))
		return ST_FILTER;
	if (has(s, convert))
		return ST_CONVERT;
	if (has(s, transform))
		return ST_TRANSFORM;
	if (has(s, pred))
		return ST_PRED;
	if (has(s, entropy))
		return ST_ENTROPY;
	if (has(s, parse))
		return ST_PARSE;
	return ST_OTHER;
}

/* ---- a codec */

struct codec {
	const char *name, *decoder, *file;
	int video;
	struct medtest_file f;
	struct medtest_pkt pkt[256];
	int n;
};

/* the stream decoded whole; per-call times into SEND and RECV (when not NULL) -> its frames */
static int pass(struct codec *c, AVCodecContext *ctx, AVPacket *pkt, AVFrame *fr, AVBufferRef *buf, uint64_t *send,
		uint64_t *recv, size_t *k)
{
	int i, frames = 0, r;
	for (i = 0; i <= c->n; i++) {
		uint64_t t0 = now_ns(), t1, t2;
		if (i < c->n) {
			pkt->buf = av_buffer_ref(buf);
			pkt->data = c->f.p + c->pkt[i].at;
			pkt->size = (int)c->pkt[i].n;
			r = avcodec_send_packet(ctx, pkt);
			av_packet_unref(pkt);
		} else
			r = avcodec_send_packet(ctx, NULL);
		t1 = now_ns();
		(void)r;
		while ((r = avcodec_receive_frame(ctx, fr)) == 0) {
			frames++;
			av_frame_unref(fr);
		}
		t2 = now_ns();
		if (send && i < c->n) {
			send[*k] = t1 - t0;
			recv[*k] = t2 - t1;
			(*k)++;
		}
	}
	avcodec_flush_buffers(ctx);
	return frames;
}

/* ns a packet of the fastest pass of the stream in SECONDS, with these skips */
static double run_skip(struct codec *c, int skip_frame, int skip_lf, double secs)
{
	AVCodecContext *ctx = medtest_open(c->decoder, NULL, 0, 0);
	AVPacket *pkt = av_packet_alloc();
	AVFrame *fr = av_frame_alloc();
	AVBufferRef *buf = medtest_buf(&c->f);
	uint64_t t0, t, a, best = UINT64_MAX;
	if (!ctx)
		return 0;
	ctx->skip_frame = skip_frame;
	ctx->skip_loop_filter = skip_lf;
	pass(c, ctx, pkt, fr, buf, NULL, NULL, NULL); /* warm */
	t0 = now_ns();
	do {
		a = now_ns();
		pass(c, ctx, pkt, fr, buf, NULL, NULL, NULL);
		t = now_ns();
		if (t - a < best)
			best = t - a;
	} while (t - t0 < (uint64_t)(secs * 1e9));
	avcodec_free_context(&ctx);
	av_packet_free(&pkt);
	av_frame_free(&fr);
	av_buffer_unref(&buf);
	/* the fastest pass: the least disturbed by the host's other work */
	return (double)best / (double)c->n;
}

static void bench_codec(struct codec *c)
{
	AVCodecContext *ctx = medtest_open(c->decoder, NULL, 0, 0);
	AVPacket *pkt = av_packet_alloc();
	AVFrame *fr = av_frame_alloc();
	AVBufferRef *buf = medtest_buf(&c->f);
	size_t cap = 1u << 18, k = 0, i;
	uint64_t *send = malloc(cap * sizeof *send), *recv = malloc(cap * sizeof *recv), t0, both_med, both_p99, s_med,
		 s_p99, r_med, r_p99;
	uint64_t *both = malloc(cap * sizeof *both);
	double full, parse = 0, nolf = 0;
	unsigned stage[ST_N] = {0};
	size_t total;
	int frames = 0;
	if (!ctx || !send || !recv || !both) {
		printf("%s: no decoder\n", c->name);
		return;
	}
	pass(c, ctx, pkt, fr, buf, NULL, NULL, NULL);
	t0 = now_ns();
	while (now_ns() - t0 < (uint64_t)(seconds * 1e9) && k + (size_t)c->n < cap)
		frames += pass(c, ctx, pkt, fr, buf, send, recv, &k);
	for (i = 0; i < k; i++)
		both[i] = send[i] + recv[i];
	stats(send, k, &s_med, &s_p99);
	stats(recv, k, &r_med, &r_p99);
	stats(both, k, &both_med, &both_p99);
	full = run_skip(c, AVDISCARD_DEFAULT, AVDISCARD_DEFAULT, seconds / 2);
	if (c->video)
		parse = run_skip(c, AVDISCARD_ALL, AVDISCARD_DEFAULT, seconds / 2);
	if (!strcmp(c->name, "h264"))
		nolf = run_skip(c, AVDISCARD_DEFAULT, AVDISCARD_ALL, seconds / 2);
	/* where the time goes: samples while decoding */
	sample_n = 0;
	sampling = 1;
	t0 = now_ns();
	while (now_ns() - t0 < (uint64_t)(seconds * 1e9))
		pass(c, ctx, pkt, fr, buf, NULL, NULL, NULL);
	sampling = 0;
	total = sample_n;
	for (i = 0; i < total; i++)
		stage[stage_of(sym_of(sample_pc[i]))]++;
	printf("\n%s (%s, %d packets): %.0f ns a packet decoded, the fastest pass (send+receive median %llu, p99 %llu)\n", c->name, c->file,
	       c->n, full, (unsigned long long)both_med, (unsigned long long)both_p99);
	printf("cost %s send_packet %llu %llu\n", c->name, (unsigned long long)s_med, (unsigned long long)s_p99);
	printf("cost %s receive_frame %llu %llu\n", c->name, (unsigned long long)r_med, (unsigned long long)r_p99);
	if (c->video)
		printf("  by skipping: parse %.0f ns (skip_frame ALL)%s", parse, nolf > 0 ? "" : "\n");
	if (nolf > 0)
		printf(", loop filter %.0f ns (full - skip_loop_filter ALL)\n", full - nolf);
	printf("  by samples (%zu):", total);
	for (i = 0; i < ST_N; i++)
		if (stage[i])
			printf(" %s %.1f%% (%.0f ns)", stage_names[i], 100.0 * stage[i] / (double)(total ? total : 1),
			       full * stage[i] / (double)(total ? total : 1));
	printf("\n  derived: -\n");
	/* the top functions, for the stage lists' sake */
	{
		struct {
			const char *name;
			unsigned n;
		} top[256];
		size_t nt = 0, j;
		for (i = 0; i < total; i++) {
			const char *s = sym_of(sample_pc[i]);
			for (j = 0; j < nt && strcmp(top[j].name, s); j++)
				;
			if (j == nt && nt < 256)
				top[nt++].name = s, top[j].n = 0;
			if (j < nt)
				top[j].n++;
		}
		for (i = 0; i < 6 && i < nt; i++) {
			size_t best = i;
			for (j = i + 1; j < nt; j++)
				if (top[j].n > top[best].n)
					best = j;
			if (best != i) {
				const char *tn = top[i].name;
				unsigned tc = top[i].n;
				top[i] = top[best];
				top[best].name = tn;
				top[best].n = tc;
			}
			printf("    %5.1f%% %s (%s)\n", 100.0 * top[i].n / (double)(total ? total : 1), top[i].name,
			       stage_names[stage_of(top[i].name)]);
		}
	}
	/* a picture's conversion to RGBA, as the media state's image asks it */
	if (c->video) {
		AVFrame *pic = NULL;
		int r;
		for (i = 0; i < (size_t)c->n && !pic; i++) {
			pkt->data = c->f.p + c->pkt[i].at;
			pkt->size = (int)c->pkt[i].n;
			avcodec_send_packet(ctx, pkt);
			if (avcodec_receive_frame(ctx, fr) == 0)
				pic = fr;
		}
		if (!pic && avcodec_send_packet(ctx, NULL) >= 0 && avcodec_receive_frame(ctx, fr) == 0)
			pic = fr;
		if (pic) {
			enum AVPixelFormat from = pic->format == AV_PIX_FMT_YUVJ420P ? AV_PIX_FMT_YUV420P : pic->format;
			struct SwsContext *sws = sws_getContext(pic->width, pic->height, from, pic->width, pic->height,
							       AV_PIX_FMT_RGBA, SWS_BILINEAR | SWS_FULL_CHR_H_INT,
							       NULL, NULL, NULL);
			uint8_t *dst = malloc((size_t)pic->width * 4 * (size_t)pic->height);
			uint8_t *d[4] = {dst, NULL, NULL, NULL};
			int dp[4] = {pic->width * 4, 0, 0, 0};
			uint64_t *t = both;
			size_t m = 0;
			if (from != pic->format)
				sws_setColorspaceDetails(sws, sws_getCoefficients(SWS_CS_ITU601), 1, sws_getCoefficients(SWS_CS_ITU601),
							 1, 0, 1 << 16, 1 << 16);
			t0 = now_ns();
			while (now_ns() - t0 < (uint64_t)(seconds * 0.5e9) && m < cap) {
				uint64_t a = now_ns();
				r = sws_scale(sws, (const uint8_t *const *)pic->data, pic->linesize, 0, pic->height, d, dp);
				t[m++] = now_ns() - a;
				(void)r;
			}
			stats(t, m, &s_med, &s_p99);
			printf("  convert %dx%d to RGBA: median %llu ns, p99 %llu (%.2f ns a pixel)\n", pic->width, pic->height,
			       (unsigned long long)s_med, (unsigned long long)s_p99,
			       (double)s_med / (double)(pic->width * pic->height));
			printf("cost %s sws_scale %llu %llu %d\n", c->name, (unsigned long long)s_med, (unsigned long long)s_p99,
			       pic->width * pic->height);
			sws_freeContext(sws);
			free(dst);
		}
	}
	/* a decoder made and freed (avcodec_open2: its tables, its contexts) */
	{
		uint64_t *t = both;
		size_t m = 0;
		t0 = now_ns();
		while (now_ns() - t0 < (uint64_t)(seconds * 0.25e9) && m < cap) {
			uint64_t a = now_ns();
			AVCodecContext *o = medtest_open(c->decoder, NULL, 0, 0);
			t[m++] = now_ns() - a;
			avcodec_free_context(&o);
		}
		stats(t, m, &s_med, &s_p99);
		printf("cost %s open %llu %llu\n", c->name, (unsigned long long)s_med, (unsigned long long)s_p99);
	}
	avcodec_free_context(&ctx);
	av_packet_free(&pkt);
	av_frame_free(&fr);
	av_buffer_unref(&buf);
	free(send);
	free(recv);
	free(both);
}

/* ---- the header parsers: derived against FFmpeg's */

static volatile int64_t sink;

#define TIME_LOOP(label, ...)                                                                                      \
	do {                                                                                                            \
		uint64_t t0_ = now_ns(), n_ = 0, t_;                                                                        \
		do {                                                                                                        \
			for (int r_ = 0; r_ < 64; r_++) {                                                                       \
				__VA_ARGS__;                                                                                            \
			}                                                                                                       \
			n_ += 64;                                                                                               \
			t_ = now_ns();                                                                                          \
		} while (t_ - t0_ < (uint64_t)(seconds * 0.25e9));                                                         \
		label = (double)(t_ - t0_) / (double)n_;                                                                    \
	} while (0)

static void bench_headers(const char *dir)
{
	double d, ff;
	/* H.264: the SPS and PPS of qcif.h264, unescaped and parsed */
	{
		struct medtest_file f = medtest_read(dir, "qcif.h264");
		uint32_t at = 0, unit, len, sps_at = 0, sps_n = 0, pps_at = 0, pps_n = 0, ps_at = 0, ps_end = 0;
		uint8_t rbsp[256];
		AVCodecContext *ctx = medtest_open("h264", NULL, 0, 0);
		AVPacket *pkt = av_packet_alloc();
		AVFrame *fr = av_frame_alloc();
		while (mfmt_h264_annexb_next(f.p, f.n, &at, &unit, &len)) {
			if ((f.p[unit] & 31) == 7 && !sps_n) {
				sps_at = unit;
				sps_n = len;
				ps_at = unit >= 4 ? unit - 4 : 0;
			}
			if ((f.p[unit] & 31) == 8 && !pps_n) {
				pps_at = unit;
				pps_n = len;
				ps_end = unit + len;
			}
		}
		TIME_LOOP(d, {
			struct mfmt_h264_sps s;
			struct mfmt_h264_pps p;
			struct mfmt_bits b = {rbsp, 0, 0, 0, 0, NULL};
			b.bits = mfmt_h264_nal_unit_unescape(f.p + sps_at + 1, sps_n - 1, rbsp) * 8u;
			mfmt_h264_sps(&b, &s);
			{
				struct mfmt_bits c = {rbsp, 0, 0, 0, 0, NULL};
				c.bits = mfmt_h264_nal_unit_unescape(f.p + pps_at + 1, pps_n - 1, rbsp) * 8u;
				mfmt_h264_pps(&c, s.chroma_format_idc, &p);
			}
			sink += s.width + p.entropy_coding_mode_flag;
		});
		TIME_LOOP(ff, { sink += medtest_decode(ctx, pkt, fr, NULL, f.p + ps_at, ps_end - ps_at); });
		printf("\nheaders: H.264 SPS+PPS: derived %.0f ns, FFmpeg %.0f ns (a packet of the two through the decoder)\n",
		       d, ff);
		avcodec_free_context(&ctx);
		av_packet_free(&pkt);
		av_frame_free(&fr);
		free(f.p);
	}
	/* JPEG: the markers and segments to the scan */
	{
		struct medtest_file f = medtest_read(dir, "test.jpg");
		AVCodecContext *ctx = medtest_open("mjpeg", NULL, 0, 0);
		AVPacket *pkt = av_packet_alloc();
		AVFrame *fr = av_frame_alloc();
		TIME_LOOP(d, {
			uint32_t at = 0, seg, len;
			int code;
			while ((code = mfmt_jpeg_markers_next(f.p, f.n, &at, &seg, &len)) >= 0) {
				struct mfmt_bits b = {f.p + seg, len * 8u, 0, 0, 0, NULL};
				if (code == 0xC0) {
					struct mfmt_jpeg_sof s;
					mfmt_jpeg_sof(&b, &s);
					sink += s.x;
				} else if (code == 0xDB) {
					struct mfmt_jpeg_dqt s;
					mfmt_jpeg_dqt(&b, &s);
				} else if (code == 0xC4) {
					struct mfmt_jpeg_dht s;
					mfmt_jpeg_dht(&b, &s);
					sink += s.codes;
				} else if (code == 0xDA) {
					struct mfmt_jpeg_sos s;
					mfmt_jpeg_sos(&b, &s);
					break;
				}
			}
		});
		if (ctx)
			ctx->skip_frame = AVDISCARD_ALL;
		TIME_LOOP(ff, { sink += medtest_decode(ctx, pkt, fr, NULL, f.p, f.n); });
		printf("headers: JPEG to the scan: derived %.0f ns, FFmpeg %.0f ns (skip_frame ALL: its Huffman tables "
		       "built too)\n", d, ff);
		avcodec_free_context(&ctx);
		av_packet_free(&pkt);
		av_frame_free(&fr);
		free(f.p);
	}
	/* MP3 and ADTS frame headers */
	{
		struct medtest_file f = medtest_read(dir, "tone.mp3");
		uint32_t w = (uint32_t)f.p[0] << 24 | (uint32_t)f.p[1] << 16 | (uint32_t)f.p[2] << 8 | f.p[3];
		MPADecodeHeader h;
		TIME_LOOP(d, {
			struct mfmt_mpa_header m;
			struct mfmt_bits b = {f.p, 32, 0, 0, 0, NULL};
			mfmt_mpa_header(&b, &m);
			sink += m.frame_bytes;
		});
		TIME_LOOP(ff, {
			avpriv_mpegaudio_decode_header(&h, w);
			sink += h.frame_size;
		});
		printf("headers: MP3 frame header: derived %.1f ns, FFmpeg %.1f ns (avpriv_mpegaudio_decode_header)\n", d, ff);
		free(f.p);
	}
	{
		struct medtest_file f = medtest_read(dir, "tone.aac");
		AACADTSHeaderInfo h;
		TIME_LOOP(d, {
			struct mfmt_aac_adts m;
			struct mfmt_bits b = {f.p, 56, 0, 0, 0, NULL};
			mfmt_aac_adts(&b, &m);
			sink += m.aac_frame_length;
		});
		TIME_LOOP(ff, {
			ff_adts_header_parse_buf(f.p, &h);
			sink += h.frame_length;
		});
		printf("headers: ADTS header: derived %.1f ns, FFmpeg %.1f ns (ff_adts_header_parse_buf)\n", d, ff);
		free(f.p);
	}
}

int main(int argc, char **argv)
{
	const char *dir = argc > 1 ? argv[1] : ".";
	struct codec codecs[] = {
		{"h264", "h264", "qcif.h264", 1, {NULL, 0}, {{0, 0}}, 0},
		{"jpeg", "mjpeg", "test.jpg", 1, {NULL, 0}, {{0, 0}}, 0},
		{"mp3", "mp3", "tone.mp3", 0, {NULL, 0}, {{0, 0}}, 0},
		{"aac", "aac", "tone.aac", 0, {NULL, 0}, {{0, 0}}, 0},
	};
	struct sigaction sa;
	struct itimerval it = {{0, 100}, {0, 100}};
	double load[3] = {0, 0, 0};
	size_t i;
	if (argc > 2)
		seconds = atof(argv[2]);
	av_log_set_level(AV_LOG_FATAL);
	load_syms(argv[0]);
	memset(&sa, 0, sizeof sa);
	sa.sa_sigaction = on_prof;
	sa.sa_flags = SA_SIGINFO | SA_RESTART;
	sigaction(SIGPROF, &sa, NULL);
	setitimer(ITIMER_PROF, &it, NULL);
	getloadavg(load, 3);
	printf("FFmpeg %s, libavcodec %u.%u.%u; configure: %s\n", av_version_info(), LIBAVCODEC_VERSION_MAJOR,
	       LIBAVCODEC_VERSION_MINOR, LIBAVCODEC_VERSION_MICRO, avcodec_configuration());
	printf("one thread a decoder; %.1f s a measure; load average %.2f %.2f %.2f; %zu functions\n", seconds, load[0],
	       load[1], load[2], nsyms);
	for (i = 0; i < sizeof codecs / sizeof codecs[0]; i++) {
		struct codec *c = &codecs[i];
		c->f = medtest_read(dir, c->file);
		if (!c->f.p) {
			printf("%s: no %s\n", c->name, c->file);
			continue;
		}
		if (!strcmp(c->name, "h264"))
			c->n = medtest_h264_units(&c->f, c->pkt, 256);
		else if (!strcmp(c->name, "mp3"))
			c->n = medtest_mpa_units(&c->f, c->pkt, 256);
		else if (!strcmp(c->name, "aac"))
			c->n = medtest_adts_units(&c->f, c->pkt, 256);
		else {
			c->n = 1;
			c->pkt[0].at = 0;
			c->pkt[0].n = c->f.n;
		}
		if (c->n > 256)
			c->n = 256;
		bench_codec(c);
	}
	bench_headers(dir);
	/* the staging's copy from guest memory: 64 KiB with memcpy, ns a thousand bytes */
	{
		static uint8_t from[65536], to[65536];
		double ns;
		TIME_LOOP(ns, {
			from[r_ & 1023]++;
			memcpy(to, from, sizeof to);
			sink += to[r_];
		});
		printf("\ncost stage memcpy %.0f ns a thousand bytes (64 KiB copies)\n", ns * 1000.0 / 65536.0);
	}
	return 0;
}
