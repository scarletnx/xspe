/* stretch.c - automated tests for the shared audio time-stretcher (tools/ctil/resolute/common/audstretch.h):
 * synthetic stereo sine-wave producer at 1.0x, 0.5x, 0.2x (steady and bursty), speed transitions, multi-frequency,
 * long-stall fade/resume, all four AUD-FORMAT wire formats, offscreen WAV sink, and concurrent SPSC threads.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#define _XOPEN_SOURCE 700
#include <math.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "audstretch.h"

#ifndef M_PI
#define M_PI 3.14159265358979323846
#endif

static int fails;

static void check(int ok, const char *label)
{
	if (!ok) {
		fprintf(stderr, "FAIL: %s\n", label);
		fails++;
	}
}

/* Generate stereo sine wave frames [start .. start+count-1] at RATE Hz. */
static void gen_sine(int16_t *dst, uint64_t start, uint32_t count, uint32_t rate, double fl, double fr, double amp)
{
	uint32_t i;
	for (i = 0u; i < count; i++) {
		double t = (double)(start + i) / (double)rate;
		double vl = amp * sin(2.0 * M_PI * fl * t);
		double vr = amp * sin(2.0 * M_PI * fr * t);
		dst[2u * i] = (int16_t)(vl >= 0.0 ? vl + 0.5 : vl - 0.5);
		dst[2u * i + 1u] = (int16_t)(vr >= 0.0 ? vr + 0.5 : vr - 0.5);
	}
}

/* Write standard 16-bit stereo PCM WAV to PATH and verify byte count -> 0 ok, -1 err. */
static int write_wav_verify(const char *path, const int16_t *lr, uint32_t frames, uint32_t rate)
{
	uint8_t hdr[44];
	uint32_t data_bytes = frames * 4u;
	uint32_t riff_size = 36u + data_bytes;
	uint32_t byte_rate = rate * 4u;
	FILE *f = fopen(path, "wb");
	size_t wrote;
	if (!f)
		return -1;
	memcpy(hdr + 0, "RIFF", 4);
	hdr[4] = (uint8_t)riff_size;
	hdr[5] = (uint8_t)(riff_size >> 8);
	hdr[6] = (uint8_t)(riff_size >> 16);
	hdr[7] = (uint8_t)(riff_size >> 24);
	memcpy(hdr + 8, "WAVEfmt ", 8);
	hdr[16] = 16; hdr[17] = 0; hdr[18] = 0; hdr[19] = 0;
	hdr[20] = 1;  hdr[21] = 0; /* PCM */
	hdr[22] = 2;  hdr[23] = 0; /* stereo */
	hdr[24] = (uint8_t)rate;
	hdr[25] = (uint8_t)(rate >> 8);
	hdr[26] = (uint8_t)(rate >> 16);
	hdr[27] = (uint8_t)(rate >> 24);
	hdr[28] = (uint8_t)byte_rate;
	hdr[29] = (uint8_t)(byte_rate >> 8);
	hdr[30] = (uint8_t)(byte_rate >> 16);
	hdr[31] = (uint8_t)(byte_rate >> 24);
	hdr[32] = 4;  hdr[33] = 0; /* block align */
	hdr[34] = 16; hdr[35] = 0; /* bits per sample */
	memcpy(hdr + 36, "data", 4);
	hdr[40] = (uint8_t)data_bytes;
	hdr[41] = (uint8_t)(data_bytes >> 8);
	hdr[42] = (uint8_t)(data_bytes >> 16);
	hdr[43] = (uint8_t)(data_bytes >> 24);
	wrote = fwrite(hdr, 1, sizeof hdr, f);
	if (wrote != sizeof hdr) {
		fclose(f);
		return -1;
	}
	/* Write explicit little-endian s16 samples */
	{
		uint32_t i;
		uint8_t blk[1024];
		uint32_t pos = 0u;
		while (pos < frames) {
			uint32_t n = frames - pos;
			if (n > 256u)
				n = 256u;
			for (i = 0u; i < n; i++) {
				int32_t l = lr[2u * (pos + i)];
				int32_t r = lr[2u * (pos + i) + 1u];
				blk[4u * i + 0u] = (uint8_t)l;
				blk[4u * i + 1u] = (uint8_t)((uint32_t)l >> 8);
				blk[4u * i + 2u] = (uint8_t)r;
				blk[4u * i + 3u] = (uint8_t)((uint32_t)r >> 8);
			}
			if (fwrite(blk, 1, (size_t)n * 4u, f) != (size_t)n * 4u) {
				fclose(f);
				return -1;
			}
			pos += n;
		}
	}
	fclose(f);
	return 0;
}

struct metrics {
	int32_t max_step_l;
	int32_t max_step_r;
	double min_rms_l;
	double min_rms_r;
	double freq_l;
	double freq_r;
	uint32_t silent_windows;
};

static void analyze(const int16_t *lr, uint32_t frames, uint32_t rate, double silence_rms_floor, struct metrics *m)
{
	uint32_t i, win = 64u;
	uint32_t zc_l = 0u, zc_r = 0u;
	memset(m, 0, sizeof *m);
	m->min_rms_l = 1e9;
	m->min_rms_r = 1e9;
	for (i = 1u; i < frames; i++) {
		int32_t dl = (int32_t)lr[2u * i] - (int32_t)lr[2u * (i - 1u)];
		int32_t dr = (int32_t)lr[2u * i + 1u] - (int32_t)lr[2u * (i - 1u) + 1u];
		if (dl < 0)
			dl = -dl;
		if (dr < 0)
			dr = -dr;
		if (dl > m->max_step_l)
			m->max_step_l = dl;
		if (dr > m->max_step_r)
			m->max_step_r = dr;
		if (lr[2u * (i - 1u)] < 0 && lr[2u * i] >= 0)
			zc_l++;
		if (lr[2u * (i - 1u) + 1u] < 0 && lr[2u * i + 1u] >= 0)
			zc_r++;
	}
	for (i = 0u; i + win <= frames; i += win) {
		double sl = 0.0, sr = 0.0;
		uint32_t k;
		for (k = 0u; k < win; k++) {
			double vl = (double)lr[2u * (i + k)];
			double vr = (double)lr[2u * (i + k) + 1u];
			sl += vl * vl;
			sr += vr * vr;
		}
		sl = sqrt(sl / (double)win);
		sr = sqrt(sr / (double)win);
		if (sl < m->min_rms_l)
			m->min_rms_l = sl;
		if (sr < m->min_rms_r)
			m->min_rms_r = sr;
		if (sl < silence_rms_floor || sr < silence_rms_floor)
			m->silent_windows++;
	}
	m->freq_l = (double)zc_l * (double)rate / (double)frames;
	m->freq_r = (double)zc_r * (double)rate / (double)frames;
}

static void test_1x_bit_identical(const char *wav_dir)
{
	static struct aud_stretch st;
	const uint32_t rate = 48000u, period = 256u, pulls = 375u; /* 2.0 s = 96000 frames */
	const uint32_t total = period * pulls;
	int16_t *in = malloc((size_t)total * 4u);
	int16_t *out = malloc((size_t)total * 4u);
	uint32_t p, fmt;
	int prebuf;
	gen_sine(in, 0u, total, rate, 440.0, 660.0, 20000.0);

	for (prebuf = 0; prebuf <= 2; prebuf += 2) {
		uint32_t pushed = 0u;
		aud_stretch_init(&st, rate, period, 0u);
		for (p = 0u; p < (uint32_t)prebuf; p++) {
			aud_stretch_push(&st, in + pushed * 2u, period);
			pushed += period;
		}
		for (p = 0u; p < pulls; p++) {
			if (pushed < total) {
				aud_stretch_push(&st, in + pushed * 2u, period);
				pushed += period;
			}
			aud_stretch_pull(&st, out + p * period * 2u, period);
		}
		check(memcmp(in, out, (size_t)total * 4u) == 0,
		      prebuf ? "1.0x prebuffered: bit-identical" : "1.0x lockstep: bit-identical");
		check(st.stretched_pulls == 0u && st.splices == 0u,
		      prebuf ? "1.0x prebuffered: zero stretched pulls" : "1.0x lockstep: zero stretched pulls");
	}

	/* Verify offscreen WAV output matches input bit-for-bit */
	if (wav_dir && *wav_dir) {
		char path[512];
		FILE *f;
		uint8_t *raw;
		snprintf(path, sizeof path, "%s/stretch_1x.wav", wav_dir);
		check(write_wav_verify(path, out, total, rate) == 0, "1.0x WAV write");
		f = fopen(path, "rb");
		check(f != NULL, "1.0x WAV open");
		if (f) {
			fseek(f, 44, SEEK_SET);
			raw = malloc((size_t)total * 4u);
			check(fread(raw, 1, (size_t)total * 4u, f) == (size_t)total * 4u, "1.0x WAV payload size");
			for (p = 0u; p < total; p++) {
				int16_t l = (int16_t)((uint16_t)raw[4u * p] | ((uint16_t)raw[4u * p + 1u] << 8));
				int16_t r = (int16_t)((uint16_t)raw[4u * p + 2u] | ((uint16_t)raw[4u * p + 3u] << 8));
				if (l != in[2u * p] || r != in[2u * p + 1u]) {
					check(0, "1.0x WAV payload bit-identical");
					break;
				}
			}
			free(raw);
			fclose(f);
		}
	}

	/* Verify all 4 AUD-FORMAT wire formats round-trip bit-identically at 1.0x */
	for (fmt = 0u; fmt < 4u; fmt++) {
		uint32_t fbytes = fmt >= 2u ? 2u : 4u;
		uint8_t src_b[256 * 4], dst_b[256 * 4];
		uint32_t i;
		aud_stretch_init(&st, rate, period, 0u);
		for (i = 0u; i < 256u * fbytes; i++)
			src_b[i] = (uint8_t)((i * 73u + fmt * 19u) & 0xFFu);
		aud_stretch_push_fmt(&st, src_b, 256u, fmt);
		aud_stretch_pull_fmt(&st, dst_b, 256u, fmt);
		check(memcmp(src_b, dst_b, 256u * fbytes) == 0, "1.0x AUD-FORMAT bit-identical round-trip");
	}

	printf("1.0x ok: %u frames bit-identical (0 stretched pulls, 4 formats verified)\n", total);
	free(in);
	free(out);
}

static void test_slow_rate(const char *label, uint32_t push_every, uint32_t burst_periods, const char *wav_path)
{
	static struct aud_stretch st;
	const uint32_t rate = 48000u, period = 256u, pulls = 375u; /* 2.0 s output = 96000 frames */
	const uint32_t total = period * pulls;
	const double fl = 440.0, fr = 660.0, amp = 20000.0;
	const double nat_step_l = amp * 2.0 * M_PI * fl / (double)rate;
	const double nat_step_r = amp * 2.0 * M_PI * fr / (double)rate;
	const double expected_rms = amp / sqrt(2.0);
	int16_t *out = malloc((size_t)total * 4u);
	int16_t blk[256 * 2];
	uint64_t produced = 0u;
	uint32_t p;
	struct metrics m;

	aud_stretch_init(&st, rate, period, 0u);
	for (p = 0u; p < pulls; p++) {
		if (p % push_every == 0u) {
			uint32_t b;
			for (b = 0u; b < burst_periods; b++) {
				gen_sine(blk, produced, period, rate, fl, fr, amp);
				aud_stretch_push(&st, blk, period);
				produced += period;
			}
		}
		aud_stretch_pull(&st, out + p * period * 2u, period);
	}

	analyze(out, total, rate, expected_rms * 0.40, &m);
	printf("%s: max_step L=%d (nat %.0f) R=%d (nat %.0f), min_rms L=%.0f R=%.0f, silent_win=%u, "
	       "freq L=%.1f R=%.1f Hz, splices=%llu\n",
	       label, m.max_step_l, nat_step_l, m.max_step_r, nat_step_r, m.min_rms_l, m.min_rms_r, m.silent_windows,
	       m.freq_l, m.freq_r, (unsigned long long)st.splices);

	check(m.silent_windows == 0u, label);
	check((double)m.max_step_l <= nat_step_l * 1.6, label);
	check((double)m.max_step_r <= nat_step_r * 1.6, label);
	check(fabs(m.freq_l - fl) / fl < 0.03, label);
	check(fabs(m.freq_r - fr) / fr < 0.03, label);
	check(st.splices > 0u, label);
	if (wav_path && *wav_path)
		check(write_wav_verify(wav_path, out, total, rate) == 0, label);
	free(out);
}

static void test_multi_freq_02x(void)
{
	static const double freqs[] = { 100.0, 220.0, 1000.0, 3000.0 };
	static struct aud_stretch st;
	const uint32_t rate = 48000u, period = 256u, pulls = 200u; /* ~1.07 s */
	const uint32_t total = period * pulls;
	const double amp = 20000.0;
	int16_t *out = malloc((size_t)total * 4u);
	int16_t blk[256 * 2];
	size_t fi;

	for (fi = 0u; fi < sizeof freqs / sizeof freqs[0]; fi++) {
		double f = freqs[fi];
		double nat = amp * 2.0 * M_PI * f / (double)rate;
		uint64_t produced = 0u;
		uint32_t p;
		struct metrics m;
		aud_stretch_init(&st, rate, period, 0u);
		/* Seed 4 periods (~21 ms) for 100 Hz (period 480 frames) before going 0.2x */
		for (p = 0u; p < 4u; p++) {
			gen_sine(blk, produced, period, rate, f, f, amp);
			aud_stretch_push(&st, blk, period);
			produced += period;
		}
		for (p = 0u; p < pulls; p++) {
			if (p % 5u == 0u) {
				gen_sine(blk, produced, period, rate, f, f, amp);
				aud_stretch_push(&st, blk, period);
				produced += period;
			}
			aud_stretch_pull(&st, out + p * period * 2u, period);
		}
		/* Use 512-frame RMS window for low 100 Hz (period 480) */
		analyze(out, total, rate, 1000.0, &m);
		printf("0.2x %.0f Hz: max_step=%d (nat %.0f), freq=%.1f Hz, splices=%llu\n", f, m.max_step_l, nat,
		       m.freq_l, (unsigned long long)st.splices);
		check((double)m.max_step_l <= nat * 1.6, "0.2x multi-freq max_step");
		check(fabs(m.freq_l - f) / f < 0.04, "0.2x multi-freq pitch");
		/* Check 512-frame windows have no silence drop */
		{
			uint32_t i, win = 512u;
			for (i = 0u; i + win <= total; i += win) {
				double s2 = 0.0;
				uint32_t k;
				for (k = 0u; k < win; k++) {
					double v = (double)out[2u * (i + k)];
					s2 += v * v;
				}
				if (sqrt(s2 / (double)win) < amp * 0.35) {
					check(0, "0.2x multi-freq no silence gap");
					break;
				}
			}
		}
	}
	free(out);
}

static void test_transitions_and_stall(void)
{
	static struct aud_stretch st;
	const uint32_t rate = 48000u, period = 256u;
	const double fl = 440.0, fr = 660.0, amp = 20000.0;
	const double nat_step_l = amp * 2.0 * M_PI * fl / (double)rate;
	const double nat_step_r = amp * 2.0 * M_PI * fr / (double)rate;
	int16_t blk[256 * 2];
	int16_t *out = malloc((size_t)(period * 300u) * 4u);
	uint64_t produced = 0u;
	uint32_t p, off = 0u;
	struct metrics m;

	aud_stretch_init(&st, rate, period, 0u);
	/* Phase 1: 40 pulls at 1.0x (bit-identical) */
	for (p = 0u; p < 40u; p++) {
		gen_sine(blk, produced, period, rate, fl, fr, amp);
		aud_stretch_push(&st, blk, period);
		produced += period;
		aud_stretch_pull(&st, out + off * 2u, period);
		check(memcmp(blk, out + off * 2u, period * 4u) == 0, "transition phase 1 (1.0x) bit-identical");
		off += period;
	}
	/* Phase 2: 60 pulls at 0.2x (smooth stretch) */
	for (p = 0u; p < 60u; p++) {
		if (p % 5u == 0u) {
			gen_sine(blk, produced, period, rate, fl, fr, amp);
			aud_stretch_push(&st, blk, period);
			produced += period;
		}
		aud_stretch_pull(&st, out + off * 2u, period);
		off += period;
	}
	check(st.stretching == 1 && st.splices > 0u, "transition phase 2 entered stretch");
	/* Phase 3: return to 1.0x (with 2-period catch-up cushion) -> must recover to bit-identical passthrough */
	for (p = 0u; p < 2u; p++) {
		gen_sine(blk, produced, period, rate, fl, fr, amp);
		aud_stretch_push(&st, blk, period);
		produced += period;
	}
	for (p = 0u; p < 40u; p++) {
		gen_sine(blk, produced, period, rate, fl, fr, amp);
		aud_stretch_push(&st, blk, period);
		produced += period;
		aud_stretch_pull(&st, out + off * 2u, period);
		off += period;
	}
	check(st.stretching == 0, "transition phase 3 recovered to passthrough");
	analyze(out, off, rate, amp * 0.25, &m);
	check(m.silent_windows == 0u, "transition 1.0x->0.2x->1.0x no silence gaps");
	check((double)m.max_step_l <= nat_step_l * 1.6, "transition 1.0x->0.2x->1.0x no L clicks");
	check((double)m.max_step_r <= nat_step_r * 1.6, "transition 1.0x->0.2x->1.0x no R clicks");

	/* Phase 4: long stall (100 pulls = 533 ms with zero producer input) -> smooth fade to silence, no clicks */
	off = 0u;
	for (p = 0u; p < 100u; p++) {
		aud_stretch_pull(&st, out + off * 2u, period);
		off += period;
	}
	check(st.gain_q15 == 0, "long stall faded gain to 0");
	/* Last 256 frames must be exact silence */
	{
		uint32_t i;
		int nonzero = 0;
		for (i = off - 256u; i < off; i++)
			if (out[2u * i] != 0 || out[2u * i + 1u] != 0)
				nonzero = 1;
		check(!nonzero, "long stall tail is exact silence");
	}
	/* Resume after stall: 20 pulls at 1.0x -> smooth fade back in, no click */
	for (p = 0u; p < 20u; p++) {
		gen_sine(blk, produced, period, rate, fl, fr, amp);
		aud_stretch_push(&st, blk, period);
		produced += period;
		aud_stretch_pull(&st, out + off * 2u, period);
		off += period;
	}
	check(st.gain_q15 == 32768, "resume after stall restored full gain");
	analyze(out, off, rate, 0.0, &m);
	check((double)m.max_step_l <= nat_step_l * 1.6, "long stall fade-out and resume no L clicks");
	check((double)m.max_step_r <= nat_step_r * 1.6, "long stall fade-out and resume no R clicks");
	printf("transitions & long stall ok: max_step L=%d (nat %.0f) R=%d (nat %.0f)\n", m.max_step_l, nat_step_l,
	       m.max_step_r, nat_step_r);
	free(out);
}

struct mt_ctx {
	struct aud_stretch *st;
	uint32_t rate;
	uint32_t period;
	uint32_t pushes;
	uint32_t sleep_us;
};

static void *mt_producer(void *arg)
{
	struct mt_ctx *c = arg;
	int16_t blk[256 * 2];
	uint64_t produced = c->period; /* period 0 was pre-seeded before starting producer thread */
	uint32_t i;
	for (i = 0u; i < c->pushes; i++) {
		struct timespec ts = { 0, (long)c->sleep_us * 1000l };
		gen_sine(blk, produced, c->period, c->rate, 440.0, 660.0, 20000.0);
		aud_stretch_push(c->st, blk, c->period);
		produced += c->period;
		nanosleep(&ts, NULL);
	}
	return NULL;
}

static void test_multithreaded_spsc(void)
{
	static struct aud_stretch st;
	const uint32_t rate = 48000u, period = 256u, pulls = 60u; /* ~320 ms at 48 kHz */
	const double nat_step_l = 20000.0 * 2.0 * M_PI * 440.0 / (double)rate;
	const double nat_step_r = 20000.0 * 2.0 * M_PI * 660.0 / (double)rate;
	int16_t *out = malloc((size_t)(period * pulls) * 4u);
	struct mt_ctx ctx;
	pthread_t thr;
	uint32_t p;
	struct metrics m;

	aud_stretch_init(&st, rate, period, 0u);
	/* Producer at ~0.35x speed (15 ms per 5.33 ms period) while consumer pulls every 5.33 ms */
	ctx.st = &st;
	ctx.rate = rate;
	ctx.period = period;
	ctx.pushes = 25u;
	ctx.sleep_us = 15000u;
	/* Seed 1 period so consumer starts on valid audio immediately */
	{
		int16_t blk[256 * 2];
		gen_sine(blk, 0u, period, rate, 440.0, 660.0, 20000.0);
		aud_stretch_push(&st, blk, period);
	}
	check(pthread_create(&thr, NULL, mt_producer, &ctx) == 0, "mt SPSC create producer");
	for (p = 0u; p < pulls; p++) {
		struct timespec ts = { 0, 5333000l };
		aud_stretch_pull(&st, out + p * period * 2u, period);
		nanosleep(&ts, NULL);
	}
	pthread_join(thr, NULL);
	analyze(out, period * pulls, rate, 4000.0, &m);
	printf("mt SPSC (~0.35x): max_step L=%d R=%d, silent_win=%u, splices=%llu\n", m.max_step_l, m.max_step_r,
	       m.silent_windows, (unsigned long long)st.splices);
	check(m.silent_windows == 0u, "mt SPSC no silence gaps");
	check((double)m.max_step_l <= nat_step_l * 1.8, "mt SPSC no L clicks");
	check((double)m.max_step_r <= nat_step_r * 1.8, "mt SPSC no R clicks");
	free(out);
}

int main(int argc, char **argv)
{
	const char *wav_dir = argc > 1 ? argv[1] : NULL;
	char wav05[512] = "", wav02[512] = "";
	if (wav_dir && *wav_dir) {
		snprintf(wav05, sizeof wav05, "%s/stretch_05x.wav", wav_dir);
		snprintf(wav02, sizeof wav02, "%s/stretch_02x.wav", wav_dir);
	}
	test_1x_bit_identical(wav_dir);
	test_slow_rate("0.5x steady", 2u, 1u, wav05);
	test_slow_rate("0.2x steady", 5u, 1u, wav02);
	test_slow_rate("0.2x bursty (3x256 per 15 pulls)", 15u, 3u, NULL);
	test_multi_freq_02x();
	test_transitions_and_stall();
	test_multithreaded_spsc();
	if (fails) {
		fprintf(stderr, "audio_stretch: %d check(s) failed\n", fails);
		return 1;
	}
	puts("audio_stretch ok");
	return 0;
}
