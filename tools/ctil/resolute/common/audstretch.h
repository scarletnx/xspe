/* audstretch.h - lock-free SPSC audio ring with pitch-preserving WSOLA time-stretching on underrun.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared across every machine and audio host in the resolute layer: sits between a producer (the emulator thread,
 * pushing stereo periods at whatever rate emulation runs) and a consumer (an audio device pump or offscreen sink,
 * pulling frames at the output sample rate).
 *
 * - At 1.0x speed (buffered input available, not stretching): exact bit-identical passthrough — zero arithmetic
 *   modification to any sample.
 * - Below 1.0x speed (e.g. 0.5x, 0.2x, or bursty slow 3D frames): pitch-preserving WSOLA overlap-add over recent
 *   history with constant-sum Hann crossfades (SSD waveform matching across stereo channels) so output stays
 *   continuous with no hard silence gaps and no boundary clicks.
 * - Never blocks the producer: audio cannot feed back into emulation timing.
 * - Long stall (> 250 ms with no new producer frames): smoothly fades gain to silence over ~125 ms to avoid an
 *   indefinite buzz on a paused or frozen guest, and smoothly fades back in when input resumes.
 */
#ifndef XSPE_AUDSTRETCH_H
#define XSPE_AUDSTRETCH_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#define AUD_STRETCH_RING_BITS 14u
#define AUD_STRETCH_RING (1u << AUD_STRETCH_RING_BITS) /* 16384 stereo frames (~341 ms at 48 kHz) */
#define AUD_STRETCH_RING_MASK (AUD_STRETCH_RING - 1u)
#define AUD_STRETCH_MAX_BUF (AUD_STRETCH_RING / 2u)    /* 8192 frames max queued ahead; other half is untouched history */
#define AUD_STRETCH_MAX_OV 128u
#define AUD_STRETCH_MAX_LAG 1024u

/* Half-period raised cosine (Hann fade-in) in Q15 [0..32768], 129 points:
 * hann[k] = round(32768 * 0.5 * (1 - cos(pi * k / 128))), exact symmetry hann[128 - k] == 32768 - hann[k]. */
static const uint16_t aud_stretch_hann[129] = {
	    0,     5,    20,    44,    79,   123,   177,   241,   315,   398,   491,   593,   705,   827,   958,  1098,
	 1247,  1406,  1573,  1749,  1935,  2128,  2331,  2542,  2761,  2989,  3224,  3468,  3719,  3978,  4244,  4518,
	 4799,  5087,  5381,  5682,  5990,  6304,  6624,  6950,  7282,  7619,  7961,  8308,  8661,  9018,  9379,  9745,
	10114, 10487, 10864, 11245, 11628, 12014, 12403, 12794, 13188, 13583, 13980, 14378, 14778, 15179, 15580, 15982,
	16384, 16786, 17188, 17589, 17990, 18390, 18788, 19185, 19580, 19974, 20365, 20754, 21140, 21523, 21904, 22281,
	22654, 23023, 23389, 23750, 24107, 24460, 24807, 25149, 25486, 25818, 26144, 26464, 26778, 27086, 27387, 27681,
	27969, 28250, 28524, 28790, 29049, 29300, 29544, 29779, 30007, 30226, 30437, 30640, 30833, 31019, 31195, 31362,
	31521, 31670, 31810, 31941, 32063, 32175, 32277, 32370, 32453, 32527, 32591, 32645, 32689, 32724, 32748, 32763,
	32768
};

struct aud_stretch {
	int16_t ring[AUD_STRETCH_RING * 2u];
	/* SPSC atomic cursors (plain uint64_t accessed with __atomic_* built-ins for strict C99 portability) */
	uint64_t write_pos;       /* producer: monotonic frames written */
	uint64_t consumed;        /* consumer: monotonic furthest input frame consumed */
	uint64_t dropped;         /* producer: frames dropped when max_buf full */
	/* configuration (immutable after init) */
	uint32_t rate;
	uint32_t period;
	uint32_t max_buf;         /* producer queue cap in frames (<= AUD_STRETCH_MAX_BUF) */
	uint32_t ov_max;          /* nominal WSOLA overlap length in frames */
	uint32_t min_lag;         /* nominal minimum WSOLA search lag */
	uint32_t max_lag;         /* nominal maximum WSOLA search lag */
	uint32_t stall_start;     /* frames without new input before smooth fade-out begins */
	uint32_t stall_fade;      /* frames for smooth fade-out from full gain to silence */
	uint32_t resume_fade;     /* frames for smooth fade-in when input resumes */
	/* consumer-private state */
	uint64_t read_pos;        /* current playback cursor in monotonic frame space */
	uint64_t max_read;        /* furthest monotonic input frame reached by consumer */
	uint64_t seen_write;      /* last write_pos observed (stall detection) */
	uint32_t stall_frames;    /* output frames emitted since write_pos last advanced */
	int stretching;           /* 0 = exact passthrough, 1 = active WSOLA stretching */
	uint32_t recover_pulls;   /* consecutive healthy pulls before returning to passthrough */
	int xfade_len;            /* active crossfade length (0 = none) */
	int xfade_pos;            /* current index within active crossfade */
	uint64_t xfade_from;      /* crossfade outgoing cursor */
	uint64_t xfade_to;        /* crossfade incoming cursor */
	int32_t res_l, res_r;     /* cold-entry boundary residual (decayed to 0 over res_len) */
	int res_pos, res_len;
	int32_t gain_q15;         /* stall fade gain in Q15 [0..32768] */
	int32_t last_l, last_r;   /* last emitted output sample */
	/* diagnostics */
	uint64_t pulled;          /* total output frames produced */
	uint64_t stretched_pulls; /* pull() calls that did not take the bit-identical passthrough path */
	uint64_t splices;         /* WSOLA splices performed */
};

static inline int16_t aud_stretch_clamp16(int32_t x)
{
	return x > 32767 ? 32767 : x < -32768 ? -32768 : (int16_t)x;
}

static inline int32_t aud_stretch_hann_q15(int pos, int len)
{
	uint32_t u, den, k, rem;
	if (len <= 0)
		return 32768;
	u = ((uint32_t)pos * 2u + 1u) * 128u;
	den = (uint32_t)len * 2u;
	k = u / den;
	rem = u % den;
	if (k >= 128u)
		return 32768;
	return (int32_t)aud_stretch_hann[k] +
	       (int32_t)(((int64_t)((int32_t)aud_stretch_hann[k + 1u] - (int32_t)aud_stretch_hann[k]) *
			  (int64_t)rem) / (int64_t)den);
}

static inline void aud_stretch_init(struct aud_stretch *s, uint32_t rate, uint32_t period, uint32_t max_buf)
{
	uint32_t ov, mlag;
	memset(s, 0, sizeof *s);
	if (rate < 8000u)
		rate = 48000u;
	if (rate > 192000u)
		rate = 192000u;
	if (period < 16u)
		period = 256u;
	if (max_buf == 0u) {
		/* default ~170 ms queue cap, at least 8 periods, at most AUD_STRETCH_MAX_BUF */
		max_buf = rate / 6u;
		if (max_buf < period * 8u)
			max_buf = period * 8u;
	}
	if (max_buf > AUD_STRETCH_MAX_BUF)
		max_buf = AUD_STRETCH_MAX_BUF;
	if (max_buf < period * 2u)
		max_buf = period * 2u;
	if (max_buf > AUD_STRETCH_MAX_BUF)
		max_buf = AUD_STRETCH_MAX_BUF;
	ov = rate / 375u; /* ~2.67 ms (128 frames at 48 kHz) */
	if (ov < 32u)
		ov = 32u;
	if (ov > AUD_STRETCH_MAX_OV)
		ov = AUD_STRETCH_MAX_OV;
	mlag = rate / 47u; /* ~21.3 ms (~1021 frames at 48 kHz; covers down to 47 Hz) */
	if (mlag < 256u)
		mlag = 256u;
	if (mlag > AUD_STRETCH_MAX_LAG)
		mlag = AUD_STRETCH_MAX_LAG;
	s->rate = rate;
	s->period = period;
	s->max_buf = max_buf;
	s->ov_max = ov;
	s->min_lag = ov + (ov >= 64u ? 32u : 16u);
	s->max_lag = mlag;
	s->stall_start = rate / 4u; /* 250 ms before long-stall fade-out */
	s->stall_fade = rate / 8u;  /* 125 ms smooth fade-out */
	s->resume_fade = ov;        /* ~2.67 ms smooth fade-in on resume */
	s->gain_q15 = 32768;
}

static inline uint64_t aud_stretch_written(const struct aud_stretch *s)
{
	return __atomic_load_n(&s->write_pos, __ATOMIC_ACQUIRE);
}

static inline uint64_t aud_stretch_consumed(const struct aud_stretch *s)
{
	return __atomic_load_n(&s->consumed, __ATOMIC_ACQUIRE);
}

static inline uint64_t aud_stretch_avail(const struct aud_stretch *s)
{
	uint64_t w = __atomic_load_n(&s->write_pos, __ATOMIC_ACQUIRE);
	uint64_t c = __atomic_load_n(&s->consumed, __ATOMIC_RELAXED);
	return w > c ? w - c : 0u;
}

/* Producer: push FRAMES stereo s16 frames (non-blocking). Returns FRAMES if accepted, 0 if queue cap reached. */
static inline uint32_t aud_stretch_push(struct aud_stretch *s, const int16_t *lr, uint32_t frames)
{
	uint64_t w, c;
	uint32_t i;
	if (frames == 0u)
		return 0u;
	w = __atomic_load_n(&s->write_pos, __ATOMIC_RELAXED);
	c = __atomic_load_n(&s->consumed, __ATOMIC_ACQUIRE);
	if (w - c + frames > s->max_buf) {
		__atomic_fetch_add(&s->dropped, frames, __ATOMIC_RELAXED);
		return 0u;
	}
	for (i = 0u; i < frames; i++) {
		uint32_t idx = (uint32_t)((w + i) & AUD_STRETCH_RING_MASK) * 2u;
		s->ring[idx] = lr[2u * i];
		s->ring[idx + 1u] = lr[2u * i + 1u];
	}
	__atomic_store_n(&s->write_pos, w + frames, __ATOMIC_RELEASE);
	return frames;
}

/* Producer: push FRAMES stereo frames in AUD-FORMAT (0 s16le, 1 s16be, 2 s8, 3 u8). */
static inline uint32_t aud_stretch_push_fmt(struct aud_stretch *s, const uint8_t *src, uint32_t frames, uint32_t fmt)
{
	uint64_t w, c;
	uint32_t i;
	if (frames == 0u)
		return 0u;
	w = __atomic_load_n(&s->write_pos, __ATOMIC_RELAXED);
	c = __atomic_load_n(&s->consumed, __ATOMIC_ACQUIRE);
	if (w - c + frames > s->max_buf) {
		__atomic_fetch_add(&s->dropped, frames, __ATOMIC_RELAXED);
		return 0u;
	}
	for (i = 0u; i < frames; i++) {
		uint32_t idx = (uint32_t)((w + i) & AUD_STRETCH_RING_MASK) * 2u;
		int16_t l, r;
		switch (fmt) {
		case 0u: {
			const uint8_t *p = src + 4u * i;
			l = (int16_t)((uint16_t)p[0] | ((uint16_t)p[1] << 8));
			r = (int16_t)((uint16_t)p[2] | ((uint16_t)p[3] << 8));
			break;
		}
		case 1u: {
			const uint8_t *p = src + 4u * i;
			l = (int16_t)(((uint16_t)p[0] << 8) | (uint16_t)p[1]);
			r = (int16_t)(((uint16_t)p[2] << 8) | (uint16_t)p[3]);
			break;
		}
		case 2u: {
			const uint8_t *p = src + 2u * i;
			l = (int16_t)((uint16_t)p[0] << 8);
			r = (int16_t)((uint16_t)p[1] << 8);
			break;
		}
		default: {
			const uint8_t *p = src + 2u * i;
			l = (int16_t)((uint16_t)((uint32_t)p[0] - 128u) << 8);
			r = (int16_t)((uint16_t)((uint32_t)p[1] - 128u) << 8);
			break;
		}
		}
		s->ring[idx] = l;
		s->ring[idx + 1u] = r;
	}
	__atomic_store_n(&s->write_pos, w + frames, __ATOMIC_RELEASE);
	return frames;
}

/* SSD (Sum of Squared Differences) over LEN stereo frames between ring[TPL..] and ring[CAND..]. */
static inline uint64_t aud_stretch_ssd(const struct aud_stretch *s, uint64_t tpl, uint64_t cand, uint32_t len,
				       uint32_t stride)
{
	uint64_t err = 0u;
	uint32_t i;
	for (i = 0u; i < len; i += stride) {
		uint32_t ia = (uint32_t)((tpl + i) & AUD_STRETCH_RING_MASK) * 2u;
		uint32_t ib = (uint32_t)((cand + i) & AUD_STRETCH_RING_MASK) * 2u;
		int64_t dl = (int64_t)s->ring[ia] - (int64_t)s->ring[ib];
		int64_t dr = (int64_t)s->ring[ia + 1u] - (int64_t)s->ring[ib + 1u];
		err += (uint64_t)(dl * dl + dr * dr);
	}
	return err;
}

/* Coarse-to-fine SSD waveform-similarity search: find lag d in [lo, hi] minimizing SSD between
 * ring[tpl .. tpl+len-1] and ring[tpl-d .. tpl-d+len-1]. */
static inline uint32_t aud_stretch_find_lag(const struct aud_stretch *s, uint64_t tpl, uint32_t len, uint32_t lo,
					    uint32_t hi)
{
	uint32_t best_d, d, fl, fh;
	uint64_t best_err;
	if (hi <= lo)
		return lo;
	best_d = lo;
	best_err = ~0ull;
	if (hi - lo <= 256u) {
		for (d = lo; d <= hi; d++) {
			uint64_t e = aud_stretch_ssd(s, tpl, tpl - d, len, 1u);
			if (e < best_err) {
				best_err = e;
				best_d = d;
			}
		}
		return best_d;
	}
	/* Coarse pass: lag stride 2, full-resolution first half (or up to 64 frames) so high frequencies never alias */
	{
		uint32_t clen = len > 64u ? 64u : len;
		for (d = lo; d <= hi; d += 2u) {
			uint64_t e = aud_stretch_ssd(s, tpl, tpl - d, clen, 1u);
			if (e < best_err) {
				best_err = e;
				best_d = d;
			}
		}
	}
	/* Fine pass: exact full-length SSD in [best_d - 2, best_d + 2] */
	fl = best_d > lo + 2u ? best_d - 2u : lo;
	fh = best_d + 2u < hi ? best_d + 2u : hi;
	best_err = ~0ull;
	for (d = fl; d <= fh; d++) {
		uint64_t e = aud_stretch_ssd(s, tpl, tpl - d, len, 1u);
		if (e < best_err) {
			best_err = e;
			best_d = d;
		}
	}
	return best_d;
}

/* Consumer: pull FRAMES stereo s16 frames. Bit-identical to input on 1.0x passthrough; seamless WSOLA stretch on
 * underrun. */
static inline void aud_stretch_pull(struct aud_stretch *s, int16_t *out_lr, uint32_t frames)
{
	uint64_t w;
	uint32_t i;
	if (frames == 0u)
		return;
	w = __atomic_load_n(&s->write_pos, __ATOMIC_ACQUIRE);
	/* Cold startup before any input has ever arrived */
	if (w == 0u) {
		memset(out_lr, 0, (size_t)frames * 4u);
		s->pulled += frames;
		return;
	}
	/* Fast path: exact bit-identical passthrough whenever not stretching and input covers the full pull */
	if (!s->stretching && s->xfade_len == 0 && s->res_pos >= s->res_len && s->gain_q15 == 32768 &&
	    w >= s->read_pos + frames) {
		for (i = 0u; i < frames; i++) {
			uint32_t idx = (uint32_t)((s->read_pos + i) & AUD_STRETCH_RING_MASK) * 2u;
			out_lr[2u * i] = s->ring[idx];
			out_lr[2u * i + 1u] = s->ring[idx + 1u];
		}
		s->read_pos += frames;
		if (s->read_pos > s->max_read)
			s->max_read = s->read_pos;
		s->last_l = out_lr[2u * (frames - 1u)];
		s->last_r = out_lr[2u * (frames - 1u) + 1u];
		s->seen_write = w;
		s->stall_frames = 0u;
		__atomic_store_n(&s->consumed, s->max_read, __ATOMIC_RELEASE);
		s->pulled += frames;
		return;
	}

	/* Track whether new input arrived since the last pull (long-stall detection) */
	if (w != s->seen_write) {
		s->seen_write = w;
		s->stall_frames = 0u;
	}
	/* Clean recovery back to bit-identical passthrough after sustained >= 1.0x production */
	if (s->stretching && s->xfade_len == 0 && s->res_pos >= s->res_len && s->gain_q15 == 32768 &&
	    s->stall_frames == 0u && w >= s->read_pos + frames + s->ov_max) {
		s->recover_pulls++;
		if (s->recover_pulls >= 8u) {
			s->stretching = 0;
			s->recover_pulls = 0u;
			for (i = 0u; i < frames; i++) {
				uint32_t idx = (uint32_t)((s->read_pos + i) & AUD_STRETCH_RING_MASK) * 2u;
				out_lr[2u * i] = s->ring[idx];
				out_lr[2u * i + 1u] = s->ring[idx + 1u];
			}
			s->read_pos += frames;
			if (s->read_pos > s->max_read)
				s->max_read = s->read_pos;
			s->last_l = out_lr[2u * (frames - 1u)];
			s->last_r = out_lr[2u * (frames - 1u) + 1u];
			__atomic_store_n(&s->consumed, s->max_read, __ATOMIC_RELEASE);
			s->pulled += frames;
			return;
		}
	} else {
		s->recover_pulls = 0u;
	}

	s->stretching = 1;
	s->stretched_pulls++;

	{
		uint64_t oldest_valid = w > (AUD_STRETCH_RING - 256u) ? w - (AUD_STRETCH_RING - 256u) : 0u;
		int32_t fade_down_step = s->stall_fade > 0u ? (int32_t)((32768u + s->stall_fade - 1u) / s->stall_fade) : 32768;
		int32_t fade_up_step = s->resume_fade > 0u ? (int32_t)((32768u + s->resume_fade - 1u) / s->resume_fade) : 32768;

		for (i = 0u; i < frames; i++) {
			int32_t l = 0, r = 0;

			if (s->xfade_len > 0) {
				/* Active Hann overlap-add crossfade */
				int32_t w_in = aud_stretch_hann_q15(s->xfade_pos, s->xfade_len);
				int32_t w_out = 32768 - w_in;
				uint32_t ia = (uint32_t)((s->xfade_from + (uint32_t)s->xfade_pos) & AUD_STRETCH_RING_MASK) * 2u;
				uint32_t ib = (uint32_t)((s->xfade_to + (uint32_t)s->xfade_pos) & AUD_STRETCH_RING_MASK) * 2u;
				l = (int32_t)(((int64_t)s->ring[ia] * w_out + (int64_t)s->ring[ib] * w_in + 16384) >> 15);
				r = (int32_t)(((int64_t)s->ring[ia + 1u] * w_out + (int64_t)s->ring[ib + 1u] * w_in + 16384) >> 15);
				s->xfade_pos++;
				if (s->xfade_from + (uint32_t)s->xfade_pos > s->max_read)
					s->max_read = s->xfade_from + (uint32_t)s->xfade_pos;
				if (s->xfade_pos >= s->xfade_len) {
					s->read_pos = s->xfade_to + (uint32_t)s->xfade_len;
					s->xfade_len = 0;
					s->xfade_pos = 0;
				}
			} else {
				uint64_t avail = w > s->read_pos ? w - s->read_pos : 0u;
				uint32_t hist = s->read_pos > oldest_valid ? (uint32_t)(s->read_pos - oldest_valid) : 0u;
				uint32_t ov = s->ov_max;
				if (hist < ov * 3u) {
					ov = hist / 4u;
					if (ov < 16u)
						ov = 16u;
					if (ov > s->ov_max)
						ov = s->ov_max;
				}
				/* Trigger WSOLA overlap-add splice before running out of buffered frames */
				if (avail >= 16u && avail <= ov && hist >= avail + 32u) {
					uint32_t ov_use = (uint32_t)avail;
					uint32_t lo = ov_use + (ov_use >= 64u ? 32u : 16u);
					uint32_t hi = hist < s->max_lag ? hist : s->max_lag;
					uint32_t best_d;
					if (lo > hi)
						lo = ov_use <= hi ? ov_use : hi;
					best_d = aud_stretch_find_lag(s, s->read_pos, ov_use, lo, hi);
					s->xfade_from = s->read_pos;
					s->xfade_to = s->read_pos - best_d;
					s->xfade_len = (int)ov_use;
					s->xfade_pos = 0;
					s->splices++;
					/* Emit sample 0 of the newly started crossfade */
					{
						int32_t w_in = aud_stretch_hann_q15(0, s->xfade_len);
						int32_t w_out = 32768 - w_in;
						uint32_t ia = (uint32_t)(s->xfade_from & AUD_STRETCH_RING_MASK) * 2u;
						uint32_t ib = (uint32_t)(s->xfade_to & AUD_STRETCH_RING_MASK) * 2u;
						l = (int32_t)(((int64_t)s->ring[ia] * w_out + (int64_t)s->ring[ib] * w_in + 16384) >> 15);
						r = (int32_t)(((int64_t)s->ring[ia + 1u] * w_out + (int64_t)s->ring[ib + 1u] * w_in + 16384) >> 15);
						s->xfade_pos = 1;
						if (s->xfade_from + 1u > s->max_read)
							s->max_read = s->xfade_from + 1u;
					}
				} else if (avail == 0u && hist >= 48u) {
					/* Cold entry into stretch (avail == 0 at passthrough boundary): match tail and apply
					 * 16-sample boundary residual ramp so sample-to-sample continuity is exact */
					uint32_t m = hist < 512u ? 32u : 64u;
					uint32_t lo = hist < 512u ? 64u : (s->ov_max + 32u);
					uint32_t hi = hist - m;
					uint32_t best_d;
					uint32_t prev_idx, cur_idx;
					if (hi > s->max_lag)
						hi = s->max_lag;
					if (lo > hi)
						lo = hi > 16u ? hi / 2u : 16u;
					best_d = aud_stretch_find_lag(s, s->read_pos - m, m, lo, hi);
					s->read_pos -= best_d;
					prev_idx = (uint32_t)((s->read_pos - 1u) & AUD_STRETCH_RING_MASK) * 2u;
					s->res_l = s->last_l - (int32_t)s->ring[prev_idx];
					s->res_r = s->last_r - (int32_t)s->ring[prev_idx + 1u];
					s->res_len = 16;
					s->res_pos = 0;
					s->splices++;
					cur_idx = (uint32_t)(s->read_pos & AUD_STRETCH_RING_MASK) * 2u;
					l = s->ring[cur_idx];
					r = s->ring[cur_idx + 1u];
					s->read_pos++;
				} else if (avail > 0u) {
					/* Normal linear read (flowing smoothly into newly arrived frames) */
					uint32_t idx = (uint32_t)(s->read_pos & AUD_STRETCH_RING_MASK) * 2u;
					l = s->ring[idx];
					r = s->ring[idx + 1u];
					s->read_pos++;
					if (s->read_pos > s->max_read)
						s->max_read = s->read_pos;
				} else {
					/* Pathological startup (< 48 frames ever pushed): gentle exponential hold decay */
					l = (s->last_l * 32600) >> 15;
					r = (s->last_r * 32600) >> 15;
				}
			}

			/* Boundary residual click-killer (active for 16 frames after a cold avail==0 splice) */
			if (s->res_pos < s->res_len) {
				int rem = s->res_len - 1 - s->res_pos;
				l += (s->res_l * rem) / s->res_len;
				r += (s->res_r * rem) / s->res_len;
				s->res_pos++;
			}

			/* Long-stall smooth fade-out / resume smooth fade-in */
			if (s->stall_frames >= s->stall_start) {
				if (s->gain_q15 > 0) {
					s->gain_q15 -= fade_down_step;
					if (s->gain_q15 < 0)
						s->gain_q15 = 0;
				}
			} else if (s->gain_q15 < 32768) {
				s->gain_q15 += fade_up_step;
				if (s->gain_q15 > 32768)
					s->gain_q15 = 32768;
			}
			if (s->gain_q15 < 32768) {
				l = (int32_t)(((int64_t)l * s->gain_q15 + 16384) >> 15);
				r = (int32_t)(((int64_t)r * s->gain_q15 + 16384) >> 15);
			}
			l = aud_stretch_clamp16(l);
			r = aud_stretch_clamp16(r);
			out_lr[2u * i] = (int16_t)l;
			out_lr[2u * i + 1u] = (int16_t)r;
			s->last_l = l;
			s->last_r = r;
			if (s->stall_frames < ~0u)
				s->stall_frames++;
		}
	}

	if (s->max_read > w)
		s->max_read = w;
	__atomic_store_n(&s->consumed, s->max_read, __ATOMIC_RELEASE);
	s->pulled += frames;
}

/* Consumer: pull FRAMES stereo frames encoded in AUD-FORMAT (0 s16le, 1 s16be, 2 s8, 3 u8). */
static inline void aud_stretch_pull_fmt(struct aud_stretch *s, uint8_t *dst, uint32_t frames, uint32_t fmt)
{
	int16_t tmp[512 * 2];
	uint32_t done = 0u;
	while (done < frames) {
		uint32_t chunk = frames - done;
		uint32_t i;
		if (chunk > 512u)
			chunk = 512u;
		aud_stretch_pull(s, tmp, chunk);
		for (i = 0u; i < chunk; i++) {
			int32_t l = tmp[2u * i];
			int32_t r = tmp[2u * i + 1u];
			switch (fmt) {
			case 0u: {
				uint8_t *p = dst + 4u * (done + i);
				p[0] = (uint8_t)l;
				p[1] = (uint8_t)((uint32_t)l >> 8);
				p[2] = (uint8_t)r;
				p[3] = (uint8_t)((uint32_t)r >> 8);
				break;
			}
			case 1u: {
				uint8_t *p = dst + 4u * (done + i);
				p[0] = (uint8_t)((uint32_t)l >> 8);
				p[1] = (uint8_t)l;
				p[2] = (uint8_t)((uint32_t)r >> 8);
				p[3] = (uint8_t)r;
				break;
			}
			case 2u: {
				uint8_t *p = dst + 2u * (done + i);
				p[0] = (uint8_t)(l >> 8);
				p[1] = (uint8_t)(r >> 8);
				break;
			}
			default: {
				uint8_t *p = dst + 2u * (done + i);
				p[0] = (uint8_t)((l >> 8) + 128);
				p[1] = (uint8_t)((r >> 8) + 128);
				break;
			}
			}
		}
		done += chunk;
	}
}

#endif
