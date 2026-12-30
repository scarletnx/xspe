/* pulse.c - the unix resolute's PulseAudio audio device: the audio state's ring kept by the host, each period stored
 * by the mixer into the server's memory, by libpulse's asynchronous API [PA-API] (docs/audio.md, "Hosts").
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A threaded main loop and a context connected to the default server (PULSE_SERVER, the user's runtime dir; never
 * one spawned for us: PA_CONTEXT_NOAUTOSPAWN), then a playback stream on KIT_AUDIO_DEV's sink (the default when
 * unset) in the ring's format (no s8 in PulseAudio: s16le for it), 2 channels and the rate. Its buffer is asked
 * small: a target length of the ring's period x periods and a minimum request of a period, with
 * PA_STREAM_ADJUST_LATENCY, so that the target is the whole latency (the server sizes the sink's own buffer to
 * it); the prebuffer is the default, the target, so the stream starts with it full.
 *
 * The frames: the host keeps the ring (the switch audio-store; src/lib/audout.lisp), the stream's buffer in
 * whole periods. At each period's start, once the stream can take it (pa_stream_writable_size), the mixer has the
 * host begin it: pa_stream_begin_write gives a block of the server's pool (the shared memory the server reads), and
 * the mixer stores each frame there (HOST-AUDIO-STORE, inline: pcmput.h); at its end pa_stream_write hands that
 * block over by reference (the pointer begin_write gave: no copy [PA-API]). The frames given back are those
 * committed less those the stream's buffer still holds (the target less what is writable); with it full the mixer
 * waits here, a request's time at most between looks, and nothing is dropped. The server's underflows are counted
 * (pa_stream_set_underflow_callback).
 *
 * The block is ours from begin_write to write, also with the loop unlocked: only the mixer's thread writes the
 * stream. Should the stream fail in between, its block goes back to the context's pool, which stays mapped until
 * pulse_close: the stores into it are lost, never into memory that is gone.
 *
 * Built only with XSPE_AUDIO_HOST=pulse (CTIL_AUDIO_PULSE).
 */
#define _XOPEN_SOURCE 700 /* clock_gettime and nanosleep under -std=c23 */
#define _DEFAULT_SOURCE
#if defined(__FreeBSD__)
#define __BSD_VISIBLE 1
#endif
#include "pulse.h"

#include <pulse/pulseaudio.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

#define ML(o) ((pa_threaded_mainloop *)(o)->ml)
#define CTX(o) ((pa_context *)(o)->ctx)
#define ST(o) ((pa_stream *)(o)->st)

static const pa_sample_format_t pulse_pfmt[4] = { PA_SAMPLE_S16LE, PA_SAMPLE_S16BE, PA_SAMPLE_S16LE, PA_SAMPLE_U8 };
static const char *const pulse_fmt_name[4] = { "s16le", "s16be", "s8", "u8" };

static uint64_t pulse_now_us(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000u + (uint64_t)ts.tv_nsec / 1000u;
}

static void pulse_ctx_state(pa_context *c, void *u)
{
	struct pulse_out *o = u;
	pa_context_state_t s = pa_context_get_state(c);
	if (s == PA_CONTEXT_READY)
		o->ready = 1;
	else if (s == PA_CONTEXT_FAILED || s == PA_CONTEXT_TERMINATED)
		o->ready = -1;
	pa_threaded_mainloop_signal(ML(o), 0);
}

static void pulse_st_state(pa_stream *st, void *u)
{
	struct pulse_out *o = u;
	pa_stream_state_t s = pa_stream_get_state(st);
	if (s == PA_STREAM_READY)
		o->ready = 2;
	else if (s == PA_STREAM_FAILED || s == PA_STREAM_TERMINATED)
		o->ready = -1;
	pa_threaded_mainloop_signal(ML(o), 0);
}

static void pulse_underflow(pa_stream *st, void *u)
{
	struct pulse_out *o = u;
	(void)st;
	if (o->started)
		o->underruns++;
}

static int pulse_fail(struct pulse_out *o, const char *what)
{
	snprintf(o->why, sizeof o->why, "%s: %s", what, o->ctx ? pa_strerror(pa_context_errno(CTX(o))) : "no context");
	return -1;
}

struct pulse_sink_check {
	struct pulse_out *o;
	int found;
	int done;
};

static void pulse_sink_info(pa_context *c, const pa_sink_info *i, int eol, void *u)
{
	struct pulse_sink_check *sc = u;
	(void)c;
	if (eol < 0)
		sc->done = -1;
	else if (eol > 0)
		sc->done = 1;
	else if (i)
		sc->found = 1;
	pa_threaded_mainloop_signal(ML(sc->o), 0);
}

/* the stream at RATE, PERIOD frames x PERIODS (the loop locked) -> 0, or -1 */
static int pulse_stream(struct pulse_out *o, unsigned rate, unsigned period, unsigned periods)
{
	pa_sample_spec ss;
	pa_buffer_attr ba;
	const pa_buffer_attr *got;
	pa_stream *st;
	const char *sink;
	/* PipeWire's PulseAudio server routes an unknown sink name to the default sink instead of failing
	   pa_stream_connect_playback: check that an explicitly requested sink exists before opening the stream. */
	if (o->name[0]) {
		struct pulse_sink_check sc = { o, 0, 0 };
		pa_operation *op = pa_context_get_sink_info_by_name(CTX(o), o->name, pulse_sink_info, &sc);
		if (!op)
			return pulse_fail(o, "the stream");
		while (!sc.done && o->ready >= 0 && pa_operation_get_state(op) == PA_OPERATION_RUNNING)
			pa_threaded_mainloop_wait(ML(o));
		pa_operation_cancel(op);
		pa_operation_unref(op);
		if (sc.done < 0 || !sc.found) {
			if (sc.done < 0 || pa_context_errno(CTX(o)) != PA_OK)
				return pulse_fail(o, "the stream");
			snprintf(o->why, sizeof o->why, "the stream: no sink named \"%s\"", o->name);
			return -1;
		}
	}
	ss.format = pulse_pfmt[o->fmt];
	ss.rate = rate;
	ss.channels = 2;
	ba.maxlength = (uint32_t)-1;
	ba.tlength = period * periods * o->bpf;
	ba.prebuf = (uint32_t)-1;
	ba.minreq = period * o->bpf;
	ba.fragsize = (uint32_t)-1;
	st = pa_stream_new(CTX(o), "xspe", &ss, NULL);
	if (!st)
		return pulse_fail(o, "pa_stream_new");
	o->st = st;
	pa_stream_set_state_callback(st, pulse_st_state, o);
	pa_stream_set_underflow_callback(st, pulse_underflow, o);
	o->ready = 1;
	if (pa_stream_connect_playback(st, o->name[0] ? o->name : NULL, &ba,
				       PA_STREAM_ADJUST_LATENCY | PA_STREAM_INTERPOLATE_TIMING |
				       PA_STREAM_AUTO_TIMING_UPDATE, NULL, NULL) < 0)
		return pulse_fail(o, "pa_stream_connect_playback");
	while (o->ready == 1)
		pa_threaded_mainloop_wait(ML(o));
	if (o->ready < 0)
		return pulse_fail(o, "the stream");
	got = pa_stream_get_buffer_attr(st);
	o->tlength = got->tlength;
	o->minreq = got->minreq;
	o->prebuf = got->prebuf;
	o->maxlength = got->maxlength;
	sink = pa_stream_get_device_name(st);
	snprintf(o->sink, sizeof o->sink, "%s", sink ? sink : "?");
	o->rate = pa_stream_get_sample_spec(st)->rate;
	o->frag = period * o->bpf;
	/* the ring is the stream's buffer, whole periods of it; a period at least */
	o->frags = o->tlength / o->frag ? o->tlength / o->frag : 1;
	o->bytes = o->frag * o->frags;
	return 0;
}

int pulse_open(struct pulse_out *o, const char *dev, unsigned fmt, unsigned rate, unsigned period, unsigned periods)
{
	memset(o, 0, sizeof *o);
	snprintf(o->name, sizeof o->name, "%s", dev ? dev : "");
	o->fmt = fmt > PULSE_FMT_U8 || fmt == PULSE_FMT_S8 ? PULSE_FMT_S16LE : fmt;
	o->bpf = o->fmt == PULSE_FMT_U8 ? 2 : 4;
	o->channels = 2;
	if (!(o->ml = pa_threaded_mainloop_new())) {
		snprintf(o->why, sizeof o->why, "pa_threaded_mainloop_new failed");
		return -1;
	}
	if (!(o->ctx = pa_context_new(pa_threaded_mainloop_get_api(ML(o)), "xspe"))) {
		snprintf(o->why, sizeof o->why, "pa_context_new failed");
		pulse_close(o);
		return -1;
	}
	pa_context_set_state_callback(CTX(o), pulse_ctx_state, o);
	if (pa_context_connect(CTX(o), NULL, PA_CONTEXT_NOAUTOSPAWN, NULL) < 0) {
		pulse_fail(o, "pa_context_connect");
		goto fail;
	}
	pa_threaded_mainloop_lock(ML(o));
	if (pa_threaded_mainloop_start(ML(o)) < 0) {
		pa_threaded_mainloop_unlock(ML(o));
		snprintf(o->why, sizeof o->why, "pa_threaded_mainloop_start failed");
		goto fail;
	}
	while (o->ready == 0)
		pa_threaded_mainloop_wait(ML(o));
	if (o->ready < 0) {
		pulse_fail(o, "no server");
		pa_threaded_mainloop_unlock(ML(o));
		goto fail;
	}
	if (pulse_stream(o, rate ? rate : 48000, period, periods < 2 ? 2 : periods) != 0) {
		pa_threaded_mainloop_unlock(ML(o));
		goto fail;
	}
	pa_threaded_mainloop_unlock(ML(o));
	return 0;
fail: {
	char why[sizeof o->why];
	memcpy(why, o->why, sizeof why);
	pulse_close(o);
	memcpy(o->why, why, sizeof why);
	return -1;
}
}

int pulse_set_rate(struct pulse_out *o, unsigned rate)
{
	unsigned period = o->frag / o->bpf, periods = o->tlength / o->frag;
	int r;
	if (rate == o->rate)
		return 0;
	pa_threaded_mainloop_lock(ML(o));
	pa_stream_disconnect(ST(o));
	pa_stream_unref(ST(o));
	o->st = NULL;
	r = pulse_stream(o, rate, period, periods < 2 ? 2 : periods);
	pa_threaded_mainloop_unlock(ML(o));
	return r;   /* the ring's periods as the new stream's buffer holds them: the mixer's begin waits for room */
}

/* the bytes the stream's buffer holds, not yet played (the loop locked) */
static size_t pulse_held(struct pulse_out *o)
{
	size_t w = pa_stream_writable_size(ST(o));
	if (w == (size_t)-1)
		return 0;
	return w >= o->tlength ? 0 : o->tlength - w;
}

/* the stream still there (the loop locked) -> 1, else 0 (stalled, said) */
static int pulse_alive(struct pulse_out *o)
{
	if (pa_stream_get_state(ST(o)) == PA_STREAM_READY)
		return 1;
	o->stalled = 1;
	pulse_fail(o, "the stream ended");
	return 0;
}

static void pulse_sleep_us(uint64_t us)
{
	struct timespec ts;
	if (us < 1000)
		us = 1000;
	ts.tv_sec = (time_t)(us / 1000000u);
	ts.tv_nsec = (long)(us % 1000000u) * 1000;
	nanosleep(&ts, NULL);
}

/* never blocks (the loop's lock aside, held for a few calls): the wait for room is pulse_wait's */
void *pulse_begin(struct pulse_out *o, unsigned bytes)
{
	size_t got;
	void *d = NULL;
	if (!o->st || o->stalled)
		return NULL;
	pa_threaded_mainloop_lock(ML(o));
	{
		size_t w;
		if (!pulse_alive(o))
			goto out;
		w = pa_stream_writable_size(ST(o));
		if (w == (size_t)-1 || w < bytes)
			goto out;
	}
	got = bytes;
	if (pa_stream_begin_write(ST(o), &d, &got) < 0 || !d) {
		o->stalled = 1;
		pulse_fail(o, "pa_stream_begin_write");
		d = NULL;
	} else if (got < bytes) {
		/* the pool's blocks are smaller than a period: refused, said; the resolute writes instead */
		pa_stream_cancel_write(ST(o));
		snprintf(o->why, sizeof o->why, "the server's pool gives blocks of %zu bytes, less than a period of %u",
			 got, bytes);
		d = NULL;
	}
out:
	pa_threaded_mainloop_unlock(ML(o));
	o->cur = d;
	return d;
}

int pulse_commit(struct pulse_out *o, unsigned bytes)
{
	int r = 0;
	if (!o->cur)
		return -1;
	pa_threaded_mainloop_lock(ML(o));
	/* the pointer pa_stream_begin_write gave: the block handed over, no copy */
	if (pa_stream_write(ST(o), o->cur, bytes, NULL, 0, PA_SEEK_RELATIVE) < 0) {
		o->stalled = 1;
		r = pulse_fail(o, "pa_stream_write");
	}
	pa_threaded_mainloop_unlock(ML(o));
	o->cur = NULL;
	return r;
}

int pulse_start(struct pulse_out *o)
{
	/* the server starts the stream itself at its prebuffer (the target): no trigger, which would start it on
	   fewer frames and underrun at once */
	o->started = 1;
	return 0;
}

uint64_t pulse_taken(struct pulse_out *o, uint64_t committed)
{
	uint64_t held;
	if (!o->st || o->stalled)
		return committed;
	pa_threaded_mainloop_lock(ML(o));
	held = pulse_alive(o) ? pulse_held(o) : 0;
	pa_threaded_mainloop_unlock(ML(o));
	return held > committed ? 0 : committed - held;
}

uint64_t pulse_wait(struct pulse_out *o, uint64_t want, uint64_t committed, unsigned timeout_ms)
{
	uint64_t at, last, since = pulse_now_us();
	if (!o->st)
		return committed;
	/* a server's sink may take nothing for a second while it lowers its latency for a new stream (PulseAudio
	   17's null sink, idle at 2 s, wakes at its old timer: measured): ten seconds at least before a stall */
	if (timeout_ms < 10000)
		timeout_ms = 10000;
	at = last = pulse_taken(o, committed);
	while (at < want && !o->stalled) {
		/* the server asks again at a minimum request free: asleep that long at most */
		if (!o->started)
			pulse_start(o);
		pulse_sleep_us((uint64_t)o->minreq / o->bpf * 1000000u / o->rate);
		at = pulse_taken(o, committed);
		if (at != last) {
			last = at;
			since = pulse_now_us();
		} else if ((pulse_now_us() - since) / 1000u > timeout_ms) {
			o->stalled = 1;
			snprintf(o->why, sizeof o->why, "the server took nothing for %u ms", timeout_ms);
		}
	}
	return o->stalled ? committed : at;
}

int pulse_write(struct pulse_out *o, const void *p, size_t n)
{
	const uint8_t *b = p;
	while (n > 0 && !o->stalled) {
		size_t c = n < o->frag ? n : o->frag;
		void *d;
		c -= c % o->bpf;
		if (!c)
			break;
		uint64_t since = pulse_now_us();
		/* blocks here, explicitly: asleep a minimum request's time between tries, 10 s at most */
		while (!(d = pulse_begin(o, (unsigned)c))) {
			if (o->stalled)
				return -1;
			if ((pulse_now_us() - since) / 1000u > 10000) {
				o->stalled = 1;
				snprintf(o->why, sizeof o->why, "the server took nothing for 10000 ms");
				return -1;
			}
			pulse_sleep_us((uint64_t)o->minreq / o->bpf * 1000000u / o->rate);
		}
		memcpy(d, b, c);
		pulse_commit(o, (unsigned)c);
		b += c;
		n -= c;
	}
	return o->stalled ? -1 : 0;
}

int pulse_delay(struct pulse_out *o)
{
	pa_usec_t us = 0;
	int neg = 0, r;
	if (!o->st)
		return -1;
	pa_threaded_mainloop_lock(ML(o));
	r = pa_stream_get_latency(ST(o), &us, &neg);
	pa_threaded_mainloop_unlock(ML(o));
	if (r < 0)
		return -1;
	return neg ? 0 : (int)(us * o->rate / 1000000u) * (int)o->bpf;
}

/* none: the threaded main loop's descriptors are its own thread's (libpulse gives the caller no descriptor that
   becomes ready when the stream can take a request); the wait is a timer, a minimum request's time */
int pulse_wait_fds(struct pulse_out *o, struct pollfd *p, int max)
{
	(void)o, (void)p, (void)max;
	return 0;
}

int pulse_driver_underruns(struct pulse_out *o)
{
	return (int)o->underruns;
}

void pulse_describe(const struct pulse_out *o, char *s, size_t n)
{
	snprintf(s, n, "sink %s: %s stereo at %u Hz, a target of %u bytes (%u frames: %.1f ms), requests of %u, "
		 "prebuffer %u, the ring its %u periods, each stored by the mixer into the server's memory "
		 "(pa_stream_begin_write)",
		 o->sink, pulse_fmt_name[o->fmt], o->rate, o->tlength, o->tlength / o->bpf,
		 1000.0 * (double)(o->tlength / o->bpf) / o->rate, o->minreq, o->prebuf, o->frags);
}

void pulse_close(struct pulse_out *o)
{
	if (o->ml) {
		pa_threaded_mainloop_lock(ML(o));
		if (o->st) {
			pa_stream_disconnect(ST(o));
			pa_stream_unref(ST(o));
		}
		if (o->ctx) {
			pa_context_disconnect(CTX(o));
			pa_context_unref(CTX(o));
		}
		pa_threaded_mainloop_unlock(ML(o));
		pa_threaded_mainloop_stop(ML(o));
		pa_threaded_mainloop_free(ML(o));
	}
	o->ml = o->ctx = o->st = NULL;
	o->cur = NULL;
}
