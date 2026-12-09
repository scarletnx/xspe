/* oss.c - checks of the unix resolute's OSS device (tools/ctil/resolute/unix/oss.c) with no kit.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *   audio_oss refuse PATH        PATH is no OSS device (/dev/null, a file): the open is refused, with its reason
 *   audio_oss probe DEV          what DEV grants (format, rate, fragments) and whether its buffer maps; no sound:
 *                                the device is never started
 *   audio_oss play DEV MS [map|write]
 *                                MS milliseconds (at most 1000) of SILENCE through DEV, the ring mapped (or
 *                                written, with "write"), paced by the device as the kit is: the latency measured
 *                                (the ring's frames ahead of the device, and on FreeBSD the device's own buffer from
 *                                /dev/sndstat), what the driver does to the stream (its feeder chain), then an
 *                                underrun made on purpose (a pause of two rings): it must be counted, and the
 *                                device's place must stay behind the writer
 *
 *   audio_oss watch UNIT PID MS  another process's channel on pcm UNIT for MS milliseconds: the frames in its soft
 *                                buffer and in the hardware's (SDL's latency in the kernel, beside the kit's)
 *
 * A device that is not there (or busy) answers 77: ctest's SKIP_RETURN_CODE. Nothing here plays a sound: every
 * frame is zero.
 */
#if defined(__FreeBSD__)
/* FreeBSD: _XOPEN_SOURCE leaves __BSD_VISIBLE 0, which hides the u_int and u_long that
 * <sys/soundcard.h>'s ioctl numbers are made of */
#define __BSD_VISIBLE 1
#endif
#define _XOPEN_SOURCE 700 /* struct timespec and nanosleep under -std=c99 and c23 */
#define _DEFAULT_SOURCE   /* glibc: the mmap flags */
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

#include "oss.h"

static int watch_pid;     /* the process whose channel is looked at: 0 this one */
static long watch_sw;     /* its soft buffer's frames ready, at the last look; -1 none */

#if defined(__FreeBSD__) && defined(XSPE_HAVE_SNDSTAT)
#include <sys/ioctl.h>
#include <sys/nv.h>
#include <sys/sndstat.h>
#include <sys/soundcard.h>

/* the device's own buffer, from /dev/sndstat [FBSD-SNDSTAT]: our channel (by our pid) and the channel it feeds
   (its parent: the vchans' mixer, then the hardware's buffer) -> the frames in the hardware's buffer, -1 */
static long sndstat_hw(int unit, int print)
{
	struct sndstioc_nv_arg arg = { 0, NULL };
	nvlist_t *nv;
	const nvlist_t *const *dsps;
	size_t ndsps, i;
	long frames = -1;
	int fd = open("/dev/sndstat", O_RDONLY);
	watch_sw = -1;
	if (fd < 0)
		return -1;
	if (ioctl(fd, SNDSTIOC_REFRESH_DEVS, NULL) != 0 || ioctl(fd, SNDSTIOC_GET_DEVS, &arg) != 0 || !arg.nbytes) {
		close(fd);
		return -1;
	}
	arg.buf = malloc(arg.nbytes);
	if (!arg.buf || ioctl(fd, SNDSTIOC_GET_DEVS, &arg) != 0) {
		free(arg.buf);
		close(fd);
		return -1;
	}
	close(fd);
	nv = nvlist_unpack(arg.buf, arg.nbytes, 0);
	free(arg.buf);
	if (!nv || !nvlist_exists_nvlist_array(nv, SNDST_DSPS)) {
		nvlist_destroy(nv);
		return -1;
	}
	dsps = nvlist_get_nvlist_array(nv, SNDST_DSPS, &ndsps);
	for (i = 0; i < ndsps; i++) {
		const nvlist_t *pi, *const *ch;
		size_t nch, j, k;
		if (!nvlist_exists_nvlist(dsps[i], SNDST_DSPS_PROVIDER_INFO))
			continue;
		pi = nvlist_get_nvlist(dsps[i], SNDST_DSPS_PROVIDER_INFO);
		if ((int)nvlist_get_number(pi, SNDST_DSPS_SOUND4_UNIT) != unit ||
		    !nvlist_exists_nvlist_array(pi, SNDST_DSPS_SOUND4_CHAN_INFO))
			continue;
		if (print)
			printf("  pcm%d: bitperfect %d, play vchans %d at %d Hz\n", unit,
			       (int)nvlist_get_bool(pi, SNDST_DSPS_SOUND4_BITPERFECT),
			       (int)nvlist_get_bool(pi, SNDST_DSPS_SOUND4_PVCHAN),
			       (int)nvlist_get_number(pi, SNDST_DSPS_SOUND4_PVCHANRATE));
		ch = nvlist_get_nvlist_array(pi, SNDST_DSPS_SOUND4_CHAN_INFO, &nch);
		for (j = 0; j < nch; j++) {
			const char *parent;
			if ((int)nvlist_get_number(ch[j], SNDST_DSPS_SOUND4_CHAN_PID) != (watch_pid ? watch_pid : (int)getpid()))
				continue;
			watch_sw = (long)nvlist_get_number(ch[j], SNDST_DSPS_SOUND4_CHAN_SWBUF_READY) / 4;
			parent = nvlist_get_string(ch[j], SNDST_DSPS_SOUND4_CHAN_PARENTCHAN);
			if (print)
				printf("  our channel %s: soft buffer %d x %d bytes; feeder chain: %s\n",
				       nvlist_get_string(ch[j], SNDST_DSPS_SOUND4_CHAN_NAME),
				       (int)nvlist_get_number(ch[j], SNDST_DSPS_SOUND4_CHAN_SWBUF_BLKCNT),
				       (int)nvlist_get_number(ch[j], SNDST_DSPS_SOUND4_CHAN_SWBUF_BLKSZ),
				       nvlist_get_string(ch[j], SNDST_DSPS_SOUND4_CHAN_FEEDERCHAIN));
			for (k = 0; k < nch; k++) {
				const nvlist_t *p = ch[k];
				unsigned fmt, bps, chans;
				if (strcmp(nvlist_get_string(p, SNDST_DSPS_SOUND4_CHAN_NAME), parent) != 0)
					continue;
				fmt = (unsigned)nvlist_get_number(p, SNDST_DSPS_SOUND4_CHAN_HWBUF_FORMAT);
				/* sound.h's AFMT_CHANNEL and AFMT_BPS: the channels in bits 20 to 26 */
				chans = (fmt >> 20) & 0x7F;
				bps = (fmt & (AFMT_S32_LE | AFMT_S32_BE | AFMT_U32_LE | AFMT_U32_BE | AFMT_F32_LE | AFMT_F32_BE)) ? 4
				    : (fmt & (AFMT_S24_LE | AFMT_S24_BE | AFMT_U24_LE | AFMT_U24_BE)) ? 3
				    : (fmt & (AFMT_S16_LE | AFMT_S16_BE | AFMT_U16_LE | AFMT_U16_BE)) ? 2 : 1;
				if (print)
					printf("  its parent %s: the hardware's buffer %d x %d bytes, %u channels of %u "
					       "bytes at %d Hz; feeder chain: %s\n", parent,
					       (int)nvlist_get_number(p, SNDST_DSPS_SOUND4_CHAN_HWBUF_BLKCNT),
					       (int)nvlist_get_number(p, SNDST_DSPS_SOUND4_CHAN_HWBUF_BLKSZ), chans, bps,
					       (int)nvlist_get_number(p, SNDST_DSPS_SOUND4_CHAN_HWBUF_RATE),
					       nvlist_get_string(p, SNDST_DSPS_SOUND4_CHAN_FEEDERCHAIN));
				if (chans && bps)
					frames = (long)nvlist_get_number(p, SNDST_DSPS_SOUND4_CHAN_HWBUF_READY) /
						 (long)(chans * bps);
			}
		}
	}
	nvlist_destroy(nv);
	return frames;
}
#else
static long sndstat_hw(int unit, int print)
{
	(void)unit;
	(void)watch_pid; /* only the sndstat reader looks for the watched process */
	if (print)
		printf("  (no /dev/sndstat in this build: the device's own buffer is not measured)\n");
	return -1;
}
#endif

static int skip_or_fail(const struct oss_out *o, const char *dev)
{
	printf("%s: %s\n", dev, o->why);
	/* not there, busy, or not ours to open: the check is skipped, not failed */
	return errno == ENOENT || errno == EBUSY || errno == EACCES || errno == ENXIO || errno == ENODEV ? 77 : 1;
}

static void sleep_us(unsigned long us)
{
	struct timespec ts = { (time_t)(us / 1000000u), (long)(us % 1000000u) * 1000 };
	nanosleep(&ts, NULL);
}

static int probe(const char *dev)
{
	struct oss_out o;
	char line[256];
	if (oss_open(&o, dev, OSS_FMT_S16LE, 0, 256, 8) != 0)
		return skip_or_fail(&o, dev);
	oss_describe(&o, line, sizeof line);
	printf("%s: granted %s\n", dev, line);
	if (oss_map(&o, NULL) == 0)
		printf("%s: mmap: yes (%u bytes; the device was not started)\n", dev, o.bytes);
	else
		printf("%s: mmap: no: %s (the kit writes whole periods: one copy, into the kernel)\n", dev, o.why);
	sndstat_hw(o.unit, 1);
	oss_close(&o);
	return 0;
}

static int play(const char *dev, unsigned ms, int force_write)
{
	struct oss_out o;
	char line[256];
	uint64_t committed = 0, taken = 0, total;
	unsigned period, n = 0, lat_min = ~0u, lat_max = 0;
	double lat_sum = 0;
	long hw_max = -1;
	int fails = 0;
	static uint8_t zero[65536];
	if (ms > 1000)
		ms = 1000;
	if (oss_open(&o, dev, OSS_FMT_S16LE, 0, 256, 8) != 0)
		return skip_or_fail(&o, dev);
	if (!force_write && oss_map(&o, NULL) != 0)
		printf("%s: mmap refused: %s: written instead\n", dev, o.why);
	oss_describe(&o, line, sizeof line);
	printf("%s: granted %s\n", dev, line);
	period = o.frag;
	total = (uint64_t)ms * o.rate / 1000 * o.bpf;
	while (committed < total) {
		unsigned lat;
		long hw;
		if (o.mapped) {
			/* the mixer's wait: its next period is free when the device took one ring back */
			if (committed + period > taken + o.bytes)
				taken = oss_wait(&o, committed + period - o.bytes, committed, 2000);
			memset(o.buf + committed % o.bytes, 0, period);   /* the mixer's frames: silence */
			committed += period;
			if (!o.started && committed >= o.bytes && oss_start(&o) != 0) {
				printf("%s: %s\n", dev, o.why);
				oss_close(&o);
				return 1;
			}
			taken = oss_taken(&o, committed);
			if (taken > committed) {
				printf("FAIL: the device's place %llu passed the writer's %llu\n", (unsigned long long)taken,
				       (unsigned long long)committed);
				fails++;
			}
			lat = (unsigned)((committed - taken) / o.bpf);
		} else {
			int d;
			if (oss_write(&o, zero, period) != 0) {
				printf("%s: %s\n", dev, o.why);
				oss_close(&o);
				return 1;
			}
			committed += period;
			d = oss_delay(&o);
			lat = d >= 0 ? (unsigned)d / o.bpf : 0;
		}
		hw = sndstat_hw(o.unit, n == 4);
		if (hw > hw_max)
			hw_max = hw;
		if (o.stalled) {
			printf("FAIL: %s\n", o.why);
			fails++;
			break;
		}
		if (n >= 4) {   /* past the start, as the ring fills */
			lat_min = lat < lat_min ? lat : lat_min;
			lat_max = lat > lat_max ? lat : lat_max;
			lat_sum += lat;
		}
		n++;
	}
	if (n > 4)
		printf("latency: ours (%s) %u to %u frames, %.1f ms on average; the device's own buffer up to %ld "
		       "frames (%.1f ms)\n", o.mapped ? "the periods given and not yet taken" : "GETODELAY", lat_min,
		       lat_max, 1000.0 * lat_sum / (n - 4) / o.rate, hw_max, hw_max > 0 ? 1000.0 * hw_max / o.rate : 0.0);
	if (o.mapped) {
		/* an underrun on purpose: two rings with nothing given */
		uint64_t before = o.underruns;
		sleep_us((unsigned long)(2 * 1000000.0 * (o.bytes / o.bpf) / o.rate) + 20000);
		taken = oss_taken(&o, committed);
		printf("underrun on purpose: %llu counted, the device's place %llu, the writer's %llu\n",
		       (unsigned long long)(o.underruns - before), (unsigned long long)taken,
		       (unsigned long long)committed);
		if (o.underruns == before || taken > committed) {
			printf("FAIL: the underrun was not counted, or the place passed the writer\n");
			fails++;
		}
	}
	printf("underruns: %llu of ours, the driver's %d\n", (unsigned long long)o.underruns, oss_driver_underruns(&o));
	oss_close(&o);
	return fails ? 1 : 0;
}

/* another process's channel on UNIT, for MS: the frames queued in its soft buffer and in the hardware's (another
   host's latency in the kernel: SDL's, beside the kit's own) */
static int watch(int unit, int pid, unsigned ms)
{
	unsigned i, n = 0;
	double sw = 0, hw = 0;
	long sw_max = 0, hw_max = 0;
	watch_pid = pid;
	for (i = 0; i < ms / 5; i++) {
		long h = sndstat_hw(unit, n == 0 && i > 20);
		if (watch_sw >= 0 && h >= 0 && i > 20) {
			sw += watch_sw;
			hw += h;
			sw_max = watch_sw > sw_max ? watch_sw : sw_max;
			hw_max = h > hw_max ? h : hw_max;
			n++;
		}
		sleep_us(5000);
	}
	if (!n) {
		printf("pid %d has no channel on pcm%d\n", pid, unit);
		return 1;
	}
	printf("pid %d on pcm%d: the soft buffer %.0f frames on average (%ld at most), the hardware's %.0f (%ld), "
	       "%d samples\n", pid, unit, sw / n, sw_max, hw / n, hw_max, (int)n);
	return 0;
}

int main(int argc, char **argv)
{
	struct oss_out o;
	if (argc >= 3 && !strcmp(argv[1], "refuse")) {
		if (oss_open(&o, argv[2], OSS_FMT_S16LE, 0, 256, 8) == 0) {
			printf("FAIL: %s was taken as an OSS device\n", argv[2]);
			oss_close(&o);
			return 1;
		}
		printf("%s: refused: %s\n", argv[2], o.why);
		return 0;
	}
	if (argc >= 3 && !strcmp(argv[1], "probe"))
		return probe(argv[2]);
	if (argc >= 5 && !strcmp(argv[1], "watch"))
		return watch(atoi(argv[2]), atoi(argv[3]), (unsigned)strtoul(argv[4], NULL, 10));
	if (argc >= 4 && !strcmp(argv[1], "play") && !*argv[2]) {
		printf("no device: XSPE_TEST_OSS_DEV is not set (an OSS device that may play silence): skipped\n");
		return 77;
	}
	if (argc >= 4 && !strcmp(argv[1], "play"))
		return play(argv[2], (unsigned)strtoul(argv[3], NULL, 10), argc >= 5 && !strcmp(argv[4], "write"));
	fprintf(stderr, "usage: audio_oss refuse PATH | probe DEV | play DEV MS [map|write]\n");
	return 2;
}
