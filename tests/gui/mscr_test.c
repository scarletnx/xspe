/* mscr_test.c - two-process test for tools/gui/src/mscr.c + tools/gui/gscreen.c (menuscr.h bridge).
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "gscreen.h"

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef __linux__
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

static uint64_t test_now_ms(void)
{
	struct timespec ts;
	if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0)
		return 0;
	return (uint64_t)ts.tv_sec * 1000u + (uint64_t)(ts.tv_nsec / 1000000l);
}
#endif

/* Minimal guest staging memory mock matching ctilrt.h for mscr.c (CTIL_PREFIX=mtest). */
enum { MOCK_MEM = 2 * 1024 * 1024 };
static uint8_t mock_mem[MOCK_MEM];

uint64_t mtest_mem_room(uint32_t ea) { return ea < MOCK_MEM ? (uint64_t)(MOCK_MEM - ea) : 0; }
void mtest_mem_copy_to(uint32_t ea, const uint8_t *src, uint32_t n) { memcpy(mock_mem + ea, src, n); }
void mtest_mem_copy_from(uint8_t *dst, uint32_t ea, uint32_t n) { memcpy(dst, mock_mem + ea, n); }

extern int32_t mtest_host_mscr_open(uint32_t w, uint32_t h, uint32_t refresh_mhz, uint32_t dpi, uint32_t side,
				    uint32_t msg_ea, uint32_t msg_max);
extern int32_t mtest_host_mscr_start(uint32_t ea, uint32_t len);
extern int32_t mtest_host_mscr_read(uint32_t ea, uint32_t max);
extern int32_t mtest_host_mscr_end(void);
extern void mtest_host_mscr_stop(void);
extern uint32_t mtest_host_mscr_shown(void);
extern int32_t mtest_host_mscr_take(uint32_t dst_ea, uint32_t dst_w, uint32_t dst_h, uint32_t msg_ea, uint32_t msg_max);
extern void mtest_host_mscr_sync(uint32_t w, uint32_t h, uint32_t refresh_mhz, uint32_t front, uint32_t bg, uint32_t pause);
extern void mtest_host_mscr_sound(void);
extern void mtest_host_mscr_release(void);
extern void mtest_host_mscr_close(void);

#ifdef __linux__
static int child_main(const char *arg, uint32_t shape)
{
	int fd = -1, sock = -1;
	struct stat st;
	struct menuscr *m;
	uint32_t *slot0;
	struct menuscr_msg msg = {MENUSCR_MSG_SHOWN, 1};
	if (sscanf(arg, "%d,%d", &fd, &sock) != 2 || fd < 0 || sock < 0)
		return 2;
	if (fstat(fd, &st) != 0 || st.st_size < (off_t)sizeof(struct menuscr))
		return 3;
	m = mmap(NULL, (size_t)st.st_size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
	if (m == MAP_FAILED)
		return 4;
	if (m->magic != MENUSCR_MAGIC || m->version != MENUSCR_VERSION)
		return 5;
	m->kit_version = MENUSCR_VERSION;
	m->kit_head_bytes = (uint32_t)sizeof *m;
	if (shape)
		menuscr_store(&m->shape, shape);
	/* Draw a 4x4 RGBX8 picture (rows 0..2 cyan, row 3 blue) into kit slot 0 and publish into MID. */
	slot0 = (uint32_t *)(void *)((uint8_t *)m + m->area);
	for (int i = 0; i < 12; i++)
		slot0[i] = 0x00F0C020u;
	for (int i = 12; i < 16; i++)
		slot0[i] = 0x001080E0u;
	m->picture[0].width = 4;
	m->picture[0].height = 4;
	m->picture[0].format = MENUSCR_RGBX8;
	m->picture[0].seq = 1;
	menuscr_store(&m->shown, 1);
	(void)menuscr_swap(m, 0, MENUSCR_FRESH);
	(void)send(sock, &msg, sizeof msg, 0);
	if (!shape) {
		/* Open a sound ring to exercise gs_sound stop-before-reconfig + sound_device handshake. */
		m->sound.rate = 48000;
		m->sound.format = 0;
		m->sound.frame_bytes = 4;
		m->sound.ring_bytes = 4096;
		menuscr_store(&m->sound.serial, 1);
	}
	/* Wait until menu asks EXIT, then simulate a save flush before exiting cleanly. */
	for (int i = 0; i < 200; i++) {
		uint32_t f = menuscr_load(&m->flags);
		if (f & MENUSCR_EXIT)
			break;
		usleep(5000);
	}
	if (!shape)
		usleep(60000);
	printf("child_ok\n");
	fflush(stdout);
	munmap(m, (size_t)st.st_size);
	close(fd);
	close(sock);
	return 0;
}

static uint32_t canvas_px(uint32_t canvas_ea, uint32_t w, uint32_t x, uint32_t y)
{
	uint32_t px = 0;
	memcpy(&px, mock_mem + canvas_ea + (y * w + x) * 4u, 4);
	return px;
}
#endif

int main(int argc, char **argv)
{
#ifndef __linux__
	(void)argc, (void)argv;
	printf("mscr_test: skip (non-Linux)\n");
	return 0;
#else
	if (argc >= 4 && !strcmp(argv[1], "--child") && !strcmp(argv[2], "--menu-screen"))
		return child_main(argv[3], 0);
	if (argc >= 4 && !strcmp(argv[1], "--child-4x3") && !strcmp(argv[2], "--menu-screen"))
		return child_main(argv[3], 4u | (3u << 16));

	uint32_t msg_ea = 0x1000, argv_ea = 0x2000, canvas_ea = 0x10000, out_ea = 0x4000;
	if (!mtest_host_mscr_open(320, 240, 60000, 96, 512, msg_ea, 256)) {
		fprintf(stderr, "mscr_open failed: %s\n", (char *)(mock_mem + msg_ea));
		return 1;
	}
	/* Pack argv: [argv[0], "--child"] */
	size_t n0 = strlen(argv[0]) + 1;
	memcpy(mock_mem + argv_ea, argv[0], n0);
	memcpy(mock_mem + argv_ea + n0, "--child", 8);
	if (mtest_host_mscr_start(argv_ea, (uint32_t)(n0 + 8)) != 0) {
		fprintf(stderr, "mscr_start failed\n");
		mtest_host_mscr_close();
		return 1;
	}
	int got_frame = 0;
	for (int i = 0; i < 200 && !got_frame; i++) {
		if (mtest_host_mscr_shown()) {
			int r = mtest_host_mscr_take(canvas_ea, 16, 16, msg_ea, 256);
			if (r == 1)
				got_frame = 1;
			else if (r < 0) {
				fprintf(stderr, "mscr_take error: %s\n", (char *)(mock_mem + msg_ea));
				break;
			}
		}
		usleep(5000);
	}
	if (!got_frame) {
		fprintf(stderr, "no frame received\n");
		mtest_host_mscr_stop();
		mtest_host_mscr_end();
		mtest_host_mscr_close();
		return 1;
	}
	uint32_t px0 = canvas_px(canvas_ea, 16, 0, 0);
	if (px0 != 0xFFF0C020u) {
		fprintf(stderr, "pixel mismatch: got 0x%08x want 0xFFF0C020\n", px0);
		mtest_host_mscr_stop();
		mtest_host_mscr_end();
		mtest_host_mscr_close();
		return 1;
	}
	/* Exercise Rule 1 (sound stop + device response), Rule 3 (front=0 drops focus + release),
	 * and non-blocking host_mscr_stop() (must return immediately while child flushes saves). */
	mtest_host_mscr_sound();
	mtest_host_mscr_sync(320, 240, 60000, 0, 0, 1);
	mtest_host_mscr_release();
	uint64_t t0 = test_now_ms();
	mtest_host_mscr_stop();
	uint64_t stop_ms = test_now_ms() - t0;
	if (stop_ms >= 50) {
		fprintf(stderr, "host_mscr_stop blocked for %llu ms\n", (unsigned long long)stop_ms);
		mtest_host_mscr_end();
		mtest_host_mscr_close();
		return 1;
	}
	int32_t st = mtest_host_mscr_end();
	int32_t nr = mtest_host_mscr_read(out_ea, 255);
	(void)nr;
	mtest_host_mscr_close();
	if (st != 0) {
		fprintf(stderr, "child exit status %d\n", st);
		return 1;
	}

	/* Verify gs_shape (4:3) letterboxes a 4x4 picture inside a 16x16 canvas (oy=2, rh=12)
	 * while still sampling source rows with fh=4 (bottom active row y=13 reads row 3). */
	if (!mtest_host_mscr_open(320, 240, 60000, 96, 512, msg_ea, 256)) {
		fprintf(stderr, "mscr_open (4:3) failed: %s\n", (char *)(mock_mem + msg_ea));
		return 1;
	}
	memcpy(mock_mem + argv_ea, argv[0], n0);
	memcpy(mock_mem + argv_ea + n0, "--child-4x3", 12);
	if (mtest_host_mscr_start(argv_ea, (uint32_t)(n0 + 12)) != 0) {
		fprintf(stderr, "mscr_start (4:3) failed\n");
		mtest_host_mscr_close();
		return 1;
	}
	got_frame = 0;
	for (int i = 0; i < 200 && !got_frame; i++) {
		if (mtest_host_mscr_shown()) {
			int r = mtest_host_mscr_take(canvas_ea, 16, 16, msg_ea, 256);
			if (r == 1)
				got_frame = 1;
			else if (r < 0) {
				fprintf(stderr, "mscr_take (4:3) error: %s\n", (char *)(mock_mem + msg_ea));
				break;
			}
		}
		usleep(5000);
	}
	mtest_host_mscr_stop();
	st = mtest_host_mscr_end();
	mtest_host_mscr_close();
	if (!got_frame || st != 0) {
		fprintf(stderr, "4:3 frame failed: got_frame=%d st=%d\n", got_frame, st);
		return 1;
	}
	if (canvas_px(canvas_ea, 16, 0, 0) != 0xFF000000u ||
	    canvas_px(canvas_ea, 16, 0, 1) != 0xFF000000u ||
	    canvas_px(canvas_ea, 16, 0, 2) != 0xFFF0C020u ||
	    canvas_px(canvas_ea, 16, 0, 13) != 0xFF1080E0u ||
	    canvas_px(canvas_ea, 16, 0, 14) != 0xFF000000u ||
	    canvas_px(canvas_ea, 16, 0, 15) != 0xFF000000u) {
		fprintf(stderr, "4:3 shape fit mismatch: y0=0x%08x y1=0x%08x y2=0x%08x y13=0x%08x y14=0x%08x y15=0x%08x\n",
			canvas_px(canvas_ea, 16, 0, 0), canvas_px(canvas_ea, 16, 0, 1),
			canvas_px(canvas_ea, 16, 0, 2), canvas_px(canvas_ea, 16, 0, 13),
			canvas_px(canvas_ea, 16, 0, 14), canvas_px(canvas_ea, 16, 0, 15));
		return 1;
	}
	printf("mscr_test: PASS\n");
	return 0;
#endif
}
