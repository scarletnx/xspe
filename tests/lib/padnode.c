/* padnode.c - a pad whose hidraw node doesn't open (tools/ctil/resolute/unix/hidraw.c with CTIL_HIDRAW_EVDEV): said once
 * and read through its event node by unix/evdev.c, with the two files linked as a kit of x11_raw_hidraw or
 * wayland_raw_hidraw has them. The devices are a folder (--input-dev DIR/): dev/ with pipes and nodes that don't open,
 * sys/class/hidraw with what the kernel shows of each one.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <ftw.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>
#include <linux/input.h>

#include "hid.h"

void CTIL_N(hidraw_pad_pump)(void);
int CTIL_N(hidraw_pad_read)(uint32_t slot, uint32_t *digital, int16_t axis[6]);
uint64_t CTIL_N(hidraw_pad_stamp)(uint32_t slot);

static char root[32] = "padnodeXXXXXX", input_dev[40];

const char *CTIL_N(setting)(const char *name)
{
	return !strcmp(name, "INPUT_DEV") ? input_dev : NULL;
}

static int failed;
#define CHECK(c, ...) do { if (!(c)) { printf("FAIL %s:%d: ", __FILE__, __LINE__); printf(__VA_ARGS__); \
	printf("\n"); fflush(stdout); failed++; } } while (0)

static void die(const char *what)
{
	perror(what);
	exit(2);
}

/* ROOT/<the format>, its folders made */
static const char *at(const char *fmt, ...)
{
	static char path[512];
	va_list ap;
	char *p;
	int n = snprintf(path, sizeof path, "%s/", root);
	va_start(ap, fmt);
	vsnprintf(path + n, sizeof path - (size_t)n, fmt, ap);
	va_end(ap);
	for (p = path; (p = strchr(p, '/')) != NULL; p++) {
		*p = 0;
		if (mkdir(path, 0777) && errno != EEXIST)
			die(path);
		*p = '/';
	}
	return path;
}

static void put(const char *path, const void *data, size_t n)
{
	int fd = open(path, O_WRONLY | O_CREAT | O_TRUNC, 0666);
	if (fd < 0 || write(fd, data, n) != (ssize_t)n)
		die(path);
	close(fd);
}

/* a node that opens: a pipe -> its writing end */
static int node(const char *path)
{
	int fd = mkfifo(path, 0666) ? -1 : open(path, O_RDWR | O_NONBLOCK | O_CLOEXEC);
	if (fd < 0)
		die(path);
	return fd;
}

/* a node that doesn't: no permission, and for root, who has every permission, a link to itself */
static const char *shut(const char *path)
{
	if (geteuid() == 0) {
		if (symlink(strrchr(path, '/') + 1, path))
			die(path);
		return strerror(ELOOP);
	}
	if (mkfifo(path, 0))
		die(path);
	return strerror(EACCES);
}

static void device(int n, unsigned vid, unsigned pid, const char *name, const uint8_t *desc, size_t len)
{
	char ue[256];
	int k = snprintf(ue, sizeof ue, "DRIVER=x\nHID_ID=0003:%08X:%08X\nHID_NAME=%s\nHID_PHYS=usb\n", vid, pid, name);
	put(at("sys/class/hidraw/hidraw%d/device/report_descriptor", n), desc, len);
	put(at("sys/class/hidraw/hidraw%d/device/uevent", n), ue, (size_t)k);
}

/* a capability file as the kernel writes it: a hex word a long, the highest that isn't 0 first; CODES end in -1 */
static void caps(const char *path, const int *codes)
{
	enum { W = 8 * (int)sizeof(long) };
	unsigned long w[KEY_MAX / W + 1] = { 0 };
	char s[512];
	int i, n = 0;
	for (; *codes >= 0; codes++)
		w[*codes / W] |= 1ul << (*codes % W);
	for (i = KEY_MAX / W; i >= 0; i--)
		if (n || w[i] || !i)
			n += snprintf(s + n, sizeof s - (size_t)n, "%lx%s", w[i], i ? " " : "\n");
	put(path, s, (size_t)n);
}

/* input device INPUT, whose node is event EVENT, of hidraw N */
static void input(int n, int in, int event, const int *keys, const int *axes, const int *props)
{
	char path[512];
	snprintf(path, sizeof path, "sys/class/hidraw/hidraw%d/device/input/input%d", n, in);
	caps(at("%s/capabilities/key", path), keys);
	caps(at("%s/capabilities/abs", path), axes);
	caps(at("%s/properties", path), props);
	at("%s/event%d/", path, event);
}

static void send(int fd, int type, int code, int value)
{
	struct input_event e;
	memset(&e, 0, sizeof e);
	e.time.tv_sec = 7;
	e.type = (uint16_t)type;
	e.code = (uint16_t)code;
	e.value = value;
	if (write(fd, &e, sizeof e) != (ssize_t)sizeof e)
		die("write");
}

/* what was sent and not read; the pipe is empty after it */
static int unread(int fd)
{
	char buf[4096];
	ssize_t r = read(fd, buf, sizeof buf);
	return r > 0;
}

/* a pad of application APP (5 gamepad, 4 joystick): X Y Z Rz of 8 bits, 12 buttons, 4 bits over, no report ID */
#define PAD(app) { 0x05, 0x01, 0x09, app, 0xA1, 0x01, 0x15, 0x00, 0x26, 0xFF, 0x00, 0x75, 0x08, 0x95, 0x04, 0x09, 0x30, \
	0x09, 0x31, 0x09, 0x32, 0x09, 0x35, 0x81, 0x02, 0x05, 0x09, 0x19, 0x01, 0x29, 0x0C, 0x25, 0x01, 0x75, 0x01, \
	0x95, 0x0C, 0x81, 0x02, 0x75, 0x04, 0x95, 0x01, 0x81, 0x03, 0xC0 }
static const uint8_t gamepad[] = PAD(0x05), joystick[] = PAD(0x04);
/* a Game Pad of fifteen buttons [HID-111] [HID-UT]: X Y Z Rz, Accelerator and Brake of 8 bits, a hat, buttons 1..15 */
static const uint8_t gamepad15[] = { 0x05, 0x01, 0x09, 0x05, 0xA1, 0x01, 0x15, 0x00, 0x26, 0xFF, 0x00, 0x75, 0x08,
	0x95, 0x04, 0x09, 0x30, 0x09, 0x31, 0x09, 0x32, 0x09, 0x35, 0x81, 0x02, 0x05, 0x02, 0x95, 0x02, 0x09, 0xC4, 0x09,
	0xC5, 0x81, 0x02, 0x05, 0x01, 0x09, 0x39, 0x25, 0x07, 0x75, 0x04, 0x95, 0x01, 0x81, 0x42, 0x81, 0x03, 0x05, 0x09,
	0x19, 0x01, 0x29, 0x0F, 0x25, 0x01, 0x75, 0x01, 0x95, 0x0F, 0x81, 0x02, 0x95, 0x01, 0x81, 0x03, 0xC0 };
static const uint8_t keyboard[] = { 0x05, 0x01, 0x09, 0x06, 0xA1, 0x01, 0x05, 0x07, 0x19, 0xE0, 0x29, 0xE7, 0x15, 0x00,
	0x25, 0x01, 0x75, 0x01, 0x95, 0x08, 0x81, 0x02, 0xC0 };

#define FROM(b) b, b + 1, b + 2, b + 3, b + 4, b + 5, b + 6, b + 7, b + 8, b + 9, b + 10, b + 11
static const int none[] = { -1 }, sensor[] = { INPUT_PROP_ACCELEROMETER, -1 };
static const int numbered[] = { FROM(BTN_GAMEPAD), -1 }, numbered_joy[] = { FROM(BTN_JOYSTICK), -1 };
static const int numbered15[] = { FROM(BTN_GAMEPAD), BTN_GAMEPAD + 12, BTN_GAMEPAD + 13, BTN_GAMEPAD + 14, -1 };
static const int placed[] = { BTN_SOUTH, BTN_EAST, BTN_NORTH, BTN_WEST, BTN_TL, BTN_TR, BTN_SELECT, BTN_START, -1 };
static const int letters[] = { KEY_ESC, KEY_A, KEY_B, -1 }, finger[] = { BTN_LEFT, BTN_TOOL_FINGER, BTN_TOUCH, -1 };
static const int sticks[] = { ABS_X, ABS_Y, ABS_Z, ABS_RZ, -1 }, sticks6[] = { ABS_X, ABS_Y, ABS_Z, ABS_RX, ABS_RY, ABS_RZ, -1 };

static uint32_t d;
static int16_t ax[6];
static int pad(uint32_t slot)
{
	return CTIL_N(hidraw_pad_read)(slot, &d, ax);
}

/* the fifteen-button pad of SLOT read through its event node, whose writing end is EV: each button, the hat, both
   sticks, both triggers */
static void pad15(int ev, uint32_t slot)
{
	static const uint32_t android[15] = {
		CTIL_HID_SOUTH, CTIL_HID_EAST, 0, CTIL_HID_WEST, CTIL_HID_NORTH, 0, CTIL_HID_L1, CTIL_HID_R1,
		CTIL_HID_L2, CTIL_HID_R2, CTIL_HID_SELECT, CTIL_HID_START, CTIL_HID_HOME, CTIL_HID_L3, CTIL_HID_R3,
	};
	int k;
	for (k = 0; k < 15; k++) {
		send(ev, EV_KEY, BTN_GAMEPAD + k, 1);
		CTIL_N(hidraw_pad_pump)();
		CHECK(pad(slot) == 0 && d == android[k], "node usage %d: 0x%x", k + 1, d);
		send(ev, EV_KEY, BTN_GAMEPAD + k, 0);
	}
	/* a pipe answers no EVIOCGABS: an axis is taken as 16 signed bits */
	send(ev, EV_ABS, ABS_X, -32768);
	send(ev, EV_ABS, ABS_Y, 32767);
	send(ev, EV_ABS, ABS_Z, 32767);
	send(ev, EV_ABS, ABS_RZ, -32768);
	send(ev, EV_ABS, ABS_BRAKE, -32768);
	send(ev, EV_ABS, ABS_GAS, -32768);
	send(ev, EV_ABS, ABS_HAT0X, -1);
	CTIL_N(hidraw_pad_pump)();
	CHECK(pad(slot) == 0 && d == CTIL_HID_LEFT && ax[0] == -32768 && ax[1] == 32767 && ax[2] == 32767 &&
		ax[3] == -32768 && ax[4] == 0 && ax[5] == 0, "node sticks 0x%x %d %d %d %d %d %d", d, ax[0], ax[1], ax[2], ax[3],
		ax[4], ax[5]);
	send(ev, EV_ABS, ABS_HAT0X, 0);
	/* a trigger comes as an axis and as a button, and is one control */
	send(ev, EV_ABS, ABS_BRAKE, 32767);
	send(ev, EV_KEY, BTN_GAMEPAD + 8, 1);
	CTIL_N(hidraw_pad_pump)();
	CHECK(pad(slot) == 0 && d == CTIL_HID_L2 && ax[4] == 32767 && ax[5] == 0, "node L2 0x%x %d %d", d, ax[4], ax[5]);
	send(ev, EV_ABS, ABS_BRAKE, -32768);
	send(ev, EV_KEY, BTN_GAMEPAD + 8, 0);
	send(ev, EV_ABS, ABS_GAS, 32767);
	send(ev, EV_KEY, BTN_GAMEPAD + 9, 1);
	CTIL_N(hidraw_pad_pump)();
	CHECK(pad(slot) == 0 && d == CTIL_HID_R2 && ax[5] == 32767 && ax[4] == 0, "node R2 0x%x %d %d", d, ax[4], ax[5]);
}

static int count(const char *in, const char *what)
{
	int n = 0;
	while ((in = strstr(in, what)) != NULL) {
		n++;
		in += strlen(what);
	}
	return n;
}

static int gone(const char *path, const struct stat *st, int type, struct FTW *f)
{
	(void)st, (void)type, (void)f;
	return remove(path);
}

int main(void)
{
	int raw0, ev0, ev_key, ev_motion, ev_touch, ev1, ev3, raw5, ev6, ev7, i, err, saved;
	const char *why;
	char said[4096], line[512];
	ssize_t n;
	uint8_t rep[6] = { 0x80, 0x80, 0x80, 0x80, 0x04, 0x00 };        /* button 3 */

	if (!mkdtemp(root))
		die("mkdtemp");
	snprintf(input_dev, sizeof input_dev, "%s/", root);

	/* 0: opens; its event node opens too, and is not to be read */
	device(0, 0x1234, 1, "Open Pad", gamepad, sizeof gamepad);
	input(0, 20, 0, numbered, sticks, none);
	raw0 = node(at("dev/hidraw0"));
	ev0 = node(at("dev/input/event0"));
	/* 1: doesn't open; a keyboard, a motion sensor and a touchpad come before the pad among its input devices */
	device(1, 0x1234, 2, "Shut Pad", gamepad, sizeof gamepad);
	input(1, 21, 1, letters, none, none);
	input(1, 22, 2, numbered, sticks6, sensor);
	input(1, 23, 3, finger, sticks, none);
	input(1, 24, 14, numbered, sticks, none);
	why = shut(at("dev/hidraw1"));
	ev_key = node(at("dev/input/event1"));
	ev_motion = node(at("dev/input/event2"));
	ev_touch = node(at("dev/input/event3"));
	ev1 = node(at("dev/input/event14"));
	/* 2: a keyboard that doesn't open: no pad, not said */
	device(2, 0x1234, 3, "Shut Keyboard", keyboard, sizeof keyboard);
	input(2, 25, 5, letters, none, none);
	shut(at("dev/hidraw2"));
	/* 3: a pad whose driver names the buttons by place */
	device(3, 0x054C, 4, "Placed Pad", gamepad, sizeof gamepad);
	input(3, 26, 6, placed, sticks6, none);
	shut(at("dev/hidraw3"));
	ev3 = node(at("dev/input/event6"));
	/* 4: neither node opens: no slot is lost to it */
	device(4, 0x1234, 5, "Dead Pad", gamepad, sizeof gamepad);
	input(4, 27, 7, numbered, sticks, none);
	shut(at("dev/hidraw4"));
	shut(at("dev/input/event7"));
	/* 5: opens; 6: a joystick that doesn't */
	device(5, 0x1234, 6, "Last Pad", gamepad, sizeof gamepad);
	raw5 = node(at("dev/hidraw5"));
	device(6, 0x1234, 7, "Shut Joystick", joystick, sizeof joystick);
	input(6, 28, 8, numbered_joy, sticks, none);
	shut(at("dev/hidraw6"));
	ev6 = node(at("dev/input/event8"));
	/* 7: a pad of fifteen buttons in Android's order that doesn't */
	device(7, 0x1234, 8, "Fifteen Pad", gamepad15, sizeof gamepad15);
	input(7, 29, 9, numbered15, sticks, none);
	shut(at("dev/hidraw7"));
	ev7 = node(at("dev/input/event9"));

	/* the devices are opened and what doesn't open is said, once however often it is pumped */
	err = open(at("said"), O_RDWR | O_CREAT | O_TRUNC, 0666);
	saved = dup(2);
	if (err < 0 || saved < 0 || dup2(err, 2) < 0)
		die("stderr");
	for (i = 0; i < 3; i++)
		CTIL_N(hidraw_pad_pump)();
	fflush(stderr);
	dup2(saved, 2);
	n = pread(err, said, sizeof said - 1, 0);
	said[n > 0 ? n : 0] = 0;
	printf("%s", said);
	CHECK(count(said, "\n") == 5, "%d lines, not 5", count(said, "\n"));
	snprintf(line, sizeof line, "input: pad Shut Pad (1234:0002): %s/dev/hidraw1: %s: read through %s/dev/input/event14\n",
		root, why, root);
	CHECK(count(said, line) == 1, "not said: %s", line);
	snprintf(line, sizeof line, "input: pad Dead Pad (1234:0005): %s/dev/hidraw4: %s, and %s/dev/input/event7: %s: not read",
		root, why, root, why);
	CHECK(count(said, line) == 1, "not said: %s", line);
	CHECK(count(said, "Placed Pad") == 1 && count(said, "Shut Joystick") == 1, "a pad is not said");

	for (i = 0; i < CTIL_HID_SLOTS; i++)
		CHECK((pad((uint32_t)i) == 0) == (i < 6), "slot %d", i);

	/* slot 0 is the hidraw pad: its event node says something else, which nobody reads */
	send(ev0, EV_KEY, BTN_GAMEPAD, 1);
	if (write(raw0, rep, sizeof rep) != (ssize_t)sizeof rep)
		die("write");
	/* slot 1 by its event node: button 3 is the same button as through hidraw, Z and Rz are the right stick */
	send(ev1, EV_KEY, BTN_GAMEPAD + 2, 1);
	send(ev1, EV_ABS, ABS_Z, 32767);
	send(ev_key, EV_KEY, KEY_A, 1);
	send(ev_motion, EV_ABS, ABS_X, 32767);
	send(ev_touch, EV_ABS, ABS_X, 32767);
	/* slot 2 by place: BTN_WEST, and Z is the left trigger */
	send(ev3, EV_KEY, BTN_WEST, 1);
	send(ev3, EV_ABS, ABS_Z, 32767);
	/* slot 4, the joystick: button 10 */
	send(ev6, EV_KEY, BTN_JOYSTICK + 9, 1);
	CTIL_N(hidraw_pad_pump)();
	CHECK(pad(0) == 0 && d == CTIL_HID_WEST, "slot 0: 0x%x", d);
	CHECK(pad(1) == 0 && d == CTIL_HID_WEST && ax[0] == 0 && ax[2] == 32767 && ax[4] == 0, "slot 1: 0x%x %d %d %d", d,
		ax[0], ax[2], ax[4]);
	CHECK(pad(2) == 0 && d == (CTIL_HID_WEST | CTIL_HID_L2) && ax[2] == 0 && ax[4] == 32767, "slot 2: 0x%x %d %d", d,
		ax[2], ax[4]);
	CHECK(pad(3) == 0 && d == 0, "slot 3: 0x%x", d);
	CHECK(pad(4) == 0 && d == CTIL_HID_START, "slot 4: 0x%x", d);
	CHECK(CTIL_N(hidraw_pad_stamp)(0) > 0 && CTIL_N(hidraw_pad_stamp)(1) == 7000000000u &&
		CTIL_N(hidraw_pad_stamp)(3) == 0, "stamps");
	CHECK(unread(ev0), "the event node of a pad that hidraw reads was read");
	CHECK(unread(ev_key) && unread(ev_motion) && unread(ev_touch), "a node that is no pad's was read");

	/* the button let go; the other hidraw pad has its slot */
	send(ev1, EV_KEY, BTN_GAMEPAD + 2, 0);
	if (write(raw5, rep, sizeof rep) != (ssize_t)sizeof rep)
		die("write");
	CTIL_N(hidraw_pad_pump)();
	CHECK(pad(1) == 0 && d == 0, "slot 1 let go: 0x%x", d);
	CHECK(pad(3) == 0 && d == CTIL_HID_WEST, "slot 3: 0x%x", d);

	pad15(ev7, 5);

	/* unplugged: nothing stays pressed or pushed, and the others keep their slots */
	close(ev3);
	CTIL_N(hidraw_pad_pump)();
	CHECK(pad(2) == -1 && d == 0 && ax[4] == 0, "slot 2 unplugged: 0x%x %d", d, ax[4]);
	CHECK(pad(1) == 0 && pad(3) == 0 && d == CTIL_HID_WEST && pad(4) == 0 && d == CTIL_HID_START, "the others' slots");

	nftw(root, gone, 16, FTW_DEPTH | FTW_PHYS);
	printf("padnode: %s\n", failed ? "FAILED" : "PASS");
	return failed ? 1 : 0;
}
