/* vk_upwords.c - one word and two of the upload memory at the borders of its chunks, over memory of the test's own.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "present.c"

/* the save states' table unix.c's host_state_save/_load read: none here */
const struct ctil_state_var CTIL_N(state)[] = { { NULL, NULL, 0 } };

#define CHECK(cond) do { \
	if (!(cond)) { \
		fprintf(stderr, "FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond); \
		exit(1); \
	} \
} while (0)

#define CHUNK 64u /* bytes */
#define NONE 0xEEEEEEEEu

/* two chunks, apart in the host's memory, a guard word before and behind each */
static uint32_t mem[2][CHUNK / 4 + 2];

static void fresh(void)
{
	memset(mem, 0xEE, sizeof mem);
	P.up_chunk = CHUNK;
	P.up_n = 2;
	P.up_ptr[0] = (uint8_t *)&mem[0][1];
	P.up_ptr[1] = (uint8_t *)&mem[1][1];
}

/* the word at byte AT of the upload space */
static uint32_t word(uint32_t at)
{
	return mem[at / CHUNK][1 + at % CHUNK / 4];
}

/* how many words anywhere, the guards too, are not as FRESH left them */
static unsigned written(void)
{
	unsigned c, i, n = 0;
	for (c = 0; c < 2; c++)
		for (i = 0; i < CHUNK / 4 + 2; i++)
			n += mem[c][i] != NONE;
	return n;
}

void CTIL_N(main)(void)
{
	uint32_t at;
	/* every place, on a multiple of 8 or not, and over the border of the chunks: the same as two calls of one word */
	for (at = 0; at + 8 <= 2 * CHUNK; at += 4) {
		fresh();
		CTIL_N(host_vkp_put32x2)(at, 0x01020304u, 0xF1F2F3F4u);
		CHECK(word(at) == 0x01020304u && word(at + 4) == 0xF1F2F3F4u && written() == 2);
	}
	/* the space ends between the two: the first word alone, as put32 would write it */
	fresh();
	CTIL_N(host_vkp_put32x2)(2 * CHUNK - 4, 1, 2);
	CHECK(word(2 * CHUNK - 4) == 1 && written() == 1);
	/* past the end, and with no upload memory: nothing */
	fresh();
	CTIL_N(host_vkp_put32x2)(2 * CHUNK, 1, 2);
	CHECK(written() == 0);
	/* the last offsets, ~0 is what host_vkp_alloc gives without memory: the second word does not come round to 0 */
	for (at = 0xFFFFFFF8u; at != 0; at++) {
		fresh();
		CTIL_N(host_vkp_put32x2)(at, 1, 2);
		CHECK(written() == 0);
	}
	P.up_n = 0;
	CTIL_N(host_vkp_put32x2)(0, 1, 2);
	CHECK(written() == 0);
	printf("vk_upwords ok\n");
}
