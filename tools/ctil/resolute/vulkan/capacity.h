/* SPDX-License-Identifier: GPL-3.0-or-later
 * Presenter resource policy. All sizes refer to available bytes, not heap indices.
 * Storage for upload handles and binding numbers is shared with the shader ABI. */
#ifndef XSPE_VK_CAPACITY_H
#define XSPE_VK_CAPACITY_H
#include <stdint.h>

enum { VKP_CHUNK_SLOTS = 8, VKP_TEXTURE_SLOTS = 20, VKP_IMAGE_SLOTS = 2048 };

struct vkp_capacity {
	uint64_t pool_bytes;
	uint32_t upload, chunk, writeback, alignment, cache, images, pool, textures, sets, storage;
};

static uint64_t vkp_less(uint64_t a, uint64_t b) { return a < b ? a : b; }

static uint32_t vkp_pow2(uint64_t size)
{
	uint32_t n = 1;
	if (!size)
		return 0;
	while (n <= (size >> 1) && n < (1u << 30))
		n <<= 1;
	return n;
}

/* Leave room for guest resources, other processes and allocation padding. Reserve at
 * most 1/16 for uploads, 1/128 for transfers (subject to the GS minimum) and 1/8 for evictable targets. Power
 * of two chunks divide both the upload space and its double-buffered slots. */
static int vkp_capacity_for(struct vkp_capacity *c, uint64_t host, uint64_t local,
	uint64_t allocation, uint32_t ssbo, uint64_t storage_align, uint64_t copy_align,
	uint64_t atom, uint32_t sampled, uint32_t samplers, uint32_t storage,
	uint32_t bound_sets, uint32_t allocations)
{
	uint64_t visible = vkp_less(host, local);
	uint64_t alignment = copy_align > atom ? copy_align : atom;
	uint32_t slots = (uint32_t)vkp_less(allocations / 2, VKP_IMAGE_SLOTS);
	if (bound_sets < 3 || !sampled || !samplers || !storage || !slots || !alignment ||
	    alignment > UINT32_MAX || !storage_align)
		return -1;
	c->alignment = alignment < 4 ? 4 : (uint32_t)alignment;
	c->chunk = vkp_pow2(vkp_less(allocation, ssbo));
	c->upload = vkp_pow2(vkp_less(visible / 16, (uint64_t)c->chunk * VKP_CHUNK_SLOTS));
	if (c->chunk > c->upload)
		c->chunk = c->upload;
	c->writeback = vkp_pow2(vkp_less(visible / 128, allocation));
	/* The GS can transfer its whole 4 MiB into the lower half. Two UBOs
	   and the program data must fit in each usable upload chunk. */
	if (c->writeback < (8u << 20) && visible / 16 >= (8u << 20) && allocation >= (8u << 20))
		c->writeback = 8u << 20;
	if (c->writeback < (8u << 20) || c->writeback / 4 < c->alignment ||
	    c->chunk < (2u << 20) || c->chunk / 2 < storage_align)
		return -1;
	c->pool_bytes = local / 8;
	c->cache = vkp_pow2(visible / 256);
	c->images = (uint32_t)vkp_less(slots, local >> 20);
	c->pool = (uint32_t)vkp_less(c->images / 2, c->pool_bytes >> 21);
	c->textures = (uint32_t)vkp_less(VKP_TEXTURE_SLOTS, vkp_less(sampled, samplers));
	c->storage = storage;
	/* maxBoundDescriptorSets limits set indices in the layout, not the number
	   of draws in a pool. Budget one aligned descriptor table per draw. */
	c->sets = (uint32_t)vkp_less(UINT32_MAX / VKP_TEXTURE_SLOTS,
		visible / 1024 / ((uint64_t)c->textures * 32 + c->alignment));
	return c->sets && c->pool ? 0 : -1;
}
#endif
