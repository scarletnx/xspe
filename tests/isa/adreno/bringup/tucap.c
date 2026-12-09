/* tucap.c - Mesa's turnip (tuhal.h: its Android HAL module, no system loader) on a phone: a buffer copied into a
 * UBWC-able RGBA8 image and a solid clear of another, both by turnip's 2D engine, read back and checked. Run with
 * FD_RD_DUMP=enable, turnip writes its command streams to /data/local/tmp as .rd files: what the GPU takes for a
 * context's init and a 2D blit into a UBWC target, decoded on the PC by Mesa's cffdump.
 *   tucap [LIB [W H]]
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "tuhal.h"

F(vkCreateImage); F(vkGetImageMemoryRequirements); F(vkBindImageMemory); F(vkCmdCopyBufferToImage);
F(vkCmdCopyImageToBuffer); F(vkCmdClearColorImage);

static VkImage make_image(uint32_t w, uint32_t h)
{
	VkImageCreateInfo ii = { VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO, NULL, 0, VK_IMAGE_TYPE_2D, VK_FORMAT_R8G8B8A8_UNORM,
				 { w, h, 1 }, 1, 1, VK_SAMPLE_COUNT_1_BIT, VK_IMAGE_TILING_OPTIMAL,
				 VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
					 VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
				 VK_SHARING_MODE_EXCLUSIVE, 0, NULL, VK_IMAGE_LAYOUT_UNDEFINED };
	VkImage img;
	VkMemoryRequirements r;
	VkMemoryAllocateInfo ai = { VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO, NULL, 0, 0 };
	VkDeviceMemory m;
	CHECK(vkCreateImage(dev, &ii, NULL, &img));
	vkGetImageMemoryRequirements(dev, img, &r);
	printf("image %ux%u: %llu bytes, alignment %llu\n", w, h, (unsigned long long)r.size,
	       (unsigned long long)r.alignment);
	ai.allocationSize = r.size;
	ai.memoryTypeIndex = mem_type(r.memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
	CHECK(vkAllocateMemory(dev, &ai, NULL, &m));
	CHECK(vkBindImageMemory(dev, img, m, 0));
	return img;
}

static void barrier(VkCommandBuffer cb, VkImage img, VkImageLayout from, VkImageLayout to)
{
	VkImageMemoryBarrier b = { VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER, NULL, VK_ACCESS_MEMORY_WRITE_BIT,
				   VK_ACCESS_MEMORY_READ_BIT | VK_ACCESS_MEMORY_WRITE_BIT, from, to,
				   VK_QUEUE_FAMILY_IGNORED, VK_QUEUE_FAMILY_IGNORED, img,
				   { VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1 } };
	vkCmdPipelineBarrier(cb, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, 0, 0, NULL, 0,
			     NULL, 1, &b);
}

int main(int argc, char **argv)
{
	uint32_t w = 256, h = 64, i, bad = 0;
	VkCommandBuffer cb;
	VkCommandBufferBeginInfo cbi = { VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO, NULL, 0, NULL };
	VkSubmitInfo si;
	VkBuffer sb, rb, cb2;
	uint8_t *sp, *rp, *cp;
	VkImage copied, cleared;
	VkBufferImageCopy bic = { 0, 0, 0, { VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1 }, { 0, 0, 0 }, { 0, 0, 1 } };
	VkClearColorValue cc = { .float32 = { 1.0f, 0.5f, 0.25f, 1.0f } };
	VkImageSubresourceRange all = { VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1 };
	VkBufferUsageFlags tr = VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT;
	size_t bytes;
	if (argc > 3) {
		w = (uint32_t)atoi(argv[2]);
		h = (uint32_t)atoi(argv[3]);
	}
	bytes = (size_t)w * h * 4;
	bic.imageExtent.width = w;
	bic.imageExtent.height = h;
	tu_open(argc > 1 ? argv[1] : "./libvulkan_freedreno.so");
	D(vkCreateImage); D(vkGetImageMemoryRequirements); D(vkBindImageMemory); D(vkCmdCopyBufferToImage);
	D(vkCmdCopyImageToBuffer); D(vkCmdClearColorImage);
	cb = tu_command_buffer(&si);
	copied = make_image(w, h);
	cleared = make_image(w, h);
	sp = make_buffer(bytes, tr, &sb);
	rp = make_buffer(bytes, tr, &rb);
	cp = make_buffer(bytes, tr, &cb2);
	srand(12345);
	for (i = 0; i < bytes; i++)
		sp[i] = (uint8_t)(rand() >> 7);
	CHECK(vkBeginCommandBuffer(cb, &cbi));
	barrier(cb, copied, VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
	vkCmdCopyBufferToImage(cb, sb, copied, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &bic);
	barrier(cb, copied, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
	vkCmdCopyImageToBuffer(cb, copied, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, rb, 1, &bic);
	barrier(cb, cleared, VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
	vkCmdClearColorImage(cb, cleared, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &cc, 1, &all);
	barrier(cb, cleared, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
	vkCmdCopyImageToBuffer(cb, cleared, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, cb2, 1, &bic);
	CHECK(vkEndCommandBuffer(cb));
	CHECK(vkQueueSubmit(queue, 1, &si, VK_NULL_HANDLE));
	CHECK(vkQueueWaitIdle(queue));
	if (memcmp(sp, rp, bytes) != 0) {
		printf("the copy read back differs\n");
		bad++;
	}
	for (i = 0; i < bytes; i += 4)
		if (cp[i] != 0xFF || cp[i + 1] != 0x80 || cp[i + 2] != 0x40 || cp[i + 3] != 0xFF) {
			printf("the clear read back differs at byte %u: %02x %02x %02x %02x\n", i, cp[i], cp[i + 1], cp[i + 2],
			       cp[i + 3]);
			bad++;
			break;
		}
	printf("tucap: %s\n", bad ? "FAIL" : "copy and clear read back as written");
	return bad ? 1 : 0;
}
