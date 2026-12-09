/* tudraw.c - Mesa's turnip (tuhal.h: its Android HAL module, no system loader) on a phone: one draw, a full-target
 * quad (two triangles) with a colour per vertex, times a 2x2 texture sampled nearest, into an RGBA8 render target,
 * read back and checked at the four quadrants' centres and a corner. Run with FD_RD_DUMP=full, turnip writes the
 * draw's command stream and both stages' ir3 to /data/local/tmp as .rd files: what the GPU takes for a graphics
 * pipeline (the vertex fetch, the stages, their varyings, the rasterizer, the render target, the sampler's
 * descriptors), decoded on the PC by Mesa's cffdump.
 *   tudraw VERT FRAG [LIB [W H [WORD...]]]  VERT, FRAG tudraw.vert and tudraw.frag compiled (glslc), W x H the target
 *                                          (64); the words: direct, the target linear in host-visible memory, read by
 *                                          the CPU after a colour-write to host-read barrier, with no copy (the raw
 *                                          path's own case: src/isa/adreno/draw.lisp's target is read so); zblend, a
 *                                          D32 depth attachment cleared to 1 with the test LESS and writes, and the
 *                                          colour blended by its alpha (SRC_ALPHA, ONE_MINUS_SRC_ALPHA: the source's
 *                                          alpha is 1, so the values checked are the same)
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "tuhal.h"

F(vkCreateImage); F(vkGetImageMemoryRequirements); F(vkBindImageMemory); F(vkCreateImageView); F(vkCreateSampler);
F(vkCmdCopyBufferToImage); F(vkCmdCopyImageToBuffer); F(vkCreateShaderModule); F(vkCreateDescriptorSetLayout);
F(vkCreatePipelineLayout); F(vkCreateGraphicsPipelines); F(vkCreateRenderPass); F(vkCreateFramebuffer);
F(vkCreateDescriptorPool); F(vkAllocateDescriptorSets); F(vkUpdateDescriptorSets); F(vkCmdBindPipeline);
F(vkCmdBindDescriptorSets); F(vkCmdBindVertexBuffers); F(vkCmdBeginRenderPass); F(vkCmdEndRenderPass); F(vkCmdDraw);
F(vkGetImageSubresourceLayout);

static uint32_t *read_spv(const char *path, size_t *bytes)
{
	FILE *f = fopen(path, "rb");
	uint32_t *w;
	long n;
	if (!f || fseek(f, 0, SEEK_END) != 0 || (n = ftell(f)) <= 0 || n % 4 || fseek(f, 0, SEEK_SET) != 0) {
		printf("%s: no SPIR-V module (a file of whole words)\n", path);
		exit(2);
	}
	w = malloc((size_t)n);
	if (!w || fread(w, 1, (size_t)n, f) != (size_t)n) {
		printf("%s: not read whole\n", path);
		exit(2);
	}
	fclose(f);
	*bytes = (size_t)n;
	return w;
}

static VkShaderModule module(const char *path)
{
	size_t bytes;
	uint32_t *spv = read_spv(path, &bytes);
	VkShaderModuleCreateInfo smi = { VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO, NULL, 0, bytes, spv };
	VkShaderModule m;
	CHECK(vkCreateShaderModule(dev, &smi, NULL, &m));
	return m;
}

static void *image_map;

/* an RGBA8 image; LINEAR: linear tiling in host-visible memory, mapped at image_map */
static VkImage make_image(uint32_t w, uint32_t h, VkImageUsageFlags usage, int linear)
{
	VkImageCreateInfo ici = { VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO, NULL, 0, VK_IMAGE_TYPE_2D, VK_FORMAT_R8G8B8A8_UNORM,
				  { w, h, 1 }, 1, 1, VK_SAMPLE_COUNT_1_BIT,
				  linear ? VK_IMAGE_TILING_LINEAR : VK_IMAGE_TILING_OPTIMAL, usage,
				  VK_SHARING_MODE_EXCLUSIVE, 0, NULL, VK_IMAGE_LAYOUT_UNDEFINED };
	VkMemoryRequirements r;
	VkMemoryAllocateInfo ai = { VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO, NULL, 0, 0 };
	VkImage img;
	VkDeviceMemory m;
	CHECK(vkCreateImage(dev, &ici, NULL, &img));
	vkGetImageMemoryRequirements(dev, img, &r);
	ai.allocationSize = r.size;
	ai.memoryTypeIndex = mem_type(r.memoryTypeBits, linear ? VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
								   VK_MEMORY_PROPERTY_HOST_COHERENT_BIT
							 : VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
	CHECK(vkAllocateMemory(dev, &ai, NULL, &m));
	CHECK(vkBindImageMemory(dev, img, m, 0));
	if (linear)
		CHECK(vkMapMemory(dev, m, 0, r.size, 0, &image_map));
	return img;
}

static VkImageView make_view(VkImage img)
{
	VkImageViewCreateInfo vi = { VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO, NULL, 0, img, VK_IMAGE_VIEW_TYPE_2D,
				     VK_FORMAT_R8G8B8A8_UNORM, { 0, 0, 0, 0 }, { VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1 } };
	VkImageView v;
	CHECK(vkCreateImageView(dev, &vi, NULL, &v));
	return v;
}

/* a D32 depth attachment in device memory, and its view */
static VkImageView make_depth(uint32_t w, uint32_t h)
{
	VkImageCreateInfo ici = { VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO, NULL, 0, VK_IMAGE_TYPE_2D, VK_FORMAT_D32_SFLOAT,
				  { w, h, 1 }, 1, 1, VK_SAMPLE_COUNT_1_BIT, VK_IMAGE_TILING_OPTIMAL,
				  VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT, VK_SHARING_MODE_EXCLUSIVE, 0, NULL,
				  VK_IMAGE_LAYOUT_UNDEFINED };
	VkMemoryRequirements r;
	VkMemoryAllocateInfo ai = { VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO, NULL, 0, 0 };
	VkImage img;
	VkDeviceMemory m;
	VkImageView v;
	CHECK(vkCreateImage(dev, &ici, NULL, &img));
	vkGetImageMemoryRequirements(dev, img, &r);
	ai.allocationSize = r.size;
	ai.memoryTypeIndex = mem_type(r.memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
	CHECK(vkAllocateMemory(dev, &ai, NULL, &m));
	CHECK(vkBindImageMemory(dev, img, m, 0));
	{
		VkImageViewCreateInfo vi = { VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO, NULL, 0, img, VK_IMAGE_VIEW_TYPE_2D,
					     VK_FORMAT_D32_SFLOAT, { 0, 0, 0, 0 }, { VK_IMAGE_ASPECT_DEPTH_BIT, 0, 1, 0, 1 } };
		CHECK(vkCreateImageView(dev, &vi, NULL, &v));
	}
	return v;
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

/* the expected byte of a channel: the vertex colours are constant (each vertex the same), the texture's quadrant */
static const float vcol[4] = { 1.0f, 0.5f, 0.25f, 1.0f };
static const uint8_t texel[4][4] = { { 255, 255, 255, 255 }, { 255, 0, 0, 255 }, { 0, 255, 0, 255 }, { 0, 0, 255, 255 } };

int main(int argc, char **argv)
{
	uint32_t w = 64, h = 64, bad = 0;
	int direct = 0, zblend = 0, i;
	VkDeviceSize row = 0;
	VkCommandBuffer cb;
	VkCommandBufferBeginInfo cbi = { VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO, NULL, 0, NULL };
	VkSubmitInfo si;
	VkBuffer vb, tb, rb, xb;
	float *vp;
	uint8_t *tp, *rp, *xp;
	VkImage target, tex;
	VkImageView tv, xv;
	VkSampler smp;
	VkSamplerCreateInfo sci = { VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO, NULL, 0, VK_FILTER_NEAREST, VK_FILTER_NEAREST,
				    VK_SAMPLER_MIPMAP_MODE_NEAREST, VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE,
				    VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE, VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE, 0.0f, VK_FALSE,
				    1.0f, VK_FALSE, VK_COMPARE_OP_NEVER, 0.0f, 0.0f, VK_BORDER_COLOR_FLOAT_TRANSPARENT_BLACK,
				    VK_FALSE };
	VkDescriptorSetLayoutBinding lb = { 0, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 1, VK_SHADER_STAGE_FRAGMENT_BIT,
					    NULL };
	VkDescriptorSetLayoutCreateInfo dli = { VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO, NULL, 0, 1, &lb };
	VkDescriptorSetLayout dl;
	VkPipelineLayoutCreateInfo pli = { VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO, NULL, 0, 1, &dl, 0, NULL };
	VkPipelineLayout pl;
	VkAttachmentDescription ad = { 0, VK_FORMAT_R8G8B8A8_UNORM, VK_SAMPLE_COUNT_1_BIT, VK_ATTACHMENT_LOAD_OP_DONT_CARE,
				       VK_ATTACHMENT_STORE_OP_STORE, VK_ATTACHMENT_LOAD_OP_DONT_CARE,
				       VK_ATTACHMENT_STORE_OP_DONT_CARE, VK_IMAGE_LAYOUT_UNDEFINED,
				       VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL };
	VkAttachmentDescription zad = { 0, VK_FORMAT_D32_SFLOAT, VK_SAMPLE_COUNT_1_BIT, VK_ATTACHMENT_LOAD_OP_CLEAR,
					VK_ATTACHMENT_STORE_OP_DONT_CARE, VK_ATTACHMENT_LOAD_OP_DONT_CARE,
					VK_ATTACHMENT_STORE_OP_DONT_CARE, VK_IMAGE_LAYOUT_UNDEFINED,
					VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL };
	VkAttachmentDescription ads[2];
	VkAttachmentReference ar = { 0, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL };
	VkAttachmentReference zr = { 1, VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL };
	VkSubpassDescription sd = { 0, VK_PIPELINE_BIND_POINT_GRAPHICS, 0, NULL, 1, &ar, NULL, NULL, 0, NULL };
	VkRenderPassCreateInfo rpi = { VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO, NULL, 0, 1, &ad, 1, &sd, 0, NULL };
	VkClearValue clears[2];
	VkImageView zv = VK_NULL_HANDLE;
	VkRenderPass rp_;
	VkFramebuffer fb;
	VkPipeline pipe;
	VkDescriptorPoolSize ps = { VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 1 };
	VkDescriptorPoolCreateInfo dpi = { VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO, NULL, 0, 1, 1, &ps };
	VkDescriptorPool dp;
	VkDescriptorSetAllocateInfo dsi = { VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO, NULL, VK_NULL_HANDLE, 1, &dl };
	VkDescriptorSet ds;
	VkDeviceSize zero = 0;
	VkBufferImageCopy tcopy = { 0, 0, 0, { VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1 }, { 0, 0, 0 }, { 2, 2, 1 } };
	VkBufferImageCopy rcopy = { 0, 0, 0, { VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1 }, { 0, 0, 0 }, { 0, 0, 1 } };
	VkMemoryBarrier mb = { VK_STRUCTURE_TYPE_MEMORY_BARRIER, NULL, VK_ACCESS_TRANSFER_WRITE_BIT, VK_ACCESS_HOST_READ_BIT };
	if (argc < 3) {
		printf("usage: tudraw VERT FRAG [LIB [W H [direct]]]\n");
		return 2;
	}
	if (argc > 5) {
		w = (uint32_t)atoi(argv[4]);
		h = (uint32_t)atoi(argv[5]);
	}
	for (i = 6; i < argc; i++) {
		if (!strcmp(argv[i], "direct")) {
			direct = 1;
		} else if (!strcmp(argv[i], "zblend")) {
			zblend = 1;
		} else {
			printf("tudraw: the word %s is refused: direct or zblend\n", argv[i]);
			return 2;
		}
	}
	rcopy.imageExtent.width = w;
	rcopy.imageExtent.height = h;
	tu_open(argc > 3 ? argv[3] : "./libvulkan_freedreno.so");
	D(vkCreateImage); D(vkGetImageMemoryRequirements); D(vkBindImageMemory); D(vkCreateImageView); D(vkCreateSampler);
	D(vkCmdCopyBufferToImage); D(vkCmdCopyImageToBuffer); D(vkCreateShaderModule); D(vkCreateDescriptorSetLayout);
	D(vkCreatePipelineLayout); D(vkCreateGraphicsPipelines); D(vkCreateRenderPass); D(vkCreateFramebuffer);
	D(vkCreateDescriptorPool); D(vkAllocateDescriptorSets); D(vkUpdateDescriptorSets); D(vkCmdBindPipeline);
	D(vkCmdBindDescriptorSets); D(vkCmdBindVertexBuffers); D(vkCmdBeginRenderPass); D(vkCmdEndRenderPass);
	D(vkCmdDraw); D(vkGetImageSubresourceLayout);
	/* two triangles over the whole target, each vertex the same colour: the interpolation keeps it */
	{
		static const float xy[6][2] = { { -1, -1 }, { 1, -1 }, { -1, 1 }, { -1, 1 }, { 1, -1 }, { 1, 1 } };
		vp = make_buffer(6 * 8 * sizeof(float), VK_BUFFER_USAGE_VERTEX_BUFFER_BIT, &vb);
		for (int v = 0; v < 6; v++) {
			float *o = vp + v * 8;
			o[0] = xy[v][0], o[1] = xy[v][1], o[2] = 0.0f, o[3] = 1.0f;
			for (int c = 0; c < 4; c++)
				o[4 + c] = vcol[c];
		}
	}
	tp = make_buffer(16, VK_BUFFER_USAGE_TRANSFER_SRC_BIT, &tb);
	memcpy(tp, texel, 16);
	rp = make_buffer((VkDeviceSize)w * h * 4, VK_BUFFER_USAGE_TRANSFER_DST_BIT, &rb);
	xp = make_buffer(16, VK_BUFFER_USAGE_TRANSFER_DST_BIT, &xb);
	memset(xp, 0xEE, 16);
	memset(rp, 0xEE, (size_t)w * h * 4);
	target = make_image(w, h, VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT, direct);
	if (direct) {
		VkImageSubresource sub = { VK_IMAGE_ASPECT_COLOR_BIT, 0, 0 };
		VkSubresourceLayout lay;
		vkGetImageSubresourceLayout(dev, target, &sub, &lay);
		row = lay.rowPitch;
		memset(image_map, 0xEE, (size_t)(row * h));
		printf("direct: the target linear, %llu bytes a row\n", (unsigned long long)row);
	}
	tex = make_image(2, 2, VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT, 0);
	tv = make_view(target);
	xv = make_view(tex);
	CHECK(vkCreateSampler(dev, &sci, NULL, &smp));
	CHECK(vkCreateDescriptorSetLayout(dev, &dli, NULL, &dl));
	CHECK(vkCreatePipelineLayout(dev, &pli, NULL, &pl));
	if (direct)
		ad.finalLayout = VK_IMAGE_LAYOUT_GENERAL;
	if (zblend) {
		ads[0] = ad;
		ads[1] = zad;
		rpi.attachmentCount = 2;
		rpi.pAttachments = ads;
		sd.pDepthStencilAttachment = &zr;
		zv = make_depth(w, h);
	}
	CHECK(vkCreateRenderPass(dev, &rpi, NULL, &rp_));
	{
		VkImageView views[2] = { tv, zv };
		VkFramebufferCreateInfo fi = { VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO, NULL, 0, rp_, zblend ? 2u : 1u, views,
					       w, h, 1 };
		CHECK(vkCreateFramebuffer(dev, &fi, NULL, &fb));
	}
	{
		VkPipelineShaderStageCreateInfo st[2] = {
			{ VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO, NULL, 0, VK_SHADER_STAGE_VERTEX_BIT,
			  module(argv[1]), "main", NULL },
			{ VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO, NULL, 0, VK_SHADER_STAGE_FRAGMENT_BIT,
			  module(argv[2]), "main", NULL } };
		VkVertexInputBindingDescription vbd = { 0, 32, VK_VERTEX_INPUT_RATE_VERTEX };
		VkVertexInputAttributeDescription vad[2] = { { 0, 0, VK_FORMAT_R32G32B32A32_SFLOAT, 0 },
							     { 1, 0, VK_FORMAT_R32G32B32A32_SFLOAT, 16 } };
		VkPipelineVertexInputStateCreateInfo vis = { VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO, NULL, 0,
							     1, &vbd, 2, vad };
		VkPipelineInputAssemblyStateCreateInfo ias = { VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO,
							       NULL, 0, VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST, VK_FALSE };
		VkViewport vpt = { 0, 0, (float)w, (float)h, 0, 1 };
		VkRect2D sc = { { 0, 0 }, { w, h } };
		VkPipelineViewportStateCreateInfo vps = { VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO, NULL, 0, 1,
							  &vpt, 1, &sc };
		VkPipelineRasterizationStateCreateInfo rs = { VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO, NULL,
							      0, VK_FALSE, VK_FALSE, VK_POLYGON_MODE_FILL,
							      VK_CULL_MODE_NONE, VK_FRONT_FACE_COUNTER_CLOCKWISE, VK_FALSE,
							      0, 0, 0, 1.0f };
		VkPipelineMultisampleStateCreateInfo ms = { VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO, NULL, 0,
							    VK_SAMPLE_COUNT_1_BIT, VK_FALSE, 0, NULL, VK_FALSE, VK_FALSE };
		VkPipelineColorBlendAttachmentState cba = { VK_FALSE, 0, 0, 0, 0, 0, 0, 0xF };
		VkPipelineDepthStencilStateCreateInfo dss = { VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO, NULL,
							      0, VK_TRUE, VK_TRUE, VK_COMPARE_OP_LESS, VK_FALSE, VK_FALSE,
							      { 0 }, { 0 }, 0.0f, 1.0f };
		VkPipelineColorBlendStateCreateInfo cbs = { VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO, NULL, 0,
							    VK_FALSE, VK_LOGIC_OP_COPY, 1, &cba, { 0, 0, 0, 0 } };
		VkGraphicsPipelineCreateInfo gpi = { VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO, NULL, 0, 2, st, &vis,
						     &ias, NULL, &vps, &rs, &ms, zblend ? &dss : NULL, &cbs, NULL, pl, rp_, 0,
						     VK_NULL_HANDLE, -1 };
		if (zblend) {
			cba.blendEnable = VK_TRUE;
			cba.srcColorBlendFactor = VK_BLEND_FACTOR_SRC_ALPHA;
			cba.dstColorBlendFactor = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
			cba.colorBlendOp = VK_BLEND_OP_ADD;
			cba.srcAlphaBlendFactor = VK_BLEND_FACTOR_ONE;
			cba.dstAlphaBlendFactor = VK_BLEND_FACTOR_ZERO;
			cba.alphaBlendOp = VK_BLEND_OP_ADD;
		}
		CHECK(vkCreateGraphicsPipelines(dev, VK_NULL_HANDLE, 1, &gpi, NULL, &pipe));
	}
	CHECK(vkCreateDescriptorPool(dev, &dpi, NULL, &dp));
	dsi.descriptorPool = dp;
	CHECK(vkAllocateDescriptorSets(dev, &dsi, &ds));
	{
		VkDescriptorImageInfo dii = { smp, xv, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL };
		VkWriteDescriptorSet wds = { VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET, NULL, ds, 0, 0, 1,
					     VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, &dii, NULL, NULL };
		vkUpdateDescriptorSets(dev, 1, &wds, 0, NULL);
	}
	cb = tu_command_buffer(&si);
	CHECK(vkBeginCommandBuffer(cb, &cbi));
	barrier(cb, tex, VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
	vkCmdCopyBufferToImage(cb, tb, tex, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &tcopy);
	/* the texture as the GPU holds it, read back: an upload that failed tells itself apart from a sample that did */
	barrier(cb, tex, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
	vkCmdCopyImageToBuffer(cb, tex, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, xb, 1, &tcopy);
	barrier(cb, tex, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);
	{
		VkRenderPassBeginInfo rbi = { VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO, NULL, rp_, fb, { { 0, 0 }, { w, h } },
					      zblend ? 2u : 0u, clears };
		memset(clears, 0, sizeof clears);
		clears[1].depthStencil.depth = 1.0f;
		vkCmdBeginRenderPass(cb, &rbi, VK_SUBPASS_CONTENTS_INLINE);
	}
	vkCmdBindPipeline(cb, VK_PIPELINE_BIND_POINT_GRAPHICS, pipe);
	vkCmdBindDescriptorSets(cb, VK_PIPELINE_BIND_POINT_GRAPHICS, pl, 0, 1, &ds, 0, NULL);
	vkCmdBindVertexBuffers(cb, 0, 1, &vb, &zero);
	vkCmdDraw(cb, 6, 1, 0, 0);
	vkCmdEndRenderPass(cb);
	if (direct) {
		VkMemoryBarrier hb = { VK_STRUCTURE_TYPE_MEMORY_BARRIER, NULL, VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
				       VK_ACCESS_HOST_READ_BIT };
		vkCmdPipelineBarrier(cb, VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT, VK_PIPELINE_STAGE_HOST_BIT, 0, 1, &hb,
				     0, NULL, 0, NULL);
	} else {
		vkCmdCopyImageToBuffer(cb, target, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, rb, 1, &rcopy);
		vkCmdPipelineBarrier(cb, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_HOST_BIT, 0, 1, &mb, 0, NULL, 0,
				     NULL);
	}
	CHECK(vkEndCommandBuffer(cb));
	CHECK(vkQueueSubmit(queue, 1, &si, VK_NULL_HANDLE));
	CHECK(vkQueueWaitIdle(queue));
	printf("texture as held:");
	for (int i = 0; i < 16; i++)
		printf(" %02x", xp[i]);
	printf("%s\n", memcmp(xp, texel, 16) ? " (not what was uploaded)" : "");
	bad += memcmp(xp, texel, 16) != 0;
	/* each quadrant's centre is its texel times the vertex colour (vuv = xy / 2 + 1/2: the texture's u follows x) */
	if (direct) {
		/* every pixel written: none left at the 0xEE the CPU put there */
		uint32_t unwritten = 0;
		for (uint32_t y = 0; y < h; y++)
			for (uint32_t x = 0; x < w; x++)
				unwritten += *(const uint32_t *)((const uint8_t *)image_map + y * row + x * 4) == 0xEEEEEEEEu;
		printf("direct: %u of %u pixels unwritten\n", unwritten, w * h);
		bad += unwritten != 0;
	}
	for (int q = 0; q < 4; q++) {
		uint32_t x = (q & 1) ? w * 3 / 4 : w / 4, y = (q & 2) ? h * 3 / 4 : h / 4;
		const uint8_t *px = direct ? (const uint8_t *)image_map + y * row + x * 4 : rp + ((size_t)y * w + x) * 4;
		for (int c = 0; c < 4; c++) {
			int want = (int)(vcol[c] * texel[q][c] + 0.5f);
			if (abs(px[c] - want) > 1) {
				printf("quadrant %d (%u, %u) channel %d reads %u, not %d\n", q, x, y, c, px[c], want);
				bad++;
			}
		}
	}
	printf("tudraw: %s (%ux%u)\n", bad ? "FAIL" : "the draw wrote each quadrant's colour", w, h);
	return bad ? 1 : 0;
}
