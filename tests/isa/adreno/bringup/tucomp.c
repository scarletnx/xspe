/* tucomp.c - Mesa's turnip (tuhal.h: its Android HAL module, no system loader) on a phone: a compute dispatch, its
 * storage buffer read back and checked. Run with FD_RD_DUMP=full, turnip writes the dispatch's command stream and
 * the shader's ir3 to /data/local/tmp as .rd files: what the GPU takes for a compute program, decoded on the PC by
 * Mesa's cffdump.
 *   tucomp SPV [LIB [GROUPS]]     SPV tucomp.comp compiled (glslc -o tucomp.spv tucomp.comp), GROUPS of 64 (4)
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "tuhal.h"

F(vkCreateShaderModule); F(vkCreateDescriptorSetLayout); F(vkCreatePipelineLayout); F(vkCreateComputePipelines);
F(vkCreateDescriptorPool); F(vkAllocateDescriptorSets); F(vkUpdateDescriptorSets); F(vkCmdBindPipeline);
F(vkCmdBindDescriptorSets); F(vkCmdDispatch);

/* the file at PATH, its 32-bit words and their count */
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

int main(int argc, char **argv)
{
	uint32_t groups = argc > 3 ? (uint32_t)atoi(argv[3]) : 4, n, i, bad = 0;
	size_t spv_bytes;
	uint32_t *spv, *out;
	VkCommandBuffer cb;
	VkCommandBufferBeginInfo cbi = { VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO, NULL, 0, NULL };
	VkSubmitInfo si;
	VkBuffer ob;
	VkShaderModule sm;
	VkDescriptorSetLayoutBinding lb = { 0, VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, 1, VK_SHADER_STAGE_COMPUTE_BIT, NULL };
	VkDescriptorSetLayoutCreateInfo dli = { VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO, NULL, 0, 1, &lb };
	VkDescriptorSetLayout dl;
	VkPipelineLayoutCreateInfo pli = { VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO, NULL, 0, 1, &dl, 0, NULL };
	VkPipelineLayout pl;
	VkComputePipelineCreateInfo cpi = { VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO, NULL, 0,
					    { VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO, NULL, 0,
					      VK_SHADER_STAGE_COMPUTE_BIT, VK_NULL_HANDLE, "main", NULL },
					    VK_NULL_HANDLE, VK_NULL_HANDLE, -1 };
	VkPipeline pipe;
	VkDescriptorPoolSize ps = { VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, 1 };
	VkDescriptorPoolCreateInfo dpi = { VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO, NULL, 0, 1, 1, &ps };
	VkDescriptorPool dp;
	VkDescriptorSetAllocateInfo dsi = { VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO, NULL, VK_NULL_HANDLE, 1, &dl };
	VkDescriptorSet ds;
	VkDescriptorBufferInfo dbi = { VK_NULL_HANDLE, 0, VK_WHOLE_SIZE };
	VkWriteDescriptorSet wds = { VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET, NULL, VK_NULL_HANDLE, 0, 0, 1,
				     VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, NULL, &dbi, NULL };
	VkMemoryBarrier mb = { VK_STRUCTURE_TYPE_MEMORY_BARRIER, NULL, VK_ACCESS_SHADER_WRITE_BIT, VK_ACCESS_HOST_READ_BIT };
	if (argc < 2) {
		printf("usage: tucomp SPV [LIB [GROUPS]]\n");
		return 2;
	}
	spv = read_spv(argv[1], &spv_bytes);
	n = groups * 64;
	tu_open(argc > 2 ? argv[2] : "./libvulkan_freedreno.so");
	D(vkCreateShaderModule); D(vkCreateDescriptorSetLayout); D(vkCreatePipelineLayout); D(vkCreateComputePipelines);
	D(vkCreateDescriptorPool); D(vkAllocateDescriptorSets); D(vkUpdateDescriptorSets); D(vkCmdBindPipeline);
	D(vkCmdBindDescriptorSets); D(vkCmdDispatch);
	{
		VkShaderModuleCreateInfo smi = { VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO, NULL, 0, spv_bytes, spv };
		CHECK(vkCreateShaderModule(dev, &smi, NULL, &sm));
	}
	CHECK(vkCreateDescriptorSetLayout(dev, &dli, NULL, &dl));
	CHECK(vkCreatePipelineLayout(dev, &pli, NULL, &pl));
	cpi.stage.module = sm;
	cpi.layout = pl;
	CHECK(vkCreateComputePipelines(dev, VK_NULL_HANDLE, 1, &cpi, NULL, &pipe));
	CHECK(vkCreateDescriptorPool(dev, &dpi, NULL, &dp));
	dsi.descriptorPool = dp;
	CHECK(vkAllocateDescriptorSets(dev, &dsi, &ds));
	out = make_buffer((VkDeviceSize)n * 4, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, &ob);
	memset(out, 0xEE, (size_t)n * 4);
	dbi.buffer = ob;
	wds.dstSet = ds;
	vkUpdateDescriptorSets(dev, 1, &wds, 0, NULL);
	cb = tu_command_buffer(&si);
	CHECK(vkBeginCommandBuffer(cb, &cbi));
	vkCmdBindPipeline(cb, VK_PIPELINE_BIND_POINT_COMPUTE, pipe);
	vkCmdBindDescriptorSets(cb, VK_PIPELINE_BIND_POINT_COMPUTE, pl, 0, 1, &ds, 0, NULL);
	vkCmdDispatch(cb, groups, 1, 1);
	vkCmdPipelineBarrier(cb, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_PIPELINE_STAGE_HOST_BIT, 0, 1, &mb, 0, NULL, 0,
			     NULL);
	CHECK(vkEndCommandBuffer(cb));
	CHECK(vkQueueSubmit(queue, 1, &si, VK_NULL_HANDLE));
	CHECK(vkQueueWaitIdle(queue));
	for (i = 0; i < n; i++)
		if (out[i] != i * 3u + 7u) {
			printf("word %u reads %08x, not %08x\n", i, out[i], i * 3u + 7u);
			bad++;
			break;
		}
	printf("tucomp: %s (%u invocations)\n", bad ? "FAIL" : "the dispatch wrote every word", n);
	return bad ? 1 : 0;
}
