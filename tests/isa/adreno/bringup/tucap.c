/* tucap.c - Mesa's turnip (its Android HAL module, dlopened, no system loader) on the F8: a buffer copied into a
 * UBWC-able RGBA8 image and a solid clear of another, both by turnip's 2D engine, read back and checked. Run with
 * FD_RD_DUMP=enable, turnip writes its command streams to /data/local/tmp as .rd files: what the a830 takes for a
 * context's init and a 2D blit into a UBWC target, decoded on the PC by Mesa's cffdump.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#define VK_NO_PROTOTYPES 1
#include <vulkan/vulkan.h>

/* Android's HAL module and Vulkan device (hardware/hardware.h, hardware/hwvulkan.h): only what is used */
struct hw_module_t;
struct hw_device_t {
	uint32_t tag, version;
	struct hw_module_t *module;
	uint64_t reserved[12];
	int (*close)(struct hw_device_t *);
};
struct hw_module_methods_t {
	int (*open)(const struct hw_module_t *, const char *, struct hw_device_t **);
};
struct hw_module_t {
	uint32_t tag;
	uint16_t module_api_version, hal_api_version;
	const char *id, *name, *author;
	struct hw_module_methods_t *methods;
	void *dso;
	uint64_t reserved[32 - 7];
};
struct hwvulkan_device_t {
	struct hw_device_t common;
	PFN_vkEnumerateInstanceExtensionProperties EnumerateInstanceExtensionProperties;
	PFN_vkCreateInstance CreateInstance;
	PFN_vkGetInstanceProcAddr GetInstanceProcAddr;
};

#define CHECK(x)                                                                    \
	do {                                                                        \
		VkResult r_ = (x);                                                  \
		if (r_ != VK_SUCCESS) {                                             \
			printf("%s:%d: %s: VkResult %d\n", __FILE__, __LINE__, #x, r_); \
			exit(2);                                                    \
		}                                                                   \
	} while (0)

static PFN_vkGetInstanceProcAddr gipa;
static VkInstance inst;
static VkPhysicalDevice phys;
static VkDevice dev;
static VkQueue queue;
#define F(name) static PFN_##name name
F(vkEnumeratePhysicalDevices); F(vkGetPhysicalDeviceProperties); F(vkGetPhysicalDeviceQueueFamilyProperties);
F(vkCreateDevice); F(vkGetDeviceQueue); F(vkGetPhysicalDeviceMemoryProperties); F(vkCreateImage);
F(vkGetImageMemoryRequirements); F(vkAllocateMemory); F(vkBindImageMemory); F(vkCreateBuffer);
F(vkGetBufferMemoryRequirements); F(vkBindBufferMemory); F(vkMapMemory); F(vkCreateCommandPool);
F(vkAllocateCommandBuffers); F(vkBeginCommandBuffer); F(vkEndCommandBuffer); F(vkCmdPipelineBarrier);
F(vkCmdCopyBufferToImage); F(vkCmdCopyImageToBuffer); F(vkCmdClearColorImage); F(vkQueueSubmit);
F(vkQueueWaitIdle); F(vkGetDeviceProcAddr);
#define I(name) name = (PFN_##name)gipa(inst, #name)

static uint32_t mem_type(uint32_t bits, VkMemoryPropertyFlags want)
{
	VkPhysicalDeviceMemoryProperties mp;
	uint32_t i;
	vkGetPhysicalDeviceMemoryProperties(phys, &mp);
	for (i = 0; i < mp.memoryTypeCount; i++)
		if ((bits & (1u << i)) && (mp.memoryTypes[i].propertyFlags & want) == want)
			return i;
	printf("no memory type in %08x with %08x\n", bits, want);
	exit(2);
}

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

static void *make_buffer(VkDeviceSize size, VkBuffer *b)
{
	VkBufferCreateInfo bi = { VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO, NULL, 0, size,
				  VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
				  VK_SHARING_MODE_EXCLUSIVE, 0, NULL };
	VkMemoryRequirements r;
	VkMemoryAllocateInfo ai = { VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO, NULL, 0, 0 };
	VkDeviceMemory m;
	void *p;
	CHECK(vkCreateBuffer(dev, &bi, NULL, b));
	vkGetBufferMemoryRequirements(dev, *b, &r);
	ai.allocationSize = r.size;
	ai.memoryTypeIndex = mem_type(r.memoryTypeBits,
				      VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
	CHECK(vkAllocateMemory(dev, &ai, NULL, &m));
	CHECK(vkBindBufferMemory(dev, *b, m, 0));
	CHECK(vkMapMemory(dev, m, 0, size, 0, &p));
	return p;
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
	const char *lib = argc > 1 ? argv[1] : "./libvulkan_freedreno.so";
	uint32_t w = 256, h = 64, n = 1, nq = 0, i, bad = 0;
	void *so = dlopen(lib, RTLD_NOW | RTLD_LOCAL);
	struct hw_module_t *mod;
	struct hwvulkan_device_t *hv = NULL;
	VkApplicationInfo app = { VK_STRUCTURE_TYPE_APPLICATION_INFO, NULL, "tucap", 1, NULL, 0, VK_API_VERSION_1_1 };
	VkInstanceCreateInfo ici = { VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO, NULL, 0, &app, 0, NULL, 0, NULL };
	VkQueueFamilyProperties qp[8];
	float prio = 1.0f;
	VkDeviceQueueCreateInfo dq = { VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO, NULL, 0, 0, 1, &prio };
	VkDeviceCreateInfo dci = { VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO, NULL, 0, 1, &dq, 0, NULL, 0, NULL, NULL };
	VkCommandPoolCreateInfo pci = { VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO, NULL, 0, 0 };
	VkCommandPool pool;
	VkCommandBuffer cb;
	VkCommandBufferAllocateInfo cai = { VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO, NULL, 0,
					    VK_COMMAND_BUFFER_LEVEL_PRIMARY, 1 };
	VkCommandBufferBeginInfo cbi = { VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO, NULL, 0, NULL };
	VkSubmitInfo si = { VK_STRUCTURE_TYPE_SUBMIT_INFO, NULL, 0, NULL, NULL, 1, NULL, 0, NULL };
	VkPhysicalDeviceProperties pp;
	VkBuffer sb, rb, cb2;
	uint8_t *sp, *rp, *cp;
	VkImage copied, cleared;
	VkBufferImageCopy bic = { 0, 0, 0, { VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1 }, { 0, 0, 0 }, { 0, 0, 1 } };
	VkClearColorValue cc = { .float32 = { 1.0f, 0.5f, 0.25f, 1.0f } };
	VkImageSubresourceRange all = { VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1 };
	size_t bytes;
	if (argc > 3) {
		w = (uint32_t)atoi(argv[2]);
		h = (uint32_t)atoi(argv[3]);
	}
	bytes = (size_t)w * h * 4;
	bic.imageExtent.width = w;
	bic.imageExtent.height = h;
	if (!so) {
		printf("dlopen %s: %s\n", lib, dlerror());
		return 2;
	}
	mod = (struct hw_module_t *)dlsym(so, "HMI");
	if (!mod || mod->methods->open(mod, "vk0", (struct hw_device_t **)&hv) != 0 || !hv) {
		printf("the HAL module's open failed\n");
		return 2;
	}
	gipa = hv->GetInstanceProcAddr;
	CHECK(hv->CreateInstance(&ici, NULL, &inst));
	I(vkEnumeratePhysicalDevices); I(vkGetPhysicalDeviceProperties); I(vkGetPhysicalDeviceQueueFamilyProperties);
	I(vkCreateDevice); I(vkGetDeviceProcAddr); I(vkGetPhysicalDeviceMemoryProperties);
	CHECK(vkEnumeratePhysicalDevices(inst, &n, &phys));
	vkGetPhysicalDeviceProperties(phys, &pp);
	printf("turnip: %s, api %u.%u\n", pp.deviceName, VK_VERSION_MAJOR(pp.apiVersion), VK_VERSION_MINOR(pp.apiVersion));
	vkGetPhysicalDeviceQueueFamilyProperties(phys, &nq, NULL);
	if (nq > 8)
		nq = 8;
	vkGetPhysicalDeviceQueueFamilyProperties(phys, &nq, qp);
	for (i = 0; i < nq && !(qp[i].queueFlags & VK_QUEUE_GRAPHICS_BIT); i++)
		;
	dq.queueFamilyIndex = i;
	pci.queueFamilyIndex = i;
	CHECK(vkCreateDevice(phys, &dci, NULL, &dev));
#define D(name) name = (PFN_##name)vkGetDeviceProcAddr(dev, #name)
	D(vkGetDeviceQueue); D(vkCreateImage); D(vkGetImageMemoryRequirements); D(vkAllocateMemory);
	D(vkBindImageMemory); D(vkCreateBuffer); D(vkGetBufferMemoryRequirements); D(vkBindBufferMemory); D(vkMapMemory);
	D(vkCreateCommandPool); D(vkAllocateCommandBuffers); D(vkBeginCommandBuffer); D(vkEndCommandBuffer);
	D(vkCmdPipelineBarrier); D(vkCmdCopyBufferToImage); D(vkCmdCopyImageToBuffer); D(vkCmdClearColorImage);
	D(vkQueueSubmit); D(vkQueueWaitIdle);
	vkGetDeviceQueue(dev, i, 0, &queue);
	CHECK(vkCreateCommandPool(dev, &pci, NULL, &pool));
	cai.commandPool = pool;
	CHECK(vkAllocateCommandBuffers(dev, &cai, &cb));
	si.pCommandBuffers = &cb;
	copied = make_image(w, h);
	cleared = make_image(w, h);
	sp = make_buffer(bytes, &sb);
	rp = make_buffer(bytes, &rb);
	cp = make_buffer(bytes, &cb2);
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
