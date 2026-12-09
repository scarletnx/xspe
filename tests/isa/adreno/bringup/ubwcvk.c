/* ubwcvk.c - where Qualcomm's own Vulkan driver puts a UBWC buffer's planes, against the layout ubwc.lisp computes.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A device run. For a UBWC AHB (android_sc's usage + VENDOR_0) and a linear one (android_sc's usage) of W x H RGBA8:
 * the AHB imported as a VkImage, random bytes copied into it (incompressible: the colour plane is written whole),
 * read back through Vulkan (the driver decompresses: the bytes must be the ones written), then the dma-buf mapped
 * raw and each region of the layout counted: the flag plane [0, flag bytes used), its padding up to flag_size, the
 * colour plane [flag_size, flag_size + pitch * rows), and the tail after it. Then the same with one solid colour
 * (compressible: the flags change, the colour plane may stay mostly unwritten).
 *
 * $NDK/toolchains/llvm/prebuilt/linux-x86_64/bin/aarch64-linux-android30-clang -std=c99 -O2 -Wall -Wextra \
 *     ubwcvk.c -landroid -lvulkan -o ubwcvk
 */
#define VK_USE_PLATFORM_ANDROID_KHR 1
#include <android/hardware_buffer.h>
#include <linux/dma-buf.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/uio.h>
#include <unistd.h>
#include <vulkan/vulkan.h>

#define CHECK(x)                                                                    \
	do {                                                                        \
		VkResult r_ = (x);                                                  \
		if (r_ != VK_SUCCESS) {                                             \
			printf("%s:%d: %s: VkResult %d\n", __FILE__, __LINE__, #x, r_); \
			exit(2);                                                    \
		}                                                                   \
	} while (0)

static uint32_t align(uint32_t v, uint32_t a) { return (v + a - 1) / a * a; }

static VkInstance inst;
static VkPhysicalDevice phys;
static VkDevice dev;
static VkQueue queue;
static uint32_t qfam;
static VkCommandPool pool;
static PFN_vkGetAndroidHardwareBufferPropertiesANDROID get_props;

static int dmabuf_of(AHardwareBuffer *b)
{
	int sv[2], fd = -1;
	uint32_t words[64];
	union {
		struct cmsghdr h;
		char c[CMSG_SPACE(sizeof(int) * 8)];
	} u;
	struct iovec io = { words, sizeof words };
	struct msghdr m;
	if (socketpair(AF_UNIX, SOCK_SEQPACKET, 0, sv) != 0)
		return -1;
	if (AHardwareBuffer_sendHandleToUnixSocket(b, sv[0]) == 0) {
		memset(&m, 0, sizeof m);
		m.msg_iov = &io;
		m.msg_iovlen = 1;
		m.msg_control = u.c;
		m.msg_controllen = sizeof u.c;
		if (recvmsg(sv[1], &m, 0) > 0) {
			struct cmsghdr *c = CMSG_FIRSTHDR(&m);
			if (c && c->cmsg_type == SCM_RIGHTS) {
				int k, n = (int)((c->cmsg_len - CMSG_LEN(0)) / sizeof(int)), *fds = (int *)CMSG_DATA(c);
				fd = n > 0 ? fds[0] : -1;
				for (k = 1; k < n; k++)
					close(fds[k]);
			}
		}
	}
	close(sv[0]);
	close(sv[1]);
	return fd;
}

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

static void vk_init(void)
{
	const char *dev_ext[] = { "VK_ANDROID_external_memory_android_hardware_buffer", "VK_EXT_queue_family_foreign",
				  "VK_KHR_external_memory", "VK_KHR_sampler_ycbcr_conversion",
				  "VK_KHR_dedicated_allocation", "VK_KHR_get_memory_requirements2" };
	VkApplicationInfo app = { VK_STRUCTURE_TYPE_APPLICATION_INFO, NULL, "ubwcvk", 1, NULL, 0, VK_API_VERSION_1_1 };
	VkInstanceCreateInfo ici = { VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO, NULL, 0, &app, 0, NULL, 0, NULL };
	uint32_t n = 1, nq = 0, i;
	VkQueueFamilyProperties qp[16];
	float prio = 1.0f;
	VkDeviceQueueCreateInfo dq = { VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO, NULL, 0, 0, 1, &prio };
	VkDeviceCreateInfo dci = { VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO, NULL, 0, 1, &dq, 0, NULL, 6, dev_ext, NULL };
	VkCommandPoolCreateInfo pci = { VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO, NULL,
					VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT, 0 };
	VkPhysicalDeviceProperties pp;
	CHECK(vkCreateInstance(&ici, NULL, &inst));
	CHECK(vkEnumeratePhysicalDevices(inst, &n, &phys));
	vkGetPhysicalDeviceProperties(phys, &pp);
	printf("vulkan: %s, driver %08x, api %u.%u\n", pp.deviceName, pp.driverVersion, VK_VERSION_MAJOR(pp.apiVersion),
	       VK_VERSION_MINOR(pp.apiVersion));
	vkGetPhysicalDeviceQueueFamilyProperties(phys, &nq, NULL);
	if (nq > 16)
		nq = 16;
	vkGetPhysicalDeviceQueueFamilyProperties(phys, &nq, qp);
	for (i = 0; i < nq && !(qp[i].queueFlags & VK_QUEUE_GRAPHICS_BIT); i++)
		;
	qfam = i;
	dq.queueFamilyIndex = qfam;
	CHECK(vkCreateDevice(phys, &dci, NULL, &dev));
	vkGetDeviceQueue(dev, qfam, 0, &queue);
	pci.queueFamilyIndex = qfam;
	CHECK(vkCreateCommandPool(dev, &pci, NULL, &pool));
	get_props = (PFN_vkGetAndroidHardwareBufferPropertiesANDROID)vkGetDeviceProcAddr(
		dev, "vkGetAndroidHardwareBufferPropertiesANDROID");
}

static void make_buffer(VkDeviceSize size, VkBufferUsageFlags usage, VkBuffer *b, VkDeviceMemory *m, void **p)
{
	VkBufferCreateInfo bi = { VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO, NULL, 0, size, usage, VK_SHARING_MODE_EXCLUSIVE,
				  0, NULL };
	VkMemoryRequirements r;
	VkMemoryAllocateInfo ai = { VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO, NULL, 0, 0 };
	CHECK(vkCreateBuffer(dev, &bi, NULL, b));
	vkGetBufferMemoryRequirements(dev, *b, &r);
	ai.allocationSize = r.size;
	ai.memoryTypeIndex = mem_type(r.memoryTypeBits,
				      VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
	CHECK(vkAllocateMemory(dev, &ai, NULL, m));
	CHECK(vkBindBufferMemory(dev, *b, *m, 0));
	CHECK(vkMapMemory(dev, *m, 0, size, 0, p));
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

/* bytes of [lo, hi) of P that are not 0 */
static size_t nonzero(const uint8_t *p, size_t lo, size_t hi)
{
	size_t n = 0, i;
	for (i = lo; i < hi; i++)
		n += p[i] != 0;
	return n;
}

/* the AHB of USAGE, W x H, written with PATTERN (0 random, else one colour): 0 when all said is as the layout
   says */
static int run(const char *name, uint64_t usage, uint32_t w, uint32_t h, uint32_t pattern)
{
	AHardwareBuffer_Desc d;
	AHardwareBuffer *ahb = NULL;
	VkAndroidHardwareBufferFormatPropertiesANDROID fp = {
		.sType = VK_STRUCTURE_TYPE_ANDROID_HARDWARE_BUFFER_FORMAT_PROPERTIES_ANDROID };
	VkAndroidHardwareBufferPropertiesANDROID hp = { .sType = VK_STRUCTURE_TYPE_ANDROID_HARDWARE_BUFFER_PROPERTIES_ANDROID,
							.pNext = &fp };
	VkExternalMemoryImageCreateInfo emi = { VK_STRUCTURE_TYPE_EXTERNAL_MEMORY_IMAGE_CREATE_INFO, NULL,
						VK_EXTERNAL_MEMORY_HANDLE_TYPE_ANDROID_HARDWARE_BUFFER_BIT_ANDROID };
	VkImageCreateInfo ii = { VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO, &emi, 0, VK_IMAGE_TYPE_2D,
				 VK_FORMAT_R8G8B8A8_UNORM, { w, h, 1 }, 1, 1, VK_SAMPLE_COUNT_1_BIT,
				 VK_IMAGE_TILING_OPTIMAL,
				 VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
					 VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
				 VK_SHARING_MODE_EXCLUSIVE, 0, NULL, VK_IMAGE_LAYOUT_UNDEFINED };
	VkImportAndroidHardwareBufferInfoANDROID imp = { .sType = VK_STRUCTURE_TYPE_IMPORT_ANDROID_HARDWARE_BUFFER_INFO_ANDROID };
	VkMemoryDedicatedAllocateInfo ded = { .sType = VK_STRUCTURE_TYPE_MEMORY_DEDICATED_ALLOCATE_INFO, .pNext = &imp };
	VkMemoryAllocateInfo ai = { VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO, &ded, 0, 0 };
	VkImage img;
	VkDeviceMemory mem, sm, rm;
	VkBuffer sb, rb;
	void *sp, *rp;
	VkCommandBuffer cb;
	VkCommandBufferAllocateInfo cai = { VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO, NULL, pool,
					    VK_COMMAND_BUFFER_LEVEL_PRIMARY, 1 };
	VkCommandBufferBeginInfo cbi = { VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO, NULL,
					 VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT, NULL };
	VkSubmitInfo si = { VK_STRUCTURE_TYPE_SUBMIT_INFO, NULL, 0, NULL, NULL, 1, &cb, 0, NULL };
	VkBufferImageCopy bic = { 0, 0, 0, { VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1 }, { 0, 0, 0 }, { w, h, 1 } };
	size_t bytes = (size_t)w * h * 4, i;
	uint32_t fpitch = align((w + 15) / 16, 64), frows = align((h + 3) / 4, 16);
	uint32_t fsize = align(fpitch * frows, 4096), pitch = align(w * 4, 256), rows = align(h, 16);
	uint32_t csize = pitch * rows, total = align(fsize + csize, 4096);
	int fd, bad = 0;
	off_t size;
	uint8_t *raw;
	struct dma_buf_sync sync = { DMA_BUF_SYNC_START | DMA_BUF_SYNC_READ };
	memset(&d, 0, sizeof d);
	d.width = w;
	d.height = h;
	d.layers = 1;
	d.format = AHARDWAREBUFFER_FORMAT_R8G8B8A8_UNORM;
	d.usage = usage;
	if (AHardwareBuffer_allocate(&d, &ahb) != 0) {
		printf("%s: allocate refused\n", name);
		return 1;
	}
	AHardwareBuffer_describe(ahb, &d);
	fd = dmabuf_of(ahb);
	size = lseek(fd, 0, SEEK_END);
	CHECK(get_props(dev, ahb, &hp));
	CHECK(vkCreateImage(dev, &ii, NULL, &img));
	imp.buffer = ahb;
	ded.image = img;
	ai.allocationSize = hp.allocationSize;
	ai.memoryTypeIndex = mem_type(hp.memoryTypeBits, 0);
	CHECK(vkAllocateMemory(dev, &ai, NULL, &mem));
	CHECK(vkBindImageMemory(dev, img, mem, 0));
	make_buffer(bytes, VK_BUFFER_USAGE_TRANSFER_SRC_BIT, &sb, &sm, &sp);
	make_buffer(bytes, VK_BUFFER_USAGE_TRANSFER_DST_BIT, &rb, &rm, &rp);
	srand(12345);
	for (i = 0; i < bytes; i++)
		((uint8_t *)sp)[i] = pattern ? (uint8_t)(pattern >> (8 * (i & 3))) : (uint8_t)(rand() >> 7);
	CHECK(vkAllocateCommandBuffers(dev, &cai, &cb));
	CHECK(vkBeginCommandBuffer(cb, &cbi));
	barrier(cb, img, VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
	vkCmdCopyBufferToImage(cb, sb, img, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &bic);
	barrier(cb, img, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
	vkCmdCopyImageToBuffer(cb, img, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, rb, 1, &bic);
	barrier(cb, img, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, VK_IMAGE_LAYOUT_GENERAL);
	CHECK(vkEndCommandBuffer(cb));
	CHECK(vkQueueSubmit(queue, 1, &si, VK_NULL_HANDLE));
	CHECK(vkQueueWaitIdle(queue));
	if (memcmp(sp, rp, bytes) != 0) {
		printf("%s: Vulkan's read back differs from what it wrote\n", name);
		bad++;
	}
	raw = mmap(NULL, (size_t)size, PROT_READ, MAP_SHARED, fd, 0);
	if (raw == MAP_FAILED) {
		printf("%s: the dma-buf's mmap failed\n", name);
		return 1;
	}
	ioctl(fd, DMA_BUF_IOCTL_SYNC, &sync);
	if (usage & AHARDWAREBUFFER_USAGE_VENDOR_0) {
		size_t f_used = (size_t)fpitch * ((h + 3) / 4), c_used = (size_t)pitch * h;
		printf("%s %ux%u %s: %lld bytes (layout %u), stride %u px; nonzero bytes: flags [0, %zu) %zu, flag padding "
		       "[%zu, %u) %zu, colour [%u, %u) %zu of %zu, colour padding [%zu, %u) %zu, tail [%u, %lld) %zu\n",
		       name, w, h, pattern ? "solid" : "random", (long long)size, total, d.stride, f_used,
		       nonzero(raw, 0, f_used), f_used, fsize, nonzero(raw, f_used, fsize), fsize, fsize + csize,
		       nonzero(raw, fsize, fsize + c_used), c_used, fsize + c_used, fsize + csize,
		       nonzero(raw, fsize + c_used, fsize + csize), fsize + csize, (long long)size,
		       nonzero(raw, fsize + csize, (size_t)size));
	} else {
		size_t lp = (size_t)d.stride * 4, used = lp * h;
		printf("%s %ux%u %s: %lld bytes, stride %u px; linear: nonzero rows [0, %zu) %zu of %zu, tail %zu; the first "
		       "row equal to the bytes written: %s\n",
		       name, w, h, pattern ? "solid" : "random", (long long)size, d.stride, used, nonzero(raw, 0, used),
		       used, nonzero(raw, used, (size_t)size), memcmp(raw, sp, (size_t)w * 4) == 0 ? "yes" : "no");
	}
	sync.flags = DMA_BUF_SYNC_END | DMA_BUF_SYNC_READ;
	ioctl(fd, DMA_BUF_IOCTL_SYNC, &sync);
	munmap(raw, (size_t)size);
	close(fd);
	vkDestroyImage(dev, img, NULL);
	vkFreeMemory(dev, mem, NULL);
	vkDestroyBuffer(dev, sb, NULL);
	vkFreeMemory(dev, sm, NULL);
	vkDestroyBuffer(dev, rb, NULL);
	vkFreeMemory(dev, rm, NULL);
	AHardwareBuffer_release(ahb);
	return bad;
}

int main(int argc, char **argv)
{
	const uint64_t sc = AHARDWAREBUFFER_USAGE_GPU_COLOR_OUTPUT | AHARDWAREBUFFER_USAGE_GPU_SAMPLED_IMAGE |
			    AHARDWAREBUFFER_USAGE_COMPOSER_OVERLAY;
	uint32_t w = argc > 2 ? (uint32_t)atoi(argv[1]) : 1280, h = argc > 2 ? (uint32_t)atoi(argv[2]) : 720;
	int bad = 0;
	vk_init();
	bad += run("ubwc", sc | AHARDWAREBUFFER_USAGE_VENDOR_0, w, h, 0);
	bad += run("ubwc", sc | AHARDWAREBUFFER_USAGE_VENDOR_0, w, h, 0xFF2080C0u);
	bad += run("linear", sc, w, h, 0);
	printf("ubwcvk: %s\n", bad ? "FAIL" : "done");
	return bad ? 1 : 0;
}
