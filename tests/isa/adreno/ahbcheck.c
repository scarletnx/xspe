/* ahbcheck.c - the raw present writer's device check: the scanout buffer allocated as android_sc allocates it,
 * presentrun (presentrun.lisp, lowered) started with its dma-buf, then the buffer read back through the phone's own
 * Vulkan driver (it decompresses UBWC) and compared with presentrun's frame (byte X of row Y is (X xor 29 Y) mod 256).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *   ahbcheck PRESENTRUN W H ubwc|linear
 *
 * src/isa/adreno/README.md, "The raw present", gives the commands that build both for a phone and run them.
 */
#define VK_USE_PLATFORM_ANDROID_KHR 1
#include <android/hardware_buffer.h>
#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/uio.h>
#include <sys/wait.h>
#include <unistd.h>
#include <vulkan/vulkan.h>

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

/* ---- Vulkan's read back of the AHB ---- */
#define CHECK(x)                                                                    \
	do {                                                                        \
		VkResult r_ = (x);                                                  \
		if (r_ != VK_SUCCESS) {                                             \
			printf("%s:%d: %s: VkResult %d\n", __FILE__, __LINE__, #x, r_); \
			exit(2);                                                    \
		}                                                                   \
	} while (0)

static int vk_read_back(AHardwareBuffer *ahb, uint32_t w, uint32_t h, uint8_t *out)
{
	const char *ext[] = { "VK_ANDROID_external_memory_android_hardware_buffer", "VK_EXT_queue_family_foreign",
			      "VK_KHR_external_memory", "VK_KHR_sampler_ycbcr_conversion", "VK_KHR_dedicated_allocation",
			      "VK_KHR_get_memory_requirements2" };
	VkApplicationInfo app = { VK_STRUCTURE_TYPE_APPLICATION_INFO, NULL, "ahbcheck", 1, NULL, 0, VK_API_VERSION_1_1 };
	VkInstanceCreateInfo ici = { VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO, NULL, 0, &app, 0, NULL, 0, NULL };
	VkInstance inst;
	VkPhysicalDevice phys;
	VkDevice dev;
	VkQueue q;
	uint32_t n = 1, qf = 0, i;
	float prio = 1.0f;
	VkDeviceQueueCreateInfo dq = { VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO, NULL, 0, 0, 1, &prio };
	VkDeviceCreateInfo dci = { VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO, NULL, 0, 1, &dq, 0, NULL, 6, ext, NULL };
	VkAndroidHardwareBufferFormatPropertiesANDROID fp = {
		.sType = VK_STRUCTURE_TYPE_ANDROID_HARDWARE_BUFFER_FORMAT_PROPERTIES_ANDROID };
	VkAndroidHardwareBufferPropertiesANDROID hp = { .sType = VK_STRUCTURE_TYPE_ANDROID_HARDWARE_BUFFER_PROPERTIES_ANDROID,
							.pNext = &fp };
	VkExternalMemoryImageCreateInfo emi = { VK_STRUCTURE_TYPE_EXTERNAL_MEMORY_IMAGE_CREATE_INFO, NULL,
						VK_EXTERNAL_MEMORY_HANDLE_TYPE_ANDROID_HARDWARE_BUFFER_BIT_ANDROID };
	VkImageCreateInfo ii = { VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO, &emi, 0, VK_IMAGE_TYPE_2D, VK_FORMAT_R8G8B8A8_UNORM,
				 { w, h, 1 }, 1, 1, VK_SAMPLE_COUNT_1_BIT, VK_IMAGE_TILING_OPTIMAL,
				 VK_IMAGE_USAGE_TRANSFER_SRC_BIT | VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT |
					 VK_IMAGE_USAGE_SAMPLED_BIT,
				 VK_SHARING_MODE_EXCLUSIVE, 0, NULL, VK_IMAGE_LAYOUT_UNDEFINED };
	VkImportAndroidHardwareBufferInfoANDROID imp = { VK_STRUCTURE_TYPE_IMPORT_ANDROID_HARDWARE_BUFFER_INFO_ANDROID,
							 NULL, ahb };
	VkMemoryDedicatedAllocateInfo ded = { VK_STRUCTURE_TYPE_MEMORY_DEDICATED_ALLOCATE_INFO, &imp, VK_NULL_HANDLE,
					      VK_NULL_HANDLE };
	VkMemoryAllocateInfo ai = { VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO, &ded, 0, 0 };
	VkImage img;
	VkDeviceMemory mem, bm;
	VkBuffer buf;
	VkBufferCreateInfo bi = { VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO, NULL, 0, (VkDeviceSize)w * h * 4,
				  VK_BUFFER_USAGE_TRANSFER_DST_BIT, VK_SHARING_MODE_EXCLUSIVE, 0, NULL };
	VkMemoryRequirements r;
	VkPhysicalDeviceMemoryProperties mp;
	VkCommandPool pool;
	VkCommandPoolCreateInfo pci = { VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO, NULL, 0, 0 };
	VkCommandBuffer cb;
	VkCommandBufferAllocateInfo cai = { VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO, NULL, 0,
					    VK_COMMAND_BUFFER_LEVEL_PRIMARY, 1 };
	VkCommandBufferBeginInfo cbi = { VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO, NULL, 0, NULL };
	VkSubmitInfo si = { VK_STRUCTURE_TYPE_SUBMIT_INFO, NULL, 0, NULL, NULL, 1, NULL, 0, NULL };
	VkImageMemoryBarrier b = { VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER, NULL, 0, VK_ACCESS_TRANSFER_READ_BIT,
				   VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
				   VK_QUEUE_FAMILY_FOREIGN_EXT, 0, VK_NULL_HANDLE, { VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1 } };
	VkBufferImageCopy bic = { 0, 0, 0, { VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1 }, { 0, 0, 0 }, { w, h, 1 } };
	void *p;
	CHECK(vkCreateInstance(&ici, NULL, &inst));
	CHECK(vkEnumeratePhysicalDevices(inst, &n, &phys));
	CHECK(vkCreateDevice(phys, &dci, NULL, &dev));
	vkGetDeviceQueue(dev, qf, 0, &q);
	CHECK(((PFN_vkGetAndroidHardwareBufferPropertiesANDROID)vkGetDeviceProcAddr(
		dev, "vkGetAndroidHardwareBufferPropertiesANDROID"))(dev, ahb, &hp));
	CHECK(vkCreateImage(dev, &ii, NULL, &img));
	ded.image = img;
	ai.allocationSize = hp.allocationSize;
	vkGetPhysicalDeviceMemoryProperties(phys, &mp);
	for (i = 0; i < mp.memoryTypeCount && !(hp.memoryTypeBits & (1u << i)); i++)
		;
	ai.memoryTypeIndex = i;
	CHECK(vkAllocateMemory(dev, &ai, NULL, &mem));
	CHECK(vkBindImageMemory(dev, img, mem, 0));
	CHECK(vkCreateBuffer(dev, &bi, NULL, &buf));
	vkGetBufferMemoryRequirements(dev, buf, &r);
	for (i = 0; i < mp.memoryTypeCount; i++)
		if ((r.memoryTypeBits & (1u << i)) && (mp.memoryTypes[i].propertyFlags & VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT))
			break;
	ai.pNext = NULL;
	ai.allocationSize = r.size;
	ai.memoryTypeIndex = i;
	CHECK(vkAllocateMemory(dev, &ai, NULL, &bm));
	CHECK(vkBindBufferMemory(dev, buf, bm, 0));
	CHECK(vkCreateCommandPool(dev, &pci, NULL, &pool));
	cai.commandPool = pool;
	CHECK(vkAllocateCommandBuffers(dev, &cai, &cb));
	si.pCommandBuffers = &cb;
	CHECK(vkBeginCommandBuffer(cb, &cbi));
	b.image = img;
	/* the AHB's contents came from outside (a foreign queue): kept, not discarded */
	b.oldLayout = VK_IMAGE_LAYOUT_GENERAL;
	vkCmdPipelineBarrier(cb, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, 0, 0, NULL, 0,
			     NULL, 1, &b);
	vkCmdCopyImageToBuffer(cb, img, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, buf, 1, &bic);
	CHECK(vkEndCommandBuffer(cb));
	CHECK(vkQueueSubmit(q, 1, &si, VK_NULL_HANDLE));
	CHECK(vkQueueWaitIdle(q));
	CHECK(vkMapMemory(dev, bm, 0, (VkDeviceSize)w * h * 4, 0, &p));
	memcpy(out, p, (size_t)w * h * 4);
	return 0;
}

int main(int argc, char **argv)
{
	uint32_t w, h, x, y, bad = 0;
	int ubwc, fd, st = 0;
	AHardwareBuffer_Desc d;
	AHardwareBuffer *ahb = NULL;
	uint8_t *back;
	pid_t pid;
	char a_fd[16], a_w[16], a_h[16], a_layout[4], a_pitch[16];
	if (argc != 5 || (strcmp(argv[4], "ubwc") != 0 && strcmp(argv[4], "linear") != 0)) {
		fprintf(stderr, "usage: ahbcheck PRESENTRUN W H ubwc|linear\n");
		return 2;
	}
	w = (uint32_t)atoi(argv[2]);
	h = (uint32_t)atoi(argv[3]);
	ubwc = strcmp(argv[4], "ubwc") == 0;
	memset(&d, 0, sizeof d);
	d.width = w;
	d.height = h;
	d.layers = 1;
	d.format = AHARDWAREBUFFER_FORMAT_R8G8B8A8_UNORM;
	/* android_sc's usage; VENDOR_0 asks Qualcomm's gralloc for UBWC */
	d.usage = AHARDWAREBUFFER_USAGE_GPU_COLOR_OUTPUT | AHARDWAREBUFFER_USAGE_GPU_SAMPLED_IMAGE |
		  AHARDWAREBUFFER_USAGE_COMPOSER_OVERLAY | (ubwc ? AHARDWAREBUFFER_USAGE_VENDOR_0 : 0);
	if (AHardwareBuffer_allocate(&d, &ahb) != 0) {
		fprintf(stderr, "ahbcheck: AHardwareBuffer_allocate %ux%u refused\n", w, h);
		return 2;
	}
	AHardwareBuffer_describe(ahb, &d);
	fd = dmabuf_of(ahb);
	if (fd < 0) {
		fprintf(stderr, "ahbcheck: the buffer's dma-buf did not come through the socket\n");
		return 2;
	}
	snprintf(a_fd, sizeof a_fd, "%d", fd);
	snprintf(a_w, sizeof a_w, "%u", w);
	snprintf(a_h, sizeof a_h, "%u", h);
	snprintf(a_layout, sizeof a_layout, "%d", ubwc ? 2 : 1);
	snprintf(a_pitch, sizeof a_pitch, "%u", d.stride * 4);
	pid = fork();
	if (pid == 0) {
		execl(argv[1], argv[1], a_fd, a_w, a_h, a_layout, a_pitch, (char *)NULL);
		fprintf(stderr, "ahbcheck: exec %s: %s\n", argv[1], strerror(errno));
		_exit(127);
	}
	if (pid < 0 || waitpid(pid, &st, 0) != pid || !WIFEXITED(st) || WEXITSTATUS(st) != 0) {
		fprintf(stderr, "ahbcheck: %s ended with status %d\n", argv[1], WIFEXITED(st) ? WEXITSTATUS(st) : -1);
		return 1;
	}
	back = malloc((size_t)w * h * 4);
	vk_read_back(ahb, w, h, back);
	for (y = 0; y < h && !bad; y++)
		for (x = 0; x < w * 4; x++)
			if (back[(size_t)y * w * 4 + x] != (uint8_t)(x ^ (29 * y))) {
				printf("ahbcheck: row %u byte %u is %02x, not %02x\n", y, x, back[(size_t)y * w * 4 + x],
				       (uint8_t)(x ^ (29 * y)));
				bad = 1;
				break;
			}
	printf("ahbcheck %ux%u %s: %s\n", w, h, ubwc ? "UBWC" : "linear",
	       bad ? "FAIL" : "Vulkan reads back the frame presentrun's 2D copy wrote");
	return bad ? 1 : 0;
}
