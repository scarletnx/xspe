/* kgslblit.c - a prototype of the raw present writer on the F8: a linear frame copied into an AHB by the a830's 2D
 * engine through KGSL, with no Vulkan driver: the stream is the one turnip sends for vkCmdCopyBufferToImage on this
 * GPU (tucap.c's capture), its addresses ours. present.lisp is the writer this prototype became. The AHB is UBWC (android_sc's usage + VENDOR_0, the
 * flag plane and the colour plane where ubwc.lisp puts them) or linear (android_sc's usage). Then Qualcomm's own
 * Vulkan imports the AHB and reads it back (decompressing it): the bytes must be the frame's.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * argv: W H mode (ubwc or linear) [init: min or full]
 */
#define VK_USE_PLATFORM_ANDROID_KHR 1
#include <android/hardware_buffer.h>
#include <errno.h>
#include <fcntl.h>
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
#include "msm_kgsl.h"

static uint32_t align(uint32_t v, uint32_t a) { return (v + a - 1) / a * a; }

/* ---- the stream ---- */
static uint32_t *cs;
static uint32_t ncs;
static uint32_t odd(uint32_t v) { return (__builtin_popcount(v) & 1) ^ 1; }
static void pkt4(uint32_t reg, uint32_t n)
{
	cs[ncs++] = 0x40000000u | odd(reg) << 27 | (reg & 0x3FFFF) << 8 | odd(n) << 7 | (n & 0x7F);
}
static void pkt7(uint32_t op, uint32_t n)
{
	cs[ncs++] = 0x70000000u | odd(op) << 23 | (op & 0x7F) << 16 | odd(n) << 15 | (n & 0x3FFF);
}
static void reg(uint32_t r, uint32_t v) { pkt4(r, 1); cs[ncs++] = v; }
static void ev(uint32_t e) { pkt7(0x46, 1); cs[ncs++] = e; }      /* CP_EVENT_WRITE7: EV_DST_RAM, USER_32B */
static void wfi(void) { pkt7(0x26, 0); }                          /* CP_WAIT_FOR_IDLE */

/* ---- KGSL ---- */
static int kfd;
static uint32_t ctx;
struct bo {
	uint32_t id;
	uint64_t va, size;
	void *map;
};
static void die(const char *what) { printf("%s: %s (errno %d)\n", what, strerror(errno), errno); exit(2); }

static struct bo alloc_bo(uint64_t size)
{
	struct kgsl_gpumem_alloc_id a = { 0 };
	struct bo b;
	a.size = size;
	a.flags = KGSL_CACHEMODE_WRITECOMBINE << KGSL_CACHEMODE_SHIFT;
	if (ioctl(kfd, IOCTL_KGSL_GPUMEM_ALLOC_ID, &a) != 0)
		die("IOCTL_KGSL_GPUMEM_ALLOC_ID");
	b.id = a.id;
	b.va = a.gpuaddr;
	b.size = a.mmapsize;
	b.map = mmap(NULL, a.mmapsize, PROT_READ | PROT_WRITE, MAP_SHARED, kfd, (off_t)a.id << 12);
	if (b.map == MAP_FAILED)
		die("mmap of a GPU allocation");
	return b;
}

static struct bo import_dmabuf(int fd)
{
	struct kgsl_gpuobj_import_dma_buf d = { fd };
	struct kgsl_gpuobj_import im = { 0 };
	struct kgsl_gpuobj_info inf = { 0 };
	struct bo b = { 0 };
	im.priv = (uint64_t)(uintptr_t)&d;
	im.priv_len = sizeof d;
	im.type = KGSL_USER_MEM_TYPE_DMABUF;
	im.flags = KGSL_CACHEMODE_WRITECOMBINE << KGSL_CACHEMODE_SHIFT;
	if (ioctl(kfd, IOCTL_KGSL_GPUOBJ_IMPORT, &im) != 0)
		die("IOCTL_KGSL_GPUOBJ_IMPORT");
	inf.id = im.id;
	if (ioctl(kfd, IOCTL_KGSL_GPUOBJ_INFO, &inf) != 0)
		die("IOCTL_KGSL_GPUOBJ_INFO");
	b.id = im.id;
	b.va = inf.gpuaddr;
	b.size = inf.size;
	return b;
}

static void submit_and_wait(struct bo *cmd)
{
	struct kgsl_command_object o = { 0 };
	struct kgsl_gpu_command c = { 0 };
	struct kgsl_device_waittimestamp_ctxtid w = { 0 };
	o.gpuaddr = cmd->va;
	o.size = ncs * 4u;
	o.flags = KGSL_CMDLIST_IB;
	o.id = cmd->id;
	c.cmdlist = (uint64_t)(uintptr_t)&o;
	c.cmdsize = sizeof o;
	c.numcmds = 1;
	c.context_id = ctx;
	if (ioctl(kfd, IOCTL_KGSL_GPU_COMMAND, &c) != 0)
		die("IOCTL_KGSL_GPU_COMMAND");
	w.context_id = ctx;
	w.timestamp = c.timestamp;
	w.timeout = 2000;
	if (ioctl(kfd, IOCTL_KGSL_DEVICE_WAITTIMESTAMP_CTXTID, &w) != 0)
		die("IOCTL_KGSL_DEVICE_WAITTIMESTAMP_CTXTID (2 s)");
	printf("kgsl: submitted %u dwords, timestamp %u retired\n", ncs, c.timestamp);
}

/* ---- the AHB ---- */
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
	VkApplicationInfo app = { VK_STRUCTURE_TYPE_APPLICATION_INFO, NULL, "kgslblit", 1, NULL, 0, VK_API_VERSION_1_1 };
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
	uint32_t w = argc > 2 ? (uint32_t)atoi(argv[1]) : 256, h = argc > 2 ? (uint32_t)atoi(argv[2]) : 64;
	int ubwc = argc > 3 ? strcmp(argv[3], "linear") != 0 : 1, full = argc > 4 && strcmp(argv[4], "full") == 0;
	AHardwareBuffer_Desc d;
	AHardwareBuffer *ahb = NULL;
	struct kgsl_drawctxt_create dc = { 0 };
	struct bo cmd, src, dst;
	uint32_t src_pitch = align(w * 4, 64), fsize = 0, fpitch = 0, dpitch, i, bad = 0;
	uint64_t color;
	uint8_t *back;
	size_t bytes = (size_t)w * h * 4;
	int fd;
	memset(&d, 0, sizeof d);
	d.width = w;
	d.height = h;
	d.layers = 1;
	d.format = AHARDWAREBUFFER_FORMAT_R8G8B8A8_UNORM;
	d.usage = AHARDWAREBUFFER_USAGE_GPU_COLOR_OUTPUT | AHARDWAREBUFFER_USAGE_GPU_SAMPLED_IMAGE |
		  AHARDWAREBUFFER_USAGE_COMPOSER_OVERLAY | (ubwc ? AHARDWAREBUFFER_USAGE_VENDOR_0 : 0);
	if (AHardwareBuffer_allocate(&d, &ahb) != 0)
		die("AHardwareBuffer_allocate");
	AHardwareBuffer_describe(ahb, &d);
	fd = dmabuf_of(ahb);
	kfd = open("/dev/kgsl-3d0", O_RDWR);
	if (kfd < 0)
		die("open /dev/kgsl-3d0");
	dc.flags = KGSL_CONTEXT_SAVE_GMEM | KGSL_CONTEXT_NO_GMEM_ALLOC | KGSL_CONTEXT_PREAMBLE;
	if (ioctl(kfd, IOCTL_KGSL_DRAWCTXT_CREATE, &dc) != 0)
		die("IOCTL_KGSL_DRAWCTXT_CREATE");
	ctx = dc.drawctxt_id;
	cmd = alloc_bo(16384);
	src = alloc_bo((uint64_t)src_pitch * h);
	dst = import_dmabuf(fd);
	srand(12345);
	for (i = 0; i < h; i++) {
		uint32_t x;
		for (x = 0; x < w * 4; x++)
			((uint8_t *)src.map)[(size_t)i * src_pitch + x] = (uint8_t)(rand() >> 7);
	}
	if (ubwc) {
		fpitch = align((w + 15) / 16, 64);
		fsize = align(fpitch * align((h + 3) / 4, 16), 4096);
		dpitch = align(w * 4, 256);
	} else
		dpitch = d.stride * 4;
	printf("ahb %ux%u %s: %llu bytes at %llx, stride %u px; colour at +%u, pitch %u; flags pitch %u\n", w, h,
	       ubwc ? "UBWC" : "linear", (unsigned long long)dst.size, (unsigned long long)dst.va, d.stride, fsize,
	       dpitch, fpitch);
	cs = cmd.map;
	ncs = 0;
	/* the context: turnip's tu_init_hw as the a830 took it (tucap-seq.txt), the part a 2D blit uses */
	pkt7(0x17, 1); cs[ncs++] = 3;                 /* CP_THREAD_CONTROL: both */
	ev(0x19); ev(0x18); ev(0x28); ev(0x33);       /* CCU invalidate colour, depth; LRZ cache; CACHE_INVALIDATE7 */
	wfi();
	reg(0xab1f, 0x3f);                            /* SP_UPDATE_CNTL */
	wfi();
	if (full) {
		reg(0x8818, 0); reg(0x8819, 0); reg(0x881a, 0); reg(0x881b, 0); reg(0x881c, 0); reg(0x881d, 0);
		reg(0x881e, 0); reg(0x8899, 0); reg(0x88f1, 1); reg(0xab01, 0); reg(0xab02, 0); reg(0xab23, 0);
		reg(0xb182, 4); reg(0xb183, 0); reg(0x980b, 0x00800280); reg(0x9b00, 0x3f00); reg(0xae0f, 0x3f);
		reg(0xab09, 0); reg(0xb182, 0); reg(0xa9a8, 0); reg(0xab00, 5); reg(0xa009, 3); reg(0x8811, 0x10);
		reg(0x8213, 2); reg(0x9310, 0); reg(0x9312, 0); reg(0x9305, 1); reg(0xb183, 0); reg(0x8234, 0);
		reg(0xb309, 0x10a2); reg(0xa9cb, 0xfc); reg(0xa007, 0); reg(0x8864, 0); reg(0xaa0c, 0);
		reg(0x9313, 0); reg(0x8c34, 0);
	}
	reg(0x88e5, 0x087009f0);                      /* RB_CCU_CACHE_CNTL: sysmem, colour and depth full */
	/* the blit: turnip's r2d copy of a buffer into an image */
	ev(0x21); ev(0x20); ev(0x19); ev(0x18); ev(0x31); ev(0x33);
	reg(0xa9c0, 1); reg(0xab08, 1);               /* SP_CS/GFX_BINDLESS_INVALIDATE */
	pkt7(0x12, 0); wfi(); pkt7(0x13, 0);          /* CP_WAIT_MEM_WRITES, CP_WAIT_FOR_IDLE, CP_WAIT_FOR_ME */
	reg(0x8c01, 0);                               /* RB_A2D_PIXEL_CNTL */
	reg(0x8c00, 0x00f03000);                      /* RB_A2D_BLT_CNTL: mask f, FMT6_8_8_8_8_UNORM */
	reg(0x8500, 0x00f03000);                      /* GRAS_A2D_BLT_CNTL */
	reg(0xb2d2, 0x20000000);                      /* TPL1_A2D_BLT_CNTL: TEX_2D */
	reg(0xa9bf, 0x0000f180);                      /* SP_A2D_OUTPUT_INFO */
	color = dst.va + fsize;
	pkt4(0x8c17, 4);                              /* RB_A2D_DEST_BUFFER_INFO, BASE, PITCH */
	cs[ncs++] = ubwc ? 0x00001330 : 0x00000030;   /* TILE6_3 + FLAGS, or linear */
	cs[ncs++] = (uint32_t)color;
	cs[ncs++] = (uint32_t)(color >> 32);
	cs[ncs++] = dpitch >> 6;
	if (ubwc) {
		pkt4(0x8c20, 3);                      /* RB_A2D_DEST_FLAG_BUFFER_BASE, PITCH */
		cs[ncs++] = (uint32_t)dst.va;
		cs[ncs++] = (uint32_t)(dst.va >> 32);
		cs[ncs++] = (fpitch >> 6) | (fsize >> 9) << 11;   /* the array pitch: the plane's dwords, in 128s */
	}
	reg(0xb2d2, 0xa0000000);                      /* TPL1_A2D_BLT_CNTL: IMG_BUFFER */
	pkt4(0xb2c0, 5);                              /* TPL1_A2D_SRC_TEXTURE_INFO, SIZE, BASE, PITCH */
	cs[ncs++] = 0x00500030;
	cs[ncs++] = w | h << 15;
	cs[ncs++] = (uint32_t)src.va;
	cs[ncs++] = (uint32_t)(src.va >> 32);
	cs[ncs++] = src_pitch << 3;
	pkt4(0x8505, 2);                              /* GRAS_A2D_DEST_TL, BR */
	cs[ncs++] = 0;
	cs[ncs++] = (w - 1) | (h - 1) << 16;
	pkt4(0x8501, 4);                              /* GRAS_A2D_SRC_XMIN, XMAX, YMIN, YMAX */
	cs[ncs++] = 0;
	cs[ncs++] = (w - 1) << 8;
	cs[ncs++] = 0;
	cs[ncs++] = (h - 1) << 8;
	pkt7(0x2c, 1); cs[ncs++] = 3;                 /* CP_BLIT: BLIT_OP_SCALE */
	ev(0x21); ev(0x20); ev(0x19); ev(0x18); ev(0x31); ev(0x33);
	pkt7(0x12, 0); wfi(); pkt7(0x13, 0);
	submit_and_wait(&cmd);
	back = malloc(bytes);
	vk_read_back(ahb, w, h, back);
	for (i = 0; i < h && !bad; i++)
		if (memcmp(back + (size_t)i * w * 4, (uint8_t *)src.map + (size_t)i * src_pitch, (size_t)w * 4) != 0) {
			uint32_t x;
			for (x = 0; x < w * 4 && back[(size_t)i * w * 4 + x] == ((uint8_t *)src.map)[(size_t)i * src_pitch + x];
			     x++)
				;
			printf("row %u differs first at byte %u: %02x, not %02x\n", i, x, back[(size_t)i * w * 4 + x],
			       ((uint8_t *)src.map)[(size_t)i * src_pitch + x]);
			bad = 1;
		}
	printf("kgslblit %ux%u %s: %s\n", w, h, ubwc ? "UBWC" : "linear",
	       bad ? "FAIL" : "Vulkan reads back the frame the 2D engine wrote");
	return bad;
}
