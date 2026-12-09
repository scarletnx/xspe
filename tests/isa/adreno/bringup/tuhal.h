/* tuhal.h - Mesa's turnip opened as Android's Vulkan HAL module (dlopened, its HMI symbol: no system loader), for
 * the bring-up probes (tucap.c, tucomp.c): the instance, the device and its queue, host-visible buffers.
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
static uint32_t queue_family;
#define F(name) static PFN_##name name
F(vkEnumeratePhysicalDevices); F(vkGetPhysicalDeviceProperties); F(vkGetPhysicalDeviceQueueFamilyProperties);
F(vkCreateDevice); F(vkGetDeviceQueue); F(vkGetPhysicalDeviceMemoryProperties); F(vkAllocateMemory);
F(vkCreateBuffer); F(vkGetBufferMemoryRequirements); F(vkBindBufferMemory); F(vkMapMemory);
F(vkCreateCommandPool); F(vkAllocateCommandBuffers); F(vkBeginCommandBuffer); F(vkEndCommandBuffer);
F(vkCmdPipelineBarrier); F(vkQueueSubmit); F(vkQueueWaitIdle); F(vkGetDeviceProcAddr);
#define I(name) name = (PFN_##name)gipa(inst, #name)
#define D(name) name = (PFN_##name)vkGetDeviceProcAddr(dev, #name)

/* turnip from LIB opened, its instance, the first physical device and a device with one queue of the first family
   that does graphics: the common entry points loaded (a probe loads its own with D) */
static void tu_open(const char *lib)
{
	void *so = dlopen(lib, RTLD_NOW | RTLD_LOCAL);
	struct hw_module_t *mod;
	struct hwvulkan_device_t *hv = NULL;
	VkApplicationInfo app = { VK_STRUCTURE_TYPE_APPLICATION_INFO, NULL, "tuhal", 1, NULL, 0, VK_API_VERSION_1_1 };
	VkInstanceCreateInfo ici = { VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO, NULL, 0, &app, 0, NULL, 0, NULL };
	VkQueueFamilyProperties qp[8];
	float prio = 1.0f;
	VkDeviceQueueCreateInfo dq = { VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO, NULL, 0, 0, 1, &prio };
	VkDeviceCreateInfo dci = { VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO, NULL, 0, 1, &dq, 0, NULL, 0, NULL, NULL };
	VkPhysicalDeviceProperties pp;
	uint32_t n = 1, nq = 0, i;
	if (!so) {
		printf("dlopen %s: %s\n", lib, dlerror());
		exit(2);
	}
	mod = (struct hw_module_t *)dlsym(so, "HMI");
	if (!mod || mod->methods->open(mod, "vk0", (struct hw_device_t **)&hv) != 0 || !hv) {
		printf("the HAL module's open failed\n");
		exit(2);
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
	queue_family = i;
	dq.queueFamilyIndex = i;
	CHECK(vkCreateDevice(phys, &dci, NULL, &dev));
	D(vkGetDeviceQueue); D(vkAllocateMemory); D(vkCreateBuffer); D(vkGetBufferMemoryRequirements);
	D(vkBindBufferMemory); D(vkMapMemory); D(vkCreateCommandPool); D(vkAllocateCommandBuffers);
	D(vkBeginCommandBuffer); D(vkEndCommandBuffer); D(vkCmdPipelineBarrier); D(vkQueueSubmit); D(vkQueueWaitIdle);
	vkGetDeviceQueue(dev, i, 0, &queue);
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

/* a host-visible, coherent buffer of SIZE bytes for USAGE, mapped */
static void *make_buffer(VkDeviceSize size, VkBufferUsageFlags usage, VkBuffer *b)
{
	VkBufferCreateInfo bi = { VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO, NULL, 0, size, usage,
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

/* one command buffer of the queue's family, and a submit of it */
static VkCommandBuffer tu_command_buffer(VkSubmitInfo *si)
{
	static VkCommandBuffer cb;
	VkCommandPoolCreateInfo pci = { VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO, NULL, 0, queue_family };
	VkCommandBufferAllocateInfo cai = { VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO, NULL, 0,
					    VK_COMMAND_BUFFER_LEVEL_PRIMARY, 1 };
	VkCommandPool pool;
	CHECK(vkCreateCommandPool(dev, &pci, NULL, &pool));
	cai.commandPool = pool;
	CHECK(vkAllocateCommandBuffers(dev, &cai, &cb));
	*si = (VkSubmitInfo){ VK_STRUCTURE_TYPE_SUBMIT_INFO, NULL, 0, NULL, NULL, 1, &cb, 0, NULL };
	return cb;
}
