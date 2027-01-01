/* gpudevices_test.c - unit tests for ctil --gpu-devices / XSPE_CTIL_GPU_DEVICES allowlist.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Verifies:
 *   1. Zero-DRM PCI pre-discovery skips unlisted GPUs BEFORE open("/dev/dri/renderD*") and BEFORE
 *      dlopen/vkCreateInstance (0 opens, 0 library loads, 0 ctil_gpu_open_attempts).
 *   2. Diagnostic message on 0 matches lists both requested vendor:device ID(s) and seen host PCI ID(s).
 *   3. Per-render-node sysfs filtering skips unlisted renderD nodes without calling open().
 *   4. Vulkan VK_DRIVER_FILES restriction selects only ICD JSONs matching the allowed vendor(s)
 *      (unless VK_DRIVER_FILES/VK_ICD_FILENAMES is already set) and cleans up afterward.
 *   5. Parser accepts empty (all GPUs) and case-insensitive vendor:device lists, and rejects malformed IDs.
 *   6. Real host /sys scan with --gpu-devices 0000:0000 guarantees 0 opens and logs real host PCI IDs.
 */
#define _POSIX_C_SOURCE 200809L
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <unistd.h>

static unsigned drm_opens, drm_ioctls, vk_libs;
static char captured_vk_driver_files[1024];

static int test_open(const char *path, int flags, ...);
static int test_close(int fd);
static int test_ioctl(int fd, unsigned long req, ...);
#ifdef CTIL_HAVE_VULKAN_H
static void *test_dlopen(const char *path, int flags);
#endif
#define open test_open
#define ioctl test_ioctl
#define dlopen test_dlopen
#define close test_close
#include "gpudisp.c"
#undef open
#undef ioctl
#undef dlopen
#undef close

#define FAKE_FD 1001

void ctil_engine_par_for(void (*fn)(void *, uint32_t), void *ctx, uint32_t n)
{
	uint32_t i;
	for (i = 0; i < n; i++)
		fn(ctx, i);
}

static int test_open(const char *path, int flags, ...)
{
	(void)flags;
	drm_opens++;
	if (!strcmp(path, "/dev/dri/renderD128"))
		return FAKE_FD;
	errno = ENOENT;
	return -1;
}

static int test_close(int fd)
{
	return fd == FAKE_FD ? 0 : close(fd);
}

#ifdef CTIL_HAVE_VULKAN_H
static void *test_dlopen(const char *path, int flags)
{
	const char *env_drv = getenv("VK_DRIVER_FILES");
	(void)path;
	(void)flags;
	vk_libs++;
	if (env_drv)
		snprintf(captured_vk_driver_files, sizeof captured_vk_driver_files, "%s", env_drv);
	else
		captured_vk_driver_files[0] = '\0';
	return NULL;
}
#endif

static int test_ioctl(int fd, unsigned long req, ...)
{
	va_list ap;
	void *arg;
	va_start(ap, req);
	arg = va_arg(ap, void *);
	va_end(ap);
	drm_ioctls++;
	errno = EINVAL;
	if (fd != FAKE_FD)
		return -1;
#ifdef CTIL_HAVE_AMDGPU_DRM
	if (req == DRM_IOCTL_VERSION) {
		struct drm_version *v = arg;
		memcpy(v->name, "amdgpu", 6);
		return 0;
	}
	if (req == DRM_IOCTL_AMDGPU_INFO) {
		const struct drm_amdgpu_info *q = arg;
		void *out = (void *)(uintptr_t)q->return_pointer;
		if (q->query == AMDGPU_INFO_DEV_INFO) {
			struct drm_amdgpu_info_device *d = out;
			d->device_id = 0x73df;
			d->family = 143u;
			d->external_rev = 0x32u;
			return 0;
		}
		if (q->query == AMDGPU_INFO_HW_IP_INFO) {
			struct drm_amdgpu_info_hw_ip *h = out;
			h->hw_ip_version_major = 10u;
			h->hw_ip_version_minor = 3u;
			h->available_rings = 0xffu;
			return 0;
		}
		return q->query == AMDGPU_INFO_MEMORY ? 0 : -1;
	}
#else
	(void)arg;
	(void)req;
#endif
	return -1;
}

static int failed;

static void check(const char *tag, const char *what, unsigned got, unsigned want)
{
	if (got == want)
		return;
	printf("FAIL [%s] %s: got %u, want %u\n", tag, what, got, want);
	failed++;
}

static void write_text(const char *path, const char *text)
{
	FILE *f = fopen(path, "w");
	if (!f) {
		printf("FAIL write_text(%s)\n", path);
		failed++;
		return;
	}
	fputs(text, f);
	fclose(f);
}

static void mkdir_p(const char *path)
{
	char tmp[512];
	char *p;
	snprintf(tmp, sizeof tmp, "%s", path);
	for (p = tmp + 1; *p; p++) {
		if (*p == '/') {
			*p = '\0';
			(void)mkdir(tmp, 0700);
			*p = '/';
		}
	}
	(void)mkdir(tmp, 0700);
}

static void capture_discover_stderr(char *errbuf, size_t errcap, uint32_t *slots_out)
{
	struct ctil_gpu_slot slots[CTIL_GPU_SLOTS_MAX];
	int pipefd[2];
	int saved_stderr;
	ssize_t r;
	errbuf[0] = '\0';
	if (pipe(pipefd) != 0) {
		*slots_out = ctil_gpu_discover(slots, CTIL_GPU_SLOTS_MAX);
		return;
	}
	fflush(stderr);
	saved_stderr = dup(STDERR_FILENO);
	dup2(pipefd[1], STDERR_FILENO);
	close(pipefd[1]);
	*slots_out = ctil_gpu_discover(slots, CTIL_GPU_SLOTS_MAX);
	fflush(stderr);
	dup2(saved_stderr, STDERR_FILENO);
	close(saved_stderr);
	r = read(pipefd[0], errbuf, errcap - 1);
	if (r > 0)
		errbuf[r] = '\0';
	close(pipefd[0]);
}

static void test_parser(void)
{
	static const char *const bad_cases[] = {
		"8086", "8086:", ":9bc8", "0x8086:0x9bc8", "808g:9bc8", "8086:9bc8,", ",8086:9bc8", "8086:9bc89",
		"8086:9bc8,bad", " 8086:9bc8"
	};
	char bad[64];
	size_t i;

	check("parse", "empty valid", (unsigned)ctil_gpu_devices("", bad, sizeof bad), 1);
	check("parse", "empty sets n=0", (unsigned)g_gpu_dev_n, 0);
	check("parse", "single valid", (unsigned)ctil_gpu_devices("8086:9bc8", bad, sizeof bad), 1);
	check("parse", "single n=1", (unsigned)g_gpu_dev_n, 1);
	check("parse", "multi uppercase valid", (unsigned)ctil_gpu_devices("8086:9BC8,1002:73df", bad, sizeof bad), 1);
	check("parse", "multi n=2", (unsigned)g_gpu_dev_n, 2);
	check("parse", "dedup valid", (unsigned)ctil_gpu_devices("8086:9bc8,8086:9BC8", bad, sizeof bad), 1);
	check("parse", "dedup n=1", (unsigned)g_gpu_dev_n, 1);

	for (i = 0; i < sizeof(bad_cases) / sizeof(bad_cases[0]); i++) {
		uint32_t prev_n = g_gpu_dev_n;
		bad[0] = '\0';
		check(bad_cases[i], "rejected", (unsigned)ctil_gpu_devices(bad_cases[i], bad, sizeof bad), 0);
		check(bad_cases[i], "previous list kept", (unsigned)g_gpu_dev_n, (unsigned)prev_n);
	}
}

static void test_mock_sysfs_and_icd(void)
{
	char root[] = "/tmp/ctil-gpudevices.XXXXXX";
	char p[512], icd_dir[512], errbuf[1024];
	char bad[64];
	uint32_t n = 0;

	if (!mkdtemp(root)) {
		printf("FAIL mkdtemp\n");
		failed++;
		return;
	}

	/* Mock PCI devices: 8086:9bc8 (GPU), 1002:73df (GPU), 8086:0685 (ISA bridge, class 0x060100 - ignored) */
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:02.0", root);
	mkdir_p(p);
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:02.0/class", root);
	write_text(p, "0x030000\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:02.0/vendor", root);
	write_text(p, "0x8086\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:02.0/device", root);
	write_text(p, "0x9bc8\n");

	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:03:00.0", root);
	mkdir_p(p);
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:03:00.0/class", root);
	write_text(p, "0x030000\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:03:00.0/vendor", root);
	write_text(p, "0x1002\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:03:00.0/device", root);
	write_text(p, "0x73df\n");

	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:1f.0", root);
	mkdir_p(p);
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:1f.0/class", root);
	write_text(p, "0x060100\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:1f.0/vendor", root);
	write_text(p, "0x8086\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:1f.0/device", root);
	write_text(p, "0x0685\n");

	/* Mock render nodes: renderD128 = 1002:73df, renderD129 = 8086:9bc8 */
	snprintf(p, sizeof p, "%s/sys/class/drm/renderD128/device", root);
	mkdir_p(p);
	snprintf(p, sizeof p, "%s/sys/class/drm/renderD128/device/vendor", root);
	write_text(p, "0x1002\n");
	snprintf(p, sizeof p, "%s/sys/class/drm/renderD128/device/device", root);
	write_text(p, "0x73df\n");

	snprintf(p, sizeof p, "%s/sys/class/drm/renderD129/device", root);
	mkdir_p(p);
	snprintf(p, sizeof p, "%s/sys/class/drm/renderD129/device/vendor", root);
	write_text(p, "0x8086\n");
	snprintf(p, sizeof p, "%s/sys/class/drm/renderD129/device/device", root);
	write_text(p, "0x9bc8\n");

	/* Mock Vulkan ICD JSONs */
	snprintf(icd_dir, sizeof icd_dir, "%s/icd.d", root);
	mkdir_p(icd_dir);
	snprintf(p, sizeof p, "%s/intel_icd.x86_64.json", icd_dir);
	write_text(p, "{\"ICD\":{\"library_path\":\"/usr/lib/libvulkan_intel.so\"}}\n");
	snprintf(p, sizeof p, "%s/radeon_icd.x86_64.json", icd_dir);
	write_text(p, "{\"ICD\":{\"library_path\":\"/usr/lib/libvulkan_radeon.so\"}}\n");
	snprintf(p, sizeof p, "%s/nvidia_icd.json", icd_dir);
	write_text(p, "{\"ICD\":{\"library_path\":\"libGLX_nvidia.so.0\"}}\n");
	snprintf(p, sizeof p, "%s/lvp_icd.x86_64.json", icd_dir);
	write_text(p, "{\"ICD\":{\"library_path\":\"/usr/lib/libvulkan_lvp.so\"}}\n");

	snprintf(p, sizeof p, "%s/sys", root);
	g_gpu_sysfs_root = p;
#if defined(__unix__) && !defined(__APPLE__) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H) && \
    !defined(CTIL_NO_GPU)
	g_gpu_icd_dirs[0] = icd_dir;
	g_gpu_icd_dirs[1] = "";
#endif
	unsetenv("VK_DRIVER_FILES");
	unsetenv("VK_ICD_FILENAMES");
	check("mock", "backends all", (unsigned)ctil_gpu_backends("all", bad, sizeof bad), 1);

	/* Case 1: 0000:0000 matches 0 GPUs -> 0 DRM opens, 0 Vulkan dlopen, 0 open attempts, diagnostic printed */
	drm_opens = drm_ioctls = vk_libs = 0;
	ctil_gpu_open_attempts_reset();
	check("zero-match", "set 0000:0000", (unsigned)ctil_gpu_devices("0000:0000", bad, sizeof bad), 1);
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
	check("zero-match", "slots == 0", n, 0);
	check("zero-match", "drm_opens == 0", drm_opens, 0);
	check("zero-match", "vk_libs == 0", vk_libs, 0);
	check("zero-match", "open_attempts == 0", (unsigned)ctil_gpu_open_attempts(), 0);
	check("zero-match", "diag names requested 0000:0000", strstr(errbuf, "0000:0000") != NULL, 1);
	check("zero-match", "diag names seen 8086:9bc8", strstr(errbuf, "8086:9bc8") != NULL, 1);
	check("zero-match", "diag names seen 1002:73df", strstr(errbuf, "1002:73df") != NULL, 1);
	check("zero-match", "diag ignores non-GPU 8086:0685", strstr(errbuf, "8086:0685") == NULL, 1);

	/* Case 2: 8086:9bc8 only -> amdgpu opens 0 render nodes (neither renderD128 nor renderD129);
	 * VK_DRIVER_FILES has intel only */
	drm_opens = drm_ioctls = vk_libs = 0;
	captured_vk_driver_files[0] = '\0';
	ctil_gpu_open_attempts_reset();
	check("intel-only", "set 8086:9bc8", (unsigned)ctil_gpu_devices("8086:9bc8", bad, sizeof bad), 1);
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
	check("intel-only", "amdgpu drm_opens == 0", drm_opens, 0);
	check("intel-only", "amdgpu drm_ioctls == 0", drm_ioctls, 0);
	check("intel-only", "open_attempts == 0", (unsigned)ctil_gpu_open_attempts(), 0);
#ifdef CTIL_HAVE_VULKAN_H
	check("intel-only", "vk_libs > 0", vk_libs > 0, 1);
	check("intel-only", "VK_DRIVER_FILES contains intel_icd", strstr(captured_vk_driver_files, "intel_icd") != NULL, 1);
	check("intel-only", "VK_DRIVER_FILES excludes radeon_icd", strstr(captured_vk_driver_files, "radeon_icd") == NULL, 1);
	check("intel-only", "VK_DRIVER_FILES excludes nvidia_icd", strstr(captured_vk_driver_files, "nvidia_icd") == NULL, 1);
	check("intel-only", "VK_DRIVER_FILES excludes lvp_icd", strstr(captured_vk_driver_files, "lvp_icd") == NULL, 1);
	check("intel-only", "VK_DRIVER_FILES restored unset", getenv("VK_DRIVER_FILES") == NULL, 1);

	/* Case 2b: caller's pre-existing VK_DRIVER_FILES is respected and not clobbered */
	setenv("VK_DRIVER_FILES", "/custom/explicit.json", 1);
	captured_vk_driver_files[0] = '\0';
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
	check("preset-icd", "VK_DRIVER_FILES preserved", !strcmp(captured_vk_driver_files, "/custom/explicit.json"), 1);
	check("preset-icd", "VK_DRIVER_FILES still set", getenv("VK_DRIVER_FILES") != NULL, 1);
	unsetenv("VK_DRIVER_FILES");
#endif

	/* Case 3: 1002:73DF (uppercase) -> renderD128 opened, VK_DRIVER_FILES has radeon only */
	drm_opens = drm_ioctls = vk_libs = 0;
	captured_vk_driver_files[0] = '\0';
	ctil_gpu_open_attempts_reset();
	check("amd-only", "set 1002:73DF", (unsigned)ctil_gpu_devices("1002:73DF", bad, sizeof bad), 1);
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
#ifdef CTIL_HAVE_AMDGPU_DRM
	check("amd-only", "amdgpu slot discovered", n, 1);
	check("amd-only", "renderD128 opened exactly once", drm_opens, 1);
	check("amd-only", "open_attempts == 1", (unsigned)ctil_gpu_open_attempts(), 1);
#endif
#ifdef CTIL_HAVE_VULKAN_H
	check("amd-only", "VK_DRIVER_FILES contains radeon_icd", strstr(captured_vk_driver_files, "radeon_icd") != NULL, 1);
	check("amd-only", "VK_DRIVER_FILES excludes intel_icd", strstr(captured_vk_driver_files, "intel_icd") == NULL, 1);
#endif

	/* Case 4: empty "" preserves existing behavior (no ICD override, opens all) */
	drm_opens = drm_ioctls = vk_libs = 0;
	captured_vk_driver_files[0] = '\0';
	ctil_gpu_open_attempts_reset();
	check("empty", "set empty", (unsigned)ctil_gpu_devices("", bad, sizeof bad), 1);
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
#ifdef CTIL_HAVE_AMDGPU_DRM
	check("empty", "amdgpu slot discovered", n, 1);
	check("empty", "probed all render nodes", drm_opens, 8);
#endif
#ifdef CTIL_HAVE_VULKAN_H
	check("empty", "VK_DRIVER_FILES untouched", captured_vk_driver_files[0] == '\0', 1);
#endif

	/* Restore real /sys and verify real host zero-DRM pre-check with 0000:0000 */
	g_gpu_sysfs_root = "/sys";
	drm_opens = drm_ioctls = vk_libs = 0;
	ctil_gpu_open_attempts_reset();
	check("real-host", "set 0000:0000", (unsigned)ctil_gpu_devices("0000:0000", bad, sizeof bad), 1);
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
	check("real-host", "slots == 0", n, 0);
	check("real-host", "drm_opens == 0", drm_opens, 0);
	check("real-host", "vk_libs == 0", vk_libs, 0);
	check("real-host", "open_attempts == 0", (unsigned)ctil_gpu_open_attempts(), 0);
	check("real-host", "diag names requested 0000:0000", strstr(errbuf, "0000:0000") != NULL, 1);
	check("real-host", "diag prints seen PCI GPUs", strstr(errbuf, "seen PCI GPUs:") != NULL, 1);

	/* Cleanup temp files */
	{
		char cmd[600];
		snprintf(cmd, sizeof cmd, "rm -rf '%s'", root);
		(void)system(cmd);
	}
}

int main(void)
{
	test_parser();
	test_mock_sysfs_and_icd();
	if (failed)
		return 1;
	puts("ok");
	return 0;
}
