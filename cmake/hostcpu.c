/* SPDX-License-Identifier: GPL-3.0-or-later
 * hostcpu.c - the building CPU's features, for cmake/hostcpu.cmake.
 *
 * Prints one line per fact: "isa <name>" (x86 or a64), "vendor <name>",
 * "family <n>", "model <n>", then "feature <name>" for each feature the CPU
 * has and the OS enables.
 *
 * x86-64: named as the x86 forms' (:cpuid ...) keywords
 * (src/isa/x86/gen/<name>.lisp). CPUID leaves and bits: [SDM] (docs/refs.md;
 * Vol. 2, 325383-093US), the CPUID page's feature tables. The OS saves the
 * vector state when XCR0[2:1] = 11b (read with XGETBV): VEX instructions
 * raise #UD otherwise ([SDM], chapter 2, the VEX exception tables); the
 * AVX-512 state (the opmasks and the upper ZMM halves and registers) when
 * XCR0[7:5] = 111b too, without which EVEX instructions raise #UD ([SDM]
 * Vol. 2A, 2.7.11.1, Table 2-39: 111xx111b).
 *
 * AArch64: on Linux/Android, the kernel's AT_HWCAP and AT_HWCAP2 bits
 * [LINUX-HWCAP] (arch/arm64/include/uapi/asm/hwcap.h), the SVE vector length
 * (PR_SVE_GET_VL) and the tagged-address state (PR_GET_TAGGED_ADDR_CTRL,
 * MTE); on macOS/iOS, sysctlbyname("hw.optional.arm.FEAT_*"); on FreeBSD,
 * elf_aux_info(AT_HWCAP / AT_HWCAP2); on Windows ARM64,
 * IsProcessorFeaturePresent(PF_ARM_*). The names are the A64 model's feature
 * keywords (src/isa/a64/state.lisp).
 */
#include <stdio.h>
#include <string.h>
#if defined(__x86_64__) || defined(__i386__)
#include <cpuid.h>

static void cpuid(unsigned leaf, unsigned sub, unsigned r[4])
{
    __cpuid_count(leaf, sub, r[0], r[1], r[2], r[3]);
}

static unsigned long long xgetbv0(void)
{
    unsigned lo, hi;
    __asm__ volatile(".byte 0x0f, 0x01, 0xd0" : "=a"(lo), "=d"(hi) : "c"(0));
    return ((unsigned long long)hi << 32) | lo;
}

#define BIT(r, n) (((r) >> (n)) & 1u)

int main(void)
{
    unsigned r[4], max, maxx, l1[4], l7[4] = {0}, l71[4] = {0}, x1[4] = {0};
    char vendor[13];
    unsigned fam, model;
    int ymm = 0, zmm = 0;

    cpuid(0, 0, r);
    max = r[0];
    memcpy(vendor, &r[1], 4);
    memcpy(vendor + 4, &r[3], 4);
    memcpy(vendor + 8, &r[2], 4);
    vendor[12] = 0;
    cpuid(1, 0, l1);
    if (max >= 7) {
        cpuid(7, 0, l7);
        if (l7[0] >= 1) cpuid(7, 1, l71);
    }
    cpuid(0x80000000u, 0, r);
    maxx = r[0];
    if (maxx >= 0x80000001u) cpuid(0x80000001u, 0, x1);

    /* family and model with their extended fields (Vol. 2A, CPUID, Figure 3-6) */
    fam = (l1[0] >> 8) & 15;
    model = (l1[0] >> 4) & 15;
    if (fam == 15) fam += (l1[0] >> 20) & 255;
    if (fam == 6 || fam >= 15) model |= ((l1[0] >> 16) & 15) << 4;
    printf("isa x86\nvendor %s\nfamily %u\nmodel %u\n", vendor, fam, model);

    /* OSXSAVE and XCR0[2:1] = 11b: the OS saves the xmm and ymm state */
    if (BIT(l1[2], 27)) ymm = (xgetbv0() & 6) == 6, zmm = ymm && (xgetbv0() & 0xE0) == 0xE0;

#define F(cond, name) do { if (cond) printf("feature %s\n", name); } while (0)
    /* leaf 1, EDX and ECX */
    F(BIT(l1[3], 25), "sse");
    F(BIT(l1[3], 26), "sse2");
    F(BIT(l1[2], 0), "sse3");
    F(BIT(l1[2], 1), "pclmulqdq");
    F(BIT(l1[2], 9), "ssse3");
    F(BIT(l1[2], 12) && ymm, "fma");
    F(BIT(l1[2], 13), "cx16");
    F(BIT(l1[2], 19), "sse4-1");
    F(BIT(l1[2], 20), "sse4-2");
    F(BIT(l1[2], 22), "movbe");
    F(BIT(l1[2], 23), "popcnt");
    F(BIT(l1[2], 25), "aes");
    F(BIT(l1[2], 26), "xsave");
    F(BIT(l1[2], 28) && ymm, "avx");
    F(BIT(l1[2], 29) && ymm, "f16c");
    F(BIT(l1[2], 30), "rdrand");
    /* leaf 7, sub-leaf 0: EBX, ECX, EDX */
    F(BIT(l7[1], 3), "bmi1");
    F(BIT(l7[1], 4), "hle");
    F(BIT(l7[1], 5) && ymm, "avx2");
    F(BIT(l7[1], 8), "bmi2");
    F(BIT(l7[1], 16) && zmm, "avx512f");
    F(BIT(l7[1], 17) && zmm, "avx512dq");
    F(BIT(l7[1], 28) && zmm, "avx512cd");
    F(BIT(l7[1], 30) && zmm, "avx512bw");
    F(BIT(l7[1], 31) && zmm, "avx512vl");
    F(BIT(l7[2], 1) && zmm, "avx512vbmi");
    F(BIT(l7[2], 6) && zmm, "avx512vbmi2");
    F(BIT(l7[2], 11) && zmm, "avx512vnni");
    F(BIT(l7[2], 12) && zmm, "avx512bitalg");
    F(BIT(l7[2], 14) && zmm, "avx512vpopcntdq");
    F(BIT(l7[1], 11), "rtm");
    F(BIT(l7[1], 18), "rdseed");
    F(BIT(l7[1], 19), "adx");
    F(BIT(l7[1], 24), "clwb");
    F(BIT(l7[1], 29), "sha");
    F(BIT(l7[2], 5), "waitpkg");
    F(BIT(l7[2], 8), "gfni");
    F(BIT(l7[2], 9) && ymm, "vaes");
    F(BIT(l7[2], 10) && ymm, "vpclmulqdq");
    F(BIT(l7[2], 22), "rdpid");
    F(BIT(l7[2], 25), "cldemote");
    F(BIT(l7[2], 27), "movdiri");
    F(BIT(l7[3], 14), "serialize");
    /* leaf 7, sub-leaf 1: EAX, EDX */
    F(BIT(l71[0], 4) && ymm, "avx-vnni");
    F(BIT(l71[0], 23) && ymm, "avx-ifma");
    F(BIT(l71[3], 4) && ymm, "avx-vnni-int8");
    F(BIT(l71[3], 10) && ymm, "avx-vnni-int16");
    /* leaf 80000001H, ECX: LZCNT (ABM), SSE4a, PREFETCHW, MWAITX */
    F(BIT(x1[2], 5), "lzcnt");
    F(BIT(x1[2], 6), "sse4a");
    F(BIT(x1[2], 8), "prefetchw");
    F(BIT(x1[2], 29), "mwaitx");
#undef F
    return 0;
}
#elif defined(__aarch64__) && (defined(__linux__) || defined(__ANDROID__))
#include "hostcpu-a64.h"
int main(void) { return hostcpu_a64(); }
#elif (defined(__aarch64__) || defined(__arm64__)) && defined(__APPLE__)
#include <stddef.h>
#include <sys/types.h>
#include <sys/sysctl.h>

static int has_sysctl(const char *name)
{
    int val = 0;
    size_t sz = sizeof val;
    return sysctlbyname(name, &val, &sz, NULL, 0) == 0 && val != 0;
}

int main(void)
{
    printf("isa a64\nvendor Apple\nfamily 0\nmodel 0\n");

#define F(cond, name) do { if (cond) printf("feature %s\n", name); } while (0)
    F(has_sysctl("hw.optional.arm.FEAT_FP16") || has_sysctl("hw.optional.neon_fp16"), "fp16");
    F(has_sysctl("hw.optional.arm.FEAT_LSE") || has_sysctl("hw.optional.armv8_1_atomics"), "lse");
    F(has_sysctl("hw.optional.arm.FEAT_RDM"), "rdm");
    F(has_sysctl("hw.optional.arm.FEAT_JSCVT"), "jscvt");
    F(has_sysctl("hw.optional.arm.FEAT_LRCPC"), "rcpc");
    F(has_sysctl("hw.optional.arm.FEAT_DotProd"), "dotprod");
    F(has_sysctl("hw.optional.arm.FEAT_FlagM"), "flagm");
    F(has_sysctl("hw.optional.arm.FEAT_LRCPC2"), "rcpc2");
    F(has_sysctl("hw.optional.arm.FEAT_PAuth"), "pauth");
    F(has_sysctl("hw.optional.arm.FEAT_SVE"), "sve");
    F(has_sysctl("hw.optional.arm.FEAT_SVE2"), "sve2");
    F(has_sysctl("hw.optional.arm.FEAT_I8MM"), "i8mm");
    F(has_sysctl("hw.optional.arm.FEAT_BF16"), "bf16");
    F(has_sysctl("hw.optional.arm.FEAT_BTI"), "bti");
    F(has_sysctl("hw.optional.arm.FEAT_MTE"), "mte");
    F(has_sysctl("hw.optional.arm.FEAT_FRINTTS"), "frintts");
    F(has_sysctl("hw.optional.arm.FEAT_DGH"), "dgh");
    F(has_sysctl("hw.optional.arm.FEAT_WFxT"), "wfxt");
    F(has_sysctl("hw.optional.arm.FEAT_LSE2"), "lse2");
    F(has_sysctl("hw.optional.arm.FEAT_AES"), "aes");
    F(has_sysctl("hw.optional.arm.FEAT_PMULL"), "pmull");
    F(has_sysctl("hw.optional.arm.FEAT_SHA1"), "sha1");
    F(has_sysctl("hw.optional.arm.FEAT_SHA256"), "sha2");
    F(has_sysctl("hw.optional.arm.FEAT_CRC32") || has_sysctl("hw.optional.armv8_crc32"), "crc32");
#undef F
    return 0;
}
#elif defined(__aarch64__) && defined(__FreeBSD__)
#include <sys/param.h>
#include <sys/auxv.h>
#ifndef AT_HWCAP
#define AT_HWCAP 25
#endif
#ifndef AT_HWCAP2
#define AT_HWCAP2 26
#endif
#ifndef HWCAP2_WFXT
#define HWCAP2_WFXT (1UL << 31)
#endif
#define BIT(w, n) (((w) >> (n)) & 1UL)

static unsigned long fbsd_auxv(int which)
{
    unsigned long v = 0;
    return elf_aux_info(which, &v, sizeof v) == 0 ? v : 0UL;
}

static int fbsd_a64_isar2_wfxt(unsigned long h1)
{
#if !defined(__xspe_cc__) && (defined(__GNUC__) || defined(__clang__)) && \
    (!defined(__FreeBSD__) || (defined(__FreeBSD_version) && __FreeBSD_version >= 1400000))
    if (BIT(h1, 11)) {
        unsigned long isar2 = 0;
        __asm__ volatile("mrs %0, S3_0_C0_C6_2" : "=r"(isar2));
        return (isar2 & 0xfUL) >= 2UL;
    }
#else
    (void)h1;
#endif
    return 0;
}

int main(void)
{
    unsigned long h1 = fbsd_auxv(AT_HWCAP), h2 = fbsd_auxv(AT_HWCAP2);

    printf("isa a64\nvendor Arm\nfamily 0\nmodel 0\n");
    printf("hwcap 0x%lx\nhwcap2 0x%lx\n", h1, h2);

#define F(cond, name) do { if (cond) printf("feature %s\n", name); } while (0)
    F(BIT(h1, 9) && BIT(h1, 10), "fp16");
    F(BIT(h1, 8), "lse");
    F(BIT(h1, 12), "rdm");
    F(BIT(h1, 13), "jscvt");
    F(BIT(h1, 15), "rcpc");
    F(BIT(h1, 20), "dotprod");
    F(BIT(h1, 25), "lse2");
    F(BIT(h1, 27), "flagm");
    F(BIT(h1, 26), "rcpc2");
    F(BIT(h1, 30) && BIT(h1, 31), "pauth");
    F(BIT(h1, 22), "sve");
    F(BIT(h2, 1), "sve2");
    F(BIT(h2, 9) || BIT(h2, 13), "i8mm");
    F(BIT(h2, 12) || BIT(h2, 14), "bf16");
    F(BIT(h2, 17), "bti");
    F(BIT(h2, 18), "mte");
    F((h2 & HWCAP2_WFXT) || fbsd_a64_isar2_wfxt(h1), "wfxt");
    F(BIT(h2, 8), "frintts");
    F(BIT(h2, 15), "dgh");
    F(BIT(h1, 3), "aes");
    F(BIT(h1, 4), "pmull");
    F(BIT(h1, 5), "sha1");
    F(BIT(h1, 6), "sha2");
    F(BIT(h1, 7), "crc32");
#undef F
    return 0;
}
#elif (defined(__aarch64__) || defined(_M_ARM64)) && defined(_WIN32)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>

int main(void)
{
    printf("isa a64\nvendor Arm\nfamily 0\nmodel 0\n");

#define F(cond, name) do { if (cond) printf("feature %s\n", name); } while (0)
    F(IsProcessorFeaturePresent(67), "fp16");
    F(IsProcessorFeaturePresent(34), "lse");
    F(IsProcessorFeaturePresent(44), "jscvt");
    F(IsProcessorFeaturePresent(45), "rcpc");
    F(IsProcessorFeaturePresent(43), "dotprod");
    F(IsProcessorFeaturePresent(46), "sve");
    F(IsProcessorFeaturePresent(47), "sve2");
    F(IsProcessorFeaturePresent(66) || IsProcessorFeaturePresent(57), "i8mm");
    F(IsProcessorFeaturePresent(52), "bf16");
    /* PF_ARM_V8_CRYPTO_INSTRUCTIONS_AVAILABLE is one answer for the four, PF_ARM_V8_CRC32_INSTRUCTIONS_AVAILABLE */
    F(IsProcessorFeaturePresent(30), "aes");
    F(IsProcessorFeaturePresent(30), "pmull");
    F(IsProcessorFeaturePresent(30), "sha1");
    F(IsProcessorFeaturePresent(30), "sha2");
    F(IsProcessorFeaturePresent(31), "crc32");
#undef F
    return 0;
}
#elif defined(__aarch64__) || defined(__arm64__) || defined(_M_ARM64)
int main(void)
{
    printf("isa a64\nvendor Arm\nfamily 0\nmodel 0\n");
    return 0;
}
#else
int main(void)
{
    printf("isa none\nvendor none\nfamily 0\nmodel 0\n");
    return 0;
}
#endif
