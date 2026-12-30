/* SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef XSPE_HOSTCPU_A64_H
#define XSPE_HOSTCPU_A64_H

#include <stdio.h>
#include <sys/auxv.h>
#include <sys/prctl.h>
#if defined(__has_include)
#if __has_include(<asm/hwcap.h>)
#include <asm/hwcap.h>
#endif
#endif

/* the kernel's AArch64 HWCAP bits (arch/arm64/include/uapi/asm/hwcap.h), for
 * an older libc header that lacks a name */
#ifndef HWCAP_FP
#define HWCAP_FP (1UL << 1)
#endif
#ifndef HWCAP_ASIMD
#define HWCAP_ASIMD (1UL << 2)
#endif
#ifndef HWCAP_ATOMICS
#define HWCAP_ATOMICS (1UL << 8)
#endif
#ifndef HWCAP_CPUID
#define HWCAP_CPUID (1UL << 11)
#endif
#ifndef HWCAP_FPHP
#define HWCAP_FPHP (1UL << 9)
#endif
#ifndef HWCAP_ASIMDHP
#define HWCAP_ASIMDHP (1UL << 10)
#endif
#ifndef HWCAP_ASIMDRDM
#define HWCAP_ASIMDRDM (1UL << 12)
#endif
#ifndef HWCAP_JSCVT
#define HWCAP_JSCVT (1UL << 13)
#endif
#ifndef HWCAP_LRCPC
#define HWCAP_LRCPC (1UL << 15)
#endif
#ifndef HWCAP_ASIMDDP
#define HWCAP_ASIMDDP (1UL << 20)
#endif
#ifndef HWCAP_SVE
#define HWCAP_SVE (1UL << 22)
#endif
#ifndef HWCAP_USCAT
#define HWCAP_USCAT (1UL << 25)
#endif
#ifndef HWCAP_ILRCPC
#define HWCAP_ILRCPC (1UL << 26)
#endif
#ifndef HWCAP_FLAGM
#define HWCAP_FLAGM (1UL << 27)
#endif
#ifndef HWCAP_PACA
#define HWCAP_PACA (1UL << 30)
#endif
#ifndef HWCAP_PACG
#define HWCAP_PACG (1UL << 31)
#endif
#ifndef HWCAP2_SVE2
#define HWCAP2_SVE2 (1UL << 1)
#endif
#ifndef HWCAP2_SVEI8MM
#define HWCAP2_SVEI8MM (1UL << 9)
#endif
#ifndef HWCAP2_SVEBF16
#define HWCAP2_SVEBF16 (1UL << 12)
#endif
#ifndef HWCAP2_I8MM
#define HWCAP2_I8MM (1UL << 13)
#endif
#ifndef HWCAP2_BF16
#define HWCAP2_BF16 (1UL << 14)
#endif
#ifndef HWCAP2_BTI
#define HWCAP2_BTI (1UL << 17)
#endif
#ifndef HWCAP2_MTE
#define HWCAP2_MTE (1UL << 18)
#endif
#ifndef HWCAP2_WFXT
#define HWCAP2_WFXT (1UL << 31)
#endif

/* prctl options and masks (linux/prctl.h), for a libc header that lacks them */
#ifndef PR_SVE_GET_VL
#define PR_SVE_GET_VL 51
#endif
#ifndef PR_SVE_VL_LEN_MASK
#define PR_SVE_VL_LEN_MASK 0xffff
#endif
#ifndef PR_GET_TAGGED_ADDR_CTRL
#define PR_GET_TAGGED_ADDR_CTRL 56
#endif

#define BIT(w, n) (((w) >> (n)) & 1UL)

static int hostcpu_a64_isar2_wfxt(unsigned long h1)
{
#if !defined(__xspe_cc__) && (defined(__GNUC__) || defined(__clang__))
    if (BIT(h1, 11)) {
        unsigned long isar2 = 0;
        /* ID_AA64ISAR2_EL1 = S3_0_C0_C6_2; WFxT [3:0] >= 2 indicates FEAT_WFxT ([ARMARM]). */
        __asm__ volatile("mrs %0, S3_0_C0_C6_2" : "=r"(isar2));
        return (isar2 & 0xfUL) >= 2UL;
    }
#else
    (void)h1;
#endif
    return 0;
}

static int hostcpu_a64(void)
{
    unsigned long h1 = getauxval(AT_HWCAP), h2 = getauxval(AT_HWCAP2);
    long vl, tag;

    printf("isa a64\nvendor Arm\nfamily 0\nmodel 0\n");
    printf("hwcap 0x%lx\nhwcap2 0x%lx\n", h1, h2);
    /* SVE's vector length in bytes (128 on the Pixel 9: 4 fp32 lanes) */
    if (BIT(h1, 22)) {
        vl = prctl(PR_SVE_GET_VL, 0, 0, 0, 0);
        if (vl >= 0) printf("sve-vl %ld\n", vl & PR_SVE_VL_LEN_MASK);
    }
    /* the tagged-address ABI: bit 0 enabled, bits 2:1 the MTE check mode
     * (0 none, 1 sync, 2 async, 3 asymmetric). The five arguments are
     * passed because prctl reads all of them (a missing one is EINVAL). */
    tag = prctl(PR_GET_TAGGED_ADDR_CTRL, 0, 0, 0, 0);
    if (tag >= 0) printf("tagged-addr 0x%lx\n", (unsigned long)tag);

#define F(cond, name) do { if (cond) printf("feature %s\n", name); } while (0)
    F(BIT(h1, 9) && BIT(h1, 10), "fp16");     /* FPHP and AdvSIMDHP */
    F(BIT(h1, 8), "lse");                     /* ATOMICS */
    F(BIT(h1, 12), "rdm");
    F(BIT(h1, 13), "jscvt");
    F(BIT(h1, 15), "rcpc");                   /* LRCPC: LDAPR */
    F(BIT(h1, 20), "dotprod");
    F(BIT(h1, 25), "lse2");                   /* USCAT */
    F(BIT(h1, 27), "flagm");                  /* FLAGM (bit 24 is DIT) */
    F(BIT(h1, 26), "rcpc2");                  /* ILRCPC: LDAPUR, STLUR */
    F(BIT(h1, 30) && BIT(h1, 31), "pauth");   /* PACA and PACG */
    F(BIT(h1, 22), "sve");
    F(BIT(h2, 1), "sve2");
    F(BIT(h2, 9) || BIT(h2, 13), "i8mm");     /* SVE I8MM or AdvSIMD I8MM */
    F(BIT(h2, 12) || BIT(h2, 14), "bf16");    /* SVE BF16 or AdvSIMD BF16 */
    F(BIT(h2, 17), "bti");
    F(BIT(h2, 18), "mte");
    F(BIT(h2, 31) || hostcpu_a64_isar2_wfxt(h1), "wfxt");
    F(BIT(h1, 3), "aes");
    F(BIT(h1, 4), "pmull");
    F(BIT(h1, 5), "sha1");
    F(BIT(h1, 6), "sha2");
    F(BIT(h1, 7), "crc32");
#undef F
    return 0;
}
#undef BIT

#endif
