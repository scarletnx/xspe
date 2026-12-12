/* mkxone.c - Xbox One PE32+ test executable of our own (no console, game or third-party file).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Writes xone.exe, a self-contained x86-64 PE32+ image ([PECOFF]) with ImageBase 140000000h
 * (above the flat 4 GiB loader range, exercising DIR64 rebasing), checking:
 *   - XGameRuntimeInitialize() == S_OK
 *   - XSystemGetDeviceType() == 2 (XboxOne) and XSystemGetConsoleType() == 2
 *   - XSystemGetAnalyticsInfo(): version 10, family "Xbox", form "Xbox One"
 *   - XMemGetWorkingSetStatistics(): TitleLimit == 5 GiB (3 GiB GPU-optimal + 2 GiB standard),
 *     GpuOptimalLimit == 3 GiB
 *   - XMemTransferMemory(0, 1) lowers TitleLimit by 2 MiB; transferring another 2 GiB fails (0)
 *   - XMemAlloc(64, 0) zeroed + XMemFree
 *   - XMemVirtualAlloc(MEM_RESERVE | MEM_COMMIT), read/write, XMemVirtualQuery (MEM_COMMIT),
 *     XMemVirtualFree(MEM_RELEASE)
 *   - unknown import and ordinal stub return 0
 *   - .data DIR64 relocation matches rebased .text -> returns exit code 42.
 *
 * usage: mkxone DIR
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define IMAGE_SIZE 0x5000
static uint8_t img[IMAGE_SIZE];
static uint32_t pc;

static void w16(uint32_t at, uint16_t v) { img[at] = v; img[at + 1] = v >> 8; }
static void w32(uint32_t at, uint32_t v) { w16(at, v); w16(at + 2, v >> 16); }
static void w64(uint32_t at, uint64_t v) { w32(at, (uint32_t)v); w32(at + 4, (uint32_t)(v >> 32)); }
static void put(const char *bytes, int n) { memcpy(img + pc, bytes, n); pc += n; }
static void b1(uint8_t v) { img[pc++] = v; }
static void d32(uint32_t v) { w32(pc, v); pc += 4; }

static void call_slot(uint32_t slot) { b1(0xFF); b1(0x15); d32(slot - (pc + 4)); }
static void fail(uint32_t code) { b1(0xB8); d32(code); put("\x48\x83\xC4\x28\xC3", 5); }
static void unless(uint8_t jcc, uint32_t code) { b1(jcc); b1(10); fail(code); }

#define JZ  0x74
#define JNZ 0x75

enum { RAX, RCX, RDX, RBX, RSP, RBP, RSI, RDI, R8, R9 };
static void rex(int r, int b) { b1(0x48 | (r >= 8 ? 4 : 0) | (b >= 8 ? 1 : 0)); }
static void movi(int r, uint64_t v) { rex(0, r); b1(0xB8 + (r & 7)); w64(pc, v); pc += 8; }
static void lea(int r, uint32_t rva) { rex(r, 0); b1(0x8D); b1(0x05 | (r & 7) << 3); d32(rva - (pc + 4)); }
static void ld(int r, uint32_t rva) { rex(r, 0); b1(0x8B); b1(0x05 | (r & 7) << 3); d32(rva - (pc + 4)); }
static void st(uint32_t rva, int r) { rex(r, 0); b1(0x89); b1(0x05 | (r & 7) << 3); d32(rva - (pc + 4)); }
static void cmpi(uint32_t v) { b1(0x48); b1(0x3D); d32(v); }
static void cmpr(int r) { rex(r, 0); b1(0x39); b1(0xC0 | (r & 7) << 3); }
static void ldx(uint32_t disp) { b1(0x48); b1(0x8B); b1(0x80); d32(disp); }
static void ldx32(uint32_t disp) { b1(0x8B); b1(0x80); d32(disp); }
static void stx(void) { put("\x48\x89\x08", 3); }
static void arg5(uint32_t v) { put("\x48\xC7\x44\x24\x20", 5); d32(v); }
static void bool_eax(void) { put("\x0F\xB6\xC0", 3); }
static void want32(uint32_t v, uint32_t code) { b1(0x3D); d32(v); unless(JZ, code); }
static void want(uint32_t v, uint32_t code) { cmpi(v); unless(JZ, code); }
static void want64(uint64_t v, uint32_t code) { movi(RCX, v); cmpr(RCX); unless(JZ, code); }
static void call4(uint32_t slot, uint64_t a, uint64_t b, uint64_t c, uint64_t d)
{
    movi(RCX, a); movi(RDX, b); movi(R8, c); movi(R9, d); call_slot(slot);
}

struct imp { const char *dll; const char *name; int ordinal; uint32_t slot; };

static void headers(void)
{
    memset(img, 0, sizeof img);
    img[0] = 'M'; img[1] = 'Z';
    w32(0x3C, 0x40);
    memcpy(img + 0x40, "PE\0\0", 4);
    uint32_t c = 0x44;
    w16(c, 0x8664); w16(c + 2, 4); w16(c + 16, 240); w16(c + 18, 0x0022);
    uint32_t o = c + 20;
    w16(o, 0x20B);
    w32(o + 16, 0x1000);
    w32(o + 20, 0x1000);
    w64(o + 24, 0x140000000ull);
    w32(o + 32, 0x1000); w32(o + 36, 0x1000);
    w16(o + 40, 10); w16(o + 48, 10);
    w32(o + 56, IMAGE_SIZE); w32(o + 60, 0x1000);
    w16(o + 68, 3);
    w16(o + 70, 0x0160);
    w64(o + 72, 0x100000); w64(o + 80, 0x1000); w64(o + 88, 0x100000); w64(o + 96, 0x1000);
    w32(o + 108, 16);
    uint32_t s = o + 240;
    static const char *names[4] = { ".text", ".idata", ".data", ".reloc" };
    static const uint32_t flags[4] = { 0x60000020, 0xC0000040, 0xC0000040, 0x42000040 };
    for (int i = 0; i < 4; i++) {
        uint32_t h = s + 40 * i;
        memcpy(img + h, names[i], strlen(names[i]));
        w32(h + 8, 0x1000); w32(h + 12, 0x1000 * (i + 1)); w32(h + 16, 0x1000); w32(h + 20, 0x1000 * (i + 1));
        w32(h + 36, flags[i]);
    }
}

static void imports(struct imp *imps, int n)
{
    uint32_t o = 0x44 + 20;
    int ndll = 0;
    for (int i = 0; i < n; i++)
        if (i == 0 || strcmp(imps[i].dll, imps[i - 1].dll) != 0) ndll++;
    uint32_t desc = 0x2000, lookup = 0x2000 + 20 * (ndll + 1), iat = lookup + 8 * (n + ndll),
             str = iat + 8 * (n + ndll);
    w32(o + 112 + 8 * 1, desc); w32(o + 112 + 8 * 1 + 4, 20 * (ndll + 1));
    w32(o + 112 + 8 * 12, iat); w32(o + 112 + 8 * 12 + 4, 8 * (n + ndll));
    for (int i = 0; i < n; i++) {
        if (i == 0 || strcmp(imps[i].dll, imps[i - 1].dll) != 0) {
            if (i > 0) { lookup += 8; iat += 8; }
            w32(desc, lookup); w32(desc + 12, str); w32(desc + 16, iat);
            desc += 20;
            strcpy((char *)img + str, imps[i].dll);
            str += ((uint32_t)strlen(imps[i].dll) + 2) & ~1u;
        }
        uint64_t e;
        if (imps[i].name) {
            e = str;
            w16(str, 0);
            strcpy((char *)img + str + 2, imps[i].name);
            str += ((uint32_t)strlen(imps[i].name) + 4) & ~1u;
        } else {
            e = (1ull << 63) | (uint64_t)imps[i].ordinal;
        }
        w64(lookup, e); w64(iat, e);
        imps[i].slot = iat;
        lookup += 8; iat += 8;
    }
}

static void relocs(void)
{
    uint32_t o = 0x44 + 20;
    w64(0x3000, 0x140001000ull);
    w32(0x4000, 0x3000); w32(0x4004, 12); w16(0x4008, (10 << 12) | 0); w16(0x400A, 0);
    w32(o + 112 + 8 * 5, 0x4000); w32(o + 112 + 8 * 5 + 4, 12);
}

static void finish(void)
{
    b1(0x48); b1(0x8D); b1(0x05); d32(0x1000 - (pc + 4));
    b1(0x48); b1(0x3B); b1(0x05); d32(0x3000 - (pc + 4));
    unless(JZ, 99);
    b1(0xB8); d32(42);
    put("\x48\x83\xC4\x28\xC3", 5);
}

int main(int argc, char **argv)
{
    if (argc != 2) {
        fprintf(stderr, "usage: mkxone DIR\n");
        return 2;
    }
    struct imp imps[] = {
        { "xgameruntime.dll", "XGameRuntimeInitialize", 0, 0 },
        { "xgameruntime.dll", "XSystemGetDeviceType", 0, 0 },
        { "xgameruntime.dll", "XSystemGetConsoleType", 0, 0 },
        { "xgameruntime.dll", "XSystemGetAnalyticsInfo", 0, 0 },
        { "xgameruntime.dll", "XMemGetWorkingSetStatistics", 0, 0 },
        { "xgameruntime.dll", "XMemTransferMemory", 0, 0 },
        { "xgameruntime.dll", "XMemAlloc", 0, 0 },
        { "xgameruntime.dll", "XMemFree", 0, 0 },
        { "xgameruntime.dll", "XMemVirtualQuery", 0, 0 },
        { "xgameruntime.dll", "XMemVirtualFree", 0, 0 },
        { "xgameruntime.dll", "XNoSuchExportForTheTest", 0, 0 },
        { "xmem.dll", "XMemVirtualAlloc", 0, 0 },
        { "xaudio2_9.dll", NULL, 4, 0 },
    };
    enum { INIT, DEVTYPE, CONTYPE, ANALYTICS, WSSTATS, TRANSFER, ALLOC, FREE, QUERY, VFREE, UNK, VALLOC, ORD, NIMP };
    const uint32_t BUF = 0x3100, WS = 0x3200, P = 0x3300, Q = 0x3400;

    headers();
    imports(imps, NIMP);
    relocs();
    pc = 0x1000;
    put("\x48\x83\xEC\x28", 4);

    /* XGameRuntimeInitialize() == S_OK */
    call_slot(imps[INIT].slot);
    want32(0, 1);

    /* Gen8 Xbox One device and console type == 2 (XboxOne) */
    call_slot(imps[DEVTYPE].slot);
    want32(2, 2);
    call_slot(imps[CONTYPE].slot);
    want32(2, 3);

    /* XSystemGetAnalyticsInfo: version 10, family "Xbox", form "Xbox One" */
    lea(RCX, BUF); call_slot(imps[ANALYTICS].slot);
    lea(RCX, BUF); cmpr(RCX); unless(JZ, 4);
    lea(RAX, BUF); ldx32(0); want(10, 5);
    lea(RAX, BUF); ldx(16); want64(0x00000000786F6258ull, 6);
    lea(RAX, BUF); ldx(80); want64(0x656E4F20786F6258ull, 7);
    lea(RAX, BUF); ldx(88); want64(0, 8);

    /* XMemGetWorkingSetStatistics: 5 GiB title limit (3 GiB GPU-optimal + 2 GiB standard) */
    movi(RCX, 0); lea(RDX, WS); call_slot(imps[WSSTATS].slot); want(1, 9);
    lea(RAX, WS); ldx(0); want64(0x140000000ull, 10);
    lea(RAX, WS); ldx(0x28); want64(0xC0000000ull, 11);

    /* XMemTransferMemory(0, 1): lowers TitleLimit by 2 MiB; another 2 GiB exceeds standard DRAM */
    call4(imps[TRANSFER].slot, 0, 1, 0, 0); want(1, 12);
    movi(RCX, 0); lea(RDX, WS); call_slot(imps[WSSTATS].slot);
    lea(RAX, WS); ldx(0); want64(0x140000000ull - 0x200000ull, 13);
    call4(imps[TRANSFER].slot, 0, 0x80000000ull, 0, 0); want(0, 14);

    /* XMemAlloc(64, 0) zeroed and freed */
    call4(imps[ALLOC].slot, 64, 0, 0, 0);
    put("\x48\x85\xC0", 3); unless(JNZ, 15);
    st(P, RAX);
    ldx(0); want64(0, 16);
    ld(RAX, P); ldx(56); want64(0, 17);
    ld(RCX, P); movi(RDX, 0); call_slot(imps[FREE].slot);

    /* XMemVirtualAlloc, write/read, XMemVirtualQuery, XMemVirtualFree */
    arg5(4); call4(imps[VALLOC].slot, 0, 0x20000, 0x3000, 0);
    put("\x48\x85\xC0", 3); unless(JNZ, 18);
    st(P, RAX);
    movi(RCX, 0xCAFEBABEull); stx();
    ld(RAX, P); ldx(0); want64(0xCAFEBABEull, 19);
    movi(RCX, 0); ld(RDX, P); lea(R8, Q); call_slot(imps[QUERY].slot); want(1, 20);
    lea(RAX, Q); ldx32(0x20); want(0x1000, 21);
    ld(RCX, P); movi(RDX, 0); movi(R8, 0x8000); call_slot(imps[VFREE].slot); bool_eax(); want(1, 22);

    /* unknown import and ordinal stub both return 0 */
    b1(0xB8); d32(0x77);
    call_slot(imps[UNK].slot);
    put("\x48\x85\xC0", 3); unless(JZ, 23);
    b1(0xB8); d32(0x77);
    call_slot(imps[ORD].slot);
    put("\x48\x85\xC0", 3); unless(JZ, 24);

    finish();

    char path[4096];
    snprintf(path, sizeof path, "%s/xone.exe", argv[1]);
    FILE *f = fopen(path, "wb");
    if (!f || fwrite(img, 1, sizeof img, f) != sizeof img || fclose(f) != 0) {
        fprintf(stderr, "mkxone: cannot write %s\n", path);
        return 1;
    }
    return 0;
}
