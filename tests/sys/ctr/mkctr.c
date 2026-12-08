/* SPDX-License-Identifier: GPL-3.0-or-later */
/* mkctr - the synthetic 3DS images the loader's tests read (src/sys/ctr/loader: crypt.lisp, ncch.lisp, cia.lisp,
   tar.lisp, dlc.lisp): no key and no content of a console or of a game. The keys are made up (key K is the 16
   bytes K*16+21h to K*16+30h, the generator's too), the code is ctrload.s's (CODE, one page at most), the RomFSs
   are a few lines of text at known places.

     mkctr CODE OUT

   writes into OUT:
     aes_keys.txt  in Azahar's format: a comment, an :AES section, generatorConstant, the KeyX of slots 2C, 25, 18,
                   1B and 3D, common0 and common1; then a second block (a dev console's) with other values for
                   four of the names, which a reader must not take (and says it passed by), and an RSA line
     dump.txt      the same keys as a plain key dump names them: generator= in place of generatorConstant=
     wrong.txt     aes_keys.txt with another slot0x2CKeyX
     nogen.txt     aes_keys.txt without the generator
     same.txt      aes_keys.txt whose second block gives the retail values again, in lowercase digits
     empty.txt     no byte: no keys file
     plain.cxi     the game's NCCH, NoCrypto (title 000400000F800100; its read-only segment says "game")
     game.cxi      the same, encrypted: crypto method 01 (secondary key slot 25), NCCH version 2's counters
     game.cia      a CIA of the game's NCCH encrypted with method 00 (slot 2C) and version 1's counters, the content
                   under the CIA's CBC layer (its title key under common0)
     game.cci      a cartridge image: partition 0 the game's NCCH with method 0A (slot 18), partition 7 its update's
                   NCCH with method 0B (slot 1B)
     update.cia    the update (title 0004000E0F800100; "update" in its read-only segment and its RomFS), method 01,
                   its title key under common1
     dlc.cia       the DLC (title 0004008C0F800100): three contents, RomFS only, each its own NCCH (method 01, each its
                   own KeyY), the CIA holding contents 0 and 1 and leaving out 2
     game.bcia     a bundle: a tar of readme.txt, then game.cia
     game.z3ds     game.cci as Azahar's z3ds keeps it: a zstd seekable stream of frames of 16 KiB of the game (raw
                   blocks, each frame's content checksum, the seek table's checksums), after a header and 8 bytes of
                   metadata
     seed.cxi      game.cxi marked for seed crypto (18Fh bit 5)
   The layouts are [3DBREW]'s "NCCH", "NCCH/Extended Header", "ExeFS", "RomFS" (IVFC), "SMDH", "CIA", "Ticket",
   "Title metadata", "NCSD"; the layers and the key scrambler as src/sys/ctr/loader/crypt.lisp describes them,
   with tools/emummc's AES-128 (crypt.c, checked by the test tools_emummc), not the kit's. */
#include "crypt.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define GAME   0x000400000F800100ull
#define UPDATE 0x0004000E0F800100ull
#define DLC    0x0004008C0F800100ull
#define PAGE   0x1000u

static const char *out_dir;

static void w16(uint8_t *p, uint32_t v) { p[0] = (uint8_t)v; p[1] = (uint8_t)(v >> 8); }
static void w32(uint8_t *p, uint32_t v) { w16(p, v & 0xFFFF); w16(p + 2, v >> 16); }
static void w64(uint8_t *p, uint64_t v) { w32(p, (uint32_t)v); w32(p + 4, (uint32_t)(v >> 32)); }
static void b16(uint8_t *p, uint32_t v) { p[0] = (uint8_t)(v >> 8); p[1] = (uint8_t)v; }
static void b32(uint8_t *p, uint32_t v) { b16(p, v >> 16); b16(p + 2, v & 0xFFFF); }
static void b64(uint8_t *p, uint64_t v) { b32(p, (uint32_t)(v >> 32)); b32(p + 4, (uint32_t)v); }

static void *zalloc(size_t n)
{
    void *p = calloc(1, n ? n : 1);
    if (!p) {
        fprintf(stderr, "mkctr: out of memory\n");
        exit(1);
    }
    return p;
}

static void put(const char *name, const void *data, size_t n)
{
    char path[4096];
    FILE *f;
    snprintf(path, sizeof path, "%s/%s", out_dir, name);
    f = fopen(path, "wb");
    if (!f || fwrite(data, 1, n, f) != n || fclose(f)) {
        fprintf(stderr, "mkctr: cannot write %s\n", path);
        exit(1);
    }
}

/* ---- the keys ---------------------------------------------------------------------------------------------- */

enum { K_GEN, K_2C, K_25, K_18, K_1B, K_3D, K_COMMON0, K_COMMON1, K_DEV };

static void key_of(int k, uint8_t out[16])
{
    for (int i = 0; i < 16; i++)
        out[i] = (uint8_t)(k * 16 + i + 0x21);
}

/* the 128-bit big-endian X rotated left by N */
static void rol128(uint8_t out[16], const uint8_t in[16], unsigned n)
{
    unsigned bytes = n / 8, bits = n % 8;
    for (unsigned i = 0; i < 16; i++) {
        unsigned a = in[(i + bytes) % 16], b = in[(i + bytes + 1) % 16];
        out[i] = (uint8_t)(bits ? (a << bits | b >> (8 - bits)) : a);
    }
}

/* the normal key of KeyX X and KeyY Y: ((X <<< 2) ^ Y) + C <<< 87 */
static void scramble(const uint8_t x[16], const uint8_t y[16], uint8_t out[16])
{
    uint8_t t[16], c[16];
    unsigned carry = 0;
    key_of(K_GEN, c);
    rol128(t, x, 2);
    for (int i = 15; i >= 0; i--) {
        unsigned s = (unsigned)(t[i] ^ y[i]) + c[i] + carry;
        t[i] = (uint8_t)s;
        carry = s >> 8;
    }
    rol128(out, t, 87);
}

static void slot_key(int k, const uint8_t y[16], uint8_t out[16])
{
    uint8_t x[16];
    key_of(k, x);
    scramble(x, y, out);
}

static void hex_line_case(FILE *f, const char *name, int k, int lower)
{
    uint8_t v[16];
    key_of(k, v);
    fprintf(f, "%s=", name);
    for (int i = 0; i < 16; i++)
        fprintf(f, lower ? "%02x" : "%02X", v[i]);
    fprintf(f, "\n");
}

static void hex_line(FILE *f, const char *name, int k)
{
    hex_line_case(f, name, k, 0);
}

/* SAME: the second block gives the first's values again (lowercase), else a dev console's other values */
static void keys_file(const char *file, int generator, const char *gen_name, int x2c, int same)
{
    char path[4096];
    FILE *f;
    snprintf(path, sizeof path, "%s/%s", out_dir, file);
    f = fopen(path, "w");
    if (!f) {
        fprintf(stderr, "mkctr: cannot write %s\n", path);
        exit(1);
    }
    fprintf(f, "# made up for the loader's tests\n:AES\n");
    if (generator)
        hex_line(f, gen_name, K_GEN);
    hex_line(f, "slot0x2CKeyX", x2c);
    hex_line(f, "slot0x25KeyX", K_25);
    hex_line(f, "slot0x18KeyX", K_18);
    hex_line(f, "slot0x1BKeyX", K_1B);
    hex_line(f, "slot0x3DKeyX", K_3D);
    hex_line(f, "common0", K_COMMON0);
    hex_line(f, "common1", K_COMMON1);
    /* a dev console's block after the retail one: names again, other values; or the retail values again */
    fprintf(f, same ? "# again\n" : "# dev\n");
    if (generator)
        hex_line_case(f, gen_name, same ? K_GEN : K_DEV, same);
    hex_line_case(f, "slot0x2CKeyX", same ? x2c : K_DEV, same);
    hex_line_case(f, "slot0x25KeyX", same ? K_25 : K_DEV, same);
    hex_line_case(f, "common0", same ? K_COMMON0 : K_DEV, same);
    fprintf(f, ":RSA\nsecureInfoExp=010001\n");
    if (fclose(f)) {
        fprintf(stderr, "mkctr: cannot write %s\n", path);
        exit(1);
    }
}

/* ---- the NCCH ---------------------------------------------------------------------------------------------- */

typedef struct {
    uint8_t *b;
    size_t n;
} Blob;

#define EXEFS_AT  0xA00u
#define ROMFS_LV3 0x2000u /* the RomFS's level 3: text at 0 and at 1003h */

/* level 3 of a RomFS of WHO: "ctrload: WHO RomFS at 0" and "... at 1003" */
static void level3(uint8_t *p, const char *who)
{
    snprintf((char *)p, 64, "ctrload: %s RomFS at 0", who);
    snprintf((char *)p + 0x1003, 64, "ctrload: %s RomFS at 1003", who);
    for (unsigned i = 0x40; i < 0x1000; i++)
        p[i] = (uint8_t)(i * 7);
}

/* the RomFS: an IVFC header (its master hash 20h bytes, level 3's blocks of 1000h), level 3 at 1000h */
static size_t romfs(uint8_t *p, const char *who)
{
    memcpy(p, "IVFC", 4);
    w32(p + 4, 0x10000);
    w32(p + 8, 0x20);            /* the master hash's size */
    w64(p + 0x44, ROMFS_LV3);    /* level 3's size */
    w32(p + 0x4C, 12);           /* its block, 2^12 */
    level3(p + 0x1000, who);
    return 0x1000 + ROMFS_LV3;
}

/* an SMDH whose English short title is TITLE */
static void smdh(uint8_t *p, const char *title)
{
    memcpy(p, "SMDH", 4);
    for (unsigned i = 0; title[i]; i++)
        w16(p + 8 + 0x200 + 2 * i, (uint8_t)title[i]);
}

/* an application's NCCH: CODE (CODE_N bytes) as its text, a read-only page with NAME, a data page; an icon titled
   "ctrload NAME"; a RomFS of NAME. KEYY its signature's first bytes */
static Blob ncch(uint64_t title, const uint8_t *code, size_t code_n, const char *name, uint8_t keyy_seed)
{
    Blob o;
    size_t code_size = 3 * PAGE, icon = 0x36C0, exefs_size, romfs_at, n;
    uint8_t *h;
    o.n = 0x20000;
    o.b = zalloc(o.n);
    h = o.b;
    for (int i = 0; i < 0x100; i++)
        h[i] = (uint8_t)(keyy_seed + i * 13);
    memcpy(h + 0x100, "NCCH", 4);
    w64(h + 0x108, title);
    w16(h + 0x112, 2);
    w64(h + 0x118, title);
    w32(h + 0x180, 0x400);
    h[0x18C] = 1;                 /* the platform */
    h[0x18D] = 3;                 /* data, executable */
    h[0x18F] = 4;                 /* NoCrypto, until a layer is laid */
    /* the ExHeader: the code set, its stack and BSS; the program ID, the main priority, a kernel version */
    {
        uint8_t *x = h + 0x200;
        memcpy(x, "ctrload", 7);
        w32(x + 0x10, 0x00100000);
        w32(x + 0x14, 1);
        w32(x + 0x18, (uint32_t)code_n);
        w32(x + 0x1C, 0x4000);
        w32(x + 0x20, 0x00101000);
        w32(x + 0x24, 1);
        w32(x + 0x28, PAGE);
        w32(x + 0x30, 0x00102000);
        w32(x + 0x34, 1);
        w32(x + 0x38, PAGE);
        w32(x + 0x3C, 0);
        w64(x + 0x200, title);
        x[0x20F] = 0x30;
        for (int i = 0; i < 28; i++)
            w32(x + 0x370 + 4 * i, 0xFFFFFFFF);
        w32(x + 0x370, 0xFC00022C);
        sha256(x, 0x400, h + 0x160);
    }
    /* the ExeFS: .code, then the icon */
    exefs_size = (0x200 + code_size + icon + 0x1FF) & ~(size_t)0x1FF;
    {
        uint8_t *e = h + EXEFS_AT;
        memcpy(e, ".code", 5);
        w32(e + 8, 0);
        w32(e + 12, (uint32_t)code_size);
        memcpy(e + 16, "icon", 4);
        w32(e + 24, (uint32_t)code_size);
        w32(e + 28, (uint32_t)icon);
        memcpy(e + 0x200, code, code_n);
        snprintf((char *)e + 0x200 + PAGE, 32, "ctrload: code from %s", name);
        {
            char t[32];
            snprintf(t, sizeof t, "ctrload %s", name);
            smdh(e + 0x200 + code_size, t);
        }
    }
    w32(h + 0x1A0, EXEFS_AT / 0x200);
    w32(h + 0x1A4, (uint32_t)(exefs_size / 0x200));
    romfs_at = EXEFS_AT + exefs_size;
    n = romfs(h + romfs_at, name);
    w32(h + 0x1B0, (uint32_t)(romfs_at / 0x200));
    w32(h + 0x1B4, (uint32_t)((n + 0x1FF) / 0x200));
    o.n = romfs_at + ((n + 0x1FF) & ~(size_t)0x1FF);
    w32(h + 0x104, (uint32_t)(o.n / 0x200));
    return o;
}

/* a DLC content's NCCH: a RomFS of WHO, no ExHeader, no ExeFS */
static Blob dlc_ncch(const char *who, uint8_t keyy_seed)
{
    Blob o;
    size_t n;
    uint8_t *h;
    o.b = zalloc(0x10000);
    h = o.b;
    for (int i = 0; i < 0x100; i++)
        h[i] = (uint8_t)(keyy_seed + i * 29);
    memcpy(h + 0x100, "NCCH", 4);
    w64(h + 0x108, DLC);
    w16(h + 0x112, 2);
    w64(h + 0x118, DLC);
    h[0x18C] = 1;
    h[0x18D] = 1;                 /* data */
    h[0x18F] = 4;
    n = romfs(h + 0x200, who);
    w32(h + 0x1B0, 1);
    w32(h + 0x1B4, (uint32_t)((n + 0x1FF) / 0x200));
    o.n = 0x200 + ((n + 0x1FF) & ~(size_t)0x1FF);
    w32(h + 0x104, (uint32_t)(o.n / 0x200));
    return o;
}

/* the section counter of TYPE at OFFSET of the NCCH H */
static void counter(const uint8_t *h, unsigned type, uint64_t offset, uint8_t out[16])
{
    memset(out, 0, 16);
    if (h[0x112] == 1) {
        memcpy(out, h + 0x108, 8);
        b32(out + 12, (uint32_t)offset);
    } else {
        for (int i = 0; i < 8; i++)
            out[i] = h[0x108 + 7 - i];
        out[8] = (uint8_t)type;
    }
}

/* the counter BASE plus BLOCKS */
static void ctr_add(uint8_t out[16], const uint8_t base[16], uint64_t blocks)
{
    unsigned carry = 0;
    for (int i = 15; i >= 0; i--) {
        unsigned s = base[i] + (unsigned)(blocks & 0xFF) + carry;
        out[i] = (uint8_t)s;
        carry = s >> 8;
        blocks >>= 8;
    }
}

/* SIZE bytes at AT of the NCCH H under KEY, counted from ORIGIN with BASE */
static void ctr_range(uint8_t *h, const uint8_t key[16], const uint8_t base[16], size_t origin, size_t at, size_t size)
{
    aes128 a;
    uint8_t c[16];
    aes128_init(&a, key);
    ctr_add(c, base, (at - origin) / 16);
    aes128_ctr(&a, c, h + at, size);
}

/* the NCCH's layer: METHOD (0, 1, 0A, 0B), counters of VERSION (1 or 2) */
static void ncch_encrypt(Blob *n, unsigned method, unsigned version)
{
    uint8_t *h = n->b, key[2][16], base[16];
    int secondary = method == 1 ? K_25 : method == 0xA ? K_18 : method == 0xB ? K_1B : K_2C;
    size_t exefs = (size_t)(h[0x1A0] | h[0x1A1] << 8) * 0x200, romfs_at = (size_t)(h[0x1B0] | h[0x1B1] << 8) * 0x200;
    size_t romfs_size = (size_t)(h[0x1B4] | h[0x1B5] << 8) * 0x200;
    uint8_t exefs_header[0x200];
    w16(h + 0x112, version);
    slot_key(K_2C, h, key[0]);
    slot_key(secondary, h, key[1]);
    h[0x18B] = (uint8_t)method;
    h[0x18F] &= (uint8_t)~4;
    if (exefs) {
        memcpy(exefs_header, h + exefs, 0x200);
        counter(h, 2, exefs, base);
        for (int i = 0; i < 10; i++) {
            const uint8_t *f = exefs_header + 16 * i;
            uint32_t off = f[8] | f[9] << 8 | f[10] << 16 | (uint32_t)f[11] << 24;
            uint32_t size = f[12] | f[13] << 8 | f[14] << 16 | (uint32_t)f[15] << 24;
            if (!f[0] || !size)
                continue;
            ctr_range(h, !strcmp((const char *)f, "icon") ? key[0] : key[1], base, exefs, exefs + 0x200 + off, size);
        }
        ctr_range(h, key[0], base, exefs, exefs, 0x200);
    }
    if (h[0x180] | h[0x181]) { /* an ExHeader (its size, 400h) */
        counter(h, 1, 0x200, base);
        ctr_range(h, key[0], base, 0x200, 0x200, 0x800);
    }
    if (romfs_size) {
        counter(h, 3, romfs_at, base);
        ctr_range(h, key[1], base, romfs_at, romfs_at, romfs_size);
    }
}

/* ---- the CIA ----------------------------------------------------------------------------------------------- */

static size_t align64(size_t x) { return (x + 63) & ~(size_t)63; }

/* a CIA of TITLE whose TMD lists COUNT contents, CONTENT[i] the content of index i, or NULL where the CIA leaves it
   out; each held content under the CBC layer of the title key TKEY, which the ticket holds under common key
   COMMON */
static Blob cia(uint64_t title, uint32_t type, Blob *content, int count, int common, const uint8_t tkey[16])
{
    Blob o;
    size_t cert = 0x40, ticket = 0x350, tmd = 0x140 + 0x9C4 + (size_t)count * 0x30, total = 0, at;
    size_t tik_at = align64(0x2040 + cert), tmd_at = align64(tik_at + ticket), data = align64(tmd_at + tmd);
    uint8_t *b, *t, *m;
    for (int i = 0; i < count; i++)
        if (content[i].b)
            total += content[i].n;
    o.n = data + total;
    o.b = b = zalloc(o.n);
    w32(b, 0x2020);
    w32(b + 8, (uint32_t)cert);
    w32(b + 12, (uint32_t)ticket);
    w32(b + 16, (uint32_t)tmd);
    w64(b + 24, total);
    for (int i = 0; i < count; i++)
        if (content[i].b)
            b[0x20 + i / 8] |= (uint8_t)(0x80 >> (i % 8));
    /* the ticket: RSA-2048 SHA-256, its body at 140h: the title key at 7Fh, the title ID at 9Ch, the common key's
       index at B1h */
    t = b + tik_at;
    b32(t, 0x00010004);
    {
        uint8_t common_key[16], ck[16], iv[16] = {0}, enc[16];
        aes128 a;
        key_of(common == 0 ? K_COMMON0 : K_COMMON1, ck);
        slot_key(K_3D, ck, common_key);
        aes128_init(&a, common_key);
        b64(iv, title);
        for (int i = 0; i < 16; i++)
            enc[i] = tkey[i] ^ iv[i];
        aes128_enc(&a, enc);
        memcpy(t + 0x140 + 0x7F, enc, 16);
        b64(t + 0x140 + 0x9C, title);
        t[0x140 + 0xB1] = (uint8_t)common;
    }
    /* the TMD: its body at 140h: the title ID at 4Ch, its type at 54h, its version at 9Ch, the content count at 9Eh,
       the records at 9C4h */
    m = b + tmd_at;
    b32(m, 0x00010004);
    b64(m + 0x140 + 0x4C, title);
    b32(m + 0x140 + 0x54, type);
    b16(m + 0x140 + 0x9C, 0x0410);
    b16(m + 0x140 + 0x9E, (uint32_t)count);
    at = data;
    for (int i = 0; i < count; i++) {
        uint8_t *r = m + 0x140 + 0x9C4 + 0x30 * i;
        size_t n = content[i].b ? content[i].n : 0x4000;
        b32(r, 0x100 + (uint32_t)i);
        b16(r + 4, (uint32_t)i);
        b16(r + 6, 1); /* encrypted */
        b64(r + 8, n);
        if (!content[i].b)
            continue;
        {
            aes128 a;
            uint8_t iv[16] = {(uint8_t)(i >> 8), (uint8_t)i}, *p = b + at;
            memcpy(p, content[i].b, n);
            aes128_init(&a, tkey);
            for (size_t k = 0; k < n; k += 16) {
                for (int j = 0; j < 16; j++)
                    p[k + j] ^= iv[j];
                aes128_enc(&a, p + k);
                memcpy(iv, p + k, 16);
            }
        }
        at += n;
    }
    return o;
}

/* ---- the NCSD and the bundle ------------------------------------------------------------------------------- */

static Blob ncsd(const Blob *game, const Blob *update)
{
    Blob o;
    size_t p0 = 0x4000, p7 = p0 + ((game->n + 0x1FF) & ~(size_t)0x1FF);
    o.n = p7 + update->n;
    o.b = zalloc(o.n);
    memcpy(o.b + 0x100, "NCSD", 4);
    w32(o.b + 0x104, (uint32_t)(o.n / 0x200));
    w64(o.b + 0x108, GAME);
    w32(o.b + 0x120, (uint32_t)(p0 / 0x200));
    w32(o.b + 0x124, (uint32_t)(game->n / 0x200));
    w32(o.b + 0x120 + 8 * 7, (uint32_t)(p7 / 0x200));
    w32(o.b + 0x124 + 8 * 7, (uint32_t)(update->n / 0x200));
    memcpy(o.b + p0, game->b, game->n);
    memcpy(o.b + p7, update->b, update->n);
    return o;
}

/* a ustar header of NAME, SIZE bytes, at P */
static void tar_header(uint8_t *p, const char *name, size_t size)
{
    unsigned sum = 0;
    snprintf((char *)p, 100, "%s", name);
    snprintf((char *)p + 100, 8, "0000644");
    snprintf((char *)p + 108, 8, "0001750");
    snprintf((char *)p + 116, 8, "0001750");
    snprintf((char *)p + 124, 12, "%011lo", (unsigned long)size);
    snprintf((char *)p + 136, 12, "%011o", 0u);
    p[156] = '0';
    memcpy(p + 257, "ustar", 6);
    memcpy(p + 263, "00", 2);
    memset(p + 148, ' ', 8);
    for (int i = 0; i < 512; i++)
        sum += p[i];
    snprintf((char *)p + 148, 8, "%06o", sum);
    p[155] = ' ';
}

static Blob bundle(const Blob *game)
{
    static const char readme[] = "A bundle of the loader's tests: a game beside a note.\n";
    Blob o;
    size_t r = (sizeof readme - 1 + 511) & ~(size_t)511, g = (game->n + 511) & ~(size_t)511;
    o.n = 512 + r + 512 + g + 1024;
    o.b = zalloc(o.n);
    tar_header(o.b, "readme.txt", sizeof readme - 1);
    memcpy(o.b + 512, readme, sizeof readme - 1);
    tar_header(o.b + 512 + r, "game.cia", game->n);
    memcpy(o.b + 1024 + r, game->b, game->n);
    return o;
}

/* ---- the z3ds ------------------------------------------------------------------------------------------- */

/* XXH64 of N bytes, seed 0 ([XXHASH], the zstd frame checksum's) */
static uint64_t rotl(uint64_t x, int k) { return x << k | x >> (64 - k); }
static uint64_t rd64(const uint8_t *p) { uint64_t v = 0; for (int i = 7; i >= 0; i--) v = v << 8 | p[i]; return v; }
static uint64_t xxh_round(uint64_t acc, uint64_t v)
{
    return rotl(acc + v * 0xC2B2AE3D27D4EB4Full, 31) * 0x9E3779B185EBCA87ull;
}
static uint64_t xxh64(const uint8_t *p, size_t n)
{
    const uint64_t p1 = 0x9E3779B185EBCA87ull, p2 = 0xC2B2AE3D27D4EB4Full, p3 = 0x165667B19E3779F9ull,
                   p4 = 0x85EBCA77C2B2AE63ull, p5 = 0x27D4EB2F165667C5ull;
    const uint8_t *end = p + n;
    uint64_t h;
    if (n >= 32) {
        uint64_t v[4] = {p1 + p2, p2, 0, (uint64_t)0 - p1};
        for (; p + 32 <= end; p += 32)
            for (int i = 0; i < 4; i++)
                v[i] = xxh_round(v[i], rd64(p + 8 * i));
        h = rotl(v[0], 1) + rotl(v[1], 7) + rotl(v[2], 12) + rotl(v[3], 18);
        for (int i = 0; i < 4; i++)
            h = (h ^ xxh_round(0, v[i])) * p1 + p4;
    } else
        h = p5;
    h += n;
    for (; p + 8 <= end; p += 8)
        h = rotl(h ^ xxh_round(0, rd64(p)), 27) * p1 + p4;
    if (p + 4 <= end) {
        h = rotl(h ^ (uint64_t)(p[0] | p[1] << 8 | p[2] << 16 | (uint32_t)p[3] << 24) * p1, 23) * p2 + p3;
        p += 4;
    }
    for (; p < end; p++)
        h = rotl(h ^ *p * p5, 11) * p1;
    h = (h ^ h >> 33) * p2;
    h = (h ^ h >> 29) * p3;
    return h ^ h >> 32;
}

#define Z3DS_FRAME 0x4000u

/* GAME as a z3ds: its frames zstd frames of raw blocks (a single segment, its size in 2 bytes, the content checksum),
   the seek table with each frame's checksum */
static Blob z3ds(const Blob *game)
{
    size_t frames = (game->n + Z3DS_FRAME - 1) / Z3DS_FRAME, stream = 0, at;
    Blob o;
    uint8_t *b;
    o.b = b = zalloc(0x40 + game->n + frames * 32 + frames * 12 + 32);
    memcpy(b, "Z3DS", 4);
    memcpy(b + 4, "NCSD", 4);
    b[8] = 1;
    w16(b + 0xA, 0x20);
    w32(b + 0xC, 8);
    memcpy(b + 0x20, "metadata", 8);
    at = 0x28;
    {
        uint8_t *table = zalloc(frames * 12);
        for (size_t f = 0; f < frames; f++) {
            size_t n = game->n - f * Z3DS_FRAME < Z3DS_FRAME ? game->n - f * Z3DS_FRAME : Z3DS_FRAME, start = at;
            const uint8_t *src = game->b + f * Z3DS_FRAME;
            w32(b + at, 0xFD2FB528);
            b[at + 4] = 0x40 | 0x20 | 0x04; /* the content size in 2 bytes (less 256), a single segment, a checksum */
            w16(b + at + 5, (uint32_t)(n - 256));
            at += 7;
            w32(b + at, (uint32_t)(n << 3 | 1)); /* one raw block, the last */
            at += 3;
            memcpy(b + at, src, n);
            at += n;
            w32(b + at, (uint32_t)xxh64(src, n));
            at += 4;
            w32(table + 12 * f, (uint32_t)(at - start));
            w32(table + 12 * f + 4, (uint32_t)n);
            w32(table + 12 * f + 8, (uint32_t)xxh64(src, n));
        }
        w32(b + at, 0x184D2A5E);
        w32(b + at + 4, (uint32_t)(frames * 12 + 9));
        memcpy(b + at + 8, table, frames * 12);
        at += 8 + frames * 12;
        w32(b + at, (uint32_t)frames);
        b[at + 4] = 0x80; /* checksums */
        w32(b + at + 5, 0x8F92EAB1);
        at += 9;
        free(table);
    }
    stream = at - 0x28;
    w64(b + 0x10, stream);
    w64(b + 0x18, game->n);
    o.n = at;
    return o;
}

/* ---- main -------------------------------------------------------------------------------------------------- */

int main(int argc, char **argv)
{
    uint8_t code[PAGE] = {0}, tkey[16], tkey_update[16], tkey_dlc[16];
    size_t code_n;
    FILE *f;
    Blob g, u, c, d[3];
    if (argc != 3) {
        fprintf(stderr, "usage: mkctr CODE OUT\n");
        return 2;
    }
    out_dir = argv[2];
    f = fopen(argv[1], "rb");
    if (!f) {
        fprintf(stderr, "mkctr: cannot read %s\n", argv[1]);
        return 1;
    }
    code_n = fread(code, 1, sizeof code, f);
    if (!feof(f) || fgetc(f) != EOF || code_n == 0) {
        fprintf(stderr, "mkctr: %s is not a code of 1 to %u bytes\n", argv[1], PAGE);
        return 1;
    }
    fclose(f);
    for (int i = 0; i < 16; i++) {
        tkey[i] = (uint8_t)(0xA0 + i);
        tkey_update[i] = (uint8_t)(0xB0 + i);
        tkey_dlc[i] = (uint8_t)(0xC0 + i);
    }
    keys_file("aes_keys.txt", 1, "generatorConstant", K_2C, 0);
    keys_file("dump.txt", 1, "generator", K_2C, 0);
    keys_file("wrong.txt", 1, "generatorConstant", K_DEV, 0);
    keys_file("nogen.txt", 0, "generatorConstant", K_2C, 0);
    keys_file("same.txt", 1, "generatorConstant", K_2C, 1);
    put("empty.txt", "", 0);

    g = ncch(GAME, code, code_n, "game", 0x11);
    put("plain.cxi", g.b, g.n);
    ncch_encrypt(&g, 1, 2);
    put("game.cxi", g.b, g.n);
    g.b[0x18F] |= 0x20;
    put("seed.cxi", g.b, g.n);
    free(g.b);

    g = ncch(GAME, code, code_n, "game", 0x11);
    ncch_encrypt(&g, 0, 1);
    c = cia(GAME, 0x40010, &g, 1, 0, tkey);
    put("game.cia", c.b, c.n);
    {
        Blob t = bundle(&c);
        put("game.bcia", t.b, t.n);
        free(t.b);
    }
    free(c.b);
    free(g.b);

    g = ncch(GAME, code, code_n, "game", 0x11);
    ncch_encrypt(&g, 0xA, 2);
    u = ncch(UPDATE, code, code_n, "update", 0x55);
    ncch_encrypt(&u, 0xB, 2);
    c = ncsd(&g, &u);
    put("game.cci", c.b, c.n);
    {
        Blob z = z3ds(&c);
        put("game.z3ds", z.b, z.n);
        free(z.b);
    }
    free(c.b);
    free(g.b);
    free(u.b);

    u = ncch(UPDATE, code, code_n, "update", 0x55);
    ncch_encrypt(&u, 1, 2);
    c = cia(UPDATE, 0x40010, &u, 1, 1, tkey_update);
    put("update.cia", c.b, c.n);
    free(c.b);
    free(u.b);

    d[0] = dlc_ncch("dlc 0", 0x70);
    d[1] = dlc_ncch("dlc 1", 0x71);
    ncch_encrypt(&d[0], 1, 2);
    ncch_encrypt(&d[1], 1, 2);
    d[2].b = NULL;
    d[2].n = 0;
    c = cia(DLC, 0x4008C, d, 3, 0, tkey_dlc);
    put("dlc.cia", c.b, c.n);
    free(c.b);
    free(d[0].b);
    free(d[1].b);
    return 0;
}
