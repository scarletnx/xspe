/* SPDX-License-Identifier: GPL-3.0-or-later
   tarxz.c: pure-C99 XZ container + LZMA2 decoder + POSIX ustar/PAX/GNU-longname tar reader (tarxz.h).
   Implements the XZ File Format 1.0.4 (stream header/footer, VLI, block headers, NONE/CRC32/CRC64/SHA-256
   checks, index verification, concatenated streams and stream padding), LZMA2 chunks + LZMA1 range coder
   with a bounded ring dictionary (up to 64 MiB), and streaming tar listing/extraction with strict path and
   entry-type checks. */
#include "port.h"
#include "tarxz.h"

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

#define TARXZ_MAX_DICT   (64u * 1024u * 1024u) /* 64 MiB cap: covers xz -0..-9, prevents OOM on phones */
#define TARXZ_MAX_BLOCKS (1u << 20)
#define TARXZ_MAX_META   (1u << 20)
#define TARXZ_MAX_PATH   4096u

/* ---- little-endian & string helpers ---- */

static uint32_t rd_le32(const uint8_t *p)
{
	return (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

static uint64_t rd_le64(const uint8_t *p)
{
	return (uint64_t)rd_le32(p) | ((uint64_t)rd_le32(p + 4) << 32);
}

static size_t tar_strnlen(const char *s, size_t max)
{
	size_t n = 0;
	while (n < max && s[n])
		n++;
	return n;
}

/* ---- CRC32 (IEEE 802.3), CRC64 (ECMA-182), SHA-256 (FIPS 180-4) ---- */

static uint32_t crc32_tab[256];
static uint64_t crc64_tab[256];
static int crc_tabs_ready;

static void crc_init_tabs(void)
{
	if (crc_tabs_ready)
		return;
	for (uint32_t i = 0; i < 256; i++) {
		uint32_t c32 = i;
		uint64_t c64 = i;
		for (int k = 0; k < 8; k++) {
			c32 = (c32 & 1u) ? (0xEDB88320u ^ (c32 >> 1)) : (c32 >> 1);
			c64 = (c64 & 1ull) ? (0xC96C5795D7870F42ull ^ (c64 >> 1)) : (c64 >> 1);
		}
		crc32_tab[i] = c32;
		crc64_tab[i] = c64;
	}
	crc_tabs_ready = 1;
}

static uint32_t crc32_update(uint32_t crc, const uint8_t *p, size_t n)
{
	for (size_t i = 0; i < n; i++)
		crc = crc32_tab[(crc ^ p[i]) & 0xFFu] ^ (crc >> 8);
	return crc;
}

static uint32_t crc32_buf(const uint8_t *p, size_t n)
{
	return ~crc32_update(~0u, p, n);
}

static uint64_t crc64_update(uint64_t crc, const uint8_t *p, size_t n)
{
	for (size_t i = 0; i < n; i++)
		crc = crc64_tab[(crc ^ p[i]) & 0xFFu] ^ (crc >> 8);
	return crc;
}

typedef struct {
	uint32_t h[8];
	uint8_t buf[64];
	size_t n;
	uint64_t total;
} Sha256Ctx;

static const uint32_t K256[64] = {
	0x428a2f98u, 0x71374491u, 0xb5c0fbcfu, 0xe9b5dba5u, 0x3956c25bu, 0x59f111f1u, 0x923f82a4u, 0xab1c5ed5u,
	0xd807aa98u, 0x12835b01u, 0x243185beu, 0x550c7dc3u, 0x72be5d74u, 0x80deb1feu, 0x9bdc06a7u, 0xc19bf174u,
	0xe49b69c1u, 0xefbe4786u, 0x0fc19dc6u, 0x240ca1ccu, 0x2de92c6fu, 0x4a7484aau, 0x5cb0a9dcu, 0x76f988dau,
	0x983e5152u, 0xa831c66du, 0xb00327c8u, 0xbf597fc7u, 0xc6e00bf3u, 0xd5a79147u, 0x06ca6351u, 0x14292967u,
	0x27b70a85u, 0x2e1b2138u, 0x4d2c6dfcu, 0x53380d13u, 0x650a7354u, 0x766a0abbu, 0x81c2c92eu, 0x92722c85u,
	0xa2bfe8a1u, 0xa81a664bu, 0xc24b8b70u, 0xc76c51a3u, 0xd192e819u, 0xd6990624u, 0xf40e3585u, 0x106aa070u,
	0x19a4c116u, 0x1e376c08u, 0x2748774cu, 0x34b0bcb5u, 0x391c0cb3u, 0x4ed8aa4au, 0x5b9cca4fu, 0x682e6ff3u,
	0x748f82eeu, 0x78a5636fu, 0x84c87814u, 0x8cc70208u, 0x90befffau, 0xa4506cebu, 0xbef9a3f7u, 0xc67178f2u};

static uint32_t ror32(uint32_t x, int n) { return (x >> n) | (x << (32 - n)); }

static void sha256_block(uint32_t h[8], const uint8_t *p)
{
	uint32_t w[64];
	for (int i = 0; i < 16; i++)
		w[i] = ((uint32_t)p[4 * i] << 24) | ((uint32_t)p[4 * i + 1] << 16) |
		       ((uint32_t)p[4 * i + 2] << 8) | (uint32_t)p[4 * i + 3];
	for (int i = 16; i < 64; i++) {
		uint32_t s0 = ror32(w[i - 15], 7) ^ ror32(w[i - 15], 18) ^ (w[i - 15] >> 3);
		uint32_t s1 = ror32(w[i - 2], 17) ^ ror32(w[i - 2], 19) ^ (w[i - 2] >> 10);
		w[i] = w[i - 16] + s0 + w[i - 7] + s1;
	}
	uint32_t a = h[0], b = h[1], c = h[2], d = h[3], e = h[4], f = h[5], g = h[6], k = h[7];
	for (int i = 0; i < 64; i++) {
		uint32_t t1 = k + (ror32(e, 6) ^ ror32(e, 11) ^ ror32(e, 25)) + ((e & f) ^ (~e & g)) + K256[i] + w[i];
		uint32_t t2 = (ror32(a, 2) ^ ror32(a, 13) ^ ror32(a, 22)) + ((a & b) ^ (a & c) ^ (b & c));
		k = g, g = f, f = e, e = d + t1, d = c, c = b, b = a, a = t1 + t2;
	}
	h[0] += a, h[1] += b, h[2] += c, h[3] += d, h[4] += e, h[5] += f, h[6] += g, h[7] += k;
}

static void sha256_init(Sha256Ctx *ctx)
{
	ctx->h[0] = 0x6a09e667u;
	ctx->h[1] = 0xbb67ae85u;
	ctx->h[2] = 0x3c6ef372u;
	ctx->h[3] = 0xa54ff53au;
	ctx->h[4] = 0x510e527fu;
	ctx->h[5] = 0x9b05688cu;
	ctx->h[6] = 0x1f83d9abu;
	ctx->h[7] = 0x5be0cd19u;
	ctx->n = 0;
	ctx->total = 0;
}

static void sha256_update(Sha256Ctx *ctx, const uint8_t *p, size_t len)
{
	ctx->total += len;
	if (ctx->n > 0) {
		size_t take = 64 - ctx->n;
		if (take > len)
			take = len;
		memcpy(ctx->buf + ctx->n, p, take);
		ctx->n += take;
		p += take;
		len -= take;
		if (ctx->n == 64) {
			sha256_block(ctx->h, ctx->buf);
			ctx->n = 0;
		}
	}
	while (len >= 64) {
		sha256_block(ctx->h, p);
		p += 64;
		len -= 64;
	}
	if (len > 0) {
		memcpy(ctx->buf, p, len);
		ctx->n = len;
	}
}

static void sha256_final(Sha256Ctx *ctx, uint8_t out[32])
{
	uint8_t tail[128] = {0};
	memcpy(tail, ctx->buf, ctx->n);
	tail[ctx->n] = 0x80u;
	size_t len = ctx->n + 1 + 8 <= 64 ? 64 : 128;
	uint64_t bits = ctx->total * 8;
	for (int i = 0; i < 8; i++)
		tail[len - 1 - i] = (uint8_t)(bits >> (8 * i));
	sha256_block(ctx->h, tail);
	if (len == 128)
		sha256_block(ctx->h, tail + 64);
	for (int i = 0; i < 8; i++) {
		out[4 * i] = (uint8_t)(ctx->h[i] >> 24);
		out[4 * i + 1] = (uint8_t)(ctx->h[i] >> 16);
		out[4 * i + 2] = (uint8_t)(ctx->h[i] >> 8);
		out[4 * i + 3] = (uint8_t)ctx->h[i];
	}
}

/* ---- buffered FILE* reader ---- */

typedef struct {
	FILE *f;
	uint8_t buf[16384];
	size_t pos, len;
	int eof, err;
} InBuf;

static int in_refill(InBuf *in)
{
	if (in->eof || in->err)
		return -1;
	size_t n = fread(in->buf, 1, sizeof in->buf, in->f);
	if (n == 0) {
		if (ferror(in->f))
			in->err = 1;
		else
			in->eof = 1;
		return -1;
	}
	in->pos = 0;
	in->len = n;
	return 0;
}

static int in_peek(InBuf *in)
{
	if (in->pos == in->len && in_refill(in) != 0)
		return -1;
	return in->buf[in->pos];
}

static int in_getc(InBuf *in)
{
	if (in->pos == in->len && in_refill(in) != 0)
		return -1;
	return in->buf[in->pos++];
}

static int in_read(InBuf *in, uint8_t *dst, size_t n)
{
	while (n > 0) {
		if (in->pos == in->len && in_refill(in) != 0)
			return -1;
		size_t take = in->len - in->pos;
		if (take > n)
			take = n;
		memcpy(dst, in->buf + in->pos, take);
		in->pos += take;
		dst += take;
		n -= take;
	}
	return 0;
}

/* ---- streaming POSIX ustar / PAX / GNU-longname tar reader ---- */

enum { TAR_HDR, TAR_FILE, TAR_META, TAR_SKIP, TAR_PAD, TAR_DONE };

typedef struct {
	int extract;
	int state;
	uint8_t hdr[512];
	size_t hdr_len;
	uint64_t rem;
	size_t pad;
	uint64_t zero_blocks;
	uint64_t seen_entries;
	FILE *out;
	char *next_path;
	uint64_t next_size;
	int next_size_set;
	uint8_t *meta_buf;
	size_t meta_len, meta_cap;
	int meta_kind;
	const char *archive;
} TarState;

static void tar_init(TarState *t, const char *archive, int extract)
{
	memset(t, 0, sizeof *t);
	t->archive = archive;
	t->extract = extract;
	t->state = TAR_HDR;
}

static void tar_cleanup(TarState *t)
{
	if (t->out) {
		fclose(t->out);
		t->out = NULL;
	}
	free(t->next_path);
	t->next_path = NULL;
	free(t->meta_buf);
	t->meta_buf = NULL;
}

static int tar_parse_octal(const uint8_t *p, size_t n, uint64_t *out)
{
	size_t i = 0;
	while (i < n && (p[i] == ' ' || p[i] == '\0'))
		i++;
	uint64_t v = 0;
	int any = 0;
	for (; i < n; i++) {
		if (p[i] == '\0' || p[i] == ' ')
			break;
		if (p[i] < '0' || p[i] > '7')
			return -1;
		if (v > (UINT64_MAX >> 3))
			return -1;
		v = (v << 3) | (uint64_t)(p[i] - '0');
		any = 1;
	}
	while (i < n && (p[i] == ' ' || p[i] == '\0'))
		i++;
	if (i != n)
		return -1;
	*out = any ? v : 0;
	return 0;
}

static int tar_parse_size(const uint8_t *p, size_t n, uint64_t *out)
{
	if (n > 0 && (p[0] & 0x80u)) {
		/* GNU / POSIX base-256 unsigned extension */
		if (p[0] != 0x80u)
			return -1;
		uint64_t v = 0;
		for (size_t i = 1; i < n; i++) {
			if (v > (UINT64_MAX >> 8))
				return -1;
			v = (v << 8) | p[i];
		}
		*out = v;
		return 0;
	}
	return tar_parse_octal(p, n, out);
}

static int tar_header_checksum_ok(const uint8_t hdr[512])
{
	uint64_t want = 0;
	if (tar_parse_octal(hdr + 148, 8, &want) != 0)
		return 0;
	uint64_t usum = 0;
	int64_t ssum = 0;
	for (size_t i = 0; i < 512; i++) {
		uint8_t b = (i >= 148 && i < 156) ? (uint8_t)' ' : hdr[i];
		usum += b;
		ssum += (int8_t)b;
	}
	return want == usum || (ssum >= 0 && want == (uint64_t)ssum);
}

static int tar_block_zero(const uint8_t hdr[512])
{
	for (size_t i = 0; i < 512; i++)
		if (hdr[i] != 0)
			return 0;
	return 1;
}

/* Validate and normalize a tar extraction path. Rejects empty paths, absolute paths,
   drive prefixes, backslashes, '..' components, and trailing slashes on regular files.
   Sets *out_empty = 1 when a directory entry refers to the current directory ("." or "./"). */
static int tar_safe_path(const char *raw, int is_dir, char *out, size_t out_cap, int *out_empty)
{
	*out_empty = 0;
	if (!raw || !raw[0])
		return -1;
	if (raw[0] == '/' || raw[0] == '\\')
		return -1;
	if (((raw[0] >= 'A' && raw[0] <= 'Z') || (raw[0] >= 'a' && raw[0] <= 'z')) && raw[1] == ':')
		return -1;
	size_t raw_len = strlen(raw);
	if (!is_dir && raw[raw_len - 1] == '/')
		return -1;
	for (size_t i = 0; i < raw_len; i++)
		if (raw[i] == '\\')
			return -1;

	size_t olen = 0;
	const char *p = raw;
	while (*p) {
		while (*p == '/')
			p++;
		if (!*p)
			break;
		const char *seg = p;
		while (*p && *p != '/')
			p++;
		size_t slen = (size_t)(p - seg);
		if (slen == 2 && seg[0] == '.' && seg[1] == '.')
			return -1;
		if (slen == 1 && seg[0] == '.')
			continue;
		if (olen + (olen ? 1u : 0u) + slen + 1u > out_cap)
			return -1;
		if (olen)
			out[olen++] = '/';
		memcpy(out + olen, seg, slen);
		olen += slen;
	}
	out[olen] = '\0';
	if (olen == 0) {
		if (!is_dir)
			return -1;
		*out_empty = 1;
	}
	return 0;
}

static int tar_ensure_dir(const char *path)
{
	struct stat st;
	if (lstat(path, &st) == 0)
		return S_ISDIR(st.st_mode) ? 0 : -1;
	if (mkdir(path, 0777) == 0)
		return 0;
	if (errno == EEXIST && lstat(path, &st) == 0 && S_ISDIR(st.st_mode))
		return 0;
	return -1;
}

static int tar_mkdir_p(const char *path)
{
	char tmp[TARXZ_MAX_PATH];
	size_t n = strlen(path);
	if (n == 0 || n >= sizeof tmp)
		return -1;
	memcpy(tmp, path, n + 1);
	for (char *s = tmp + 1; *s; s++) {
		if (*s == '/') {
			*s = '\0';
			if (tar_ensure_dir(tmp) != 0)
				return -1;
			*s = '/';
		}
	}
	return tar_ensure_dir(tmp);
}

static FILE *tar_open_out(const char *path, uint64_t mode)
{
	const char *slash = strrchr(path, '/');
	if (slash) {
		char dir[TARXZ_MAX_PATH];
		size_t dlen = (size_t)(slash - path);
		if (dlen >= sizeof dir)
			return NULL;
		memcpy(dir, path, dlen);
		dir[dlen] = '\0';
		if (tar_mkdir_p(dir) != 0)
			return NULL;
	}
#if defined(_WIN32) || defined(__DJGPP__)
	(void)mode;
	return fopen(path, "wb");
#else
	int flags = O_WRONLY | O_CREAT | O_TRUNC;
#ifdef O_NOFOLLOW
	flags |= O_NOFOLLOW;
#endif
	int fd = open(path, flags, (mode & 0111u) ? 0777 : 0666);
	if (fd < 0)
		return NULL;
	FILE *f = fdopen(fd, "wb");
	if (!f) {
		close(fd);
		return NULL;
	}
	return f;
#endif
}

static int tar_parse_pax(TarState *t, const uint8_t *buf, size_t len)
{
	size_t pos = 0;
	while (pos < len) {
		size_t rec_start = pos;
		uint64_t rec_len = 0;
		int digits = 0;
		while (pos < len && buf[pos] >= '0' && buf[pos] <= '9') {
			if (rec_len > 100000000ull)
				return -1;
			rec_len = rec_len * 10 + (uint64_t)(buf[pos] - '0');
			pos++;
			digits++;
		}
		if (!digits || pos >= len || buf[pos] != ' ')
			return -1;
		pos++;
		if (rec_len < (uint64_t)(pos - rec_start + 1) || rec_start + rec_len > len)
			return -1;
		size_t rec_end = (size_t)(rec_start + rec_len);
		if (buf[rec_end - 1] != '\n')
			return -1;
		const uint8_t *eq = memchr(buf + pos, '=', rec_end - 1 - pos);
		if (!eq)
			return -1;
		size_t klen = (size_t)(eq - (buf + pos));
		const uint8_t *val = eq + 1;
		size_t vlen = (size_t)((buf + rec_end - 1) - val);
		if (klen == 4 && memcmp(buf + pos, "path", 4) == 0) {
			if (vlen == 0 || vlen >= TARXZ_MAX_PATH || memchr(val, '\0', vlen) != NULL)
				return -1;
			char *s = malloc(vlen + 1);
			if (!s)
				return -1;
			memcpy(s, val, vlen);
			s[vlen] = '\0';
			free(t->next_path);
			t->next_path = s;
		} else if (klen == 4 && memcmp(buf + pos, "size", 4) == 0) {
			if (vlen == 0)
				return -1;
			uint64_t sv = 0;
			for (size_t i = 0; i < vlen; i++) {
				if (val[i] < '0' || val[i] > '9')
					return -1;
				if (sv > (UINT64_MAX - 9) / 10)
					return -1;
				sv = sv * 10 + (uint64_t)(val[i] - '0');
			}
			t->next_size = sv;
			t->next_size_set = 1;
		}
		pos = rec_end;
	}
	return 0;
}

static int tar_finish_meta(TarState *t)
{
	if (t->meta_kind == 'x') {
		if (tar_parse_pax(t, t->meta_buf, t->meta_len) != 0) {
			fprintf(stderr, "gui: %s: invalid pax extended header\n", t->archive);
			return -1;
		}
	} else if (t->meta_kind == 'L') {
		size_t n = t->meta_len;
		while (n > 0 && t->meta_buf[n - 1] == '\0')
			n--;
		if (n == 0 || n >= TARXZ_MAX_PATH || memchr(t->meta_buf, '\0', n) != NULL) {
			fprintf(stderr, "gui: %s: invalid long filename header\n", t->archive);
			return -1;
		}
		char *s = malloc(n + 1);
		if (!s)
			return -1;
		memcpy(s, t->meta_buf, n);
		s[n] = '\0';
		free(t->next_path);
		t->next_path = s;
	}
	free(t->meta_buf);
	t->meta_buf = NULL;
	t->meta_len = t->meta_cap = 0;
	return 0;
}

static int tar_process_header(TarState *t)
{
	if (tar_block_zero(t->hdr)) {
		if (t->next_path || t->next_size_set) {
			fprintf(stderr, "gui: %s: dangling tar extended header\n", t->archive);
			return -1;
		}
		t->zero_blocks++;
		if (t->zero_blocks >= 2)
			t->state = TAR_DONE;
		return 0;
	}
	t->zero_blocks = 0;
	if (!tar_header_checksum_ok(t->hdr)) {
		fprintf(stderr, "gui: %s: invalid tar header checksum\n", t->archive);
		return -1;
	}
	uint64_t size = 0, mode = 0644;
	if (tar_parse_size(t->hdr + 124, 12, &size) != 0) {
		fprintf(stderr, "gui: %s: invalid tar entry size\n", t->archive);
		return -1;
	}
	if (tar_parse_octal(t->hdr + 100, 8, &mode) != 0)
		mode = 0644;
	uint8_t tf = t->hdr[156];
	size_t pad = (size_t)((512u - (size & 511u)) & 511u);

	if (tf == 'x' || tf == 'g' || tf == 'L' || tf == 'K') {
		if (size > TARXZ_MAX_META) {
			fprintf(stderr, "gui: %s: tar metadata header too large\n", t->archive);
			return -1;
		}
		free(t->meta_buf);
		t->meta_buf = size ? malloc((size_t)size) : NULL;
		if (size && !t->meta_buf)
			return -1;
		t->meta_len = 0;
		t->meta_cap = (size_t)size;
		t->meta_kind = tf;
		t->rem = size;
		t->pad = pad;
		if (size == 0) {
			if (tar_finish_meta(t) != 0)
				return -1;
			t->state = pad ? TAR_PAD : TAR_HDR;
		} else {
			t->state = TAR_META;
		}
		return 0;
	}

	char name_buf[TARXZ_MAX_PATH];
	const char *entry_name = NULL;
	if (t->next_path) {
		entry_name = t->next_path;
	} else {
		size_t nlen = tar_strnlen((const char *)t->hdr, 100);
		size_t plen = 0;
		if (memcmp(t->hdr + 257, "ustar", 5) == 0 && t->hdr[345] != '\0')
			plen = tar_strnlen((const char *)t->hdr + 345, 155);
		if (plen > 0) {
			if (plen + 1 + nlen >= sizeof name_buf) {
				fprintf(stderr, "gui: %s: tar path too long\n", t->archive);
				return -1;
			}
			memcpy(name_buf, t->hdr + 345, plen);
			name_buf[plen] = '/';
			memcpy(name_buf + plen + 1, t->hdr, nlen);
			name_buf[plen + 1 + nlen] = '\0';
		} else {
			memcpy(name_buf, t->hdr, nlen);
			name_buf[nlen] = '\0';
		}
		entry_name = name_buf;
	}
	if (t->next_size_set) {
		size = t->next_size;
		pad = (size_t)((512u - (size & 511u)) & 511u);
		t->next_size_set = 0;
	}
	t->seen_entries++;

	if (!t->extract) {
		printf("%s\n", entry_name);
		free(t->next_path);
		t->next_path = NULL;
		t->rem = size;
		t->pad = pad;
		t->state = size ? TAR_SKIP : (pad ? TAR_PAD : TAR_HDR);
		return 0;
	}

	/* Extraction: strictly allow only regular files ('0' / '\0') and directories ('5'). */
	int is_dir = (tf == '5');
	int is_reg = (tf == '0' || tf == '\0');
	if (tf == '\0' && size == 0 && entry_name[0] && entry_name[strlen(entry_name) - 1] == '/') {
		is_dir = 1;
		is_reg = 0;
	}
	if (!is_dir && !is_reg) {
		fprintf(stderr, "gui: %s: refusing unsupported tar entry type '%c' for %s\n", t->archive,
			(tf >= 32 && tf < 127) ? (char)tf : '?', entry_name);
		free(t->next_path);
		t->next_path = NULL;
		return -1;
	}

	char safe[TARXZ_MAX_PATH];
	int empty_dir = 0;
	if (tar_safe_path(entry_name, is_dir, safe, sizeof safe, &empty_dir) != 0) {
		fprintf(stderr, "gui: %s: refusing unsafe tar path: %s\n", t->archive, entry_name);
		free(t->next_path);
		t->next_path = NULL;
		return -1;
	}
	free(t->next_path);
	t->next_path = NULL;

	if (is_dir) {
		if (!empty_dir && tar_mkdir_p(safe) != 0) {
			fprintf(stderr, "gui: %s: cannot create directory %s: %s\n", t->archive, safe, strerror(errno));
			return -1;
		}
		t->rem = size;
		t->pad = pad;
		t->state = size ? TAR_SKIP : (pad ? TAR_PAD : TAR_HDR);
		return 0;
	}

	t->out = tar_open_out(safe, mode);
	if (!t->out) {
		fprintf(stderr, "gui: %s: cannot write %s: %s\n", t->archive, safe, strerror(errno));
		return -1;
	}
	if (size == 0) {
		if (fclose(t->out) != 0) {
			t->out = NULL;
			fprintf(stderr, "gui: %s: close failed for %s\n", t->archive, safe);
			return -1;
		}
		t->out = NULL;
		t->state = TAR_HDR;
		return 0;
	}
	t->rem = size;
	t->pad = pad;
	t->state = TAR_FILE;
	return 0;
}

static int tar_feed(TarState *t, const uint8_t *p, size_t n)
{
	while (n > 0) {
		if (t->state == TAR_DONE)
			return 0;
		if (t->state == TAR_HDR) {
			size_t need = 512 - t->hdr_len;
			size_t take = n < need ? n : need;
			memcpy(t->hdr + t->hdr_len, p, take);
			t->hdr_len += take;
			p += take;
			n -= take;
			if (t->hdr_len == 512) {
				t->hdr_len = 0;
				if (tar_process_header(t) != 0)
					return -1;
			}
		} else if (t->state == TAR_FILE) {
			size_t take = (uint64_t)n < t->rem ? n : (size_t)t->rem;
			if (fwrite(p, 1, take, t->out) != take) {
				fprintf(stderr, "gui: %s: write error while unpacking\n", t->archive);
				return -1;
			}
			p += take;
			n -= take;
			t->rem -= take;
			if (t->rem == 0) {
				if (fclose(t->out) != 0) {
					t->out = NULL;
					fprintf(stderr, "gui: %s: write error on close\n", t->archive);
					return -1;
				}
				t->out = NULL;
				t->state = t->pad ? TAR_PAD : TAR_HDR;
			}
		} else if (t->state == TAR_META) {
			size_t take = (uint64_t)n < t->rem ? n : (size_t)t->rem;
			memcpy(t->meta_buf + t->meta_len, p, take);
			t->meta_len += take;
			p += take;
			n -= take;
			t->rem -= take;
			if (t->rem == 0) {
				if (tar_finish_meta(t) != 0)
					return -1;
				t->state = t->pad ? TAR_PAD : TAR_HDR;
			}
		} else if (t->state == TAR_SKIP) {
			size_t take = (uint64_t)n < t->rem ? n : (size_t)t->rem;
			p += take;
			n -= take;
			t->rem -= take;
			if (t->rem == 0)
				t->state = t->pad ? TAR_PAD : TAR_HDR;
		} else if (t->state == TAR_PAD) {
			size_t take = n < t->pad ? n : t->pad;
			p += take;
			n -= take;
			t->pad -= take;
			if (t->pad == 0)
				t->state = TAR_HDR;
		}
	}
	return 0;
}

static int tar_finish(TarState *t)
{
	if (t->state != TAR_DONE && (t->state != TAR_HDR || t->hdr_len != 0)) {
		fprintf(stderr, "gui: %s: truncated tar archive\n", t->archive);
		return -1;
	}
	if (t->next_path || t->next_size_set) {
		fprintf(stderr, "gui: %s: dangling tar extended header at EOF\n", t->archive);
		return -1;
	}
	if (t->zero_blocks == 0 && t->seen_entries == 0) {
		fprintf(stderr, "gui: %s: empty tar archive\n", t->archive);
		return -1;
	}
	return 0;
}

/* ---- XZ check & sink ---- */

typedef struct {
	int type;
	uint32_t crc32;
	uint64_t crc64;
	Sha256Ctx sha;
} XzCheck;

static int xz_check_size(int type)
{
	switch (type) {
	case 0x00: return 0;
	case 0x01: return 4;
	case 0x04: return 8;
	case 0x0A: return 32;
	default: return -1;
	}
}

static void xz_check_init(XzCheck *c, int type)
{
	c->type = type;
	c->crc32 = ~0u;
	c->crc64 = ~0ull;
	if (type == 0x0A)
		sha256_init(&c->sha);
}

static void xz_check_update(XzCheck *c, const uint8_t *p, size_t n)
{
	if (c->type == 0x01)
		c->crc32 = crc32_update(c->crc32, p, n);
	else if (c->type == 0x04)
		c->crc64 = crc64_update(c->crc64, p, n);
	else if (c->type == 0x0A)
		sha256_update(&c->sha, p, n);
}

static int xz_check_verify(XzCheck *c, const uint8_t *want)
{
	if (c->type == 0x00)
		return 0;
	if (c->type == 0x01)
		return (~c->crc32) == rd_le32(want) ? 0 : -1;
	if (c->type == 0x04)
		return (~c->crc64) == rd_le64(want) ? 0 : -1;
	if (c->type == 0x0A) {
		uint8_t got[32];
		sha256_final(&c->sha, got);
		return memcmp(got, want, 32) == 0 ? 0 : -1;
	}
	return -1;
}

typedef struct {
	XzCheck *chk;
	TarState *tar;
} XzSink;

static int sink_write(XzSink *s, const uint8_t *p, size_t n)
{
	if (n == 0)
		return 0;
	xz_check_update(s->chk, p, n);
	return tar_feed(s->tar, p, n);
}

/* ---- LZMA1 / LZMA2 decoder ---- */

#define LZMA_TOP       0x01000000u
#define LZMA_PROB_INIT 1024u

typedef struct {
	const uint8_t *p, *end;
	uint32_t range, code;
	int eof;
} RangeDec;

static void rc_norm(RangeDec *rc)
{
	if (rc->range < LZMA_TOP) {
		if (rc->p >= rc->end) {
			rc->eof = 1;
			return;
		}
		rc->range <<= 8;
		rc->code = (rc->code << 8) | *rc->p++;
	}
}

static uint32_t rc_bit(RangeDec *rc, uint16_t *prob)
{
	uint32_t p = *prob;
	uint32_t bound = (rc->range >> 11) * p;
	if (rc->code < bound) {
		rc->range = bound;
		*prob = (uint16_t)(p + ((2048u - p) >> 5));
		rc_norm(rc);
		return 0;
	}
	rc->range -= bound;
	rc->code -= bound;
	*prob = (uint16_t)(p - (p >> 5));
	rc_norm(rc);
	return 1;
}

static uint32_t rc_direct(RangeDec *rc, uint32_t nbits)
{
	uint32_t v = 0;
	for (uint32_t i = 0; i < nbits; i++) {
		rc->range >>= 1;
		v <<= 1;
		if (rc->code >= rc->range) {
			rc->code -= rc->range;
			v |= 1u;
		}
		rc_norm(rc);
	}
	return v;
}

static uint32_t rc_bit_tree(RangeDec *rc, uint16_t *probs, uint32_t nbits)
{
	uint32_t m = 1;
	for (uint32_t i = 0; i < nbits; i++)
		m = (m << 1) | rc_bit(rc, &probs[m]);
	return m - (1u << nbits);
}

static uint32_t rc_rev_bit_tree(RangeDec *rc, uint16_t *probs, uint32_t nbits)
{
	uint32_t m = 1, sym = 0;
	for (uint32_t i = 0; i < nbits; i++) {
		uint32_t bit = rc_bit(rc, &probs[m]);
		m = (m << 1) | bit;
		sym |= bit << i;
	}
	return sym;
}

typedef struct {
	uint16_t choice;
	uint16_t choice2;
	uint16_t low[16][8];
	uint16_t mid[16][8];
	uint16_t high[256];
} LenDec;

static void len_reset(LenDec *l)
{
	l->choice = LZMA_PROB_INIT;
	l->choice2 = LZMA_PROB_INIT;
	for (int i = 0; i < 16; i++)
		for (int j = 0; j < 8; j++) {
			l->low[i][j] = LZMA_PROB_INIT;
			l->mid[i][j] = LZMA_PROB_INIT;
		}
	for (int i = 0; i < 256; i++)
		l->high[i] = LZMA_PROB_INIT;
}

static uint32_t len_decode(RangeDec *rc, LenDec *l, uint32_t pstate)
{
	if (!rc_bit(rc, &l->choice))
		return rc_bit_tree(rc, l->low[pstate], 3);
	if (!rc_bit(rc, &l->choice2))
		return 8u + rc_bit_tree(rc, l->mid[pstate], 3);
	return 16u + rc_bit_tree(rc, l->high, 8);
}

typedef struct {
	uint8_t *buf;
	uint32_t cap;
	uint32_t limit;
	uint32_t pos;
	uint32_t flush_pos;
	uint64_t total;
} LzDict;

static int dict_init(LzDict *d, uint32_t limit)
{
	memset(d, 0, sizeof *d);
	if (limit < 4096u)
		limit = 4096u;
	d->limit = limit;
	d->cap = limit < 65536u ? limit : 65536u;
	d->buf = malloc(d->cap);
	return d->buf ? 0 : -1;
}

static void dict_free(LzDict *d)
{
	free(d->buf);
	d->buf = NULL;
}

static void dict_reset(LzDict *d)
{
	d->pos = 0;
	d->flush_pos = 0;
	d->total = 0;
}

static int dict_flush(LzDict *d, XzSink *sink)
{
	if (d->pos > d->flush_pos) {
		if (sink_write(sink, d->buf + d->flush_pos, d->pos - d->flush_pos) != 0)
			return -1;
		d->flush_pos = d->pos;
	}
	return 0;
}

static int dict_put(LzDict *d, uint8_t b, XzSink *sink)
{
	if (d->pos == d->cap) {
		if (d->cap < d->limit) {
			uint32_t nc = d->cap * 2u;
			if (nc > d->limit || nc < d->cap)
				nc = d->limit;
			uint8_t *nb = realloc(d->buf, nc);
			if (!nb)
				return -1;
			d->buf = nb;
			d->cap = nc;
		} else {
			if (dict_flush(d, sink) != 0)
				return -1;
			d->pos = 0;
			d->flush_pos = 0;
		}
	}
	d->buf[d->pos++] = b;
	d->total++;
	return 0;
}

static uint32_t dict_avail(const LzDict *d)
{
	return d->total < (uint64_t)d->limit ? (uint32_t)d->total : d->limit;
}

static uint8_t dict_get(const LzDict *d, uint32_t dist)
{
	uint32_t back = dist + 1u;
	uint32_t idx = d->pos >= back ? (d->pos - back) : (d->cap - (back - d->pos));
	return d->buf[idx];
}

typedef struct {
	LzDict dict;
	uint32_t lc, lp, pb;
	uint32_t state;
	uint32_t rep0, rep1, rep2, rep3;
	uint16_t is_match[192];
	uint16_t is_rep[12];
	uint16_t is_rep_g0[12];
	uint16_t is_rep_g1[12];
	uint16_t is_rep_g2[12];
	uint16_t is_rep0_long[192];
	uint16_t pos_slot[4][64];
	uint16_t spec_pos[128];
	uint16_t align[16];
	LenDec len_match;
	LenDec len_rep;
	uint16_t lit[16 * 768]; /* LZMA2 guarantees lc + lp <= 4 -> at most 16 tables */
} LzmaDec;

static void lzma_reset_state(LzmaDec *lz, uint32_t lc, uint32_t lp, uint32_t pb)
{
	lz->lc = lc;
	lz->lp = lp;
	lz->pb = pb;
	lz->state = 0;
	lz->rep0 = lz->rep1 = lz->rep2 = lz->rep3 = 0;
	for (int i = 0; i < 192; i++) {
		lz->is_match[i] = LZMA_PROB_INIT;
		lz->is_rep0_long[i] = LZMA_PROB_INIT;
	}
	for (int i = 0; i < 12; i++) {
		lz->is_rep[i] = LZMA_PROB_INIT;
		lz->is_rep_g0[i] = LZMA_PROB_INIT;
		lz->is_rep_g1[i] = LZMA_PROB_INIT;
		lz->is_rep_g2[i] = LZMA_PROB_INIT;
	}
	for (int i = 0; i < 4; i++)
		for (int j = 0; j < 64; j++)
			lz->pos_slot[i][j] = LZMA_PROB_INIT;
	for (int i = 0; i < 128; i++)
		lz->spec_pos[i] = LZMA_PROB_INIT;
	for (int i = 0; i < 16; i++)
		lz->align[i] = LZMA_PROB_INIT;
	len_reset(&lz->len_match);
	len_reset(&lz->len_rep);
	uint32_t nlit = (1u << (lc + lp)) * 768u;
	for (uint32_t i = 0; i < nlit; i++)
		lz->lit[i] = LZMA_PROB_INIT;
}

static uint8_t lzma_decode_lit(RangeDec *rc, uint16_t *probs, uint32_t state, uint8_t match_byte)
{
	uint32_t sym = 1;
	if (state >= 7) {
		uint32_t mb = match_byte;
		do {
			uint32_t mbit = (mb >> 7) & 1u;
			mb <<= 1;
			uint32_t bit = rc_bit(rc, &probs[0x100u + (mbit << 8) + sym]);
			sym = (sym << 1) | bit;
			if (mbit != bit)
				break;
		} while (sym < 0x100u);
	}
	while (sym < 0x100u)
		sym = (sym << 1) | rc_bit(rc, &probs[sym]);
	return (uint8_t)(sym & 0xFFu);
}

static int lzma_decode_chunk(LzmaDec *lz, const uint8_t *cbuf, uint32_t csize, uint32_t usize, XzSink *sink)
{
	if (csize < 5u || cbuf[0] != 0x00u)
		return -1;
	RangeDec rc;
	rc.p = cbuf + 5;
	rc.end = cbuf + csize;
	rc.range = 0xFFFFFFFFu;
	rc.code = ((uint32_t)cbuf[1] << 24) | ((uint32_t)cbuf[2] << 16) |
		  ((uint32_t)cbuf[3] << 8) | (uint32_t)cbuf[4];
	rc.eof = 0;

	uint32_t pb_mask = (1u << lz->pb) - 1u;
	uint32_t lp_mask = (1u << lz->lp) - 1u;
	uint32_t out = 0;

	while (out < usize) {
		uint32_t pstate = (uint32_t)lz->dict.total & pb_mask;
		uint32_t ms_idx = (lz->state << 4) + pstate;
		if (!rc_bit(&rc, &lz->is_match[ms_idx])) {
			uint32_t avail = dict_avail(&lz->dict);
			if (lz->state >= 7 && lz->rep0 >= avail)
				return -1;
			uint8_t prev = avail ? dict_get(&lz->dict, 0) : 0;
			uint32_t lit_idx = (((uint32_t)lz->dict.total & lp_mask) << lz->lc) |
					   ((uint32_t)prev >> (8u - lz->lc));
			uint8_t mbyte = lz->state >= 7 ? dict_get(&lz->dict, lz->rep0) : 0;
			uint8_t b = lzma_decode_lit(&rc, &lz->lit[lit_idx * 768u], lz->state, mbyte);
			if (rc.eof || dict_put(&lz->dict, b, sink) != 0)
				return -1;
			out++;
			if (lz->state < 4)
				lz->state = 0;
			else if (lz->state < 10)
				lz->state -= 3;
			else
				lz->state -= 6;
		} else {
			uint32_t mlen = 0;
			if (rc_bit(&rc, &lz->is_rep[lz->state])) {
				if (!rc_bit(&rc, &lz->is_rep_g0[lz->state])) {
					if (!rc_bit(&rc, &lz->is_rep0_long[ms_idx])) {
						if (lz->rep0 >= dict_avail(&lz->dict))
							return -1;
						uint8_t b = dict_get(&lz->dict, lz->rep0);
						if (rc.eof || dict_put(&lz->dict, b, sink) != 0)
							return -1;
						out++;
						lz->state = lz->state < 7 ? 9u : 11u;
						continue;
					}
				} else {
					uint32_t dist;
					if (!rc_bit(&rc, &lz->is_rep_g1[lz->state])) {
						dist = lz->rep1;
					} else {
						if (!rc_bit(&rc, &lz->is_rep_g2[lz->state])) {
							dist = lz->rep2;
						} else {
							dist = lz->rep3;
							lz->rep3 = lz->rep2;
						}
						lz->rep2 = lz->rep1;
					}
					lz->rep1 = lz->rep0;
					lz->rep0 = dist;
				}
				mlen = 2u + len_decode(&rc, &lz->len_rep, pstate);
				lz->state = lz->state < 7 ? 8u : 11u;
			} else {
				lz->rep3 = lz->rep2;
				lz->rep2 = lz->rep1;
				lz->rep1 = lz->rep0;
				mlen = 2u + len_decode(&rc, &lz->len_match, pstate);
				lz->state = lz->state < 7 ? 7u : 10u;
				uint32_t lstate = (mlen - 2u < 4u) ? (mlen - 2u) : 3u;
				uint32_t pslot = rc_bit_tree(&rc, lz->pos_slot[lstate], 6);
				if (pslot < 4u) {
					lz->rep0 = pslot;
				} else {
					uint32_t ndir = (pslot >> 1) - 1u;
					uint32_t base = (2u | (pslot & 1u)) << ndir;
					if (pslot < 14u)
						lz->rep0 = base + rc_rev_bit_tree(&rc, lz->spec_pos + (base - pslot), ndir);
					else
						lz->rep0 = base + (rc_direct(&rc, ndir - 4u) << 4) +
							   rc_rev_bit_tree(&rc, lz->align, 4);
				}
				if (lz->rep0 == 0xFFFFFFFFu)
					return -1; /* EOS marker not allowed in LZMA2 */
			}
			if (rc.eof || lz->rep0 >= dict_avail(&lz->dict) || mlen > usize - out)
				return -1;
			for (uint32_t k = 0; k < mlen; k++) {
				uint8_t b = dict_get(&lz->dict, lz->rep0);
				if (dict_put(&lz->dict, b, sink) != 0)
					return -1;
			}
			out += mlen;
		}
	}
	if (rc.eof || rc.code != 0 || rc.p != rc.end)
		return -1;
	return 0;
}

static int lzma2_decode_block(InBuf *in, uint32_t dict_size, XzSink *sink, uint64_t *comp_out, uint64_t *uncomp_out,
			      const char *archive)
{
	LzmaDec *lz = calloc(1, sizeof *lz);
	uint8_t *cbuf = malloc(65536);
	if (!lz || !cbuf) {
		free(lz);
		free(cbuf);
		return -1;
	}
	if (dict_init(&lz->dict, dict_size) != 0) {
		free(lz);
		free(cbuf);
		return -1;
	}

	int need_dict_reset = 1;
	int need_props = 1;
	uint64_t comp = 0, uncomp = 0;
	int rc = -1;

	for (;;) {
		int c = in_getc(in);
		if (c < 0) {
			fprintf(stderr, "gui: %s: truncated lzma2 stream\n", archive);
			goto done;
		}
		comp++;
		uint8_t ctrl = (uint8_t)c;
		if (ctrl == 0x00u) {
			rc = 0;
			break;
		}
		if (ctrl == 0x01u || ctrl == 0x02u) {
			if (ctrl == 0x01u) {
				dict_reset(&lz->dict);
				need_dict_reset = 0;
			} else if (need_dict_reset) {
				fprintf(stderr, "gui: %s: lzma2 uncompressed chunk without dictionary reset\n", archive);
				goto done;
			}
			uint8_t sz[2];
			if (in_read(in, sz, 2) != 0) {
				fprintf(stderr, "gui: %s: truncated lzma2 uncompressed chunk header\n", archive);
				goto done;
			}
			comp += 2;
			uint32_t usize = (((uint32_t)sz[0] << 8) | sz[1]) + 1u;
			if (in_read(in, cbuf, usize) != 0) {
				fprintf(stderr, "gui: %s: truncated lzma2 uncompressed chunk\n", archive);
				goto done;
			}
			comp += usize;
			for (uint32_t i = 0; i < usize; i++) {
				if (dict_put(&lz->dict, cbuf[i], sink) != 0)
					goto done;
			}
			if (dict_flush(&lz->dict, sink) != 0)
				goto done;
			uncomp += usize;
		} else if (ctrl >= 0x80u) {
			int mode = (ctrl >> 5) & 3;
			uint8_t hdr[4];
			if (in_read(in, hdr, 4) != 0) {
				fprintf(stderr, "gui: %s: truncated lzma2 chunk header\n", archive);
				goto done;
			}
			comp += 4;
			uint32_t usize = (((uint32_t)(ctrl & 0x1Fu) << 16) | ((uint32_t)hdr[0] << 8) | hdr[1]) + 1u;
			uint32_t csize = (((uint32_t)hdr[2] << 8) | hdr[3]) + 1u;
			if (mode == 3) {
				dict_reset(&lz->dict);
				need_dict_reset = 0;
			} else if (need_dict_reset) {
				fprintf(stderr, "gui: %s: lzma2 chunk without dictionary reset\n", archive);
				goto done;
			}
			if (mode >= 2) {
				int pb_c = in_getc(in);
				if (pb_c < 0 || pb_c >= 225) {
					fprintf(stderr, "gui: %s: invalid lzma2 properties byte\n", archive);
					goto done;
				}
				comp++;
				uint32_t prop = (uint32_t)pb_c;
				uint32_t lc = prop % 9u;
				prop /= 9u;
				uint32_t lp = prop % 5u;
				uint32_t pb = prop / 5u;
				if (lc + lp > 4u) {
					fprintf(stderr, "gui: %s: invalid lzma2 lc+lp > 4\n", archive);
					goto done;
				}
				lzma_reset_state(lz, lc, lp, pb);
				need_props = 0;
			} else {
				if (need_props) {
					fprintf(stderr, "gui: %s: lzma2 chunk missing properties\n", archive);
					goto done;
				}
				if (mode == 1)
					lzma_reset_state(lz, lz->lc, lz->lp, lz->pb);
			}
			if (in_read(in, cbuf, csize) != 0) {
				fprintf(stderr, "gui: %s: truncated lzma2 compressed payload\n", archive);
				goto done;
			}
			comp += csize;
			if (lzma_decode_chunk(lz, cbuf, csize, usize, sink) != 0) {
				fprintf(stderr, "gui: %s: corrupt lzma2 compressed stream\n", archive);
				goto done;
			}
			if (dict_flush(&lz->dict, sink) != 0)
				goto done;
			uncomp += usize;
		} else {
			fprintf(stderr, "gui: %s: invalid lzma2 control byte 0x%02x\n", archive, ctrl);
			goto done;
		}
	}

	*comp_out = comp;
	*uncomp_out = uncomp;
done:
	dict_free(&lz->dict);
	free(lz);
	free(cbuf);
	return rc;
}

/* ---- XZ container decoder ---- */

static int vli_mem(const uint8_t *buf, size_t len, size_t *pos, uint64_t *out)
{
	uint64_t v = 0;
	for (int i = 0; i < 9; i++) {
		if (*pos >= len)
			return -1;
		uint8_t b = buf[(*pos)++];
		if (i > 0 && b == 0)
			return -1;
		v |= (uint64_t)(b & 0x7Fu) << (7 * i);
		if (!(b & 0x80u)) {
			*out = v;
			return 0;
		}
	}
	return -1;
}

static int vli_in(InBuf *in, uint32_t *crc, uint64_t *nbytes, uint64_t *out)
{
	uint64_t v = 0;
	for (int i = 0; i < 9; i++) {
		int c = in_getc(in);
		if (c < 0)
			return -1;
		uint8_t b = (uint8_t)c;
		*crc = crc32_update(*crc, &b, 1);
		(*nbytes)++;
		if (i > 0 && b == 0)
			return -1;
		v |= (uint64_t)(b & 0x7Fu) << (7 * i);
		if (!(b & 0x80u)) {
			*out = v;
			return 0;
		}
	}
	return -1;
}

typedef struct {
	uint64_t unpadded;
	uint64_t uncomp;
} XzRec;

static int xz_decode_stream(InBuf *in, TarState *tar, const char *archive)
{
	static const uint8_t magic[6] = {0xFDu, '7', 'z', 'X', 'Z', 0x00u};
	uint8_t shdr[12];
	if (in_read(in, shdr, 12) != 0) {
		fprintf(stderr, "gui: %s: truncated xz stream header\n", archive);
		return -1;
	}
	if (memcmp(shdr, magic, 6) != 0) {
		fprintf(stderr, "gui: %s: bad xz stream magic\n", archive);
		return -1;
	}
	if (shdr[6] != 0x00u || (shdr[7] & 0xF0u) != 0) {
		fprintf(stderr, "gui: %s: unsupported xz stream flags\n", archive);
		return -1;
	}
	if (crc32_buf(shdr + 6, 2) != rd_le32(shdr + 8)) {
		fprintf(stderr, "gui: %s: xz stream header CRC32 mismatch\n", archive);
		return -1;
	}
	int check_type = shdr[7] & 0x0Fu;
	int check_len = xz_check_size(check_type);
	if (check_len < 0) {
		fprintf(stderr, "gui: %s: unsupported xz check type %d\n", archive, check_type);
		return -1;
	}

	XzRec *recs = NULL;
	size_t nrecs = 0, caprecs = 0;
	int rc = -1;

	for (;;) {
		int b0 = in_getc(in);
		if (b0 < 0) {
			fprintf(stderr, "gui: %s: unexpected EOF in xz stream\n", archive);
			goto done;
		}
		if (b0 == 0x00)
			break; /* Index Indicator */

		size_t bhdr_size = (size_t)(b0 + 1) * 4u;
		uint8_t bhdr[1024];
		bhdr[0] = (uint8_t)b0;
		if (in_read(in, bhdr + 1, bhdr_size - 1) != 0) {
			fprintf(stderr, "gui: %s: truncated xz block header\n", archive);
			goto done;
		}
		if (crc32_buf(bhdr, bhdr_size - 4) != rd_le32(bhdr + bhdr_size - 4)) {
			fprintf(stderr, "gui: %s: xz block header CRC32 mismatch\n", archive);
			goto done;
		}

		uint8_t bflags = bhdr[1];
		if ((bflags & 0x3Cu) != 0) {
			fprintf(stderr, "gui: %s: unsupported xz block flags\n", archive);
			goto done;
		}
		int nfilters = (bflags & 0x03) + 1;
		size_t bp = 2, bend = bhdr_size - 4;
		uint64_t hdr_comp = 0, hdr_uncomp = 0;
		int has_comp = (bflags & 0x40u) != 0;
		int has_uncomp = (bflags & 0x80u) != 0;
		if (has_comp && vli_mem(bhdr, bend, &bp, &hdr_comp) != 0) {
			fprintf(stderr, "gui: %s: invalid xz block compressed size\n", archive);
			goto done;
		}
		if (has_uncomp && vli_mem(bhdr, bend, &bp, &hdr_uncomp) != 0) {
			fprintf(stderr, "gui: %s: invalid xz block uncompressed size\n", archive);
			goto done;
		}
		if (nfilters != 1) {
			fprintf(stderr, "gui: %s: unsupported xz filter chain (%d filters)\n", archive, nfilters);
			goto done;
		}
		uint64_t fid = 0, psize = 0;
		if (vli_mem(bhdr, bend, &bp, &fid) != 0 || vli_mem(bhdr, bend, &bp, &psize) != 0 ||
		    fid != 0x21ull || psize != 1ull || bp >= bend) {
			fprintf(stderr, "gui: %s: unsupported xz filter (expected LZMA2)\n", archive);
			goto done;
		}
		uint8_t dprop = bhdr[bp++];
		if (dprop > 40u) {
			fprintf(stderr, "gui: %s: invalid lzma2 dictionary property %u\n", archive, dprop);
			goto done;
		}
		uint64_t dict64 = dprop == 40u ? 0xFFFFFFFFull : ((uint64_t)(2u | (dprop & 1u)) << (dprop / 2u + 11u));
		if (dict64 > TARXZ_MAX_DICT) {
			fprintf(stderr, "gui: %s: lzma2 dictionary %llu exceeds %u byte limit\n", archive,
				(unsigned long long)dict64, (unsigned)TARXZ_MAX_DICT);
			goto done;
		}
		while (bp < bend) {
			if (bhdr[bp++] != 0x00u) {
				fprintf(stderr, "gui: %s: non-zero xz block header padding\n", archive);
				goto done;
			}
		}

		XzCheck chk;
		xz_check_init(&chk, check_type);
		XzSink sink = {&chk, tar};
		uint64_t comp = 0, uncomp = 0;
		if (lzma2_decode_block(in, (uint32_t)dict64, &sink, &comp, &uncomp, archive) != 0)
			goto done;
		if (has_comp && comp != hdr_comp) {
			fprintf(stderr, "gui: %s: xz block compressed size mismatch\n", archive);
			goto done;
		}
		if (has_uncomp && uncomp != hdr_uncomp) {
			fprintf(stderr, "gui: %s: xz block uncompressed size mismatch\n", archive);
			goto done;
		}

		size_t bpad = (size_t)((4u - (comp & 3u)) & 3u);
		uint8_t padbuf[4];
		if (bpad > 0) {
			if (in_read(in, padbuf, bpad) != 0) {
				fprintf(stderr, "gui: %s: truncated xz block padding\n", archive);
				goto done;
			}
			for (size_t i = 0; i < bpad; i++) {
				if (padbuf[i] != 0x00u) {
					fprintf(stderr, "gui: %s: non-zero xz block padding\n", archive);
					goto done;
				}
			}
		}

		uint8_t cbytes[32];
		if (check_len > 0) {
			if (in_read(in, cbytes, (size_t)check_len) != 0) {
				fprintf(stderr, "gui: %s: truncated xz block check\n", archive);
				goto done;
			}
			if (xz_check_verify(&chk, cbytes) != 0) {
				fprintf(stderr, "gui: %s: xz block integrity check failed\n", archive);
				goto done;
			}
		}

		if (nrecs >= TARXZ_MAX_BLOCKS) {
			fprintf(stderr, "gui: %s: too many xz blocks\n", archive);
			goto done;
		}
		if (nrecs == caprecs) {
			caprecs = caprecs ? caprecs * 2 : 16;
			XzRec *nr = realloc(recs, caprecs * sizeof *nr);
			if (!nr)
				goto done;
			recs = nr;
		}
		recs[nrecs].unpadded = (uint64_t)bhdr_size + comp + (uint64_t)check_len;
		recs[nrecs].uncomp = uncomp;
		nrecs++;
	}

	/* Index (starts with 0x00 already consumed) */
	uint8_t ind = 0x00u;
	uint32_t icrc = crc32_update(~0u, &ind, 1);
	uint64_t ibytes = 1, rec_count = 0;
	if (vli_in(in, &icrc, &ibytes, &rec_count) != 0 || rec_count != (uint64_t)nrecs) {
		fprintf(stderr, "gui: %s: xz index record count mismatch\n", archive);
		goto done;
	}
	for (size_t i = 0; i < nrecs; i++) {
		uint64_t up = 0, uc = 0;
		if (vli_in(in, &icrc, &ibytes, &up) != 0 || vli_in(in, &icrc, &ibytes, &uc) != 0 ||
		    up != recs[i].unpadded || uc != recs[i].uncomp) {
			fprintf(stderr, "gui: %s: xz index record mismatch\n", archive);
			goto done;
		}
	}
	size_t ipad = (size_t)((4u - (ibytes & 3u)) & 3u);
	if (ipad > 0) {
		uint8_t padbuf[4];
		if (in_read(in, padbuf, ipad) != 0) {
			fprintf(stderr, "gui: %s: truncated xz index padding\n", archive);
			goto done;
		}
		for (size_t i = 0; i < ipad; i++) {
			if (padbuf[i] != 0x00u) {
				fprintf(stderr, "gui: %s: non-zero xz index padding\n", archive);
				goto done;
			}
		}
		icrc = crc32_update(icrc, padbuf, ipad);
		ibytes += ipad;
	}
	uint8_t icrc_bytes[4];
	if (in_read(in, icrc_bytes, 4) != 0 || (~icrc) != rd_le32(icrc_bytes)) {
		fprintf(stderr, "gui: %s: xz index CRC32 mismatch\n", archive);
		goto done;
	}
	uint64_t index_size = ibytes + 4;

	/* Stream Footer (12 bytes) */
	uint8_t ftr[12];
	if (in_read(in, ftr, 12) != 0) {
		fprintf(stderr, "gui: %s: truncated xz stream footer\n", archive);
		goto done;
	}
	if (crc32_buf(ftr + 4, 6) != rd_le32(ftr)) {
		fprintf(stderr, "gui: %s: xz stream footer CRC32 mismatch\n", archive);
		goto done;
	}
	uint64_t back_size = ((uint64_t)rd_le32(ftr + 4) + 1ull) * 4ull;
	if (back_size != index_size || ftr[8] != shdr[6] || ftr[9] != shdr[7] || ftr[10] != 'Y' || ftr[11] != 'Z') {
		fprintf(stderr, "gui: %s: xz stream footer mismatch\n", archive);
		goto done;
	}
	rc = 0;
done:
	free(recs);
	return rc;
}

static int xz_decode_all(InBuf *in, TarState *tar, const char *archive)
{
	for (;;) {
		if (xz_decode_stream(in, tar, archive) != 0)
			return -1;
		for (;;) {
			int c = in_peek(in);
			if (c < 0)
				return in->err ? -1 : 0;
			if (c != 0x00)
				break; /* start of concatenated XZ stream */
			uint8_t pad[4];
			if (in_read(in, pad, 4) != 0 || pad[0] || pad[1] || pad[2] || pad[3]) {
				fprintf(stderr, "gui: %s: invalid xz stream padding\n", archive);
				return -1;
			}
		}
	}
}

/* ---- public entry point ---- */

static int is_other_compressed(const uint8_t *h, size_t n)
{
	if (n >= 2 && h[0] == 0x1Fu && h[1] == 0x8Bu) /* gzip */
		return 1;
	if (n >= 3 && h[0] == 'B' && h[1] == 'Z' && h[2] == 'h') /* bzip2 */
		return 1;
	if (n >= 4 && h[0] == 0x28u && h[1] == 0xB5u && h[2] == 0x2Fu && h[3] == 0xFDu) /* zstd */
		return 1;
	if (n >= 4 && h[0] == 'L' && h[1] == 'Z' && h[2] == 'I' && h[3] == 'P') /* lzip */
		return 1;
	if (n >= 4 && h[0] == 0x04u && h[1] == 0x22u && h[2] == 0x4Du && h[3] == 0x18u) /* lz4 */
		return 1;
	if (n >= 2 && h[0] == 0x1Fu && h[1] == 0x9Du) /* compress (.Z) */
		return 1;
	return 0;
}

int tarxz_run(const char *path, int extract)
{
	crc_init_tabs();
	FILE *f = fopen(path, "rb");
	if (!f) {
		fprintf(stderr, "gui: %s: %s\n", path, strerror(errno));
		return 1;
	}

	InBuf in;
	memset(&in, 0, sizeof in);
	in.f = f;
	in.len = fread(in.buf, 1, 512, f);
	if (ferror(f)) {
		fprintf(stderr, "gui: %s: read error\n", path);
		fclose(f);
		return 1;
	}

	static const uint8_t xz_magic[6] = {0xFDu, '7', 'z', 'X', 'Z', 0x00u};
	int is_xz = (in.len >= 6 && memcmp(in.buf, xz_magic, 6) == 0);
	int is_tar = (!is_xz && in.len == 512 && (tar_block_zero(in.buf) || tar_header_checksum_ok(in.buf)));

	if (!is_xz && !is_tar) {
		int other = is_other_compressed(in.buf, in.len);
		fclose(f);
		if (other)
			return 2;
		fprintf(stderr, "gui: %s: not a valid xz or tar archive\n", path);
		return 1;
	}

	TarState tar;
	tar_init(&tar, path, extract);
	int rc = 0;

	if (is_xz) {
		rc = xz_decode_all(&in, &tar, path);
	} else {
		for (;;) {
			if (in.pos < in.len) {
				if (tar_feed(&tar, in.buf + in.pos, in.len - in.pos) != 0) {
					rc = -1;
					break;
				}
				in.pos = in.len;
			}
			if (in_refill(&in) != 0) {
				if (in.err)
					rc = -1;
				break;
			}
		}
	}

	if (rc == 0)
		rc = tar_finish(&tar);
	tar_cleanup(&tar);
	fclose(f);
	if (rc == 0 && !extract)
		fflush(stdout);
	return rc == 0 ? 0 : 1;
}
