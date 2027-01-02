/* SHA-256 (FIPS 180-4), and whole files read and written.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#define _POSIX_C_SOURCE 200809L /* rename, getpid: ctil is C99 */
#include "lisp.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <process.h>
#elif !defined(_WIN32)
#include <unistd.h>
#endif

typedef ctil_sha256 sha256;

static const uint32_t K[64] = {
	0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
	0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
	0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
	0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
	0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
	0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
	0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
	0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2};

static inline uint32_t ror(uint32_t x, int n) { return (x >> n) | (x << (32 - n)); }

void ctil_sha_init(ctil_sha256 *s)
{
	static const uint32_t h0[8] = {0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
				       0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19};
	memcpy(s->h, h0, sizeof h0);
	s->n = 0;
	s->used = 0;
}

#define SHA_R(a, b, c, d, e, f, g, h, idx)                                                                \
	do {                                                                                              \
		uint32_t s1_ = ror((e), 6) ^ ror((e), 11) ^ ror((e), 25);                                 \
		uint32_t ch_ = ((e) & (f)) ^ (~(e) & (g));                                                \
		uint32_t t1_ = (h) + s1_ + ch_ + K[(idx)] + w[(idx)];                                     \
		uint32_t s0_ = ror((a), 2) ^ ror((a), 13) ^ ror((a), 22);                                 \
		uint32_t maj_ = ((a) & (b)) ^ ((a) & (c)) ^ ((b) & (c));                                  \
		(d) += t1_;                                                                               \
		(h) = t1_ + s0_ + maj_;                                                                   \
	} while (0)

static void sha_block(sha256 *s, const unsigned char *p)
{
	uint32_t w[64], a, b, c, d, e, f, g, h;
	int i;
	for (i = 0; i < 16; i++)
		w[i] = (uint32_t)p[4 * i] << 24 | (uint32_t)p[4 * i + 1] << 16 | (uint32_t)p[4 * i + 2] << 8 | p[4 * i + 3];
	for (; i < 64; i++) {
		uint32_t w2 = w[i - 2], w15 = w[i - 15];
		w[i] = (ror(w2, 17) ^ ror(w2, 19) ^ (w2 >> 10)) + w[i - 7] +
		       (ror(w15, 7) ^ ror(w15, 18) ^ (w15 >> 3)) + w[i - 16];
	}
	a = s->h[0], b = s->h[1], c = s->h[2], d = s->h[3], e = s->h[4], f = s->h[5], g = s->h[6], h = s->h[7];
	for (i = 0; i < 64; i += 8) {
		SHA_R(a, b, c, d, e, f, g, h, i + 0);
		SHA_R(h, a, b, c, d, e, f, g, i + 1);
		SHA_R(g, h, a, b, c, d, e, f, i + 2);
		SHA_R(f, g, h, a, b, c, d, e, i + 3);
		SHA_R(e, f, g, h, a, b, c, d, i + 4);
		SHA_R(d, e, f, g, h, a, b, c, i + 5);
		SHA_R(c, d, e, f, g, h, a, b, i + 6);
		SHA_R(b, c, d, e, f, g, h, a, i + 7);
	}
	s->h[0] += a, s->h[1] += b, s->h[2] += c, s->h[3] += d, s->h[4] += e, s->h[5] += f, s->h[6] += g, s->h[7] += h;
}

void ctil_sha_add(ctil_sha256 *s, const void *data, size_t n)
{
	const unsigned char *p = data;
	if (!n)
		return;
	s->n += n;
	if (s->used) {
		size_t k = 64 - s->used < n ? 64 - s->used : n;
		memcpy(s->buf + s->used, p, k);
		s->used += (unsigned)k, p += k, n -= k;
		if (s->used == 64) {
			sha_block(s, s->buf);
			s->used = 0;
		}
	}
	while (n >= 64) {
		sha_block(s, p);
		p += 64;
		n -= 64;
	}
	if (n) {
		memcpy(s->buf, p, n);
		s->used = (unsigned)n;
	}
}

void ctil_sha_end(ctil_sha256 *s, unsigned char out[32])
{
	uint64_t bits = s->n * 8;
	unsigned u = s->used;
	int i;
	s->buf[u++] = 0x80;
	if (u > 56) {
		memset(s->buf + u, 0, 64 - u);
		sha_block(s, s->buf);
		u = 0;
	}
	memset(s->buf + u, 0, 56 - u);
	for (i = 0; i < 8; i++)
		s->buf[56 + i] = (unsigned char)(bits >> (56 - 8 * i));
	sha_block(s, s->buf);
	s->used = 0;
	for (i = 0; i < 8; i++) {
		out[4 * i] = (unsigned char)(s->h[i] >> 24), out[4 * i + 1] = (unsigned char)(s->h[i] >> 16);
		out[4 * i + 2] = (unsigned char)(s->h[i] >> 8), out[4 * i + 3] = (unsigned char)s->h[i];
	}
}

/* the whole of FILE in a buffer of its own (*N its length), NULL when it cannot be read */
unsigned char *ctil_read_whole(const char *path, size_t *n)
{
	FILE *f = fopen(path, "rb");
	unsigned char *p = NULL;
	size_t cap = 0, k;
	*n = 0;
	if (!f)
		return NULL;
	for (;;) {
		if (*n == cap) {
			unsigned char *q = realloc(p, cap = cap ? 2 * cap : 1 << 20);
			if (!q) {
				free(p);
				fclose(f);
				return NULL;
			}
			p = q;
		}
		k = fread(p + *n, 1, cap - *n, f);
		*n += k;
		if (k == 0)
			break;
	}
	if (ferror(f)) {
		free(p);
		p = NULL;
	}
	fclose(f);
	return p;
}

void ctil_sha_hex(const unsigned char d[32], char hex[65])
{
	int i;
	for (i = 0; i < 32; i++)
		sprintf(hex + 2 * i, "%02x", d[i]);
}

static int write_direct(const char *path, const void *data, size_t n)
{
	FILE *f = fopen(path, "wb");
	int werr, cerr;
	if (!f)
		return -1;
	werr = (n && fwrite(data, 1, n, f) != n);
	cerr = (fclose(f) != 0);
	return (werr || cerr) ? -1 : 0;
}

int ctil_write_if_changed(const char *path, const void *data, size_t n)
{
	size_t old_n = 0;
	unsigned char *old = ctil_read_whole(path, &old_n);
	char *tmp;
	FILE *f;
	if (old) {
		int same = (old_n == n && (n == 0 || memcmp(old, data, n) == 0));
		free(old);
		if (same)
			return 0;
	}
	tmp = malloc(strlen(path) + 32);
	if (!tmp)
		return -1;
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
	sprintf(tmp, "%s.%ld.tmp", path, (long)_getpid());
#else
	sprintf(tmp, "%s.%ld.tmp", path, (long)getpid());
#endif
	f = fopen(tmp, "wb");
	if (!f) {
		free(tmp);
		return write_direct(path, data, n);
	}
	{
		int werr = (n && fwrite(data, 1, n, f) != n);
		int cerr = (fclose(f) != 0);
		if (werr || cerr) {
			remove(tmp);
			free(tmp);
			return -1;
		}
	}
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
	if (!MoveFileExA(tmp, path, MOVEFILE_REPLACE_EXISTING)) {
		remove(tmp);
		free(tmp);
		return write_direct(path, data, n);
	}
#else
	if (rename(tmp, path) != 0) {
		remove(tmp);
		free(tmp);
		return write_direct(path, data, n);
	}
#endif
	free(tmp);
	return 0;
}

int ctil_write_tmp_if_changed(FILE *src, const char *path)
{
	unsigned char a[65536], b[65536];
	FILE *oldf, *f;
	char *tmp;
	size_t got;
	int werr = 0, cerr;
	if (fflush(src) != 0 || ferror(src))
		return -1;
	rewind(src);
	oldf = fopen(path, "rb");
	if (oldf) {
		int same = 1;
		for (;;) {
			size_t na = fread(a, 1, sizeof a, src);
			size_t nb = fread(b, 1, sizeof b, oldf);
			if (na != nb || (na && memcmp(a, b, na) != 0)) {
				same = 0;
				break;
			}
			if (na == 0)
				break;
		}
		if (ferror(src) || ferror(oldf))
			same = 0;
		fclose(oldf);
		if (same)
			return 0;
		rewind(src);
	}
	tmp = malloc(strlen(path) + 32);
	if (!tmp)
		return -1;
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
	sprintf(tmp, "%s.%ld.tmp", path, (long)_getpid());
#else
	sprintf(tmp, "%s.%ld.tmp", path, (long)getpid());
#endif
	f = fopen(tmp, "wb");
	if (!f) {
		free(tmp);
		f = fopen(path, "wb");
		if (!f)
			return -1;
		while ((got = fread(a, 1, sizeof a, src)) > 0)
			if (fwrite(a, 1, got, f) != got) {
				werr = 1;
				break;
			}
		if (ferror(src))
			werr = 1;
		cerr = (fclose(f) != 0);
		return (werr || cerr) ? -1 : 0;
	}
	while ((got = fread(a, 1, sizeof a, src)) > 0)
		if (fwrite(a, 1, got, f) != got) {
			werr = 1;
			break;
		}
	if (ferror(src))
		werr = 1;
	cerr = (fclose(f) != 0);
	if (werr || cerr) {
		remove(tmp);
		free(tmp);
		return -1;
	}
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
	if (!MoveFileExA(tmp, path, MOVEFILE_REPLACE_EXISTING)) {
#else
	if (rename(tmp, path) != 0) {
#endif
		remove(tmp);
		free(tmp);
		rewind(src);
		f = fopen(path, "wb");
		if (!f)
			return -1;
		while ((got = fread(a, 1, sizeof a, src)) > 0)
			if (fwrite(a, 1, got, f) != got) {
				werr = 1;
				break;
			}
		if (ferror(src))
			werr = 1;
		cerr = (fclose(f) != 0);
		return (werr || cerr) ? -1 : 0;
	}
	free(tmp);
	return 0;
}
