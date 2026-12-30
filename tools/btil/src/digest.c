/* ctil: the digest of what an evaluation has read, for a cache of a search's result.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Every input the Lisp can see is noted in order: each file loaded (its bytes), each file opened
 * for reading (its path and bytes) or probed (its path and whether it is there), each environment
 * value read. A digest is SHA-256 (FIPS 180-4) of ctil's own binary, those notes as they stand, and a
 * name the caller gives: two evaluations that read the same things before they ask it get the same
 * digest. The binary counts without the one part that says where it was built, the paths of the Lisp
 * files it loads first (ctil_lisp_paths): their bytes are inputs as loads, so the ctil of another
 * tree built the same from the same sources is the same ctil.
 *
 *   (%input-digest NAME [WHOLE]) -> the digest as 64 hex digits (an error when ctil cannot read its own
 *                            binary: /proc/self/exe, else the path it was started by). A file that is being
 *                            loaded counts as far as the form that is evaluated now: nothing has read what is
 *                            behind it. With WHOLE true it counts whole: for who keeps the digest and asks with it
 *                            for what later forms of the same file do
 *   (%input-last)          -> (COUNT . LAST): how many files and settings were read so far, and the last one, a
 *                            string of its kind and its name; a name looked up is none of them
 *   (%notes-mark)          remember the notes; (%notes-reset) puts them back as they were, so that a search leaves
 *                            none: what comes after it has the same name whether it ran or a cache gave its result.
 *                            It answers the last file or setting that was read since the mark, or NIL
 *   (%export-digest)       -> the digest of the package files read so far (a file of DEFPACKAGE alone) as 64 hex
 *                            digits: %INPUT-DIGEST holds an export of theirs only once it was looked up, and who keeps
 *                            what an evaluation still to come gives has to name them all
 *   (%cache-read PATH)     -> the whole file PATH as a string, NIL when there is none; not an input
 *                            (NIL under ctil --cache-verify, which runs the search again; with a second
 *                            argument that is not NIL the file all the same, for a caller that checks it)
 *   (%cache-verify-p)      -> T under ctil --cache-verify
 *   (%cache-names DIR)     -> the names of the entries in the searches' pack of the folder DIR
 *   (%cache-write PATH STR) -> STR written to PATH through a temporary file renamed over it, so that a
 *                            reader sees the whole file or none; T (nothing written under --cache-verify)
 *   (%form-tag TAG OWNED...) -> T: the top-level form that LOAD evaluates now is TAG's (a string: core's
 *                            REGISTER-INSN gives "isa name"), and may define the symbols OWNED (the
 *                            instruction's function); NIL outside a load
 *   (%form-digest NAME TAG) -> as %INPUT-DIGEST, but of each file loaded with a tagged form only the
 *                            forms that are TAG's or no other tag's: one instruction's digest, which an
 *                            edit of another instruction's form does not change
 *   (%form-lines X)        -> a string: the file and line of each cons of X, for a cache that keeps X printed
 *   (%form-lines-set X S)  -> X, read back from what was printed, its conses given the files and lines of S; S
 *                            NIL: none, so that an error names the form around them
 *
 * What the Lisp reads from the cache is no input of the digest: a search that ran and one that was
 * read back leave the same notes for what comes after.
 */
#define _POSIX_C_SOURCE 200809L /* rename, getpid: ctil is C99 */
#include "lisp.h"
#include "engine.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <process.h>
#else
#include <unistd.h>
#endif
#if (defined(__unix__) || defined(__APPLE__)) && !defined(__xspe_cc__) && !defined(__DJGPP__)
#include <sys/utsname.h>
#define HAVE_UNAME 1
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
#undef SHA_R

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

const char *ctil_argv0;

static sha256 inputs; /* every note, in order */
static int inputs_begun;
static long inputs_read;	 /* the notes of files and settings (%INPUT-LAST), not those of names looked up */
static sha256 exports; /* the bytes of each package file (%EXPORT-DIGEST) */
static int exports_begun;
static char input_last[1024]; /* the last of them: its kind and its name, cut to fit */

/* The notes again, kept apart for %FORM-DIGEST: a run of notes between two loads as its digest, and each
 * file loaded as the digest of its bytes and of each of its top-level forms (its bytes from the end of
 * the form before), with the tags the form took (%FORM-TAG), the symbols they own and those it defined
 * (ctil_form_def: a function, a macro, a variable, a property, a value set). */
#define FORM_DEFS 16 /* past these, a form defines too much to own: no tag drops it */
typedef struct {
	unsigned char d[32];
	sha256 pkg_sha;
	size_t off, len;
	int hashed, has_pkg, done;
	char **tags;
	int ntags;
	unsigned *owned, ndefs, defs[FORM_DEFS];
	int nowned, shared; /* shared: a definition no tag owns (or past FORM_DEFS) */
} form_note;
typedef struct {
	int load; /* 0: notes between loads (d), 1: a file loaded (d: its bytes; forms) */
	int has_tags; /* 1 once any form in this segment called %FORM-TAG */
	int has_pkg;  /* 1 once any form in this segment noted a deferred package lookup */
	const unsigned char *buf; /* live file bytes while LOAD runs, NULL afterwards */
	unsigned char d[32];
	sha256 pkg_sha;
	form_note *forms;
	size_t nforms, cap;
} seg_note;
static seg_note *segs;
static size_t nsegs, capsegs;
static sha256 plain; /* the notes since the last load */
static int plain_n;
static long cur_seg = -1, cur_form = -1; /* the form LOAD evaluates now */
static int read_pkg_active, read_pkg_any;
static sha256 read_pkg_sha;
static const ctil_read_pkg_state *read_pkg_stack;

static void note_into(sha256 *s, const char *kind, const void *a, size_t na, const void *b, size_t nb)
{
	uint64_t len[2];
	len[0] = na, len[1] = nb;
	ctil_sha_add(s, kind, strlen(kind) + 1);
	ctil_sha_add(s, len, sizeof len);
	ctil_sha_add(s, a, na);
	ctil_sha_add(s, b, nb);
}

static seg_note *push_seg(int load)
{
	seg_note *g;
	if (nsegs == capsegs) {
		seg_note *q = realloc(segs, (capsegs = capsegs ? 2 * capsegs : 256) * sizeof *segs);
		if (!q)
			ctil_error(ABSENT, "%%form-digest: no memory for the notes of %lu files", (unsigned long)nsegs);
		segs = q;
	}
	g = &segs[nsegs++];
	memset(g, 0, sizeof *g);
	g->load = load;
	return g;
}

/* the notes since the last load, as a segment of their own */
static void flush_plain(void)
{
	if (plain_n) {
		ctil_sha_end(&plain, push_seg(0)->d);
		plain_n = 0;
	}
}

/* a note: its kind, then each part's length and bytes, so that no two notes read alike */
void ctil_note_input(const char *kind, const void *a, size_t na, const void *b, size_t nb)
{
	if (!inputs_begun) {
		ctil_sha_init(&inputs);
		inputs_begun = 1;
	}
	inputs_read++;
	snprintf(input_last, sizeof input_last, "%s %.*s", kind, na < sizeof input_last ? (int)na : (int)sizeof input_last,
		 (const char *)a);
	note_into(&inputs, kind, a, na, b, nb);
	if (!plain_n)
		ctil_sha_init(&plain);
	plain_n++;
	note_into(&plain, kind, a, na, b, nb);
}

static form_note *cur_note(void);

static void hash_form_note(const seg_note *g, form_note *f, unsigned char out[32])
{
	sha256 s;
	if (f->hashed) {
		memcpy(out, f->d, 32);
		return;
	}
	if (!g->buf) {
		memcpy(out, f->d, 32);
		return;
	}
	ctil_sha_init(&s);
	ctil_sha_add(&s, g->buf + f->off, f->len);
	if (f->has_pkg) {
		sha256 pt = f->pkg_sha;
		unsigned char pd[32];
		ctil_sha_end(&pt, pd);
		ctil_sha_add(&s, "P", 1);
		ctil_sha_add(&s, pd, 32);
	}
	ctil_sha_end(&s, out);
	if (f->done) {
		memcpy(f->d, out, 32);
		f->hashed = 1;
	}
}

void ctil_read_form_begin(void)
{
	read_pkg_active = 1;
	read_pkg_any = 0;
}

void ctil_read_pkg_save(ctil_read_pkg_state *st)
{
	st->active = read_pkg_active;
	st->any = read_pkg_any;
	st->sha = read_pkg_sha;
	st->prev = read_pkg_stack;
	read_pkg_stack = st;
	read_pkg_active = 0;
	read_pkg_any = 0;
}

void ctil_read_pkg_restore(const ctil_read_pkg_state *st)
{
	read_pkg_active = st->active;
	read_pkg_any = st->any;
	read_pkg_sha = st->sha;
	read_pkg_stack = st->prev;
}

void ctil_form_file_start(long seg, const void *buf)
{
	if (seg >= 0 && (size_t)seg < nsegs)
		segs[seg].buf = (const unsigned char *)buf;
}

void ctil_form_file_end(long seg)
{
	seg_note *g;
	size_t j;
	int tail_pkg = read_pkg_active && read_pkg_any;
	unsigned char tail_pd[32];
	if (tail_pkg)
		ctil_sha_end(&read_pkg_sha, tail_pd);
	read_pkg_active = 0;
	read_pkg_any = 0;
	if (seg < 0 || (size_t)seg >= nsegs)
		return;
	g = &segs[seg];
	if (g->has_tags) {
		unsigned char tmp[32];
		for (j = 0; j < g->nforms; j++) {
			g->forms[j].done = 1;
			hash_form_note(g, &g->forms[j], tmp);
		}
		if (tail_pkg) {
			form_note *f;
			sha256 s;
			if (g->nforms == g->cap) {
				form_note *q = realloc(g->forms, (g->cap = g->cap ? 2 * g->cap : 64) * sizeof *g->forms);
				if (!q)
					ctil_error(ABSENT, "%%form-digest: no memory for trailing read notes");
				g->forms = q;
			}
			f = &g->forms[g->nforms++];
			memset(f, 0, sizeof *f);
			ctil_sha_init(&s);
			ctil_sha_add(&s, "R", 1);
			ctil_sha_add(&s, tail_pd, 32);
			ctil_sha_end(&s, f->d);
			f->done = 1;
			f->hashed = 1;
		}
	} else {
		if (tail_pkg) {
			if (!g->has_pkg) {
				ctil_sha_init(&g->pkg_sha);
				g->has_pkg = 1;
			}
			ctil_sha_add(&g->pkg_sha, tail_pd, 32);
		}
		if (g->has_pkg) {
			unsigned char pd[32];
			sha256 s;
			ctil_sha_end(&g->pkg_sha, pd);
			ctil_sha_init(&s);
			ctil_sha_add(&s, g->d, 32);
			ctil_sha_add(&s, "P", 1);
			ctil_sha_add(&s, pd, 32);
			ctil_sha_end(&s, g->d);
		}
		free(g->forms);
		g->forms = NULL;
		g->nforms = g->cap = 0;
	}
	g->buf = NULL;
}

long ctil_form_begin(long seg, const void *bytes, size_t n)
{
	long prev = cur_seg < 0 ? -1 : cur_seg * 0x100000L + cur_form;
	seg_note *g;
	form_note *f;
	int had_pkg = read_pkg_active && read_pkg_any;
	sha256 rsha = read_pkg_sha;
	read_pkg_active = 0;
	read_pkg_any = 0;
	if (seg < 0 || (size_t)seg >= nsegs)
		return prev;
	g = &segs[seg];
	if (g->nforms == g->cap) {
		form_note *q = realloc(g->forms, (g->cap = g->cap ? 2 * g->cap : 64) * sizeof *g->forms);
		if (!q)
			ctil_error(ABSENT, "%%form-digest: no memory for the notes of a file's %lu forms",
				   (unsigned long)g->nforms);
		g->forms = q;
	}
	f = &g->forms[g->nforms];
	memset(f, 0, sizeof *f);
	if (had_pkg) {
		sha256 pt = rsha;
		unsigned char pd[32];
		ctil_sha_end(&pt, pd);
		f->has_pkg = 1;
		f->pkg_sha = rsha;
		if (!g->has_pkg) {
			ctil_sha_init(&g->pkg_sha);
			g->has_pkg = 1;
		}
		ctil_sha_add(&g->pkg_sha, pd, 32);
	}
	if (g->buf) {
		f->off = (size_t)((const unsigned char *)bytes - g->buf);
		f->len = n;
		f->hashed = 0;
	} else {
		sha256 s;
		ctil_sha_init(&s);
		ctil_sha_add(&s, bytes, n);
		if (f->has_pkg) {
			sha256 pt = f->pkg_sha;
			unsigned char pd[32];
			ctil_sha_end(&pt, pd);
			ctil_sha_add(&s, "P", 1);
			ctil_sha_add(&s, pd, 32);
		}
		ctil_sha_end(&s, f->d);
		f->hashed = 1;
	}
	cur_seg = seg, cur_form = (long)g->nforms++;
	return prev;
}

void ctil_form_end(long prev)
{
	form_note *cf = cur_note();
	if (cf)
		cf->done = 1;
	cur_seg = prev < 0 ? -1 : prev / 0x100000L;
	cur_form = prev < 0 ? -1 : prev % 0x100000L;
}

long ctil_form_seg(void) { return nsegs ? (long)nsegs - 1 : -1; }

static form_note *cur_note(void)
{
	if (cur_seg < 0 || (size_t)cur_seg >= nsegs || cur_form < 0 || (size_t)cur_form >= segs[cur_seg].nforms)
		return NULL;
	return &segs[cur_seg].forms[cur_form];
}

void ctil_form_def(L sym)
{
	form_note *f = cur_note();
	unsigned id, i;
	if (!f || f->shared || !SYMBOLP(sym))
		return;
	id = SYM_ID(sym);
	for (i = 0; i < f->ndefs; i++)
		if (f->defs[i] == id)
			return;
	if (f->ndefs == FORM_DEFS)
		f->shared = 1;
	else
		f->defs[f->ndefs++] = id;
}

/* does form F hold a definition no tag of it owns? */
static int form_shared(const form_note *f)
{
	unsigned i;
	int k;
	if (f->shared)
		return 1;
	for (i = 0; i < f->ndefs; i++) {
		for (k = 0; k < f->nowned && f->owned[k] != f->defs[i]; k++)
			;
		if (k == f->nowned)
			return 1;
	}
	return 0;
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

static void bytes_hex(const void *p, size_t n, char hex[65])
{
	sha256 s;
	unsigned char d[32];
	ctil_sha_init(&s);
	ctil_sha_add(&s, p, n);
	ctil_sha_end(&s, d);
	ctil_sha_hex(d, hex);
}

/* Each input is noted twice: in the digest's notes, and for the run cache (runcache.c), which keeps
 * what the Lisp read besides the files ctil was started with, by name, to ask it again. */

static const char *ctil_src_root(void)
{
	static int known;
	static char root[CTIL_LISP_PATH_MAX];
	if (!known) {
		static const char suffix[] = "/tools/ctil/lisp/prelude.lisp";
		const size_t slen = sizeof suffix - 1;
		size_t n = 0;
		char tmp[CTIL_LISP_PATH_MAX];
		const char *p = ctil_lisp_paths[0];
		while (p[n] && n + 1 < sizeof tmp) {
			tmp[n] = p[n] == '\\' ? '/' : p[n];
			n++;
		}
		tmp[n] = 0;
		if (!p[n] && n > slen && !strcmp(tmp + n - slen, suffix)) {
			memcpy(root, tmp, n - slen);
			root[n - slen] = 0;
			known = 1;
		} else {
			known = -1;
		}
	}
	return known > 0 ? root : NULL;
}

static int char_path_eq(char a, char b)
{
	if (a == '\\')
		a = '/';
	if (b == '\\')
		b = '/';
#ifdef _WIN32
	if (a >= 'A' && a <= 'Z')
		a = (char)(a - 'A' + 'a');
	if (b >= 'A' && b <= 'Z')
		b = (char)(b - 'A' + 'a');
#endif
	return a == b;
}

const char *ctil_canon_path(const char *path, char *buf, size_t cap)
{
	const char *root = ctil_src_root();
	size_t rlen, i, pos;
	if (!path || !buf || cap < 6 || !root)
		return path;
	rlen = strlen(root);
	for (i = 0; i < rlen; i++) {
		if (!path[i] || !char_path_eq(path[i], root[i]))
			return path;
	}
	if (path[rlen] == '\0') {
		snprintf(buf, cap, "$SRC");
		return buf;
	}
	if (path[rlen] != '/' && path[rlen] != '\\')
		return path;
	i = rlen + 1;
	while (path[i] == '/' || path[i] == '\\')
		i++;
	if (path[i] == '\0') {
		snprintf(buf, cap, "$SRC");
		return buf;
	}
	if (4 + 1 + strlen(path + i) + 1 > cap)
		return path;
	memcpy(buf, "$SRC/", 5);
	pos = 5;
	for (; path[i]; i++)
		buf[pos++] = path[i] == '\\' ? '/' : path[i];
	buf[pos] = 0;
	return buf;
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
	long sz;
	size_t n;
	unsigned char *buf;
	int rc;
	if (fflush(src) != 0 || ferror(src))
		return -1;
	if (fseek(src, 0, SEEK_END) != 0)
		return -1;
	sz = ftell(src);
	if (sz < 0)
		return -1;
	rewind(src);
	n = (size_t)sz;
	buf = malloc(n ? n : 1);
	if (!buf)
		return -1;
	if (n && fread(buf, 1, n, src) != n) {
		free(buf);
		return -1;
	}
	rc = ctil_write_if_changed(path, buf, n);
	free(buf);
	return rc;
}

const char *ctil_canon_file_path(const char *path, char *buf, size_t cap)
{
	const char *c = ctil_canon_path(path, buf, cap);
	if (c != path)
		return c;
#ifdef _WIN32
	if (path && buf && cap > 0 && !(path[0] == '\\' && path[1] == '\\')) {
		size_t n = strlen(path), i;
		if (n + 1 <= cap) {
			for (i = 0; i < n; i++)
				buf[i] = path[i] == '\\' ? '/' : path[i];
			if (n >= 2 && buf[1] == ':' && buf[0] >= 'A' && buf[0] <= 'Z')
				buf[0] = (char)(buf[0] - 'A' + 'a');
			buf[n] = 0;
			return buf;
		}
	}
#endif
	return path;
}

const char *ctil_uncanon_path(const char *path, char *buf, size_t cap)
{
	const char *root = ctil_src_root();
	if (!path || !buf || !cap || !root)
		return path;
	if (!strcmp(path, "$SRC"))
		return root;
	if (!strncmp(path, "$SRC/", 5)) {
		if ((size_t)snprintf(buf, cap, "%s/%s", root, path + 5) < cap)
			return buf;
	}
	return path;
}

/* the files that are being loaded, the innermost last: what of each LOAD has not read yet. An error that leaves a LOAD
 * leaves its entry (and its bytes) too; the next form of an outer file drops it */
typedef struct {
	const char *at, *end;
	int reading; /* a form from AT on is being read (its #. are evaluated), and is not noted yet */
} load_frame;
static load_frame *loads;
static int nloads, capload;

int ctil_load_begin(const char *bytes, size_t n)
{
	if (nloads == capload) {
		load_frame *q = realloc(loads, (size_t)(capload = capload ? 2 * capload : 16) * sizeof *loads);
		if (!q)
			ctil_error(ABSENT, "%%input-digest: no memory for the notes of %d files", nloads);
		loads = q;
	}
	loads[nloads].at = bytes;
	loads[nloads].end = bytes + n;
	loads[nloads].reading = 0;
	return nloads++;
}

void ctil_load_reading(int load)
{
	nloads = load + 1;
	loads[load].reading = 1;
}

/* the form that ends at NEXT was read: a note, before it is evaluated */
void ctil_load_form(int load, const char *next)
{
	load_frame *f = &loads[load];
	nloads = load + 1;
	note_into(&inputs, "form", "", 0, f->at, (size_t)(next - f->at));
	f->at = next;
	f->reading = 0;
}

/* the end of the file: what stands behind its last form */
void ctil_load_end(int load)
{
	load_frame *f = &loads[load];
	note_into(&inputs, "end", "", 0, f->at, (size_t)(f->end - f->at));
	nloads = load;
}

/* a file is loaded: its forms' bytes are noted as they are read (ctil_load_form) */
void ctil_note_load(const char *path, const void *bytes, size_t n)
{
	sha256 s;
	if (!inputs_begun) {
		ctil_sha_init(&inputs);
		inputs_begun = 1;
	}
	inputs_read++;
	snprintf(input_last, sizeof input_last, "load %s", path);
	note_into(&inputs, "load", "", 0, "", 0);
	flush_plain();
	ctil_sha_init(&s);
	note_into(&s, "load", "", 0, bytes, n);
	ctil_sha_end(&s, push_seg(1)->d);
	if (runcache_notes())
		runcache_note_load(path, bytes, n);
}

void ctil_note_pkg_file(const char *path, const void *bytes, size_t n, const void *struct_bytes, size_t sn)
{
	sha256 s;
	if (!inputs_begun) {
		ctil_sha_init(&inputs);
		inputs_begun = 1;
	}
	inputs_read++;
	snprintf(input_last, sizeof input_last, "load %s", path);
	if (!exports_begun) {
		ctil_sha_init(&exports);
		exports_begun = 1;
	}
	note_into(&exports, "pkgfile", "", 0, bytes, n);
	note_into(&inputs, "pkgfile", "", 0, struct_bytes, sn);
	flush_plain();
	ctil_sha_init(&s);
	note_into(&s, "pkgfile", "", 0, struct_bytes, sn);
	ctil_sha_end(&s, push_seg(1)->d);
	if (runcache_notes())
		runcache_note_load(path, bytes, n);
}

/* open-addressed map from (pkg_name, sym_name) -> most recent (home_name, status) noted in inputs */
struct pkg_note_ent {
	char *key; /* "pkg\0sym" */
	size_t len;
	char *val; /* "home\0status" */
	size_t vlen;
	uint64_t hash;
};
static struct pkg_note_ent *pkg_notes;
static size_t pkg_notes_cap, pkg_notes_n;

enum { CTIL_SETTINGS_NOTED = 128 };
static char *settings[CTIL_SETTINGS_NOTED];
static size_t nsettings;

/* (%notes-mark) ... (%notes-reset): the notes as they stood when a search began, put back when it ends, so that
 * what comes after it has the name it has when a cache gave the search's result back. The table of looked-up names
 * is copied at the first change after the mark: most marks see none */
typedef struct notes_mark {
	struct notes_mark *prev;
	sha256 inputs, exports, plain, read_sha, form_sha, seg_sha;
	int inputs_begun, exports_begun, plain_n, read_active, read_any, form_has, form_hashed, seg_has, copied;
	long inputs_read, seg, form;
	int ntags, nowned, shared, seg_tags;
	unsigned ndefs;
	size_t nsegs, nsettings, cap, n;
	struct pkg_note_ent *pkg;
	char last[1024];
} notes_mark;
static notes_mark *marks;

static char *bytes_copy(const char *p, size_t n)
{
	char *q = malloc(n ? n : 1);
	if (q)
		memcpy(q, p, n);
	return q;
}

/* before the table changes: every mark that has no copy of it yet takes one */
static int marks_keep_pkg(void)
{
	notes_mark *m;
	size_t i;
	for (m = marks; m && !m->copied; m = m->prev) {
		m->pkg = calloc(pkg_notes_cap ? pkg_notes_cap : 1, sizeof *m->pkg);
		if (!m->pkg)
			return 0;
		for (i = 0; i < pkg_notes_cap; i++)
			if (pkg_notes[i].key) {
				m->pkg[i] = pkg_notes[i];
				m->pkg[i].key = bytes_copy(pkg_notes[i].key, pkg_notes[i].len);
				m->pkg[i].val = bytes_copy(pkg_notes[i].val, pkg_notes[i].vlen);
				if (!m->pkg[i].key || !m->pkg[i].val)
					return 0;
			}
		m->cap = pkg_notes_cap;
		m->n = pkg_notes_n;
		m->copied = 1;
	}
	return 1;
}

static uint64_t fnv64(const void *p, size_t n)
{
	const unsigned char *b = (const unsigned char *)p;
	uint64_t h = 14695981039346656037ULL;
	size_t i;
	for (i = 0; i < n; i++) {
		h ^= b[i];
		h *= 1099511628211ULL;
	}
	return h ? h : 1;
}

/* Return 1 if (lhs -> rhs) is new or changed since the last note for lhs; 0 if unchanged */
static int pkg_lookup_changed(const char *lhs, size_t len, const char *rhs, size_t rlen)
{
	uint64_t h = fnv64(lhs, len);
	size_t mask, i;
	/* found and the same: nothing changes, and no mark needs a copy */
	for (i = pkg_notes_cap ? (size_t)(h & (pkg_notes_cap - 1)) : 0; pkg_notes_cap && pkg_notes[i].key;
	     i = (i + 1) & (pkg_notes_cap - 1))
		if (pkg_notes[i].hash == h && pkg_notes[i].len == len && !memcmp(pkg_notes[i].key, lhs, len)) {
			if (pkg_notes[i].vlen == rlen && !memcmp(pkg_notes[i].val, rhs, rlen))
				return 0;
			break;
		}
	if (!marks_keep_pkg())
		ctil_error(ABSENT, "%%notes-mark: no memory for a copy of %lu looked-up names", (unsigned long)pkg_notes_n);
	if (pkg_notes_n * 2 >= pkg_notes_cap) {
		size_t ncap = pkg_notes_cap ? pkg_notes_cap * 2 : 512;
		struct pkg_note_ent *nt = calloc(ncap, sizeof *nt);
		if (!nt)
			return 1;
		for (i = 0; i < pkg_notes_cap; i++) {
			if (!pkg_notes[i].key)
				continue;
			size_t j = (size_t)(pkg_notes[i].hash & (ncap - 1));
			while (nt[j].key)
				j = (j + 1) & (ncap - 1);
			nt[j] = pkg_notes[i];
		}
		free(pkg_notes);
		pkg_notes = nt;
		pkg_notes_cap = ncap;
	}
	mask = pkg_notes_cap - 1;
	for (i = (size_t)(h & mask); pkg_notes[i].key; i = (i + 1) & mask)
		if (pkg_notes[i].hash == h && pkg_notes[i].len == len && !memcmp(pkg_notes[i].key, lhs, len)) {
			if (pkg_notes[i].vlen == rlen && !memcmp(pkg_notes[i].val, rhs, rlen))
				return 0; /* same resolution as last time */
			{
				char *nv = malloc(rlen);
				if (nv) {
					memcpy(nv, rhs, rlen);
					free(pkg_notes[i].val);
					pkg_notes[i].val = nv;
					pkg_notes[i].vlen = rlen;
				}
			}
			return 1;
		}
	pkg_notes[i].key = malloc(len);
	pkg_notes[i].val = malloc(rlen);
	if (!pkg_notes[i].key || !pkg_notes[i].val) {
		free(pkg_notes[i].key);
		free(pkg_notes[i].val);
		pkg_notes[i].key = NULL;
		pkg_notes[i].val = NULL;
		return 1;
	}
	memcpy(pkg_notes[i].key, lhs, len);
	memcpy(pkg_notes[i].val, rhs, rlen);
	pkg_notes[i].len = len;
	pkg_notes[i].vlen = rlen;
	pkg_notes[i].hash = h;
	pkg_notes_n++;
	return 1;
}

void ctil_note_pkg_lookup(const char *pkg_name, const char *sym_name, const char *home_name, int status)
{
	size_t pl = strlen(pkg_name), sl = strlen(sym_name), hl = strlen(home_name);
	char lstack[256], rstack[256];
	char *lhs = pl + 1 + sl <= sizeof lstack ? lstack : malloc(pl + 1 + sl);
	char *rhs = hl + 2 <= sizeof rstack ? rstack : malloc(hl + 2);
	size_t ll = pl + 1 + sl, rl = hl + 2;
	form_note *cf;
	if (!lhs || !rhs) {
		if (lhs != lstack) free(lhs);
		if (rhs != rstack) free(rhs);
		return;
	}
	memcpy(lhs, pkg_name, pl);
	lhs[pl] = 0;
	memcpy(lhs + pl + 1, sym_name, sl);
	memcpy(rhs, home_name, hl);
	rhs[hl] = 0;
	rhs[hl + 1] = (char)('0' + (status & 7));
	if (read_pkg_active) {
		if (!read_pkg_any) {
			ctil_sha_init(&read_pkg_sha);
			read_pkg_any = 1;
		}
		note_into(&read_pkg_sha, "pkg", lhs, ll, rhs, rl);
	} else if ((cf = cur_note()) != NULL) {
		seg_note *cg = &segs[cur_seg];
		if (!cf->has_pkg) {
			ctil_sha_init(&cf->pkg_sha);
			cf->has_pkg = 1;
		}
		note_into(&cf->pkg_sha, "pkg", lhs, ll, rhs, rl);
		cf->hashed = 0;
		if (!cg->has_pkg) {
			ctil_sha_init(&cg->pkg_sha);
			cg->has_pkg = 1;
		}
		note_into(&cg->pkg_sha, "pkg", lhs, ll, rhs, rl);
	} else {
		if (!plain_n)
			ctil_sha_init(&plain);
		plain_n++;
		note_into(&plain, "pkg", lhs, ll, rhs, rl);
	}
	if (pkg_lookup_changed(lhs, ll, rhs, rl)) {
		if (!inputs_begun) {
			ctil_sha_init(&inputs);
			inputs_begun = 1;
		}
		note_into(&inputs, "pkg", lhs, ll, rhs, rl);
	}
	if (lhs != lstack)
		free(lhs);
	if (rhs != rstack)
		free(rhs);
}

void ctil_note_file(const char *path)
{
	size_t n;
	unsigned char *p = ctil_read_whole(path, &n);
	char hex[65], cbuf[CTIL_LISP_PATH_MAX];
	const char *canon = ctil_canon_file_path(path, cbuf, sizeof cbuf);
	if (p)
		ctil_note_input("file", canon, strlen(canon), p, n);
	else
		ctil_note_input("no file", canon, strlen(canon), "", 0);
	if (runcache_notes()) {
		if (p)
			bytes_hex(p, n, hex);
		runcache_note("file", canon, p ? hex : "none");
	}
	free(p);
}

void ctil_note_probe(const char *path, int there)
{
	char cbuf[CTIL_LISP_PATH_MAX];
	const char *canon = ctil_canon_file_path(path, cbuf, sizeof cbuf);
	ctil_note_input(there ? "probe there" : "probe missing", canon, strlen(canon), "", 0);
	if (runcache_notes())
		runcache_note("probe", canon, there ? "there" : "missing");
}

/* whether NAME's value, one for the whole run, is in the notes already: a search that ran has read settings that one a
 * cache gave back has not, and what comes after both must have one name (CTIL_SETTINGS_NOTED: past it, noted again) */
static int setting_noted(const char *name)
{
	size_t i, len = strlen(name) + 1;
	for (i = 0; i < nsettings; i++)
		if (!strcmp(settings[i], name))
			return 1;
	if (nsettings < CTIL_SETTINGS_NOTED && (settings[nsettings] = malloc(len)))
		memcpy(settings[nsettings++], name, len);
	return 0;
}

/* multiplexer shared-prefix setting tracking: records every (%setting NAME) read while loading a
 * shared prefix so jobs that override a setting read during shared load fall back to a cold run */
struct mux_set_rec {
	char *name;
	char *value; /* NULL when unset during shared load */
};
static struct mux_set_rec *mux_sets;
static size_t mux_sets_n, mux_sets_cap;
static int mux_sets_rec;

void digest_mux_record_start(void)
{
	size_t i;
	for (i = 0; i < mux_sets_n; i++) {
		free(mux_sets[i].name);
		free(mux_sets[i].value);
	}
	mux_sets_n = 0;
	mux_sets_rec = 1;
}

void digest_mux_record_stop(void) { mux_sets_rec = 0; }

static void mux_record_setting(const char *name, const char *value)
{
	size_t i;
	if (!mux_sets_rec)
		return;
	for (i = 0; i < mux_sets_n; i++)
		if (!strcmp(mux_sets[i].name, name))
			return;
	if (mux_sets_n == mux_sets_cap) {
		size_t ncap = mux_sets_cap ? mux_sets_cap * 2 : 16;
		struct mux_set_rec *nv = realloc(mux_sets, ncap * sizeof *nv);
		if (!nv) {
			fputs("ctil: --mux: out of memory recording shared settings\n", stderr);
			exit(1);
		}
		mux_sets = nv;
		mux_sets_cap = ncap;
	}
	mux_sets[mux_sets_n].name = malloc(strlen(name) + 1);
	if (!mux_sets[mux_sets_n].name) {
		fputs("ctil: --mux: out of memory recording shared settings\n", stderr);
		exit(1);
	}
	strcpy(mux_sets[mux_sets_n].name, name);
	if (value) {
		mux_sets[mux_sets_n].value = malloc(strlen(value) + 1);
		if (!mux_sets[mux_sets_n].value) {
			fputs("ctil: --mux: out of memory recording shared settings\n", stderr);
			exit(1);
		}
		strcpy(mux_sets[mux_sets_n].value, value);
	} else
		mux_sets[mux_sets_n].value = NULL;
	mux_sets_n++;
}

int digest_mux_setting_conflict(const struct ctil_opts *job_opt)
{
	size_t i;
	for (i = 0; i < mux_sets_n; i++) {
		const char *nm = mux_sets[i].name;
		const char *sv = mux_sets[i].value;
		const char *jv = NULL;
		size_t nlen = strlen(nm);
		int k;
		for (k = 0; k < job_opt->nsets; k++)
			if (job_opt->set_name_len[k] == nlen && !strncmp(job_opt->set_name[k], nm, nlen)) {
				jv = job_opt->set_value[k];
				break;
			}
		if ((sv == NULL) != (jv == NULL))
			return 1;
		if (sv && jv && strcmp(sv, jv) != 0)
			return 1;
	}
	return 0;
}

/* plan-set and plan-set-out (src/core/bits.lisp) are inputs of the run and of no search: what a set gives has the
 * set's own words in its name. synth-trace and prove-times only say more about a search (src/isel/synth.lisp,
 * prove.lisp): a search is the first to read them, and they are no input of it */
void ctil_note_setting(const char *name, const char *value)
{
	char hex[65];
	int input = strcmp(name, "plan-set") && strcmp(name, "plan-set-out") && strcmp(name, "synth-trace") &&
		    strcmp(name, "prove-times") && !setting_noted(name);
	mux_record_setting(name, value);
	if (!strcmp(name, "search-cache")) {
		const char *mode = (value && *value) ? "on" : "off";
		if (input)
			ctil_note_input("set", name, strlen(name), mode, strlen(mode));
		if (runcache_notes()) {
			bytes_hex(mode, strlen(mode), hex);
			runcache_note("set", name, hex);
		}
		return;
	}
	{
		char cbuf[CTIL_LISP_PATH_MAX];
		const char *canon = value ? ctil_canon_path(value, cbuf, sizeof cbuf) : NULL;
		if (input)
			ctil_note_input(canon ? "set" : "no set", name, strlen(name), canon ? canon : "",
					canon ? strlen(canon) : 0);
		if (runcache_notes()) {
			if (canon)
				bytes_hex(canon, strlen(canon), hex);
			runcache_note("set", name, canon ? hex : "none");
		}
	}
}

static uint16_t rd16(const unsigned char *p) { return (uint16_t)p[0] | ((uint16_t)p[1] << 8); }
static uint32_t rd32(const unsigned char *p)
{
	return (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

/* an ELF word of W bytes (2, 4 or 8) at P, in the file's byte order (BE: big-endian) */
static uint64_t elf_rd(const unsigned char *p, int w, int be)
{
	uint64_t v = 0;
	int i;
	for (i = 0; i < w; i++)
		v |= (uint64_t)p[be ? w - 1 - i : i] << (8 * i);
	return v;
}

static int is_dwarf_section(const char *name, size_t max_len)
{
	size_t len = 0;
	while (len < max_len && name[len])
		len++;
	if (len == max_len && name[len - 1] != 0)
		return 0;
	return (len >= 7 && !memcmp(name, ".debug_", 7)) || (len >= 8 && !memcmp(name, ".zdebug_", 8));
}

/* Clear the GNU build-id and DWARF debug sections of the ELF binary P (N bytes): the linker's hash
 * of the whole file, and compilation-dir / source-path debug records from RelWithDebInfo, so builds
 * from different worktrees share the same self-digest. Anything not well-formed ELF is left untouched. */
static void elf_clear_build_id(unsigned char *p, size_t n)
{
	int w, be;
	uint64_t phoff, phent, phnum, shoff, shent, shnum, shstr, k;
	if (n < 0x34 || memcmp(p, "\177ELF", 4) || (p[4] != 1 && p[4] != 2) || (p[5] != 1 && p[5] != 2))
		return;
	w = p[4] == 2 ? 8 : 4;
	be = p[5] == 2;
	if (w == 8 && n < 0x40)
		return;
	phoff = elf_rd(p + (w == 8 ? 0x20 : 0x1c), w, be);
	phent = elf_rd(p + (w == 8 ? 0x36 : 0x2a), 2, be);
	phnum = elf_rd(p + (w == 8 ? 0x38 : 0x2c), 2, be);
	if (phent >= (w == 8 ? 0x38u : 0x20u) && phoff <= n && phnum <= (n - phoff) / phent) {
		for (k = 0; k < phnum; k++) {
			const unsigned char *ph = p + phoff + k * phent;
			uint64_t off, size, align, at;
			if (elf_rd(ph, 4, be) != 4) /* PT_NOTE */
				continue;
			off = elf_rd(ph + (w == 8 ? 0x08 : 0x04), w, be);
			size = elf_rd(ph + (w == 8 ? 0x20 : 0x10), w, be);
			align = elf_rd(ph + (w == 8 ? 0x30 : 0x1c), w, be) == 8 ? 8 : 4;
			if (off > n || size > n - off)
				continue;
			for (at = 0; at + 12 <= size;) {
				unsigned char *nt = p + off + at;
				uint64_t namesz = elf_rd(nt, 4, be), descsz = elf_rd(nt + 4, 4, be),
					 type = elf_rd(nt + 8, 4, be);
				uint64_t name_end = 12 + ((namesz + align - 1) & ~(align - 1));
				uint64_t desc_end = name_end + ((descsz + align - 1) & ~(align - 1));
				if (desc_end > size - at)
					break;
				if (type == 3 && namesz == 4 && !memcmp(nt + 12, "GNU", 4))
					memset(nt + name_end, 0, (size_t)descsz);
				at += desc_end;
			}
		}
	}
	shoff = elf_rd(p + (w == 8 ? 0x28 : 0x20), w, be);
	shent = elf_rd(p + (w == 8 ? 0x3a : 0x2e), 2, be);
	shnum = elf_rd(p + (w == 8 ? 0x3c : 0x30), 2, be);
	shstr = elf_rd(p + (w == 8 ? 0x3e : 0x32), 2, be);
	if (shent >= (w == 8 ? 64u : 40u) && shoff <= n && shnum <= (n - shoff) / shent && shstr < shnum) {
		const unsigned char *str_sh = p + shoff + shstr * shent;
		uint64_t str_off = elf_rd(str_sh + (w == 8 ? 0x18 : 0x10), w, be);
		uint64_t str_sz = elf_rd(str_sh + (w == 8 ? 0x20 : 0x14), w, be);
		if (str_off <= n && str_sz <= n - str_off) {
			for (k = 0; k < shnum; k++) {
				const unsigned char *sh = p + shoff + k * shent;
				uint64_t stype = elf_rd(sh + 4, 4, be);
				uint64_t sname = elf_rd(sh, 4, be);
				uint64_t soff = elf_rd(sh + (w == 8 ? 0x18 : 0x10), w, be);
				uint64_t ssz = elf_rd(sh + (w == 8 ? 0x20 : 0x14), w, be);
				if (stype == 8 || sname >= str_sz) /* SHT_NOBITS or bad name */
					continue;
				if (is_dwarf_section((const char *)(p + str_off + sname), (size_t)(str_sz - sname)) &&
				    soff <= n && ssz <= n - soff)
					memset(p + soff, 0, (size_t)ssz);
			}
		}
	}
}

static void pe_clear_metadata(unsigned char *p, size_t n)
{
	uint32_t pe, sym, nsym;
	uint16_t nsec, opt, k;
	size_t sec_off, str_off = 0, str_sz = 0, sym_end = 0;
	if (n < 0x40 || p[0] != 'M' || p[1] != 'Z')
		return;
	pe = rd32(p + 0x3c);
	if (pe > n - 24 || memcmp(p + pe, "PE\0\0", 4))
		return;
	nsec = rd16(p + pe + 6);
	sym = rd32(p + pe + 12), nsym = rd32(p + pe + 16);
	opt = rd16(p + pe + 20);
	memset(p + pe + 8, 0, 4); /* COFF TimeDateStamp */
	if (opt >= 68 && (size_t)pe + 24 + opt <= n) {
		uint16_t magic = rd16(p + pe + 24);
		if (magic == 0x10b || magic == 0x20b)
			memset(p + pe + 24 + 64, 0, 4); /* PE CheckSum */
	}
	if (sym && nsym && (size_t)sym >= (size_t)pe + 24 + opt && (size_t)sym <= n &&
	    (size_t)nsym <= (n - sym) / 18) {
		sym_end = (size_t)sym + (size_t)nsym * 18;
		if (sym_end + 4 <= n) {
			uint32_t ssz = rd32(p + sym_end);
			if (ssz >= 4 && (size_t)ssz <= n - sym_end) {
				str_off = sym_end;
				str_sz = ssz;
				sym_end += ssz;
			} else {
				sym_end += 4;
			}
		}
	}
	sec_off = (size_t)pe + 24 + opt;
	if (sec_off <= n && (size_t)nsec <= (n - sec_off) / 40) {
		for (k = 0; k < nsec; k++) {
			const unsigned char *sh = p + sec_off + (size_t)k * 40;
			char nbuf[9];
			const char *sname = NULL;
			size_t smax = 0;
			if (sh[0] == '/' && str_sz >= 4) {
				size_t off = 0, j;
				int ok = 0;
				for (j = 1; j < 8 && sh[j] >= '0' && sh[j] <= '9'; j++) {
					off = off * 10 + (size_t)(sh[j] - '0');
					ok = 1;
				}
				if (ok && (j == 8 || sh[j] == 0) && off >= 4 && off < str_sz) {
					sname = (const char *)(p + str_off + off);
					smax = str_sz - off;
				}
			} else {
				memcpy(nbuf, sh, 8);
				nbuf[8] = 0;
				sname = nbuf;
				smax = 9;
			}
			if (sname && is_dwarf_section(sname, smax)) {
				uint32_t rsz = rd32(sh + 16), rptr = rd32(sh + 20);
				if (rptr && rsz && (size_t)rptr >= sec_off && (size_t)rptr <= n &&
				    (size_t)rsz <= n - rptr)
					memset(p + rptr, 0, rsz);
			}
		}
	}
	if (sym_end > sym)
		memset(p + sym, 0, sym_end - sym);
}

/* SHA-256 of ctil's own binary, the bytes of ctil_lisp_paths (paths.c) in it as zeros; 0 when ctil
 * cannot read it. A binary that does not hold those bytes once (packed, or another file at the path
 * ctil was started by) counts whole. On PE binaries (Windows), also clear COFF TimeDateStamp, PE
 * CheckSum, and the trailing COFF symbol/string table (whose .rdata CRC varies with ctil_lisp_paths).
 * On ELF binaries, also clear the GNU build-id, the linker's hash of the whole file. */
int ctil_self_digest(unsigned char out[32])
{
	static int known; /* 0 not read yet, 1 read, -1 cannot be read */
	static unsigned char digest[32];
	if (!known) {
		size_t n, i, at = 0, found = 0;
		const size_t field = sizeof ctil_lisp_paths;
		unsigned char *p = ctil_read_whole("/proc/self/exe", &n);
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
		if (!p) {
			char exe[4096];
			DWORD m = GetModuleFileNameA(NULL, exe, sizeof exe);
			if (m > 0 && m < sizeof exe)
				p = ctil_read_whole(exe, &n);
		}
#endif
		if (!p && ctil_argv0 && (strchr(ctil_argv0, '/') || strchr(ctil_argv0, '\\')))
			p = ctil_read_whole(ctil_argv0, &n);
		if (p) {
			sha256 s;
			for (i = 0; i + field <= n; i++)
				if (p[i] == (unsigned char)ctil_lisp_paths[0][0] && !memcmp(p + i, ctil_lisp_paths, field)) {
					at = i;
					found++;
				}
			if (found == 1) {
				memset(p + at, 0, field);
				elf_clear_build_id(p, n);
				pe_clear_metadata(p, n);
			}
			ctil_sha_init(&s);
			ctil_sha_add(&s, p, n);
			ctil_sha_end(&s, digest);
			known = 1;
			free(p);
		} else
			known = -1;
	}
	if (known > 0)
		memcpy(out, digest, 32);
	return known > 0;
}

/* what names ctil in a search's key: its sources' digest, the same on every machine for one commit; the binary's own
 * where the build gives none. 0 when there is neither */
static int ctil_id_add(sha256 *s)
{
	unsigned char self[32];
	if (ctil_sources_id[0]) {
		ctil_sha_add(s, ctil_sources_id, strlen(ctil_sources_id));
		if (ctil_engines_id[0]) {
			ctil_sha_add(s, "\0", 1);
			ctil_sha_add(s, ctil_engines_id, strlen(ctil_engines_id));
		}
		return 1;
	}
	if (!ctil_self_digest(self))
		return 0;
	ctil_sha_add(s, self, sizeof self);
	return 1;
}

#define DEF(name) static L name(L args, L form)
#define A0 car(args)
#define A1 car(cdr(args))

static const char *string_arg(L x, size_t *n, L form)
{
	if (!STRP(x))
		ctil_error(form, "%s is not a string", print_to_string(x, 1));
	*n = STR_N(x);
	return STR_P(x);
}

DEF(p_input_digest)
{
	size_t nn;
	const char *name = string_arg(A0, &nn, form);
	sha256 s;
	unsigned char d[32];
	char hex[65];
	int i;
	if (!inputs_begun) {
		ctil_sha_init(&inputs);
		inputs_begun = 1;
	}
	s = inputs; /* the notes go on after this digest */
	for (i = 0; i < nloads; i++)
		if (loads[i].reading || (CONSP(CDR(args)) && A1 != NIL))
			note_into(&s, "rest", "", 0, loads[i].at, (size_t)(loads[i].end - loads[i].at));
	if (!ctil_id_add(&s))
		ctil_error(form, "%%input-digest: ctil cannot read its own binary (/proc/self/exe, nor %s): no digest for %.*s",
			   ctil_argv0 ? ctil_argv0 : "a path it was started by", (int)nn, name);
	ctil_sha_add(&s, name, nn);
	ctil_sha_end(&s, d);
	ctil_sha_hex(d, hex);
	return mk_str(hex, 64);
}

/* (%ctil-build) -> what wrote an entry of the search cache, for whoever finds another answer than it holds: the first 16
 * digits of ctil's own binary's digest, then the system and the processor. Not the machine's name: entries travel */
DEF(p_ctil_build)
{
	unsigned char self[32];
	char hex[65], s[160];
	(void)args;
	if (!ctil_self_digest(self))
		ctil_error(form, "%%ctil-build: ctil cannot read its own binary (/proc/self/exe, nor %s)",
			   ctil_argv0 ? ctil_argv0 : "a path it was started by");
	ctil_sha_hex(self, hex);
#ifdef HAVE_UNAME
	{
		struct utsname u;
		if (uname(&u) == 0) {
			snprintf(s, sizeof s, "%.16s %.60s %.60s", hex, u.sysname, u.machine);
			return mk_str(s, strlen(s));
		}
	}
#endif
	snprintf(s, sizeof s, "%.16s", hex);
	return mk_str(s, strlen(s));
}

DEF(p_form_tag)
{
	size_t n;
	const char *tag = string_arg(A0, &n, form);
	form_note *f = cur_note();
	L p;
	char *t;
	if (!f)
		return NIL;
	segs[cur_seg].has_tags = 1;
	t = malloc(n + 1);
	if (!t || !(f->tags = realloc(f->tags, (size_t)(f->ntags + 1) * sizeof *f->tags)))
		ctil_error(form, "%%form-tag: no memory for the tag %.*s", (int)n, tag);
	memcpy(t, tag, n);
	t[n] = 0;
	f->tags[f->ntags++] = t;
	for (p = CDR(args); CONSP(p); p = CDR(p)) {
		if (!SYMBOLP(CAR(p)))
			ctil_error(form, "%%form-tag: %s is not a symbol", print_to_string(CAR(p), 1));
		if (!(f->owned = realloc(f->owned, (size_t)(f->nowned + 1) * sizeof *f->owned)))
			ctil_error(form, "%%form-tag: no memory for the symbols of %.*s", (int)n, tag);
		f->owned[f->nowned++] = SYM_ID(CAR(p));
	}
	return T;
}

/* is form F out of TAG's digest: another tag's, and no definition of it shared? */
static int form_other(const form_note *f, const char *tag, size_t n)
{
	int k;
	if (!f->ntags)
		return 0;
	for (k = 0; k < f->ntags; k++)
		if (strlen(f->tags[k]) == n && !memcmp(f->tags[k], tag, n))
			return 0;
	return !form_shared(f);
}

DEF(p_form_digest)
{
	size_t nn, nt, i, j;
	const char *name = string_arg(A0, &nn, form);
	const char *tag = string_arg(A1, &nt, form);
	sha256 s, t;
	unsigned char d[32];
	char hex[65];
	uint64_t kept;
	ctil_sha_init(&s);
	ctil_sha_add(&s, "form digest", 12);
	for (i = 0; i < nsegs; i++) {
		seg_note *g = &segs[i];
		if (!g->has_tags) {
			ctil_sha_add(&s, g->load ? "L" : "N", 1);
			if (g->buf && g->has_pkg) {
				sha256 pt = g->pkg_sha, gt;
				unsigned char pd[32], gd[32];
				ctil_sha_end(&pt, pd);
				ctil_sha_init(&gt);
				ctil_sha_add(&gt, g->d, 32);
				ctil_sha_add(&gt, "P", 1);
				ctil_sha_add(&gt, pd, 32);
				ctil_sha_end(&gt, gd);
				ctil_sha_add(&s, gd, 32);
			} else {
				ctil_sha_add(&s, g->d, 32);
			}
			continue;
		}
		/* the forms kept, each with how many were kept before it: where it stands among them */
		ctil_sha_add(&s, "F", 1);
		for (j = 0, kept = 0; j < g->nforms; j++)
			if (!form_other(&g->forms[j], tag, nt)) {
				unsigned char fd[32];
				hash_form_note(g, &g->forms[j], fd);
				ctil_sha_add(&s, &kept, sizeof kept);
				ctil_sha_add(&s, fd, 32);
				kept++;
			}
		ctil_sha_add(&s, &kept, sizeof kept);
	}
	if (plain_n) {
		t = plain;
		ctil_sha_end(&t, d);
		ctil_sha_add(&s, "N", 1);
		ctil_sha_add(&s, d, 32);
	}
	{
		const ctil_read_pkg_state *st;
		for (st = read_pkg_stack; st; st = st->prev)
			if (st->active && st->any) {
				t = st->sha;
				ctil_sha_end(&t, d);
				ctil_sha_add(&s, "R", 1);
				ctil_sha_add(&s, d, 32);
			}
		if (read_pkg_active && read_pkg_any) {
			t = read_pkg_sha;
			ctil_sha_end(&t, d);
			ctil_sha_add(&s, "R", 1);
			ctil_sha_add(&s, d, 32);
		}
	}
	if (!ctil_id_add(&s))
		ctil_error(form, "%%form-digest: ctil cannot read its own binary (/proc/self/exe, nor %s): no digest for %.*s",
			   ctil_argv0 ? ctil_argv0 : "a path it was started by", (int)nn, name);
	ctil_sha_add(&s, tag, nt);
	ctil_sha_add(&s, "", 1);
	ctil_sha_add(&s, name, nn);
	ctil_sha_end(&s, d);
	ctil_sha_hex(d, hex);
	return mk_str(hex, 64);
}

/* PATH is an entry of the folder that --set search-cache names -> its name there, and the folder in DIR (free it);
   NULL: a file of its own, as all are with --set search-cache-files=1 (for who looks into one or damages one) */
static const char *searches_entry(const char *path, char **dir)
{
	const char *d = ctil_setting("search-cache-files") ? NULL : ctil_setting("search-cache");
	size_t n = d ? strlen(d) : 0;
	if (n == 0 || strncmp(path, d, n) != 0 || path[n] != '/' || path[n + 1] == 0 || strchr(path + n + 1, '/'))
		return NULL;
	*dir = malloc(n + 1);
	if (*dir)
		memcpy(*dir, d, n + 1);
	return *dir ? path + n + 1 : NULL;
}

/* a kept entry: from the searches' pack, or from a file of its own, which then goes into the pack too */
static unsigned char *kept_read(const char *path, size_t *n)
{
	char *dir = NULL;
	const char *name = searches_entry(path, &dir);
	unsigned char *p = name ? pack_get(dir, name, n) : NULL;
	if (!p) {
		p = ctil_read_whole(path, n);
		if (p && name)
			(void)pack_put(dir, name, p, *n);
	}
	free(dir);
	return p;
}

DEF(p_cache_read)
{
	size_t plen, n = 0;
	const char *path = string_arg(A0, &plen, form);
	unsigned char *p = NULL;
	L r;
	if (ctil_cache_verify && (!CONSP(CDR(args)) || A1 == NIL))
		return NIL; /* the search runs again, and its result is held to the kept run's */
	if (!worker_replay_cache_read(&p, &n)) {
		p = kept_read(path, &n);
		worker_record_cache_read(p, n);
	}
	if (!p)
		return NIL;
	runcache_search_hit(path);
	r = mk_str((const char *)p, n);
	str_set_no_pkg_note(r);
	free(p);
	return r;
}

DEF(p_input_last)
{
	(void)args, (void)form;
	return cons(mk_int64(inputs_read), mk_str(input_last, strlen(input_last)));
}

DEF(p_export_digest)
{
	unsigned char d[32];
	char hex[65];
	sha256 s;
	(void)args, (void)form;
	if (!exports_begun) {
		ctil_sha_init(&exports);
		exports_begun = 1;
	}
	s = exports;
	ctil_sha_end(&s, d);
	bytes_hex(d, sizeof d, hex);
	return mk_str(hex, 64);
}

DEF(p_cache_verify_p)
{
	(void)args, (void)form;
	return BOOL(ctil_cache_verify);
}

DEF(p_cache_write)
{
	size_t plen, n;
	const char *path = string_arg(A0, &plen, form);
	const char *text = string_arg(A1, &n, form);
	char *tmp, *dir = NULL;
	const char *name;
	int packed;
	FILE *f;
	if (worker_in_replay() || ctil_cache_verify)
		return T;
	name = searches_entry(path, &dir);
	packed = name && pack_put(dir, name, text, n);
	free(dir);
	if (packed)
		return T;
	tmp = malloc(plen + 32);
	if (!tmp)
		ctil_error(form, "%%cache-write: no memory for the name of %s's temporary file", path);
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
	sprintf(tmp, "%s.%ld.tmp", path, (long)_getpid());
#else
	sprintf(tmp, "%s.%ld.tmp", path, (long)getpid());
#endif
	f = fopen(tmp, "wb");
	if (!f || fwrite(text, 1, n, f) != n || fclose(f) != 0) {
		if (f)
			remove(tmp);
		ctil_error(form, "%%cache-write: cannot write %s", tmp);
	}
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
	if (!MoveFileExA(tmp, path, MOVEFILE_REPLACE_EXISTING)) {
		remove(tmp);
		ctil_error(form, "%%cache-write: cannot rename %s to %s", tmp, path);
	}
#else
	if (rename(tmp, path) != 0) {
		remove(tmp);
		ctil_error(form, "%%cache-write: cannot rename %s to %s", tmp, path);
	}
#endif
	free(tmp);
	return T;
}

static void name_cons(void *u, const char *name, size_t name_n, size_t n)
{
	L *l = u;
	(void)n;
	*l = cons(mk_str(name, name_n), *l);
}

/* the names of the entries in the searches' pack of a folder, in no order: for tests and tools */
DEF(p_cache_names)
{
	size_t n;
	L l = NIL;
	pack_each(string_arg(A0, &n, form), name_cons, &l);
	return l;
}

/* the walk over the conses of a form in one order, which its printed and read copy has too (each once, the CAR's
 * before the CDR's), with the text that is written and the table of files: all that an error has to give back, for it
 * does not come back, and under --mux the process lives on */
typedef struct cons_walk {
	unsigned char *seen; /* a bit for each cons */
	L *todo;
	size_t n, cap;
	void *files; /* the caller's table, a file's number -> what it keeps of it */
	char *text;
	size_t text_n, text_cap;
} cons_walk;

static void cons_walk_free(cons_walk *w)
{
	free(w->seen);
	free(w->todo);
	free(w->files);
	free(w->text);
	memset(w, 0, sizeof *w);
}

static void cons_walk_full(cons_walk *w, L form)
{
	cons_walk_free(w);
	ctil_error(form, "%%form-lines: no memory");
}

static void cons_walk_push(cons_walk *w, L x, L form)
{
	if (w->n == w->cap) {
		size_t cap = w->cap ? w->cap * 2 : 256;
		L *p = realloc(w->todo, cap * sizeof *p);
		if (!p)
			cons_walk_full(w, form);
		w->todo = p;
		w->cap = cap;
	}
	w->todo[w->n++] = x;
}

/* FILES: the bytes of an entry in the caller's table of files */
static void cons_walk_begin(cons_walk *w, L x, size_t files, L form)
{
	memset(w, 0, sizeof *w);
	w->seen = calloc((size_t)CTIL_MAX_CONS / 8 + 1, 1);
	w->files = calloc(65536, files);
	if (!w->seen || !w->files)
		cons_walk_full(w, form);
	cons_walk_push(w, x, form);
}

/* the next cons, or ABSENT at the end */
static L cons_walk_next(cons_walk *w, L form)
{
	while (w->n) {
		L x = w->todo[--w->n];
		uint32_t i;
		if (x == NIL || !CONSP(x))
			continue;
		i = H_IDX(x);
		if (w->seen[i >> 3] >> (i & 7) & 1)
			continue;
		w->seen[i >> 3] |= (unsigned char)(1 << (i & 7));
		cons_walk_push(w, CDR(x), form);
		cons_walk_push(w, CAR(x), form);
		return x;
	}
	return ABSENT;
}

static void text_add(cons_walk *w, const char *s, L form)
{
	size_t n = strlen(s);
	if (w->text_n + n + 1 > w->text_cap) {
		size_t cap = (w->text_cap + n + 1) * 2;
		char *p = realloc(w->text, cap);
		if (!p)
			cons_walk_full(w, form);
		w->text = p;
		w->text_cap = cap;
	}
	memcpy(w->text + w->text_n, s, n + 1);
	w->text_n += n;
}

/* a path's last four names: enough to tell the tree's files apart, and nothing of where the tree is */
static const char *path_tail(const char *path)
{
	const char *p = path + strlen(path);
	int names = 0;
	while (p > path) {
		if ((p[-1] == '/' || p[-1] == '\\') && ++names == 4)
			break;
		p--;
	}
	return p;
}

/* the text: runs of conses with the same place, "FILE LINE COUNT;" (FILE 0: no place), and at a file's first run its
 * name before that, "=FILE LENGTH NAME;" */
DEF(p_form_lines)
{
	cons_walk w;
	unsigned char *named; /* the files whose name is in the text */
	unsigned file = 0, line = 0;
	size_t run = 0;
	char s[64];
	L x, r;
	cons_walk_begin(&w, A0, sizeof *named, form);
	named = w.files;
	text_add(&w, "", form);
	for (;;) {
		unsigned f = 0, l = 0;
		x = cons_walk_next(&w, form);
		if (x != ABSENT && OBJ_FILE(x) && OBJ_LINE(x)) {
			f = OBJ_FILE(x);
			l = OBJ_LINE(x);
		}
		if (run && (x == ABSENT || f != file || l != line)) {
			if (file && !named[file]) {
				named[file] = 1;
				const char *name = path_tail(ctil_file_name((int)file));
				snprintf(s, sizeof s, "=%u %lu ", file, (unsigned long)strlen(name));
				text_add(&w, s, form);
				text_add(&w, name, form);
				text_add(&w, ";", form);
			}
			snprintf(s, sizeof s, "%u %u %lu;", file, line, (unsigned long)run);
			text_add(&w, s, form);
			run = 0;
		}
		if (x == ABSENT)
			break;
		file = f;
		line = l;
		run++;
	}
	r = mk_str(w.text, w.text_n);
	cons_walk_free(&w);
	return r;
}

/* the number at *P, at most MOST, and STOP behind it, all before END -> 1 and *P behind them; 0: not there */
static int text_number(const char **p, const char *end, unsigned long most, char stop, unsigned long *n)
{
	const char *q = *p;
	unsigned long v = 0;
	for (; q < end && *q >= '0' && *q <= '9'; q++) {
		unsigned long d = (unsigned long)(*q - '0');
		if (v > (most - d) / 10)
			return 0;
		v = v * 10 + d;
	}
	if (q == *p || q >= end || *q != stop)
		return 0;
	*p = q + 1;
	*n = v;
	return 1;
}

DEF(p_form_lines_set)
{
	cons_walk w;
	const char *p = "", *end;
	size_t n = 0;
	unsigned short *id; /* a file's number in the text -> here */
	unsigned long file = 0, line = 0, run = 0;
	L x;
	if (A1 != NIL)
		p = string_arg(A1, &n, form);
	end = p + n;
	cons_walk_begin(&w, A0, sizeof *id, form);
	id = w.files;
	while ((x = cons_walk_next(&w, form)) != ABSENT) {
		while (!run && p < end) {
			if (*p == '=') {
				char name[1024];
				const char *tail;
				unsigned long f, m;
				p++;
				if (!text_number(&p, end, 65535, ' ', &f) || !f ||
				    !text_number(&p, end, sizeof name - 1, ' ', &m) || !m || m >= (size_t)(end - p) || p[m] != ';')
					goto bad;
				memcpy(name, p, m);
				name[m] = 0;
				/* the first of the four names may be the folder of the tree that wrote it: then without it */
				tail = name;
				while (!(id[f] = (unsigned short)ctil_file_by_tail(tail, (int)f))) {
					while (*tail && *tail != '/' && *tail != '\\')
						tail++;
					if (!*tail)
						break;
					tail++;
				}
				p += m + 1;
				continue;
			}
			if (!text_number(&p, end, 65535, ' ', &file) || !text_number(&p, end, 0xFFFFFFFFul, ' ', &line) ||
			    !text_number(&p, end, (unsigned long)-1, ';', &run) || !run)
				goto bad;
		}
		if (!run && A1 != NIL)
			goto bad; /* the text has fewer conses than the form */
		OBJ_FILE(x) = 0;
		OBJ_LINE(x) = 0;
		if (run) {
			run--;
			if (id[file]) {
				OBJ_FILE(x) = id[file];
				OBJ_LINE(x) = (unsigned)line;
			}
		}
	}
	if (run || p != end)
		goto bad; /* the text has more */
	cons_walk_free(&w);
	return A0;
bad:
	cons_walk_free(&w);
	ctil_error(form, "%%form-lines-set: not a text of %%form-lines");
	return NIL;
}

DEF(p_notes_mark)
{
	notes_mark *m = calloc(1, sizeof *m);
	form_note *f = cur_note();
	(void)args;
	if (!m)
		ctil_error(form, "%%notes-mark: no memory");
	m->inputs = inputs, m->inputs_begun = inputs_begun, m->inputs_read = inputs_read;
	m->exports = exports, m->exports_begun = exports_begun;
	m->plain = plain, m->plain_n = plain_n;
	m->read_sha = read_pkg_sha, m->read_active = read_pkg_active, m->read_any = read_pkg_any;
	memcpy(m->last, input_last, sizeof m->last);
	m->nsegs = nsegs, m->nsettings = nsettings;
	m->seg = m->form = -1;
	if (f) {
		m->seg = cur_seg, m->form = cur_form;
		m->form_has = f->has_pkg, m->form_hashed = f->hashed, m->form_sha = f->pkg_sha;
		m->seg_has = segs[cur_seg].has_pkg, m->seg_sha = segs[cur_seg].pkg_sha;
		m->seg_tags = segs[cur_seg].has_tags;
		m->ntags = f->ntags, m->nowned = f->nowned, m->shared = f->shared, m->ndefs = f->ndefs;
	}
	m->prev = marks;
	marks = m;
	return T;
}

DEF(p_notes_reset)
{
	notes_mark *m = marks;
	size_t i, j;
	L late = NIL;
	(void)args;
	if (!m)
		ctil_error(form, "%%notes-reset: no %%notes-mark is open");
	marks = m->prev;
	if (inputs_read > m->inputs_read || nsegs > m->nsegs)
		late = mk_str(input_last, strlen(input_last));
	inputs = m->inputs, inputs_begun = m->inputs_begun, inputs_read = m->inputs_read;
	exports = m->exports, exports_begun = m->exports_begun;
	plain = m->plain, plain_n = m->plain_n;
	read_pkg_sha = m->read_sha, read_pkg_active = m->read_active, read_pkg_any = m->read_any;
	memcpy(input_last, m->last, sizeof input_last);
	for (i = m->nsegs; i < nsegs; i++) {
		for (j = 0; j < segs[i].nforms; j++) {
			int k;
			for (k = 0; k < segs[i].forms[j].ntags; k++)
				free(segs[i].forms[j].tags[k]);
			free(segs[i].forms[j].tags);
			free(segs[i].forms[j].owned);
		}
		free(segs[i].forms);
	}
	nsegs = m->nsegs;
	while (nsettings > m->nsettings)
		free(settings[--nsettings]);
	if (m->seg >= 0 && (size_t)m->seg < nsegs && (size_t)m->form < segs[m->seg].nforms) {
		form_note *f = &segs[m->seg].forms[m->form];
		f->has_pkg = m->form_has, f->hashed = m->form_hashed, f->pkg_sha = m->form_sha;
		segs[m->seg].has_pkg = m->seg_has, segs[m->seg].pkg_sha = m->seg_sha;
		/* what the search defined or tagged while this form was the current one */
		segs[m->seg].has_tags = m->seg_tags;
		while (f->ntags > m->ntags)
			free(f->tags[--f->ntags]);
		f->nowned = m->nowned, f->shared = m->shared, f->ndefs = m->ndefs;
	}
	if (m->copied) {
		for (i = 0; i < pkg_notes_cap; i++)
			free(pkg_notes[i].key), free(pkg_notes[i].val);
		free(pkg_notes);
		pkg_notes = m->pkg, pkg_notes_cap = m->cap, pkg_notes_n = m->n;
	}
	free(m);
	return late;
}

void digest_init(void)
{
	defprim("%NOTES-MARK", p_notes_mark, 0, 0);
	defprim("%NOTES-RESET", p_notes_reset, 0, 0);
	defprim("%FORM-LINES", p_form_lines, 1, 1);
	defprim("%FORM-LINES-SET", p_form_lines_set, 2, 2);
	defprim("%CACHE-NAMES", p_cache_names, 1, 1);
	defprim("%INPUT-DIGEST", p_input_digest, 1, 2);
	defprim("%CTIL-BUILD", p_ctil_build, 0, 0);
	defprim("%CACHE-READ", p_cache_read, 1, 2);
	defprim("%INPUT-LAST", p_input_last, 0, 0);
	defprim("%EXPORT-DIGEST", p_export_digest, 0, 0);
	defprim("%CACHE-VERIFY-P", p_cache_verify_p, 0, 0);
	defprim("%CACHE-WRITE", p_cache_write, 2, 2);
	defprim("%FORM-TAG", p_form_tag, 1, -1);
	defprim("%FORM-DIGEST", p_form_digest, 2, 2);
}
