/* Lazy virtual-memory arena allocator tests (tools/btil/src/obj.c's ctil_valloc):
 * 0-byte allocation, zero-initialization, 4096-byte alignment (including the calloc fallback path),
 * multi-64 KiB-chunk demand touch, and on Windows the VEH demand-commit, GetLastError preservation,
 * DEP/execute guard, and non-valloc fault pass-through.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "obj.c"

/* Minimal stubs for symbols referenced by other functions in obj.c (never invoked by ctil_valloc). */
struct ctil_opts ctil_opt;
char *np_chunk[NP_MAX_CHUNKS];
nview nm_tab[NM_COUNT_];

void nm_init(void) {}
nview np_intern(const char *s, size_t n)
{
	nview v = {0, 0};
	(void)s;
	(void)n;
	return v;
}
int np_find(const char *s, size_t n, nview *v)
{
	(void)s;
	(void)n;
	(void)v;
	return 0;
}
void worker_fail(const char *msg) { (void)msg; }
void bc_mark_proto(uint32_t id) { (void)id; }
void bc_post_gc(void) {}
void bc_release_all(void) {}
const char *eval_active_fn_name(void) { return NULL; }
void ctil_committed_check(const char *step) { (void)step; }
const char *lowering_fn = "?";
char *print_to_string(L x, int escape)
{
	static char empty[] = "";
	(void)x;
	(void)escape;
	return empty;
}
iv iv_from_i64(int64_t v)
{
	iv r;
	memset(&r, 0, sizeof r);
	r.w[0] = (uint64_t)v;
	return r;
}
iv iv_from_u64(uint64_t v)
{
	iv r;
	memset(&r, 0, sizeof r);
	r.w[0] = v;
	return r;
}
int iv_eq(iv a, iv b) { return memcmp(&a, &b, sizeof a) == 0; }
int iv_negp(iv a) { return (a.w[IV_WORDS - 1] >> 63) != 0; }
int iv_fits_i64(iv a)
{
	(void)a;
	return 1;
}
int iv_fits_u64(iv a)
{
	(void)a;
	return 1;
}
int64_t iv_to_i64(iv a) { return (int64_t)a.w[0]; }
uint64_t iv_lo(iv a) { return a.w[0]; }

static int failed;

static void check(int cond, const char *what)
{
	if (!cond) {
		fprintf(stderr, "valloc_test: FAIL: %s\n", what);
		failed++;
	}
}

static void check_aligned_and_zero(unsigned char *p, size_t n, const char *what)
{
	size_t i, pmask = ctil_os_page_size() - 1u;
	check(p != NULL, what);
	if (!p)
		return;
	check(((uintptr_t)p & (uintptr_t)pmask) == 0, what);
	for (i = 0; i < n; i++) {
		if (p[i] != 0) {
			fprintf(stderr, "valloc_test: FAIL: %s non-zero byte at offset %zu (0x%02x)\n", what, i,
				(unsigned)p[i]);
			failed++;
			return;
		}
	}
}

int main(void)
{
	static const size_t align_sizes[] = {0, 1, 17, 4095, 4096, 4097, 70000};
	unsigned char *z, *big, *odd;
	size_t i, big_sz = 1024u * 1024u;          /* 16 x 64 KiB chunks */
	size_t odd_sz = 3u * 65536u + 137u;        /* 3 full 64 KiB chunks + partial tail */
	static const size_t touch_order[] = {0, 15, 7, 3, 12, 1, 14, 8, 5, 10, 2, 13, 6, 9, 4, 11};

	/* 1. 0-byte allocation: non-NULL, OS-page-size aligned, zero-initialized, writable */
	z = (unsigned char *)ctil_valloc(0);
	check(z != NULL, "ctil_valloc(0) returns non-NULL");
	if (z) {
		check(((uintptr_t)z & (uintptr_t)(ctil_os_page_size() - 1u)) == 0,
		      "ctil_valloc(0) is OS-page-size aligned");
		check(z[0] == 0, "ctil_valloc(0) first byte is zero");
		z[0] = 0xA5u;
		check(z[0] == 0xA5u, "ctil_valloc(0) first byte is writable");
		ctil_vfree(z, 0);
	}

	/* 2. Alignment and zero-initialization across small, page-boundary, and unaligned sizes */
	for (i = 0; i < sizeof align_sizes / sizeof align_sizes[0]; i++) {
		size_t sz = align_sizes[i];
		unsigned char *p = (unsigned char *)ctil_valloc(sz);
		check_aligned_and_zero(p, sz ? sz : 1u, "small/boundary allocation");
		if (p) {
			p[0] = (unsigned char)(0x10u + i);
			if (sz > 1)
				p[sz - 1] = (unsigned char)(0x80u + i);
			check(p[0] == (unsigned char)(0x10u + i), "first byte write/readback");
			if (sz > 1)
				check(p[sz - 1] == (unsigned char)(0x80u + i), "last byte write/readback");
			ctil_vfree(p, sz);
		}
	}

	/* 3. Multi-64 KiB-chunk demand touch in non-sequential order */
	big = (unsigned char *)ctil_valloc(big_sz);
	check(big != NULL && ((uintptr_t)big & (uintptr_t)4095u) == 0, "1 MiB arena alignment");
	if (big) {
		for (i = 0; i < sizeof touch_order / sizeof touch_order[0]; i++) {
			size_t c = touch_order[i];
			size_t base = c * 65536u;
			unsigned char tag = (unsigned char)(0x30u + c);
			check(big[base] == 0 && big[base + 4095u] == 0 && big[base + 4096u] == 0 &&
				      big[base + 65535u] == 0,
			      "1 MiB chunk zero-initialized before first write");
			big[base] = tag;
			big[base + 4096u] = (unsigned char)(tag ^ 0x55u);
			big[base + 65535u] = (unsigned char)(tag ^ 0xAAu);
		}
		for (i = 0; i < 16u; i++) {
			size_t base = i * 65536u;
			unsigned char tag = (unsigned char)(0x30u + i);
			check(big[base] == tag && big[base + 4096u] == (unsigned char)(tag ^ 0x55u) &&
				      big[base + 65535u] == (unsigned char)(tag ^ 0xAAu),
			      "1 MiB chunk values preserved across all 16 chunks");
		}
	}

	/* 4. Multi-chunk arena with non-64 KiB-aligned tail */
	odd = (unsigned char *)ctil_valloc(odd_sz);
	check_aligned_and_zero(odd, odd_sz, "3*64KiB+137 arena zero-init & alignment");
	if (odd) {
		odd[0] = 0x11u;
		odd[65536u] = 0x22u;
		odd[2u * 65536u] = 0x33u;
		odd[odd_sz - 1u] = 0x44u;
		check(odd[0] == 0x11u && odd[65536u] == 0x22u && odd[2u * 65536u] == 0x33u &&
			      odd[odd_sz - 1u] == 0x44u,
		      "3*64KiB+137 arena readback");
		ctil_vfree(odd, odd_sz);
	}
	if (big)
		ctil_vfree(big, big_sz);

	/* 4b. Slot reuse across > WIN_VALLOC_MAX_ARENAS (128) alloc/free cycles */
	for (i = 0; i < 300u; i++) {
		unsigned char *p = (unsigned char *)ctil_valloc(65536u);
		check(p != NULL && p[0] == 0 && p[65535u] == 0, "slot-reuse cycle zero-init");
		if (p) {
			p[0] = (unsigned char)(i & 0xFFu);
			p[65535u] = (unsigned char)((i ^ 0x5Au) & 0xFFu);
			check(p[0] == (unsigned char)(i & 0xFFu) &&
				      p[65535u] == (unsigned char)((i ^ 0x5Au) & 0xFFu),
			      "slot-reuse cycle write/readback");
			ctil_vfree(p, 65536u);
		}
	}
#ifdef CTIL_WIN32_VALLOC
	check(win_valloc_narenas <= WIN_VALLOC_MAX_ARENAS, "Win32 arena table reuses freed slots");
#endif

#ifdef CTIL_WIN32_VALLOC
	/* 5. Win32 VEH demand-commit, GetLastError preservation, DEP/execute guard, and pass-through */
	{
		unsigned char *w = (unsigned char *)ctil_valloc(512u * 1024u);
		unsigned char outside_local = 0;
		EXCEPTION_RECORD er;
		EXCEPTION_POINTERS ep;
		check(w != NULL && ((uintptr_t)w & (uintptr_t)4095u) == 0, "Win32 512 KiB arena");
		if (w) {
			/* Real demand-commit on read (chunk 0) preserves GetLastError */
			SetLastError(0x13579BDFu);
			check(w[0] == 0, "Win32 VEH read demand-commit zero-init");
			check(GetLastError() == 0x13579BDFu, "Win32 VEH preserves GetLastError on read fault");

			/* Real demand-commit on write (chunk 5) preserves GetLastError */
			SetLastError(0x2468ACE0u);
			w[5u * 65536u + 123u] = 0x5Au;
			check(GetLastError() == 0x2468ACE0u, "Win32 VEH preserves GetLastError on write fault");
			check(w[5u * 65536u + 123u] == 0x5Au, "Win32 VEH write readback");

			/* Direct VEH dispatch checks: DEP/execute fault inside arena must NOT loop */
			memset(&er, 0, sizeof er);
			memset(&ep, 0, sizeof ep);
			ep.ExceptionRecord = &er;
			er.ExceptionCode = EXCEPTION_ACCESS_VIOLATION;
			er.NumberParameters = 2;
			er.ExceptionInformation[0] = 8; /* DEP / execute violation */
			er.ExceptionInformation[1] = (ULONG_PTR)(w + 2u * 65536u);
			check(win_valloc_veh(&ep) == EXCEPTION_CONTINUE_SEARCH,
			      "Win32 VEH passes through DEP/execute fault inside arena");

			/* Unknown AV subtype inside arena passes through */
			er.ExceptionInformation[0] = 2;
			check(win_valloc_veh(&ep) == EXCEPTION_CONTINUE_SEARCH,
			      "Win32 VEH passes through unknown AV access type");

			/* Non-valloc read and write faults pass through */
			er.ExceptionInformation[0] = 0;
			er.ExceptionInformation[1] = (ULONG_PTR)&outside_local;
			check(win_valloc_veh(&ep) == EXCEPTION_CONTINUE_SEARCH,
			      "Win32 VEH passes through non-valloc read fault");
			er.ExceptionInformation[0] = 1;
			er.ExceptionInformation[1] = (ULONG_PTR)NULL;
			check(win_valloc_veh(&ep) == EXCEPTION_CONTINUE_SEARCH,
			      "Win32 VEH passes through NULL write fault");

			/* Non-AV exception and truncated ExceptionRecord pass through */
			er.ExceptionCode = 0xC0000094u; /* EXCEPTION_INT_DIVIDE_BY_ZERO */
			er.ExceptionInformation[0] = 0;
			er.ExceptionInformation[1] = (ULONG_PTR)(w + 3u * 65536u);
			check(win_valloc_veh(&ep) == EXCEPTION_CONTINUE_SEARCH,
			      "Win32 VEH passes through non-AV exception");
			er.ExceptionCode = EXCEPTION_ACCESS_VIOLATION;
			er.NumberParameters = 1;
			check(win_valloc_veh(&ep) == EXCEPTION_CONTINUE_SEARCH,
			      "Win32 VEH passes through AV with NumberParameters < 2");

			/* Valid read and write AVs inside arena commit chunk and preserve GetLastError */
			er.NumberParameters = 2;
			er.ExceptionInformation[0] = 0;
			er.ExceptionInformation[1] = (ULONG_PTR)(w + 3u * 65536u + 7u);
			SetLastError(0x55AA1234u);
			check(win_valloc_veh(&ep) == EXCEPTION_CONTINUE_EXECUTION,
			      "Win32 VEH handles read fault inside arena");
			check(GetLastError() == 0x55AA1234u,
			      "Win32 VEH preserves GetLastError on synthetic read fault");

			er.ExceptionInformation[0] = 1;
			er.ExceptionInformation[1] = (ULONG_PTR)(w + 6u * 65536u + 99u);
			SetLastError(0xCAFEBABEu);
			check(win_valloc_veh(&ep) == EXCEPTION_CONTINUE_EXECUTION,
			      "Win32 VEH handles write fault inside arena");
			check(GetLastError() == 0xCAFEBABEu,
			      "Win32 VEH preserves GetLastError on synthetic write fault");
		}
		win_valloc_release();
	}
#endif

	printf("%s: %d failures\n", failed ? "FAIL" : "ok", failed);
	return failed != 0;
}
