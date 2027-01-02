/* wmem_flat.h - bulk copies between flat guest memory and the wide space (src/core/mem.lisp, HOST-WMEM-COPY-FROM-FLAT
 * and HOST-WMEM-COPY-TO-FLAT).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included once, by the resolute's own file, with wmem_copy_check(ea, n, who), which ends the run when the N bytes at EA
 * are not in the space.
 */
#ifndef XSPE_RESOLUTE_COMMON_WMEM_FLAT_H
#define XSPE_RESOLUTE_COMMON_WMEM_FLAT_H

/* the N bytes of a copy between EA of the wide space and AT of flat memory; TO_WIDE: the wide ones are written. Either may
 * be in pieces of 4 KiB (unix.h) */
static uint32_t wmem_flat_copy(uint64_t ea, uint32_t at, uint32_t n, int to_wide, const char *who)
{
	uint32_t left = n;
	if (n == 0)
		return 0;
	wmem_copy_check(ea, n, who);
	if (n - 1u <= CTIL_MEM_TOP && CTIL_MEM_FITS(at, n)) {
		uint8_t *pf = CTIL_N(mem_span)(at, n);
		uint8_t *pw = CTIL_N(wmem_span)(ea, n);
		if (CTIL_MEM_SPAN_OK(pf) && CTIL_WMEM_SPAN_OK(pw)) {
			memcpy(to_wide ? pw : pf, to_wide ? pf : pw, n);
			return n;
		}
		while (left > 0) {
			uint32_t cf = 4096u - (at & 4095u);
			uint32_t cw = 4096u - (uint32_t)(ea & 4095u);
			uint32_t chunk = cf < cw ? cf : cw;
			if (chunk > left)
				chunk = left;
			pf = CTIL_N(mem_at)(at);
			pw = CTIL_N(wmem_at)(ea);
			memcpy(to_wide ? pw : pf, to_wide ? pf : pw, chunk);
			ea += chunk;
			at += chunk;
			left -= chunk;
		}
		return n;
	}
	/* (past flat memory's end: byte by byte, each address as its own access has it) */
	for (; left > 0; left--, ea++, at++) {
		if (to_wide)
			*CTIL_N(wmem_at)(ea) = *CTIL_N(mem_at)(at);
		else
			*CTIL_N(mem_at)(at) = *CTIL_N(wmem_at)(ea);
	}
	return n;
}

uint32_t CTIL_N(host_wmem_copy_from_flat)(uint64_t dst, uint32_t src, uint32_t n)
{
	return wmem_flat_copy(dst, src, n, 1, "CTIL_N(host_wmem_copy_from_flat)");
}

uint32_t CTIL_N(host_wmem_copy_to_flat)(uint32_t dst, uint64_t src, uint32_t n)
{
	return wmem_flat_copy(src, dst, n, 0, "CTIL_N(host_wmem_copy_to_flat)");
}

#endif
