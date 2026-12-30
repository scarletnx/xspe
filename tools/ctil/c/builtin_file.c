/* Builtin functions on files: bytes, sequences, positions.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "lisp.h"
#include "value.h"
#include "builtin.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>

DEF(p_probe_file)
{
	const char *path = str_arg(A0, form);
	FILE *f = fopen(path, "rb");
	ctil_note_probe(path, f != NULL);
	if (!f)
		return NIL;
	fclose(f);
	return A0;
}

DEF(p_write_byte)
{
	L s = A1;
	unsigned char b = (unsigned char)iv_lo(int_arg(A0, form));
	if (KIND(s) != K_STREAM || !STREAM_F(s))
		type_err(s, "an open file stream", form);
	fputc(b, STREAM_F(s));
	return A0;
}

DEF(p_read_byte)
{
	L s = A0;
	int c;
	if (KIND(s) != K_STREAM || !STREAM_F(s))
		type_err(s, "an open file stream", form);
	c = fgetc(STREAM_F(s));
	if (c == EOF)
		return CDR(args) != NIL ? A1 : NIL;
	return mk_int64(c);
}

DEF(p_read_line)
{
	L s = A0;
	char buf[8192];
	if (KIND(s) != K_STREAM || !STREAM_F(s))
		type_err(s, "an open file stream", form);
	if (!fgets(buf, sizeof buf, STREAM_F(s)))
		return call_values(list2(NIL, T));
	{
		size_t n = strlen(buf);
		int nl = n && buf[n - 1] == '\n';
		if (nl)
			buf[--n] = 0;
		return call_values(list2(mk_str(buf, n), BOOL(!nl)));
	}
}

static FILE *file_of(L s, L form)
{
	if (KIND(s) != K_STREAM || !STREAM_F(s))
		type_err(s, "an open file stream", form);
	return STREAM_F(s);
}

/* (%read-sequence seq stream start end) -> index after the last element read */
DEF(p_read_sequence)
{
	L seq = A0;
	FILE *f = file_of(A1, form);
	size_t start = A2 != NIL ? (size_t)small_int(A2, form) : 0, i;
	size_t len = STRP(seq) ? STR_N(seq) : arrp(seq) ? arr_n(seq) : 0;
	size_t end = A3 != NIL ? (size_t)small_int(A3, form) : len;
	if (!STRP(seq) && !arrp(seq))
		type_err(seq, "a vector", form);
	if (end > len)
		ctil_error(form, "READ-SEQUENCE: end %zu past the length %zu", end, len);
	if (KIND(seq) == K_PVEC && PVEC_TYPE(seq) == 8 && start <= end) { /* bytes: read in one call */
		size_t got = fread((char *)PVEC_P(seq) + start, 1, end - start, f);
		if (got > 0)
			PVEC_DIRTY(seq) = 1;
		return mk_int64((int64_t)(start + got));
	}
	for (i = start; i < end; i++) {
		int ch = fgetc(f);
		if (ch == EOF)
			break;
		if (STRP(seq))
			STR_P(seq)[i] = (char)ch;
		else
			arr_set(seq, i, mk_int64(ch), form);
	}
	return mk_int64((int64_t)i);
}

/* (%write-sequence seq stream start end) */
DEF(p_write_sequence)
{
	L seq = A0;
	FILE *f = file_of(A1, form);
	size_t start = A2 != NIL ? (size_t)small_int(A2, form) : 0, i;
	size_t len = STRP(seq) ? STR_N(seq) : arrp(seq) ? arr_n(seq) : 0;
	size_t end = A3 != NIL ? (size_t)small_int(A3, form) : len;
	if (end > len)
		ctil_error(form, "WRITE-SEQUENCE: end %zu past the length %zu", end, len);
	for (i = start; i < end; i++)
		fputc(STRP(seq) ? (unsigned char)STR_P(seq)[i] : (int)iv_lo(int_arg(arr_ref(seq, i), form)), f);
	return seq;
}

/* (file-position stream &optional position) */
DEF(p_file_position)
{
	FILE *f = file_of(A0, form);
	if (CDR(args) != NIL) {
		L pos = A1;
		int r;
		if (SYMBOLP(pos) && NV_EQ(SYM_NV(pos), NV(k_START)))
			r = fseek(f, 0, SEEK_SET);
		else if (SYMBOLP(pos) && NV_EQ(SYM_NV(pos), NV(k_END)))
			r = fseek(f, 0, SEEK_END);
		else
			r = fseek(f, (long)iv_to_i64(int_arg(pos, form)), SEEK_SET);
		return BOOL(r == 0);
	}
	return mk_int64((int64_t)ftell(f));
}

DEF(p_file_length)
{
	FILE *f = file_of(A0, form);
	long here = ftell(f), n;
	fseek(f, 0, SEEK_END);
	n = ftell(f);
	fseek(f, here, SEEK_SET);
	return mk_int64((int64_t)n);
}

void builtin_file_init(void)
{
	defprim("PROBE-FILE", p_probe_file, 1, 1);
	defprim("WRITE-BYTE", p_write_byte, 2, 2);
	defprim("READ-BYTE", p_read_byte, 1, 3);
	defprim("READ-LINE", p_read_line, 1, 3);
	defprim("%READ-SEQUENCE", p_read_sequence, 4, 4);
	defprim("%WRITE-SEQUENCE", p_write_sequence, 4, 4);
	defprim("FILE-POSITION", p_file_position, 1, 2);
	defprim("FILE-LENGTH", p_file_length, 1, 1);
}
