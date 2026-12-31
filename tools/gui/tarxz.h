/* SPDX-License-Identifier: GPL-3.0-or-later
   tarxz.h: pure-C99 XZ/LZMA2 decompression and POSIX ustar/pax/GNU-longname tar reader for cmk.c
   (`cmake -E tar tf` and `cmake -E tar xf`), so plan-set unpacking works with no external tar(1) or xz(1). */
#ifndef GUI_TARXZ_H
#define GUI_TARXZ_H

/* List (extract == 0) or unpack into the current directory (extract != 0) an XZ-compressed or plain tar archive.
   Returns 0 on success, 1 on native error (diagnostic printed to stderr), or 2 when the archive uses another
   compression format (gzip, bzip2, zstd, ...) and the caller may fall back to system tar(1). */
int tarxz_run(const char *path, int extract);

#endif
