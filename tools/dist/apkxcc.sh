#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
# apkxcc.sh - what an Android package holds for its xcc beside the programs themselves: xcc's C library and what xcc
# was made from (xcc.srcid, xcc.commit), in one folder, and the names in it. In the other packages the last two lie
# beside xcc; an app's xcc lies where the system puts nothing but lib*.so, so the app copies this folder to its data
# (sdlmain.c, by the names) and gives it to its builds as --xcc-libc (tools/gui/build.c reads the two files there).
#
#   apkxcc.sh LIBC SRCID COMMIT OUT    LIBC the library's folder (its *.c), SRCID and COMMIT the two files, OUT the
#                                      package's assets/xcc: OUT/libc/*, OUT/libc.txt
set -eu
if [ $# -ne 4 ]; then
	echo "usage: apkxcc.sh LIBC SRCID COMMIT OUT" >&2
	exit 2
fi
libc=$1 srcid=$2 commit=$3 out=$4
for f in "$srcid" "$commit"; do
	[ -s "$f" ] || {
		echo "apkxcc.sh: no $f, or it is empty: the app would make its xcc again on every phone" >&2
		exit 1
	}
done
mkdir -p "$out/libc"
cp "$libc"/*.c "$out/libc/"
cp "$srcid" "$out/libc/xcc.srcid"
cp "$commit" "$out/libc/xcc.commit"
(cd "$out/libc" && ls -- *.c xcc.srcid xcc.commit) >"$out/libc.txt"
