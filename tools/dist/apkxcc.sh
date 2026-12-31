#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
# apkxcc.sh - what an Android package holds for its xcc beside the programs themselves: xcc's C library and what xcc
# was made from (xcc.srcid, xcc.commit), in one folder, the Vulkan headers a kit is compiled with in another, and the
# names in each. In the other packages the last two lie
# beside xcc; an app's xcc lies where the system puts nothing but lib*.so, so the app copies this folder to its data
# (sdlmain.c, by the names) and gives it to its builds as --xcc-libc (tools/gui/build.c reads the two files there).
#
#   apkxcc.sh LIBC SRCID COMMIT INCLUDE OUT
#       LIBC the library's folder (its *.c), SRCID and COMMIT the two files, INCLUDE an include folder that has vulkan/
#       and vk_video/ (the NDK sysroot's), OUT the package's assets/xcc: OUT/libc/*, OUT/include/*/*.h, OUT/libc.txt,
#       OUT/include.txt
set -eu
if [ $# -ne 5 ]; then
	echo "usage: apkxcc.sh LIBC SRCID COMMIT INCLUDE OUT" >&2
	exit 2
fi
libc=$1 srcid=$2 commit=$3 include=$4 out=$5
for f in "$srcid" "$commit"; do
	[ -s "$f" ] || {
		echo "apkxcc.sh: no $f, or it is empty: the app would make its xcc again on every phone" >&2
		exit 1
	}
done
[ -s "$include/vulkan/vulkan.h" ] || {
	echo "apkxcc.sh: no $include/vulkan/vulkan.h: the app's kits could not draw with Vulkan" >&2
	exit 1
}
for d in vulkan vk_video; do
	mkdir -p "$out/include/$d"
	cp "$include/$d"/*.h "$out/include/$d/"
done
(cd "$out/include" && ls -- vulkan/*.h vk_video/*.h) >"$out/include.txt"
mkdir -p "$out/libc"
cp "$libc"/*.c "$out/libc/"
cp "$srcid" "$out/libc/xcc.srcid"
cp "$commit" "$out/libc/xcc.commit"
(cd "$out/libc" && ls -- *.c xcc.srcid xcc.commit) >"$out/libc.txt"
