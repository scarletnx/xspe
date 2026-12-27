#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
# Stage the Windows C SDK from llvm-mingw. The destination must be new.
set -eu
prefix=${1:?llvm-mingw prefix}
root=$prefix/${2:?target triple}
sdk=${3:?SDK destination}

require() {
	if [ ! -f "$1" ] || [ ! -s "$1" ]; then
		echo "win-sdk: missing or empty required file: $1" >&2
		exit 1
	fi
}

for header in _mingw.h stdio.h windows.h winsock2.h d3d12.h dxgi.h; do
	require "$root/include/$header"
done
require "$prefix/LICENSE.TXT"
require "$root/share/mingw32/COPYING.MinGW-w64-runtime.txt"

# cmake/kit.cmake, cmake/win32plat.cmake and tests/xcc/kit_a2600_win64.cmake.
# Older XInput variants vary by architecture. Keep all those the target provides.
set --
for name in advapi32 avrt bcrypt d3d12 dxgi dxguid gdi32 hid iphlpapi kernel32 ksuser mmdevapi \
	ole32 setupapi shell32 shlwapi ucrt user32 uuid winmm ws2_32 xinput; do
	require "$root/lib/lib$name.a"
	set -- "$@" "$root/lib/lib$name.a"
done
mkdir "$sdk"
mkdir "$sdk/include" "$sdk/lib" "$sdk/licenses"
cp -L "$@" "$sdk/lib/"
for lib in "$root"/lib/libxinput?*.a; do
	if [ -f "$lib" ]; then
		cp -L "$lib" "$sdk/lib/"
	fi
done
cp -L "$prefix/LICENSE.TXT" "$root"/share/mingw32/COPYING* "$sdk/licenses/"

# Each target's include points outside its sysroot. Materialize nested links too:
# dist.sh uses zip -y, which would otherwise preserve links into the build tree.
set --
for entry in "$root"/include/*; do
	case ${entry##*/} in
	c++ | mach-o | *.modulemap) continue ;;
	esac
	set -- "$@" "$entry"
done
cp -RL "$@" "$sdk/include/"
