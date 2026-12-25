#!/bin/bash
# build.sh: the comparison programs into ./exe. In an MSYS2 UCRT64 shell as it is; elsewhere CC=x86_64-w64-mingw32-clang
cd "$(dirname "$0")" || exit 1
CC=${CC:-gcc}; O="-O1 -g0 -w -nostartfiles"; S="-fno-builtin -fms-extensions -Wl,-e,start"; bad=0
mkdir -p exe
for c in *.c; do
  p=${c%.c}; [ $p = dll ] && continue
  $CC $O $S -o exe/$p.exe $c $(sed -n 's/^\/\/ LIBS: //p' $c) -lkernel32 || { echo "$p: not built"; bad=1; }
done
L="$CC $O -shared -Wl,-e,DllMain -x c"
$L dllstat.src -x none -o exe/dll-stat.dll -Wl,--out-implib,exe/libstat.a -lkernel32 &&
$L dlltwo.src -x none -o exe/dll-two.dll -Wl,--out-implib,exe/libtwo.a -lkernel32 &&
$L dllone.src -x none exe/libtwo.a -o exe/dll-one.dll -lkernel32 &&
$CC $O $S -o exe/dll.exe dll.c exe/libstat.a -lkernel32 || { echo "dll: not built"; bad=1; }
echo "$(ls exe/*.exe | wc -l) programs"; exit $bad
