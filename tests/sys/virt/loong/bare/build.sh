#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
# build.sh DIR: the bare-metal programs of this folder as ELF64 files in DIR.
# LLVM_MC and LD_LLD name the tools (LLVM 19 or later: the LSX, LASX and LSPW instructions)
set -e
here=$(cd "$(dirname "$0")" && pwd)
out=${1:?build.sh DIR}
mc=${LLVM_MC:-llvm-mc}
ld=${LD_LLD:-ld.lld}
mkdir -p "$out"
for s in "$here"/*.s; do
    n=$(basename "$s" .s)
    "$mc" --triple=loongarch64 --mattr=+d,+lsx,+lasx,+lbt,+lvz -I "$here" -filetype=obj -o "$out/$n.o" "$s"
    "$ld" -m elf64loongarch --no-relax -T "$here/link.ld" -o "$out/$n.elf" "$out/$n.o"
    rm "$out/$n.o"
done
