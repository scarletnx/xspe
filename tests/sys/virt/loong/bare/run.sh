#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
# run.sh DIR KIT: each program of DIR (build.sh) on QEMU's virt board and on KIT, the virt/loong kit; the two consoles
# must be the same. QEMU names the emulator, TIMEOUT the seconds that a run may take
qemu=${QEMU:-qemu-system-loongarch64}
dir=${1:?run.sh DIR KIT}
kit=${2:?run.sh DIR KIT}
bad=0
for e in "$dir"/*.elf; do
    n=$(basename "$e" .elf)
    dev=
    [ "$n" = virtio ] && dev="-device virtio-rng-pci,addr=2,disable-legacy=on"
    timeout "${TIMEOUT:-60}" "$qemu" -M virt -m 1G -nic none -display none -monitor none -serial stdio $dev -kernel "$e" \
        < /dev/null > "$dir/$n.qemu" 2> "$dir/$n.qemu.err" || echo "$n: qemu ended with $?"
    timeout "${TIMEOUT:-60}" "$kit" "$e" < /dev/null > "$dir/$n.out" 2> "$dir/$n.kit.err" || echo "$n: kit ended with $?"
    # the kit's own lines
    grep -v -e '^run: ' -e '^virt-loong: ' "$dir/$n.out" > "$dir/$n.kit"
    if diff "$dir/$n.qemu" "$dir/$n.kit" > "$dir/$n.diff"; then
        echo "$n: same, $(wc -l < "$dir/$n.qemu" | tr -d ' ') lines"
    else
        echo "$n: DIFFERENT"
        bad=1
    fi
done
exit $bad
