# SPDX-License-Identifier: GPL-3.0-or-later
# ps3.sh - the PS3's package, which tools/dist/dist.sh reads for the target ps3-ppc64: the Lisp menu and a kit of each
# machine in PS3_KITS, in one title on the console's home menu (docs/ps3-host.md, "The program's folder"). It needs
# dist.sh's tree, work, stage, gen, jobs, cache, full, short and its functions; it leaves xspe.pkg, LICENSE and README in $stage.
#
# The environment: PS3_KITS ("gba ps1 n64"), PS3_CC and PS3_LLD (a clang with PowerPC and its ld.lld, clang and ld.lld),
# PS3DEV (an unpacked ps3dev, whose make_self and make_self_npdrm sign; else the pin, on a Linux x86-64 machine).
# shellcheck disable=SC2154
: "${PS3_KITS:=gba ps1 n64}" "${PS3_CC:=clang}" "${PS3_LLD:=ld.lld}"
for t in "$PS3_CC" "$PS3_LLD" python3 rsvg-convert; do
	command -v "$t" >/dev/null 2>&1 || die "$target: $t is not on the PATH"
done
if [ -z "${PS3DEV:-}" ]; then
	PS3DEV=$(unpack_tar ps3dev "$cache/ps3dev/ps3dev-$(pinned ps3dev version)")
fi
id=XSPE00000
ps3_menu="" ps3_launch="" ps3_files=""
for m in $PS3_KITS; do
	b=$work/ps3-$m menu=OFF goals=kit
	# the menu is a program of the first kit's build
	if [ -z "$ps3_menu" ]; then menu=ON goals="kit xspe_xmb_lisp xspe_ps3_launch"; fi
	echo "dist.sh: $target: the kit of $m, menu $menu"
	# shellcheck disable=SC2086
	cmake -S "$tree" -B "$b" $gen -DCMAKE_C_COMPILER="$PS3_CC" -DCMAKE_BUILD_TYPE=Release -DXSPE_PLATFORM=lv2 -DXSPE_KIT_CC=cc \
		-DXSPE_MACHINE="$m" -DXSPE_GPU=sw -DXSPE_ENABLE_TESTING=OFF -DXSPE_BUILD_XMB_LISP=$menu \
		-DXSPE_LLD="$(command -v "$PS3_LLD")" >"$b.log" 2>&1 || {
		tail -n 20 "$b.log" >&2
		die "$target: $m: the configure failed"
	}
	for g in $goals; do
		cmake --build "$b" --target "$g" -j "$jobs" >>"$b.log" 2>&1 || {
			grep -nE "error|undefined" "$b.log" | head -n 20 >&2
			tail -n 20 "$b.log" >&2
			die "$target: $m: $g: the build failed"
		}
	done
	kit=
	for k in "$b"/kit."$m".*.elf; do kit=$k; done
	[ -f "$kit" ] || die "$target: $m: the build left no kit.$m.*.elf"
	ps3_files="$ps3_files --file kit.$m.self=$kit"
	if [ -z "$ps3_menu" ]; then
		ps3_menu=$b/tools/gui/src/xspe_xmb_lisp.elf ps3_launch=$b/tools/gui/src/launch/launch.elf
	fi
done
printf '/dev_hdd0/game/%s/USRDIR/bar.self' "$id" >"$work/start.txt"
# the icon: the mascot on the ground of the other packages, 320 x 176
cat >"$work/icon.svg" <<EOI
<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" width="320" height="176">
<rect width="320" height="176" fill="#1b1b1f"/><image x="72" y="0" width="176" height="176" xlink:href="mascot.svg"/></svg>
EOI
cp "$tree/dist/mascot.svg" "$work/mascot.svg"
rsvg-convert -w 320 -h 176 -f png -o "$work/ICON0.PNG" "$work/icon.svg"
# shellcheck disable=SC2086
python3 "$tree/tools/lv2/lv2pack.py" pkg --id "$id" --title xspe --icon "$work/ICON0.PNG" --sign "$PS3DEV/bin" \
	--file bar.self="$ps3_menu" $ps3_files --file start.txt="$work/start.txt" "$ps3_launch" "$stage/xspe.pkg"
cp "$tree/COPYING" "$stage/LICENSE"
cat >"$stage/README" <<EOR
xspe $short for $target

xspe is a meta-recompiler: it makes emulators ("kits") from descriptions of
consoles. This archive holds:

  xspe.pkg  xspe for the PS3's home menu: the menu and the kits of $PS3_KITS
  LICENSE   the licence: GPL-3.0-or-later

Installing xspe
---------------

The console needs HEN or a custom firmware. Copy xspe.pkg to the top of a USB
stick with FAT32, or to /dev_hdd0/packages, and install it with the Package
Manager. HEN has to be enabled each time before xspe is started.

Using xspe
----------

xspe lists the games of the folders that its settings name. A game's end, or L3
and R3 held for a second, brings the menu back. The PS button's "Quit Game"
leaves xspe. Its settings are in xspe.conf, in /dev_hdd0/game/$id/USRDIR; what
each run said is there in the files that end in .log. A PS3 makes no kit: the
package has all that it runs.

The source
----------

This build was made from commit $full of
https://github.com/scarletnx/xspe. LICENSE (GPL-3.0-or-later) gives the terms.
$sources_note
EOR
