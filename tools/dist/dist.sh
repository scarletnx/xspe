#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
# dist.sh - the archive of the xmb GUI (tools/gui, "xmb") for one platform. .github/workflows/dist.yml
# runs it for each platform; a person can run it too. The archive holds, at its top and nothing else:
#
#   xcc       tools/xcc, the C compiler to the C bitcode, built for the platform (xcc.exe on Windows)
#   xspe      the xmb GUI (tools/gui's `xmb`, renamed): a program; xspe.apk on Android; xspe.app on iOS
#   src/      the source of the commit (git archive)
#   LICENSE   COPYING, GPL-3.0-or-later
#   README    how to start xspe, what xcc is for, where the source is
#
# usage: dist.sh [-t TARGET] [-o OUT] [-w WORK] [-j JOBS] [-r REV] [-x XCCDIR] [--system-deps]
#
#   -t TARGET      linux-x86_64 linux-arm64 macos-x86_64 macos-arm64 android-x86_64 android-arm64
#                  ios-x86_64 (the simulator) ios-arm64 windows-x86_64 windows-arm64; default: this machine's
#   -o OUT         the folder for the archive (./dist)
#   -w WORK        the work folder (a new one under TMPDIR, removed at the end)
#   -j JOBS        jobs for make and for the dependencies' builds (2)
#   -r REV         the commit (HEAD)
#   -x XCCDIR      keep the built xcc in XCCDIR, and use it again while its sources, compiler and flags are the
#                  same (XCCDIR/xcc.stamp holds them)
#   --system-deps  SDL 3 and FreeType from this machine's pkg-config, not the pinned sources (Linux and macOS,
#                  the target this machine's own)
#
# The pins are cpmfile.json's: sdl3, freetype, and for Android android-ndk, android-build-tools and
# android-platform. They go to the package cache (CPM_SOURCE_CACHE, else <source>/.cache/cpm), checked by SHA-512
# (tools/dist/fetch.cmake). It needs cmake, git, make, pkg-config, tar and a C compiler; zip for the zip archives;
# for Android also javac, java, keytool and unzip; for macOS and iOS Xcode.
#
# The environment: CC (the C compiler of a Linux or macOS target, cc), XCC_CFLAGS (xcc's optimisation, -O2),
# ANDROID_NDK, ANDROID_BUILD_TOOLS, ANDROID_JAR (else the pins, on a Linux x86-64 machine), DIST_KEYSTORE and
# DIST_KEYPASS (the APK's key; else a new key in WORK, with a warning), DIST_IOS_IDENTITY (codesign's identity
# for an iOS device; else an ad-hoc signature, with a warning).
#
# Refused, by name, with status 3: Windows (no SDL 3 and FreeType for Windows here yet), a Linux target of another CPU than
# this machine's, macOS and iOS targets off macOS.
set -eu

here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
target='' out=$PWD/dist work='' jobs=2 rev=HEAD xccdir='' sysdeps=0 keepwork=0

die() {
	echo "dist.sh: $*" >&2
	exit 1
}
usage() {
	sed -n '/^# usage:/,/^#   --system-deps/p' "$0" | sed 's/^# \{0,1\}//' >&2
	exit 2
}

while [ $# -gt 0 ]; do
	case $1 in
	-t) target=${2:?}; shift 2 ;;
	-o) out=${2:?}; shift 2 ;;
	-w) work=${2:?}; keepwork=1; shift 2 ;;
	-j) jobs=${2:?}; shift 2 ;;
	-r) rev=${2:?}; shift 2 ;;
	-x) xccdir=${2:?}; shift 2 ;;
	--system-deps) sysdeps=1; shift ;;
	-h | --help) usage ;;
	*) echo "dist.sh: $1: not an option" >&2; usage ;;
	esac
done

# ---- the target ----

host_os=$(uname -s)
case $(uname -m) in
x86_64 | amd64) host_arch=x86_64 ;;
aarch64 | arm64) host_arch=arm64 ;;
*) host_arch=$(uname -m) ;;
esac
case $host_os in
Linux) host=linux-$host_arch ;;
Darwin) host=macos-$host_arch ;;
*) host=unknown-$host_arch ;;
esac
[ -n "$target" ] || target=$host
os=${target%-*} arch=${target#*-}
case $os-$arch in
linux-x86_64 | linux-arm64 | macos-x86_64 | macos-arm64 | android-x86_64 | android-arm64 | ios-x86_64 | ios-arm64 | \
	windows-x86_64 | windows-arm64) ;;
*) die "$target: not a target (dist.sh -h)" ;;
esac

refuse() {
	echo "dist.sh: $target: refused: $*" >&2
	exit 3
}
case $os in
windows)
	refuse "no Windows archive yet: tools/gui builds for Windows (make win, proc.c), but dist.sh does not build" \
		"SDL 3 and FreeType for Windows, which xmb needs. No archive is made."
	;;
linux)
	[ "$host_os" = Linux ] || refuse "a Linux archive is built on Linux (this machine is $host_os)"
	[ "$arch" = "$host_arch" ] || refuse "a Linux archive for $arch is built on an $arch machine (this one is $host_arch):" \
		"SDL 3's build needs the X11 and Wayland headers of the target, which dist.sh does not cross-build"
	;;
macos | ios)
	[ "$host_os" = Darwin ] || refuse "the $os archive is built on macOS, with Xcode (this machine is $host_os)"
	;;
esac
if [ $sysdeps = 1 ] && [ "$target" != "$host" ]; then
	die "--system-deps: only for this machine's own target ($host), not $target"
fi

# ---- the work folder ----

mkdir -p "$out"
out=$(cd "$out" && pwd)
if [ -z "$work" ]; then
	work=$(mktemp -d "${TMPDIR:-/tmp}/xspe-dist.XXXXXX")
fi
mkdir -p "$work"
work=$(cd "$work" && pwd)
[ $keepwork = 1 ] || trap 'rm -rf "$work"' EXIT
cache=${CPM_SOURCE_CACHE:-$root/.cache/cpm}

fetch() { # fetch KEY -> the path of the pinned file
	cmake -DJSON="$root/cpmfile.json" -DKEY="$1" -DCACHE="$cache" -P "$here/fetch.cmake"
}
pinned() { # pinned KEY FIELD -> the field of cpmfile.json's entry
	cmake -DJSON="$root/cpmfile.json" -DKEY="$1" -DFIELD="$2" -P "$here/pin.cmake"
}

full=$(git -C "$root" rev-parse --verify "$rev^{commit}") || die "$rev: not a commit"
short=$(printf %.12s "$full")
echo "dist.sh: $target, commit $full"

# the commit's tree, twice: one to build in, one for src/
git -C "$root" archive --format=tar "$full" >"$work/src.tar"
tree=$work/tree
stage=$work/stage
rm -rf "$tree" "$stage"
mkdir -p "$tree" "$stage/src"
tar -xf "$work/src.tar" -C "$tree"
tar -xf "$work/src.tar" -C "$stage/src"
rm -f "$work/src.tar"

# ---- the toolchain of the target ----

gen=''
if command -v ninja >/dev/null 2>&1; then gen='-G Ninja'; fi
cmake_args=''
# Android: API 28, the first whose bionic has glob and globfree (tools/gui/cmk.c; glob.h of NDK r30 [NDK-R30])
min_ios=15.0 min_macos=11.0 api=28
case $os in
linux)
	cc=${CC:-cc}
	;;
macos)
	cc="${CC:-cc} -arch $arch -mmacosx-version-min=$min_macos"
	cmake_args="-DCMAKE_OSX_ARCHITECTURES=$arch -DCMAKE_OSX_DEPLOYMENT_TARGET=$min_macos"
	;;
ios)
	if [ "$arch" = arm64 ]; then
		sdk=iphoneos plat=iPhoneOS
		cc="xcrun -sdk $sdk clang -arch arm64 -miphoneos-version-min=$min_ios"
	else
		sdk=iphonesimulator plat=iPhoneSimulator
		cc="xcrun -sdk $sdk clang -arch x86_64 -mios-simulator-version-min=$min_ios"
	fi
	cmake_args="-DCMAKE_SYSTEM_NAME=iOS -DCMAKE_OSX_SYSROOT=$sdk -DCMAKE_OSX_ARCHITECTURES=$arch"
	cmake_args="$cmake_args -DCMAKE_OSX_DEPLOYMENT_TARGET=$min_ios"
	;;
android)
	if [ "$arch" = arm64 ]; then abi=arm64-v8a triple=aarch64-linux-android; else abi=x86_64 triple=x86_64-linux-android; fi
	unpack() { # unpack KEY DIR -> DIR/<the zip's top folder>
		if [ ! -f "$2/.done" ]; then
			rm -rf "$2"
			mkdir -p "$2"
			unzip -q "$(fetch "$1")" -d "$2"
			touch "$2/.done"
		fi
		for d in "$2"/*/; do printf '%s\n' "${d%/}"; break; done
	}
	if [ -z "${ANDROID_NDK:-}" ] || [ -z "${ANDROID_BUILD_TOOLS:-}" ] || [ -z "${ANDROID_JAR:-}" ]; then
		[ "$host" = linux-x86_64 ] || die "android: the pinned NDK and SDK parts are Linux x86-64's; set ANDROID_NDK," \
			"ANDROID_BUILD_TOOLS and ANDROID_JAR on this machine ($host)"
	fi
	if [ -z "${ANDROID_NDK:-}" ]; then
		ANDROID_NDK=$(unpack android-ndk "$cache/android/ndk-$(pinned android-ndk version)")
	fi
	if [ -z "${ANDROID_BUILD_TOOLS:-}" ]; then
		ANDROID_BUILD_TOOLS=$(unpack android-build-tools "$cache/android/build-tools-$(pinned android-build-tools version)")
	fi
	if [ -z "${ANDROID_JAR:-}" ]; then
		ANDROID_JAR=$(unpack android-platform "$cache/android/platform-$(pinned android-platform version)")/android.jar
	fi
	ndkbin=$(ls -d "$ANDROID_NDK"/toolchains/llvm/prebuilt/*/bin | head -n 1)
	[ -x "$ndkbin/clang" ] || die "android: no clang in $ANDROID_NDK/toolchains/llvm/prebuilt/*/bin"
	cc="$ndkbin/clang --target=$triple$api -fPIC"
	cmake_args="-DCMAKE_TOOLCHAIN_FILE=$ANDROID_NDK/build/cmake/android.toolchain.cmake -DANDROID_ABI=$abi"
	cmake_args="$cmake_args -DANDROID_PLATFORM=android-$api"
	;;
esac

# ---- xcc ----

exe=''
xcc_srcs=$(sed -n 's/^set(xcc_srcs \(.*\))$/\1/p' "$tree/tools/xcc/CMakeLists.txt")
[ -n "$xcc_srcs" ] || die "tools/xcc/CMakeLists.txt: no set(xcc_srcs ...) line"
xcc_flags=${XCC_CFLAGS:--O2}
xcc_stamp=$work/xcc.stamp
{
	echo "target $target"
	echo "cc $cc $xcc_flags"
	$cc --version 2>/dev/null | head -n 1
	(cd "$tree/tools/xcc" && cmake -E sha256sum $xcc_srcs *.h)
} >"$xcc_stamp"
if [ -n "$xccdir" ] && [ -f "$xccdir/xcc$exe" ] && cmp -s "$xcc_stamp" "$xccdir/xcc.stamp"; then
	echo "dist.sh: xcc: the same sources, compiler and flags as $xccdir/xcc$exe: not built again"
	cp "$xccdir/xcc$exe" "$stage/xcc$exe"
else
	echo "dist.sh: xcc: $cc -std=c99 $xcc_flags"
	(cd "$tree/tools/xcc" && $cc -std=c99 $xcc_flags -o "$stage/xcc$exe" $xcc_srcs)
	if [ -n "$xccdir" ]; then
		mkdir -p "$xccdir"
		cp "$stage/xcc$exe" "$xccdir/xcc$exe"
		cp "$xcc_stamp" "$xccdir/xcc.stamp"
	fi
fi

# ---- SDL 3 and FreeType ----

deps=$work/deps
pkgc='pkg-config'
if [ $sysdeps = 1 ]; then
	pkg-config --exists sdl3 freetype2 || die "--system-deps: pkg-config has no sdl3 or no freetype2"
else
	sdl_shared=OFF sdl_static=ON
	if [ "$os" = android ]; then
		sdl_shared=ON sdl_static=OFF # SDLActivity loads libSDL3.so [SDL3-ANDROID]
	fi
	build_dep() { # build_dep KEY ARGS...
		key=$1
		shift
		tgz=$(fetch "$key")
		rm -rf "$work/$key"
		mkdir -p "$work/$key"
		tar -xf "$tgz" -C "$work/$key"
		srcdir=$(ls -d "$work/$key"/*/ | head -n 1)
		echo "dist.sh: $key: $(basename "$srcdir") for $target"
		# shellcheck disable=SC2086 # the lists are words
		cmake -S "$srcdir" -B "$work/$key/build" $gen -DCMAKE_BUILD_TYPE=Release -DCMAKE_INSTALL_PREFIX="$deps" \
			-DCMAKE_INSTALL_LIBDIR=lib -DCMAKE_POSITION_INDEPENDENT_CODE=ON $cmake_args "$@" >"$work/$key.log" 2>&1 ||
			{ tail -n 40 "$work/$key.log" >&2; die "$key: the configure failed"; }
		cmake --build "$work/$key/build" --parallel "$jobs" >>"$work/$key.log" 2>&1 ||
			{ tail -n 40 "$work/$key.log" >&2; die "$key: the build failed"; }
		cmake --install "$work/$key/build" >>"$work/$key.log" 2>&1 || die "$key: the install failed"
	}
	build_dep sdl3 -DSDL_SHARED=$sdl_shared -DSDL_STATIC=$sdl_static -DSDL_TEST_LIBRARY=OFF -DSDL_TESTS=OFF \
		-DSDL_EXAMPLES=OFF -DSDL_INSTALL_DOCS=OFF
	build_dep freetype -DBUILD_SHARED_LIBS=OFF -DFT_DISABLE_ZLIB=ON -DFT_DISABLE_BZIP2=ON -DFT_DISABLE_PNG=ON \
		-DFT_DISABLE_HARFBUZZ=ON -DFT_DISABLE_BROTLI=ON -DFT_DISABLE_HVF=ON
	# only the pinned builds: not the machine's own .pc files (and so no fontconfig: ftext.c's list of paths)
	PKG_CONFIG_LIBDIR=$deps/lib/pkgconfig
	export PKG_CONFIG_LIBDIR
	unset PKG_CONFIG_PATH || :
	pkgc='pkg-config --static'
fi

# ---- the xmb GUI ----

gui=$tree/tools/gui
case $os in
linux | macos)
	echo "dist.sh: tools/gui: make xmb"
	make -C "$gui" -j"$jobs" CC="$cc" PKG_CONFIG="$pkgc" xmb
	cp "$gui/xmb" "$stage/xspe"
	;;
android | ios)
	# SDL owns the entry (sdlmain.c): xmb.c's main is renamed, the objects are the Makefile's own
	objs=$(make -s -C "$gui" -f Makefile -f "$here/objs.mk" dist-objs)
	cflags="$(make -s -C "$gui" -f Makefile -f "$here/objs.mk" dist-cflags) -Dmain=xspe_gui_main"
	echo "dist.sh: tools/gui: make $objs"
	# shellcheck disable=SC2086
	make -C "$gui" -j"$jobs" CC="$cc" CFLAGS="$cflags" PKG_CONFIG="$pkgc" $objs
	# shellcheck disable=SC2086
	$cc -std=c99 -O2 $($pkgc --cflags sdl3) -c "$here/sdlmain.c" -o "$gui/sdlmain.o"
	libs="$($pkgc --libs sdl3 freetype2) -lm"
	if [ "$os" = android ]; then
		# shellcheck disable=SC2086
		(cd "$gui" && $cc -shared -Wl,-soname,libmain.so -o libmain.so $objs sdlmain.o $libs)
	else
		# shellcheck disable=SC2086
		(cd "$gui" && $cc -o xspe $objs sdlmain.o $libs)
	fi
	;;
esac

# ---- the package of the platform ----

ver=$short
case $os in
android)
	# an APK: SDL's Java (org.libsdl.app, its activity the launcher's), libSDL3.so and libmain.so [SDL3-ANDROID]
	a=$work/apk
	rm -rf "$a"
	mkdir -p "$a/lib/$abi" "$a/classes"
	cp "$deps/lib/libSDL3.so" "$gui/libmain.so" "$a/lib/$abi/"
	"$ndkbin/llvm-strip" --strip-unneeded "$a/lib/$abi/libSDL3.so" "$a/lib/$abi/libmain.so"
	sdlsrc=$(ls -d "$work/sdl3"/*/ | head -n 1)
	javac -nowarn -source 1.8 -target 1.8 -bootclasspath "$ANDROID_JAR" -d "$a/classes" \
		"$sdlsrc"android-project/app/src/main/java/org/libsdl/app/*.java
	# shellcheck disable=SC2046
	"$ANDROID_BUILD_TOOLS/d8" --release --min-api $api --lib "$ANDROID_JAR" --output "$a" \
		$(find "$a/classes" -name '*.class')
	cat >"$a/AndroidManifest.xml" <<EOM
<?xml version="1.0" encoding="utf-8"?>
<manifest xmlns:android="http://schemas.android.com/apk/res/android" package="dev.xspe.gui"
    android:versionCode="1" android:versionName="$ver">
  <uses-sdk android:minSdkVersion="$api" android:targetSdkVersion="36"/>
  <uses-feature android:glEsVersion="0x00020000"/>
  <uses-feature android:name="android.hardware.touchscreen" android:required="false"/>
  <application android:label="xspe" android:extractNativeLibs="true" android:hardwareAccelerated="true">
    <activity android:name="org.libsdl.app.SDLActivity" android:exported="true" android:launchMode="singleInstance"
        android:alwaysRetainTaskState="true"
        android:configChanges="layoutDirection|locale|orientation|uiMode|screenLayout|screenSize|smallestScreenSize|keyboard|keyboardHidden|navigation">
      <intent-filter>
        <action android:name="android.intent.action.MAIN"/>
        <category android:name="android.intent.category.LAUNCHER"/>
      </intent-filter>
    </activity>
  </application>
</manifest>
EOM
	"$ANDROID_BUILD_TOOLS/aapt2" link --manifest "$a/AndroidManifest.xml" -I "$ANDROID_JAR" -o "$a/base.apk"
	(cd "$a" && zip -q -r base.apk classes.dex lib)
	"$ANDROID_BUILD_TOOLS/zipalign" -P 16 -f 4 "$a/base.apk" "$a/aligned.apk"
	if [ -n "${DIST_KEYSTORE:-}" ]; then
		ks=$DIST_KEYSTORE pass=${DIST_KEYPASS:?DIST_KEYSTORE needs DIST_KEYPASS}
	else
		echo "dist.sh: warning: no DIST_KEYSTORE: the APK is signed with a new key; it cannot update an install" \
			"of another build" >&2
		ks=$work/xspe.keystore pass=xspe-dist
		rm -f "$ks"
		keytool -genkeypair -keystore "$ks" -storepass "$pass" -keypass "$pass" -alias xspe -keyalg RSA \
			-keysize 2048 -validity 10000 -dname CN=xspe >/dev/null 2>&1
	fi
	"$ANDROID_BUILD_TOOLS/apksigner" sign --ks "$ks" --ks-pass "pass:$pass" --out "$stage/xspe.apk" "$a/aligned.apk"
	rm -f "$stage/xspe.apk.idsig"
	item=xspe.apk
	;;
ios)
	app=$stage/xspe.app
	mkdir -p "$app"
	cp "$gui/xspe" "$app/xspe"
	cat >"$app/Info.plist" <<EOP
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleExecutable</key><string>xspe</string>
  <key>CFBundleIdentifier</key><string>dev.xspe.gui</string>
  <key>CFBundleName</key><string>xspe</string>
  <key>CFBundleDisplayName</key><string>xspe</string>
  <key>CFBundlePackageType</key><string>APPL</string>
  <key>CFBundleShortVersionString</key><string>0.0.0</string>
  <key>CFBundleVersion</key><string>$ver</string>
  <key>CFBundleSupportedPlatforms</key><array><string>$plat</string></array>
  <key>DTPlatformName</key><string>$sdk</string>
  <key>MinimumOSVersion</key><string>$min_ios</string>
  <key>LSRequiresIPhoneOS</key><true/>
  <key>UIDeviceFamily</key><array><integer>1</integer><integer>2</integer></array>
  <key>UILaunchScreen</key><dict/>
  <key>UIRequiresFullScreen</key><true/>
</dict>
</plist>
EOP
	if [ -n "${DIST_IOS_IDENTITY:-}" ]; then
		codesign --force --sign "$DIST_IOS_IDENTITY" "$app"
	else
		if [ "$arch" = arm64 ]; then
			echo "dist.sh: warning: no DIST_IOS_IDENTITY: xspe.app has an ad-hoc signature;" \
				"an iPhone or iPad does not install it" >&2
		fi
		codesign --force --sign - "$app"
	fi
	item=xspe.app
	;;
*)
	item=xspe
	;;
esac

# ---- LICENSE, README, the archive ----

cp "$tree/COPYING" "$stage/LICENSE"
case $os in
linux | macos)
	start="Start it from this folder:

    ./xspe --src src

--src names the source tree, from which xspe makes a kit (an emulator for one
console). xspe makes a kit with a C compiler: cc on the PATH, or the one that
CC names. xcc cannot make a kit yet (\"xcc\", below)."
	if [ "$os" = macos ]; then
		start="$start

macOS keeps files from the Internet in quarantine. If macOS refuses to open
xspe or xcc, remove the quarantine first:

    xattr -d com.apple.quarantine xspe xcc"
	fi
	;;
android)
	start="xspe.apk is the app. Install it with adb (or open the file on the phone):

    adb install xspe.apk

The app shows the consoles, the games and the messages. It cannot make a kit
(an emulator for one console) on the phone: that needs a C compiler and the
source tree, which an app does not have. Make a kit on a computer.

xcc is a program for a terminal on the phone (adb shell, or a terminal app)."
	;;
ios)
	if [ "$arch" = x86_64 ]; then
		start="xspe.app is the app for the iOS simulator on an Intel Mac. Install it with:

    xcrun simctl install booted xspe.app
    xcrun simctl launch booted dev.xspe.gui"
	else
		start="xspe.app is the app for an iPhone or an iPad. It has an ad-hoc signature,
unless the build was given an identity: sign it with your own identity
before you install it (Xcode, or codesign and a provisioning profile)."
	fi
	start="$start

The app shows the consoles, the games and the messages. It cannot make a kit
(an emulator for one console) on iOS: that needs a C compiler and the source
tree, which an app does not have. Make a kit on a computer.

xcc is a command-line program built for iOS. iOS does not run such programs
on a device; on the simulator, run it with xcrun simctl spawn."
	;;
esac
cat >"$stage/README" <<EOR
xspe $short for $target

xspe is a meta-recompiler: it makes emulators ("kits") from descriptions of
consoles. This archive holds:

  xspe     the window of xspe (xmb, tools/gui)
  xcc      a C compiler (tools/xcc)
  src/     the source code of this build
  LICENSE  the licence: GPL-3.0-or-later

Starting xspe
-------------

$start

xcc
---

xcc compiles C to the C bitcode of xspe (src/isa/cbc), not to machine code
for this computer. Its programs run on the kit of the machine "cbc":

    ./xcc --exe hello.cbc hello.c src/tools/xcc/libc/*.c

The C library of xcc is in src/tools/xcc/libc. xcc with no arguments, and
src/tools/xcc/README.md, tell more. xcc cannot yet replace the C compiler that
makes a kit.

The source
----------

src/ is the source of commit $full,
from https://github.com/scarletnx/xspe. LICENSE (GPL-3.0-or-later) gives the
terms. Each part of src/ names its own licence and source.
EOR

cd "$stage"
items="xcc$exe $item src LICENSE README"
name=xspe-$short-$target
case $os in
android | ios | windows)
	rm -f "$out/$name.zip"
	# shellcheck disable=SC2086
	zip -q -r -y "$out/$name.zip" $items
	echo "dist.sh: $out/$name.zip"
	;;
*)
	# shellcheck disable=SC2086
	tar -cf - $items | gzip -9 >"$out/$name.tar.gz"
	echo "dist.sh: $out/$name.tar.gz"
	;;
esac
