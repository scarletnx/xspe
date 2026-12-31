#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
# apk.sh - an APK around one NativeActivity library (docs/android.md, "App"): its manifest, packed with aapt2,
# aligned and signed with a key of the OUT folder's own, made the first time. A kit built with
# XSPE_PLATFORM=android and XSPE_ANDROID_ROOTED=OFF is such a library (lib<kit>.so); so is the raw present's
# (tests/isa/adreno/bringup/presentapk.sh).
#
#   apk.sh LIB NAME OUT    LIB the library (lib<x>.so, arm64-v8a), NAME the app's short name (its package
#                          dev.xspe.NAME and its label), OUT the folder the APK goes to (OUT/NAME.apk)
#
# ANDROID_SDK (~/Android/Sdk: build-tools and platforms, the newest of each), JAVA_HOME (/opt/android-studio/jbr:
# apksigner and keytool are Java). On the phone:
#   adb install -r OUT/NAME.apk
#   adb shell am start -n dev.xspe.NAME/android.app.NativeActivity --es args '...'
#   adb shell cat /sdcard/Android/data/dev.xspe.NAME/files/kit.log
set -eu
if [ $# -ne 3 ]; then
	echo "usage: apk.sh LIB NAME OUT" >&2
	exit 2
fi
lib=$1 name=$2 out=$3
case $lib in
*/lib*.so | lib*.so) ;;
*)
	echo "apk.sh: LIB $lib: a lib<name>.so" >&2
	exit 2
	;;
esac
[ -f "$lib" ] || {
	echo "apk.sh: no $lib" >&2
	exit 1
}
case $name in
*[!a-z0-9_]* | "" | [0-9_]*)
	echo "apk.sh: NAME $name: lower-case letters, digits and _, a letter first (it is a package's last part)" >&2
	exit 2
	;;
esac
sdk=${ANDROID_SDK:-$HOME/Android/Sdk}
bt=$(ls -d "$sdk"/build-tools/* | sort -V | tail -1)
jar=$(ls -d "$sdk"/platforms/android-*/android.jar | sort -V | tail -1)
export JAVA_HOME=${JAVA_HOME:-/opt/android-studio/jbr}
export PATH="$JAVA_HOME/bin:$PATH"
libname=$(basename "$lib" .so)
libname=${libname#lib}
w=$out/$name.apkdir
mkdir -p "$w/lib/arm64-v8a"
cp "$lib" "$w/lib/arm64-v8a/"

cat >"$w/AndroidManifest.xml" <<EOM
<?xml version="1.0" encoding="utf-8"?>
<manifest xmlns:android="http://schemas.android.com/apk/res/android" package="dev.xspe.$name"
    android:versionCode="1" android:versionName="1">
  <uses-sdk android:minSdkVersion="33" android:targetSdkVersion="35"/>
  <application android:label="$name" android:hasCode="false" android:debuggable="true"
      android:theme="@android:style/Theme.NoTitleBar.Fullscreen"
      android:extractNativeLibs="true" android:enableOnBackInvokedCallback="false">
    <activity android:name="android.app.NativeActivity" android:exported="true"
        android:screenOrientation="unspecified"
        android:theme="@android:style/Theme.NoTitleBar.Fullscreen"
        android:configChanges="layoutDirection|locale|orientation|uiMode|screenLayout|screenSize|smallestScreenSize|keyboard|keyboardHidden|navigation|density|fontScale">
      <meta-data android:name="android.app.lib_name" android:value="$libname"/>
      <intent-filter>
        <action android:name="android.intent.action.MAIN"/>
        <category android:name="android.intent.category.LAUNCHER"/>
      </intent-filter>
    </activity>
  </application>
</manifest>
EOM

rm -f "$w/base.apk" "$w/aligned.apk"
"$bt/aapt2" link --manifest "$w/AndroidManifest.xml" -I "$jar" -o "$w/base.apk"
(cd "$w" && zip -q -r base.apk lib)
"$bt/zipalign" -P 16 -f 4 "$w/base.apk" "$w/aligned.apk"
if [ ! -f "$out/xspe.keystore" ]; then
	keytool -genkeypair -keystore "$out/xspe.keystore" -storepass xspe-test -keypass xspe-test \
		-alias xspe -keyalg RSA -keysize 2048 -validity 10000 -dname CN=xspe >/dev/null 2>&1
fi
"$bt/apksigner" sign --ks "$out/xspe.keystore" --ks-pass pass:xspe-test --ks-key-alias xspe \
	--out "$out/$name.apk" "$w/aligned.apk"
echo "apk.sh: $out/$name.apk (dev.xspe.$name, library $libname)"
