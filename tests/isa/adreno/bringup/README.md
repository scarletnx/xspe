# Bringing up a new Adreno: the tools

How the raw present writer (`src/isa/adreno/present.lisp`) was found on the a830, and how the next GPU is brought up
the same way: Mesa's turnip as the reference, run on the phone, its command streams captured and decoded, then the
same stream sent by us. None of these is a ctest: each runs on a phone over adb.

| Tool | What it answers |
|---|---|
| `../ahbprobe.c` | what gralloc gives android_sc's buffers at each size: linear or UBWC, its stride and size, the handle's UBWC bit |
| `ubwcvk.c` | where the phone's own Vulkan driver puts a UBWC buffer's planes: it writes random bytes, reads them back, and counts the written bytes in each region `ubwc.lisp` computes |
| `tucap.c` | Mesa's turnip opened through its `HMI` symbol (no system loader): a buffer copied into an image and an image cleared, read back; with `FD_RD_DUMP=full` turnip writes its command streams as `.rd` files |
| `tucomp.c` with `tucomp.comp` | turnip's compute dispatch (a storage buffer, 3 I + 7 into word I), read back; with `FD_RD_DUMP=full` its stream and the shader's ir3: the CS state, the bindless descriptor, `CP_EXEC_CS` |
| `tudraw.c` with `tudraw.vert`, `tudraw.frag` | turnip's draw: a full-target quad, a colour per vertex times a 2x2 texture sampled nearest, into an RGBA8 target, read back at each quadrant and the texture as held; with `FD_RD_DUMP=enable,full` its stream (`CP_DRAW_INDX_OFFSET`, the draw's state groups, its bindless descriptors). On the 830 (09/12, Mesa 26.3.1) turnip samples a UBWC texture as 0 when it renders in sysmem (its default for a small target): `TU_DEBUG=sysmem,noubwc` and `gmem` pass, and Qualcomm's own driver passes, so the capture is taken with `TU_DEBUG=sysmem,noubwc`; `zblend` adds a D32 depth attachment (test LESS, writes) and alpha blending: the registers turnip writes for them |
| `tuhal.h` | what `tucap.c`, `tucomp.c` and `tudraw.c` share: turnip opened as the HAL module, the device and its queue, buffers |
| `kgslblit.c` | the C prototype of the writer: a stream sent through KGSL with no Vulkan driver, read back by the phone's Vulkan |
| `android-aarch64.cross` | meson's cross file for Mesa with the NDK (`@NDK_BIN@`: the NDK's `toolchains/llvm/prebuilt/linux-x86_64/bin`) |
| `../ahbcheck.c` with `../presentrun.lisp` | the writer itself on the phone ("The raw present" in `src/isa/adreno/README.md`) |
| `presentapk.sh` with `../presentwin.lisp` | the whole present in an app's window: the APK (NDK, aapt2, zipalign, apksigner with Android Studio's Java), the window's own three scanout buffers in the model's layout (or linear, or UBWC, asked), each frame copied after the display's release fence and shown with the copy's sync file |

## Turnip on the phone, and its streams

Mesa's pinned source (`cpmfile.json`, `mesa`) built for Android: turnip alone, KGSL, the Android stubs.

```sh
sed "s|@NDK_BIN@|$NDK/toolchains/llvm/prebuilt/linux-x86_64/bin|" android-aarch64.cross > /path/android.cross
meson setup /path/mesa-android $MESA --cross-file /path/android.cross -Dbuildtype=release -Dplatforms=android \
  -Dandroid-stub=true -Dandroid-libbacktrace=disabled -Dvulkan-drivers=freedreno -Dgallium-drivers= \
  -Dfreedreno-kmds=kgsl -Dllvm=disabled -Dopengl=false -Dgles1=disabled -Dgles2=disabled -Degl=disabled \
  -Dglx=disabled -Dgbm=disabled -Dzstd=disabled -Dexpat=disabled -Dvalgrind=disabled -Dlibunwind=disabled -Dperfetto=false
ninja -C /path/mesa-android
```

and Mesa's decoder on the PC (`-Dtools=freedreno` needs Lua 5.4 and libarchive):

```sh
meson setup /path/mesa-tools $MESA -Dbuildtype=release -Dtools=freedreno -Dplatforms= -Dvulkan-drivers=freedreno \
  -Dfreedreno-kmds=kgsl -Dgallium-drivers= -Dllvm=disabled -Dopengl=false -Dgles1=disabled -Dgles2=disabled \
  -Degl=disabled -Dglx=disabled -Dgbm=disabled -Dvalgrind=disabled -Dlibunwind=disabled -Dperfetto=false
ninja -C /path/mesa-tools src/freedreno/decode/cffdump
```

Then on the phone (libc++_shared.so from the NDK's sysroot beside turnip):

```sh
CC=$NDK/toolchains/llvm/prebuilt/linux-x86_64/bin/aarch64-linux-android30-clang
$CC -std=gnu23 -O2 tucap.c -ldl -o tucap
$CC -std=gnu23 -O2 tucomp.c -ldl -o tucomp
$NDK/shader-tools/linux-x86_64/glslc -o tucomp.spv tucomp.comp
$CC -std=gnu23 -O2 tudraw.c -ldl -o tudraw
$NDK/shader-tools/linux-x86_64/glslc -o tudraw.vert.spv tudraw.vert && $NDK/shader-tools/linux-x86_64/glslc -o tudraw.frag.spv tudraw.frag
adb push tucap tucomp tucomp.spv tudraw tudraw.vert.spv tudraw.frag.spv /path/mesa-android/src/freedreno/vulkan/libvulkan_freedreno.so libc++_shared.so /data/local/tmp/tu/
adb shell 'cd /data/local/tmp/tu && LD_LIBRARY_PATH=. FD_RD_DUMP=full FD_RD_DUMP_PATH=/data/local/tmp/tu ./tucap ./libvulkan_freedreno.so 256 64'
adb shell 'cd /data/local/tmp/tu && LD_LIBRARY_PATH=. FD_RD_DUMP=full FD_RD_DUMP_PATH=/data/local/tmp/tu/comp ./tucomp ./tucomp.spv ./libvulkan_freedreno.so 4'
adb shell 'cd /data/local/tmp/tu && LD_LIBRARY_PATH=. TU_DEBUG=sysmem,noubwc FD_RD_DUMP=enable,full FD_RD_DUMP_PATH=/data/local/tmp/tu/draw ./tudraw tudraw.vert.spv tudraw.frag.spv ./libvulkan_freedreno.so 64 64'
adb pull /data/local/tmp/tu/ .
/path/mesa-tools/src/freedreno/decode/cffdump --no-color tu/*.rd > decode.txt
```

The decode gives every packet with its dwords: the context's state, the caches' events and the 2D copy
(`CP_BLIT`). A new GPU's writer starts from its own decode; its host test compares our dwords with turnip's
(`tests/isa/adreno/present.lisp`).

## What the phones gave (09/12)

| Phone | GPU | gralloc, android_sc's usage | with `VENDOR_0` | the handle's UBWC bit (0x08000000) |
|---|---|---|---|---|
| POCO F8 Pro (SM8750, Android 16) | Adreno 830v2 | linear, stride x align(h, 32) | UBWC, `ubwc.lisp`'s layout at 11 sizes (1x1 linear) | no magic; the 3rd int |
| Poco M3 (SM6115, LineageOS, Android 17) | Adreno 610v1 | linear, stride x h | UBWC, `ubwc.lisp`'s layout at 11 sizes (1x1 linear) | the magic `gmsm`, then the flags (Mesa's u_gralloc reader) |
