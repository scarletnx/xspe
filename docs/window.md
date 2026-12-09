# The window

The abstract window state (src/lib/window.lisp, tools/ctil/resolute/window) is what a run knows of its window(s):
their size in logical units and in pixels, scale and DPI, mode (windowed, full screen, borderless), focus,
minimised, close asked, refresh rate, present mode, cursor hidden or captured, and the events that changed them,
each with its stamp. One back end writes it, chosen when the build is configured (`XSPE_WINDOW_HOST`); the
description and the device layers read it in place. As with the audio and the HID state, the build pays and the
run does not: no back end table, no indirection, only the chosen back end's file compiled in.

## The state

`struct ctil_window_state` (window.h) is a structure of arrays. Each per-window field is an array of `CTIL_WIN_N`
(flags, mode, size, pixels, scale, DPI, refresh, present, resizes, the close/resize/focus stamps, the wants, the
title), so one field of all the windows sits together. `CTIL_WIN_N` is 1 unless the build multiplexes a machine's
screens (below). With 1, `CTIL_WIN_I(w)` folds every index to the constant 0, so the multiplexer leaves no index
and no loop in the code.

- **Events**: the back end calls `win_note(w, kind, arg, ns)`. win_note applies the transition (window.c) and,
  when the event changed something, writes a ring entry: `kind | w << 8`, the argument, the stamp. A ConfigureNotify
  for a move, a repeated close, or a focus that did not change writes nothing. `head` counts every entry. A reader
  keeps its own count, so readers never race each other. The run loop's reader (`window-events`, src/lib/window.lisp)
  counts the entries it lost when it falls more than the ring's 64 entries behind. The close and resize stamps
  also stay in the state, so a lost entry loses no close.
- **Wants**: the run's requests (mode, present mode, cursor, fit to a logical size, title) are inline stores of a
  value plus a serial. The next pump applies them. A pump where nothing changed costs one compare.
- **Stamps** are the back end's monotonic nanoseconds (`host-win-now`). sdl3 uses SDL's own event timestamps. x11
  uses CLOCK_MONOTONIC at the pump that takes the event; X's timestamps are server milliseconds on another clock,
  and not every event carries one. A run that ends on a close says at `--log 1` how long after the close it stopped.
- **The vsync stamp** (`host-win-stamp` with `win-stamp-vsync`, `win-stamp-msc`): where the window system says
  when a shown picture reached the display, the back end records that vblank's time and count. x11_raw, x11_xcb
  and x11_xlib take them from Present's CompleteNotify (UST in microseconds on the server's CLOCK_MONOTONIC, made
  nanoseconds; MSC). It is separate from the event stamps, which stay the pump's CLOCK_MONOTONIC. It writes no
  ring entry (it changes every frame). Where RandR gives no refresh (Xvfb), the refresh is measured from the
  completions (vblanks over time since the window's first) and noted when it moves by more than 1%.
- **The reference** (src/lib/window.lisp) models two windows and the none back end's obedient window system. The
  eval and lowered tests (`window_state`, `lower_window_state`) share one transition script and one golden.

## Back ends

| `XSPE_WINDOW_HOST` | is | file | Vulkan | picture in memory |
|---|---|---|---|---|
| `sdl3` | SDL 3's window | winsdl.c | SDL_Vulkan_CreateSurface | streaming texture, locked |
| `x11_raw` | X11, the wire protocol spoken by us (no Xlib, no XCB) | winxraw.c, xraw.c | none (no WSI): exported dma-bufs, DRI3 + Present | MIT-SHM pixmaps shown by Present |
| `x11_xcb` | X11 via XCB | winx11.c | VK_KHR_xcb_surface | MIT-SHM pixmaps shown by Present (else CopyArea) |
| `x11_xlib` | X11 on Xlib's connection, XCB's paths | winxlib.c (winx11.c) | VK_KHR_xlib_surface | as x11_xcb |
| `win_raw` | Win32 on its own pump thread | winwin.c | VK_KHR_win32_surface | DIB section (not built yet) |
| `android_sc` | an Android app's window with a child ASurfaceControl (API 29+) | winand.c | VK_KHR_android_surface | the window's buffer, locked; scanout: 3 AHardwareBuffers |
| `android_ndk` | an Android app's ANativeWindow (API 21+) | winand.c | VK_KHR_android_surface | the window's buffer, locked |
| `android_kms` | rooted Android: the display through atomic KMS (API 21+) | winkms.c | — | dumb buffers, also the scanout buffers |
| `android_fbdev` | rooted Android: the framebuffer (every level) | winkms.c | — | the framebuffer, two pages panned |
| `none` | no window system | window.c | — | the platform's direct display, or the screen's own buffer |
| `sdl` | alias: `sdl3` | | | |
| `x11` | alias: `x11_raw`, then `x11_xcb`, then `x11_xlib` | | | |
| `win` | alias: `win_raw` | | | |
| `android` | alias: `android_sc`, `android_ndk` (app); `android_kms`, `android_fbdev` (rooted), by API level | | | |

The rows are `xspe_host_option`'s (cmake/switch.cmake). An alias resolves at configure time to the first
candidate that builds and whose library pkg-config finds, and configure prints the result
(`XSPE_WINDOW_HOST=x11 resolves to x11_xcb`). A concrete name can always be given. A host that cannot build here
is refused, never swapped. The default is sdl where SDL 3 is found, otherwise win on Windows, otherwise x11,
otherwise none. MS-DOS is always none. Metal needs sdl, because its layer is SDL's view.

x11_raw is preferred, then XCB, then Xlib:
- x11_raw allocates nothing per event or reply (XCB mallocs each), keeps every request in our own ring with no
  lock (XCB takes a mutex a call), and never waits inside a library: each wait is one of ours, named below. Its
  extension facts can be baked at build time (below), and the code of an absent extension is not compiled.
- XCB's requests are sent without waiting for their replies, and the replies are taken when wanted (cookies);
  `xcb_poll_for_event` hands over the buffer it read the event into. Each event is still a malloc.
- Xlib's XNextEvent copies every event into the caller's XEvent and keeps its own queue beside the connection's.
  So x11_xlib takes Xlib's connection (XOpenDisplay), the XCB connection under it (XGetXCBConnection), and gives
  the event queue to XCB (XSetEventQueueOwner(XCBOwnsEventQueue)): every path is x11_xcb's (winxlib.c is
  winx11.c with CTIL_WINDOW_X11_XLIB), and Vulkan's surface is VK_KHR_xlib_surface. It is there for a program
  that must hold a Display.

The input back ends follow the window: x11_raw's input reads x11_raw's connection, XCB's input (x11_xinput,
x11_core) the XCB connection of x11_xcb or x11_xlib. Configure refuses the other pairs (docs/hid.md).

## Present paths, copies and latency

| path | CPU copies | GPU/server copies | waits |
|---|---|---|---|
| Vulkan, any windowed host | 0 | 2: the presenter's blit into its show image, then the show thread's copy into the swapchain image | the present mode's: FIFO a vblank, MAILBOX none, IMMEDIATE none |
| sdl3, picture | 0: the stores go into the locked texture | 1: the texture's upload (SDL or the driver), plus the scaling draw | SDL_RenderPresent with vsync: a vblank |
| x11_raw, x11_xcb, x11_xlib, picture, Present | 0: the stores go into the SHM segment | 1: Present's copy at the vblank (the server's; a flip where it can), +1 for RENDER's Composite into a window-sized pixmap when scaled (+1 with a compositor) | none at the show; at the next begin, only when both segments are still held (no IdleNotify yet: the display's pace) |
| x11_raw, x11_xcb, picture, no Present | 0 | 1: CopyArea, or Composite when scaled | at the next begin, only when both segments are in flight (GetInputFocus's reply) |
| x11_raw, Vulkan (DRI3) | 0 | 0 past the frame's own: the GPU writes the exported image the server shows | the acquire sync file, before the PresentPixmap; a buffer's IdleNotify before it is written again |
| none, offscreen (`--headless`, `--shot`) | 0: the screen's own buffer | — | none |
| none, MS-DOS VBE | 0: the stores go into the LFB, or into an off-screen page flipped with 4F07 at vblank | — | the flip's vblank (planned) |

The Vulkan path's second copy (show image to swapchain) can go: render or blit straight into the acquired image.
That needs the presenter to acquire before the frame's last draw, which costs latency if the acquire blocks. It is
listed as a decision.

The sw rasterizer's flip stores each pixel through `host-scr-put`, an inline store into the back end's memory in
its pixel order (`CTIL_WIN_PIC`: B G R X for X11 and Win32 DIBs, R G B A for SDL). The swizzle happens at the
store, with no pass of its own and no picture of its own.

## Blocking points (the calls as a command ISA)

Each window-system call is kept separate, and whether it blocks is explicit, so a build-time scheduler can order
the calls later (docs/hostisa.md on branch cmdisa: a back end's calls as priced commands, in
`src/hostisa/window/<host>.lisp`).
The table lists every call that can wait and what it waits on. All other calls only issue.

| back end | call | waits on | when |
|---|---|---|---|
| all | `win_pump` | nothing (non-blocking drain) | each frame / poll |
| x11_raw | `xr_connect` | the socket's connect, the setup reply (a round trip) | the first `win_open` |
| x11_raw | the atoms (`xr_wait`) | one round trip; with the facts dynamic, the same one as the facts' first | the first `win_open` |
| x11_raw | `xr_query_facts` (dynamic only) | two round trips: the QueryExtensions, then the versions, RandR's modes, RENDER's formats, BIG-REQUESTS | the first `win_open` |
| x11_raw | `_NET_SUPPORTING_WM_CHECK` | its reply, only for a window opened full screen | `win_open` |
| x11_raw | `win_pic_begin` (`pic_wait`) | the IdleNotify of the older picture (or its GetInputFocus without Present), only when both are held | each picture: the display's pace |
| x11_raw | `pic_free` | a round trip before `shmdt` | a size change, a close |
| x11_raw | `xr_req` (`xr_room`) | POLLOUT, only when the 256 KiB ring is full and the server takes nothing | never in practice |
| x11_raw | `win_dmabuf_show` | the acquire sync file (poll), then the buffer's IdleNotify if it is still held | each GPU frame |
| x11_raw | `xr_flush`, `xr_read`, every request, `_NET_WM_STATE`'s GetProperty, RandR's resources on a change | nothing: issues, and completions taken by the pump | |
| x11_xcb, x11_xlib | `xcb_connect` / `XOpenDisplay`, the atoms, `_NET_SUPPORTING_WM_CHECK`, Render's formats (dynamic only), XCB's own QueryExtension the first time each extension's request is made | round trips | the first `win_open` |
| x11_xcb, x11_xlib | RandR `get_screen_resources_current` | a round trip | open (dynamic only), and on RRScreenChangeNotify |
| x11_xcb, x11_xlib | `read_state` (`_NET_WM_STATE`) | a round trip | a PropertyNotify of that atom |
| x11_xcb, x11_xlib | `win_pic_begin` | the older show's IdleNotify (Present) or GetInputFocus reply | only when both segments are held |
| x11_xcb, x11_xlib | `pic_free` | a round trip before `shmdt` | a size change, a close |
| android_* | see [docs/android.md](android.md#blocking-points) | the transaction's OnComplete (android_sc), a free buffer (android_ndk's lock), a pending flip (android_kms), the vblank (android_fbdev's pan) | per show |
| sdl3 | `SDL_RenderPresent` with vsync | the vblank | each picture shown |
| sdl3 | SDL's own Win32 move/size loop | the user's drag (DefWindowProc's modal loop) | on Windows only |
| Vulkan | `vkAcquireNextImageKHR`, `vkQueuePresentKHR` | the present mode | the show thread, not the run's |
| win_raw (planned) | none on the run's thread: the window and its message loop run on a pump thread (GetMessage), so DefWindowProc's modal move/size loop (WM_ENTERSIZEMOVE) blocks only that thread | | |

**x11_raw as a command ISA.** Every request is an issue: `xr_req` encodes it into the ring and returns at once, and
`X.seq` is the 32-bit sequence number its answer will carry. A request with a reply also calls `xr_expect(kind,
arg)`, a row of the pending table. Every reply, event and error is a completion: `xr_read` parses it in place and
widens its 16-bit sequence against the last issued (fewer than 65536 requests are ever in flight). Replies and
errors find their row in order, with no search; events go to the window's handler, and device events go to the
input back end. `X.issued` and `X.completed` count both sides. The issues of a frame are: PresentPixmap (with its
target MSC), RENDER's SetPictureTransform + Composite when scaled, the wants' ConfigureWindow / SendEvent /
ChangeWindowAttributes / XFIXES Hide/ShowCursor / GrabPointer, the title's ChangeProperty, and one `xr_flush` (one
`sendmsg`). The completions of a frame are: CompleteNotify (the vsync stamp), IdleNotify (a segment free), the
window's events and the device events. The waits are the table's. The connection's fd
(`win_native(w, CTIL_WIN_NATIVE_FD)`, the fd + 1) lets the frame loop put it in its one `kevent` with its other
fds and the next deadline; x11_xcb and x11_xlib give theirs the same way.

The per-frame order (pump, wants, title, begin, stores, show) belongs to the callers: the screen resolute and
present.c. It is not fixed inside the back ends. Each step is its own entry point.

## Several screens: the multiplexer

A machine declares its screens in its machine.cmake (`XSPE_MACHINE_SCREENS`: 2 for nds and ctr).
`XSPE_WINDOW_MUX` defaults to on for these machines and off for the rest. When it is on with a window system,
`CTIL_WIN_N` is the screen count and the `window-mux` build switch is on. Each window has its own slot of the
state. They share the one non-blocking pump, and the ring tells their events apart by the window bits.
- **Closing either window ends the run**: `window-events` treats any window's close as the run's.
- **x11 placement**: x11 places a multiplexer's windows side by side, the second to the right of the first. A
  window manager may place them again.
- **Present targets**: each window gets its own target (a Vulkan surface and swapchain each, an SHM pair each, a
  texture each). The back ends and their tests already take two windows.
- **With mux off, or on none**: the screens are stitched into one picture as the machine lays them out, exactly as
  before.

Not done yet: the presenters' side. present.c and screen.c drive window 0 only. Also not done: a machine's
present split into per-screen targets, and the byte-identity tests (each window's image against its half of
today's stitched shot).

## The direct display (`none`)

On a platform without a window system, a picture in memory is the platform's own framebuffer, through the
`CTIL_WIN_DIRECT` hook: `win_direct_begin(w, width, height)` and `win_direct_show(w, width, height)`. The hook
takes a window index, so a firmware with several framebuffers can give one to each screen. With one framebuffer,
the screens are stitched into it in the machine's layout.

- **MS-DOS (planned)**: VESA VBE 2.0+, using int 10h 4F00/4F01/4F02 through the DOS loader.
  - The mode is chosen at start for the guest's size: 32 bpp if available, else 16 or 15 bpp, packed at the
    rasterizer's store.
  - The stores go into the linear framebuffer, or into an off-screen page that 4F07 flips at vblank.
  - VGA mode 13h is the fallback when there is no VBE.
- **UEFI GOP (not built)**: one more filler of the same hook: base, pitch, format, size, and an optional flip.
  Where the firmware exposes several GOP framebuffers, there is one per window; otherwise one, stitched.
- **Headless and `--shot`** use the screen's malloc'd buffer on every back end.

## x11_raw: the wire protocol of our own

xraw.c speaks the X11 protocol [XPROTO] on the socket. winxraw.c is the window on it, and hidxraw.c is the input.

- **The connection**: DISPLAY's `[host]:n[.s]`. With no host or `unix`, the Unix socket `/tmp/.X11-unix/Xn`;
  otherwise TCP to port 6000 + n, with TCP_NODELAY. The authority is the MIT-MAGIC-COOKIE-1 record of XAUTHORITY
  (or ~/.Xauthority) for the family and address: FamilyLocal with the host's name for a local connection,
  FamilyInternet with the address for TCP, and FamilyWild for any. The byte order is the host's, so every field
  after the setup is native.
- **Sending**: a 256 KiB ring, preallocated. A request is encoded in place (`xr_req`: opcode, data byte, length).
  `xr_flush` sends the unsent bytes in one non-blocking `sendmsg`, and what the socket does not take stays. fds
  (DRI3's dma-bufs) ride as SCM_RIGHTS with the first unsent byte.
- **Receiving**: a 256 KiB buffer that grows only once, for a reply larger than it. `xr_read` takes what the socket
  has, and dispatches every complete packet (32 bytes, or 32 + 4 x length for a reply or a GenericEvent) in place.
- **Extensions**: BIG-REQUESTS (enabled per connection), MIT-SHM, Present, RANDR, XFIXES (Hide/ShowCursor),
  XInputExtension (XI2's raw events, for the input), DRI3, RENDER (scaling).

**Pictures** are two MIT-SHM pixmaps a window. A picture of the window's size is shown by PresentPixmap. When the
sizes differ, it is first composited by RENDER (nearest) into a window-sized pixmap of its own, and that pixmap is
presented. The target MSC follows the present mode:
- FIFO: the vblank after the last target and after the last completed, so each picture gets its own;
- MAILBOX: 0, the next vblank, where a newer request replaces an older one;
- IMMEDIATE: PresentOptionAsync.

A segment is free again at the IdleNotify of the pixmap it was shown through. Without Present, the show is
CopyArea / Composite into the window, and a GetInputFocus reply is the free signal, as x11_xcb did before Present.

## Build-time X11 facts

With the window build model native (`XSPE_WINDOW_MODEL=native`, the default of `XSPE_BUILD_MODEL=native`;
docs/build-models.md), configure probes the target X server and the kit bakes what it
finds:
- **The target**: `XSPE_X11_DISPLAY`, else `DISPLAY`. With neither (a headless machine, CI) the tree's facts are
  dynamic, as with `XSPE_WINDOW_MODEL=dynamic`, and the configure says so; a server named that cannot be probed is an
  error.
- **The probe**: tools/x11probe, xraw.c's own code. It opens no window: it connects, asks and disconnects.
- **What is baked** (`<build>/gen/x11facts.h`):
  - each extension's presence, major opcode, first event, first error and agreed version;
  - the vendor and release;
  - the root visual and depth, and depth 24's pixmap format;
  - RandR's refresh;
  - RENDER's format of the root visual;
  - BIG-REQUESTS' maximum.
- **When it probes again**: when the display, the probe or xraw.c changes, or the file is deleted.

The C sees `KIT_MODEL_WINDOW_DYNAMIC` 0 (native) or 1 (dynamic). xfacts.h has one `struct xraw_facts` either way:
- **native**: a const struct initialised from the header. `XRAW_CAN(EXT)` is a constant, so the code of an absent
  extension is not compiled.
- **dynamic**: a variable filled at run time.

The ON/OFF paths share every field name, so the struct can move into the shared build-model mechanism.

| | native (`XSPE_WINDOW_MODEL=native`) | dynamic (`XSPE_WINDOW_MODEL=dynamic`: CI, a build for another machine) |
|---|---|---|
| x11_raw at start | the setup, the atoms: 1 round trip after the setup | the setup, then 2 (the atoms ride with the first) |
| the check | folded into the setup reply read anyway: the vendor, the release, the root visual and depth must be the probed ones, else the connection is refused and the message says how to rebuild. The version requests a connection needs anyway (XIQueryVersion, XFixesQueryVersion, BigReqEnable) are issued with the baked opcodes and never waited for. Their replies are compared when they come, and an error against a baked opcode refuses the connection too | every fact asked, every extension's code compiled and tested by its presence |
| x11_xcb, x11_xlib | RENDER's format and RandR's refresh baked: their two round trips at the first open are gone (XCB still sends its own QueryExtension) | as before |

An x11_raw_xi2 build against a probed server without XI 2.0 is refused at configure.

Measured on the tests' Xvfb (xorg-vfbserver 21.1.26): x11probe finds BIG-REQUESTS, MIT-SHM 1.2, Present 1.2, RANDR
1.6, XFIXES 6.0, XInputExtension 2.4 and RENDER 0.11, and no DRI3. RandR's refresh is 0 there (its mode has no dot
clock); the completions measure Xvfb's timer at 58 to 64 Hz.

## Vulkan on x11_raw

VK_KHR_xcb_surface and VK_KHR_xlib_surface take those libraries' connections, so x11_raw has no WSI surface
(`win_vk_surface` refuses and says so). The GPU host shows its own images instead, with no copy past the frame's
own:

1. **Export** (vulkan/vkdmabuf.c, [VK-DMABUF]): a B8G8R8A8 image with tiling DRM_FORMAT_MODIFIER and the modifier
   list {LINEAR}. Its memory is dedicated and exported as a dma-buf (VK_KHR_external_memory_fd,
   VK_EXT_external_memory_dma_buf, VK_EXT_image_drm_format_modifier). Plane 0's offset and pitch are asked of the
   driver.
2. **Import**: `win_dmabuf_import(w, i, fd, ...)` sends DRI3PixmapFromBuffers with the fd as SCM_RIGHTS (DRI3 1.2;
   PixmapFromBuffer for 1.0, linear only). The result is pixmap i of the window [DRI3PROTO].
3. **Show**: `win_dmabuf_show(w, i, acquire)` takes the frame submit's semaphore exported as a sync file, polls it,
   and sends PresentPixmap. The buffer is held until its IdleNotify (`win_dmabuf_idle`).

Status:
- **What ran**: the import is refused on Xvfb, which has no DRI3 (window_x11_raw_dmabuf).
- **What was only compiled**: the export, the import with DRI3 and the show. lavapipe here has neither
  VK_EXT_external_memory_dma_buf nor VK_EXT_image_drm_format_modifier, and Xvfb has no DRI3. The test runs the
  whole path, with a readback, wherever both exist.
- **Not wired**: the device layer (present.c) does not use it yet. Its show thread would call the X connection
  from a second thread, and xraw.c has no lock (a decision).

## Scanout buffers

`win_scanout_get(w, i, width, height, fourcc, &fd, &stride, &offset)` gives buffer i (0 to 2) of window w as a
dma-buf that the back end owns. `win_scanout_show(w, i, acquire_fence)` shows it once the acquire fence signals
and returns the previous buffer's release fence. These are for android_kms, the Android SurfaceControl, and i915. Every back end refuses them
for now. x11_raw allocates no buffers (it has no GBM), so on X11 the GPU host exports its own and imports them
(`win_dmabuf_import`, above). `win_dxgi_hwnd` (dx12) and `win_dmabuf_present` are declared and refused outside their back ends.
`win_metal_layer` works on sdl3 on Apple.

## Adding a back end

1. Add a row to `xspe_host_option(XSPE_WINDOW_HOST ...)` in cmake/switch.cmake. Set its availability
   (`XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_<name>`) from a library check, and add it to an alias's candidates if it
   has a generic name.
2. In cmake/window.cmake (`xspe_window_target`), add its file, its `CTIL_WINDOW_<NAME>` and family define, and its
   libraries.
3. In the file, define what window.h's "back end's side" declares:
   - `win_now_ns`, `win_available`, `win_open`, `win_close`, `win_pump`;
   - `win_pic_begin` and `win_pic_show`, `win_native`;
   - `win_vk_extensions` and `win_vk_surface`;
   - the refused hooks.

   The pump must never wait. It calls `win_note_injected()` first, notes events through `win_note`, applies the
   wants once per serial, and gives the title once per title serial.
4. Add the back end to tests/window/tests.cmake's `window_backends`. backend.c runs it with 1 and 2 windows.

## Tests

- `window_state`, `lower_window_state`: the transitions, eval and lowered, one golden.
- `window_x11_raw_{1,2}`, `window_x11_xlib_{1,2}`: as x11_xcb's, below. x11_raw runs without Vulkan (no WSI); all
  three check Present's completions (the vsync stamp, the MSC rising by one a FIFO show) and the connection fd.
- `window_x11_{raw,xcb,xlib}_probe_1`: the same with the facts baked. tools/x11probe runs first on an Xvfb of
  its own; the run is on another, the same server binary. `window_x11_raw_probe_mismatch` bakes a wrong release
  and must be refused at connect, with the message.
- `window_hid_*`: the input back ends with their windows (docs/hid.md).
- `window_x11_raw_dmabuf`: Vulkan on x11_raw (above); compiled only here.
- `window_x11_xcb_{1,2}`:
  - runs on an Xvfb of its own (tests/window/xvfb.sh: the first free display from :90, a fresh cookie, TCP off,
    stopped after);
  - the pictures are read back with GetImage, unscaled and scaled 2x;
  - fit, full screen and back;
  - a Vulkan surface on lavapipe;
  - a close sent by another client (WM_DELETE_WINDOW), checked in the state and the ring.
- `window_sdl3_{1,2}`: the same on SDL's offscreen driver (no readback).
- `present_sdl3`, `present_swgpu`, `run_*`: the presenters and the run loop on the state.

Vulkan in these tests is lavapipe only (`VK_DRIVER_FILES`), never the desktop's GPU.

[XPROTO] [XCB] [ICCCM] [EWMH] [MIT-SHM] [RENDER] [RANDR] [PRESENT] [DRI3PROTO] [XI2PROTO] [XFIXES] [BIGREQ]
[XLIB-XCB] [VK-WSI] [VK-DMABUF] [SDL3] [XVFB]
