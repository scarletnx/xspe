;;;; dev.lisp - unit tests for Wii U Espresso cores, memory map, Latte/Hollywood MMIO and Cafe OS HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(defparameter *fail* 0)
(defun chk (name got want)
  (when (/= got want)
    (setq *fail* (+ *fail* 1))
    (format t "FAIL ~A: got ~8,'0X want ~8,'0X~%" name got want)))

(defun run-dev-tests ()
  (wiiu-reset)
  ;; 1. Tri-core Espresso PIR/UPIR and default Core 1 selection
  (chk "core1-id" *core-id* 1)
  (chk "core0-pir" (aref (ppu-spr *core0*) +spr-pir+) 0)
  (chk "core1-pir" (aref (ppu-spr *core1*) +spr-pir+) 1)
  (chk "core2-pir" (aref (ppu-spr *core2*) +spr-pir+) 2)
  (chk "core2-upir" (aref (ppu-spr *core2*) +spr-upir+) 2)
  (chk "core1-hid2" (ppu-hid2 *core1*) #xE0000000)

  ;; 2. MEM1 virtual (F4000000h) and physical mirror (00000000h)
  (wiiu-write32 #xF4001000 #xDEADBEEF)
  (chk "mem1-phys-mirror" (wiiu-read32 #x00001000) #xDEADBEEF)
  (wiiu-write16 #x00001002 #xCAFE)
  (chk "mem1-virt-half" (wiiu-read32 #xF4001000) #xDEADCAFE)

  ;; 3. MEM0 mirror (08000000h <-> F8000000h) and Locked Cache (E0000000h <-> FFC00000h)
  (wiiu-write32 #x08000100 #x11223344)
  (chk "mem0-mirror" (wiiu-read32 #xF8000100) #x11223344)
  (wiiu-write32 #xE0000020 #x55667788)
  (chk "lc-mirror" (wiiu-read32 #xFFC00020) #x55667788)

  ;; 4. Hollywood / Latte MMIO: chip rev, version and IPC mailbox ping/reply
  (chk "hw-version" (wiiu-read32 #x0D800214) #x00000021)
  (chk "lt-chiprev" (wiiu-read32 #x0D8005A0) #xCAFE0021)
  (wiiu-write32 #x0D800410 #x00001234)  ; LT_IPC_PPCMSG1
  (wiiu-write32 #x0D800414 #x00000001)  ; LT_IPC_PPCCTRL1 X1 send
  (chk "ipc-reply-msg" (wiiu-read32 #x0D800418) #xCAFE1234)
  (chk "ipc-reply-ctrl" (logand (wiiu-read32 #x0D800414) #x06) #x06)
  (chk "ipc-intsr" (logand (wiiu-read32 #x0D800038) #x40000000) #x40000000)

  ;; 5. Latte display controller + TV pixel scan-out (RGBA8888 and RGB565)
  (wiiu-write32 #x0C206110 #xF4100000)  ; D1GRPH_PRIMARY_SURFACE_ADDRESS
  (wiiu-write32 #x0C206134 16)          ; D1GRPH_X_END
  (wiiu-write32 #x0C206138 8)           ; D1GRPH_Y_END
  (wiiu-write32 #x0C206120 16)          ; D1GRPH_PITCH
  (wiiu-write32 #x0C206104 +tv-fmt-rgba8888+)
  (wiiu-write32 #x0C206100 1)           ; D1GRPH_ENABLE
  (wiiu-write32 #xF4100000 #x123456FF)
  (chk "tv-rgba-px" (tv-pixel 0 0) #x123456)
  (wiiu-write32 #x0C206104 +tv-fmt-rgb565+)
  (wiiu-write16 #xF4100000 #xF800)      ; pure red
  (chk "tv-rgb565-px" (tv-pixel 0 0) #xFF0000)

  ;; 6. Cafe OS symbol lookup, HLE thunk installation & .dimport_* data import slots
  (let ((saddr stage-base))
    (let ((bytes '(79 83 71 101 116 67 111 114 101 73 100 0))) ; "OSGetCoreId\0"
      (let ((i 0))
        (dolist (b bytes)
          (mem-write 8 (+ saddr i) b)
          (setq i (+ i 1)))))
    (chk "lookup-coreid" (cafe-lookup-import saddr) +cafe-os-get-core-id+)
    (chk "thunk-base" +hle-thunk-base+ #x0F000000)
    (chk "thunk-sc" (wiiu-read32 (cafe-thunk-addr +cafe-os-get-core-id+)) #x44000002)
    (chk "thunk-blr" (wiiu-read32 (+ (cafe-thunk-addr +cafe-os-get-core-id+) 4)) #x4E800020)
    ;; Data import for known function-pointer export MEMAllocFromDefaultHeap
    (let ((dbytes '(77 69 77 65 108 108 111 99 70 114 111 109 68 101 102 97 117 108 116 72 101 97 112 0)))
      (let ((i 0))
        (dolist (b dbytes)
          (mem-write 8 (+ saddr 64 i) b)
          (setq i (+ i 1)))))
    (let* ((d1 (cafe-register-data-import (+ saddr 64)))
           (d2 (cafe-register-data-import (+ saddr 64))))
      (chk "dimport-dedup" d1 d2)
      (chk "dimport-fnptr" (wiiu-read32 d1) (cafe-thunk-addr +cafe-mem-alloc-default+)))
    ;; Data import for unknown data symbol resolves to zeroed RAM slot
    (let ((ubytes '(95 95 117 110 107 95 100 97 116 97 0))) ; "__unk_data\0"
      (let ((i 0))
        (dolist (b ubytes)
          (mem-write 8 (+ saddr 128 i) b)
          (setq i (+ i 1)))))
    (let ((du (cafe-register-data-import (+ saddr 128))))
      (chk "dimport-unk-zero" (wiiu-read32 du) 0))
    ;; Per-symbol unknown function import deduplication & thunk installation
    (let* ((u1 (cafe-register-import (+ saddr 128)))
           (u2 (cafe-register-import (+ saddr 128))))
      (chk "fimport-unk-dedup" u1 u2)
      (chk "fimport-unk-sc" (wiiu-read32 u1) #x44000002)))

  ;; 7. Cafe OS allocator, coreinit structs (OSSystemInfo, OSThread, ExpHeap, Allocator, MsgQ) & VPAD
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x1000
        (aref (ppu-gpr (cur-cpu)) 4) #x100)
  (cafe-dispatch (cur-cpu) +cafe-os-alloc+)
  (chk "cafe-alloc" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #x12000000)
  ;; OSGetSystemInfo -> busClockSpeed 248625000, coreClockSpeed 1243125000
  (cafe-dispatch (cur-cpu) +cafe-os-get-system-info+)
  (let ((si (wrap 32 (aref (ppu-gpr (cur-cpu)) 3))))
    (chk "sysinfo-bus" (wiiu-read32 si) 248625000)
    (chk "sysinfo-core" (wiiu-read32 (+ si 4)) 1243125000))
  ;; OSGetMemBound(OS_MEM1=1) -> F4000000h, 02000000h
  (setf (aref (ppu-gpr (cur-cpu)) 3) 1
        (aref (ppu-gpr (cur-cpu)) 4) #x10300100
        (aref (ppu-gpr (cur-cpu)) 5) #x10300104)
  (cafe-dispatch (cur-cpu) +cafe-os-get-mem-bound+)
  (chk "membound-rc" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
  (chk "membound-m1-addr" (wiiu-read32 #x10300100) #xF4000000)
  (chk "membound-m1-size" (wiiu-read32 #x10300104) #x02000000)
  ;; OSGetCurrentThread + OSSetThreadSpecific / OSGetThreadSpecific
  (cafe-dispatch (cur-cpu) +cafe-os-get-current-thread+)
  (let ((th (wrap 32 (aref (ppu-gpr (cur-cpu)) 3))))
    (chk "thread-tag" (wiiu-read32 (+ th #x320)) #x74487244))
  (setf (aref (ppu-gpr (cur-cpu)) 3) 3 (aref (ppu-gpr (cur-cpu)) 4) #xCAFEBABE)
  (cafe-dispatch (cur-cpu) +cafe-os-set-thread-spec+)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 3)
  (cafe-dispatch (cur-cpu) +cafe-os-get-thread-spec+)
  (chk "thread-spec" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #xCAFEBABE)
  ;; MEMCreateExpHeapEx + positive/negative align + MEMInitAllocatorForExpHeap + MEMAllocFromAllocator
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10400000
        (aref (ppu-gpr (cur-cpu)) 4) #x00010000
        (aref (ppu-gpr (cur-cpu)) 5) 0)
  (cafe-dispatch (cur-cpu) +cafe-mem-create-exp-heap+)
  (let ((eh (wrap 32 (aref (ppu-gpr (cur-cpu)) 3))))
    (chk "exp-handle" eh #x10400000)
    (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300200
          (aref (ppu-gpr (cur-cpu)) 4) eh
          (aref (ppu-gpr (cur-cpu)) 5) 64)
    (cafe-dispatch (cur-cpu) +cafe-mem-init-alloc-exp+)
    (let ((fns (wiiu-read32 #x10300200)))
      (chk "alloc-vtable" (wiiu-read32 fns) (cafe-thunk-addr +cafe-mem-alloc-from-allocator+)))
    (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300200
          (aref (ppu-gpr (cur-cpu)) 4) #x200)
    (cafe-dispatch (cur-cpu) +cafe-mem-alloc-from-allocator+)
    (chk "alloc-exp-head" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #x10400040)
    ;; Negative alignment allocates from tail downward
    (setf (aref (ppu-gpr (cur-cpu)) 3) eh
          (aref (ppu-gpr (cur-cpu)) 4) #x100
          (aref (ppu-gpr (cur-cpu)) 5) #xFFFFFFC0) ; -64
    (cafe-dispatch (cur-cpu) +cafe-mem-alloc-exp-heap+)
    (chk "alloc-exp-tail" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #x1040FF00))
  ;; OSBlockSet + OSBlockMove + OSInitMessageQueue / OSSendMessage / OSReceiveMessage
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300300
        (aref (ppu-gpr (cur-cpu)) 4) #x5A
        (aref (ppu-gpr (cur-cpu)) 5) 16)
  (cafe-dispatch (cur-cpu) +cafe-os-block-set+)
  (chk "block-set" (wiiu-read32 #x10300300) #x5A5A5A5A)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300400
        (aref (ppu-gpr (cur-cpu)) 4) #x10300500
        (aref (ppu-gpr (cur-cpu)) 5) 4)
  (cafe-dispatch (cur-cpu) +cafe-os-init-msgq+)
  (wiiu-write32 #x10300340 #x12345678)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300400
        (aref (ppu-gpr (cur-cpu)) 4) #x10300340
        (aref (ppu-gpr (cur-cpu)) 5) 0)
  (cafe-dispatch (cur-cpu) +cafe-os-send-msg+)
  (chk "msgq-send" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300400
        (aref (ppu-gpr (cur-cpu)) 4) #x10300380
        (aref (ppu-gpr (cur-cpu)) 5) 0)
  (cafe-dispatch (cur-cpu) +cafe-os-recv-msg+)
  (chk "msgq-recv" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (chk "msgq-val" (wiiu-read32 #x10300380) #x12345678)
  ;; Overlay arena, GX2CalcTVSize/DRCSize, GX2SetEventCallback & FS/SAVE lifecycle
  (cafe-dispatch (cur-cpu) +cafe-os-overlay-enabled-p+)
  (chk "ovl-off" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 0
        (aref (ppu-gpr (cur-cpu)) 4) #x10300600
        (aref (ppu-gpr (cur-cpu)) 5) #x10300604)
  (cafe-dispatch (cur-cpu) +cafe-os-enable-overlay+)
  (cafe-dispatch (cur-cpu) +cafe-os-overlay-enabled-p+)
  (chk "ovl-on" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (chk "ovl-size" (wiiu-read32 #x10300604) #x01C00000)
  ;; GX2CalcTVSize(720p=3, RGBA8=0x1A, DOUBLE=2) = 1280*720*4*2 = 7372800 (0x00708000)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 3
        (aref (ppu-gpr (cur-cpu)) 4) #x1A
        (aref (ppu-gpr (cur-cpu)) 5) 2
        (aref (ppu-gpr (cur-cpu)) 6) #x10300608
        (aref (ppu-gpr (cur-cpu)) 7) #x1030060C)
  (cafe-dispatch (cur-cpu) +cafe-gx2-calc-tv-size+)
  (chk "gx2-tv-sz" (wiiu-read32 #x10300608) #x00708000)
  ;; GX2SetEventCallback / GX2GetEventCallback round-trip
  (setf (aref (ppu-gpr (cur-cpu)) 3) 2
        (aref (ppu-gpr (cur-cpu)) 4) #x02001234
        (aref (ppu-gpr (cur-cpu)) 5) #x10555555)
  (cafe-dispatch (cur-cpu) +cafe-gx2-set-event-cb+)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 2
        (aref (ppu-gpr (cur-cpu)) 4) #x10300610
        (aref (ppu-gpr (cur-cpu)) 5) #x10300614)
  (cafe-dispatch (cur-cpu) +cafe-gx2-get-event-cb+)
  (chk "gx2-ev-cb" (wiiu-read32 #x10300610) #x02001234)
  (chk "gx2-ev-ud" (wiiu-read32 #x10300614) #x10555555)
  ;; FSGetVolumeState -> FS_VOLUME_STATE_READY (1) & SAVEInit -> 0
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300700)
  (cafe-dispatch (cur-cpu) +cafe-fs-get-vol-state+)
  (chk "fs-vol-ready" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (cafe-dispatch (cur-cpu) +cafe-save-init+)
  (chk "save-init" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
  ;; OSCreateThread / OSResumeThread / OSJoinThread worker round-trip on src/core/sched
  ;; Worker code at 02001000h: stw r3, 0(r4); addi r3, r3, 1; blr (returns to OSExitThread thunk!)
  (wiiu-write32 #x02001000 #x90640000) ; stw r3, 0(r4)
  (wiiu-write32 #x02001004 #x38630001) ; addi r3, r3, 1
  (wiiu-write32 #x02001008 #x4E800020) ; blr
  (wiiu-write32 #x10300720 0)
  (wiiu-write32 #x10300724 0)
  ;; OSCreateThread(thread=10420000h, entry=02001000h, argc=41, argv=10300720h, stack=10430000h, sz=0x4000, prio=10, attr=2)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10420000
        (aref (ppu-gpr (cur-cpu)) 4) #x02001000
        (aref (ppu-gpr (cur-cpu)) 5) 41
        (aref (ppu-gpr (cur-cpu)) 6) #x10300720
        (aref (ppu-gpr (cur-cpu)) 7) #x10430000
        (aref (ppu-gpr (cur-cpu)) 8) #x4000
        (aref (ppu-gpr (cur-cpu)) 9) 10
        (aref (ppu-gpr (cur-cpu)) 10) 2)
  (cafe-dispatch (cur-cpu) +cafe-os-create-thread+)
  (chk "thr-create" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10420000)
  (cafe-dispatch (cur-cpu) +cafe-os-resume-thread+)
  (chk "thr-resume" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  ;; Switch to higher-priority worker, run its 4 instructions (stw, addi, blr, sc->OSExitThread), switch back
  (chk "thr-switch-in" (cafe-sched-switch (cur-cpu)) 1)
  (dotimes (i 6)
    (wiiu-step-one (cur-cpu) 1))
  (chk "thr-worker-wrote" (wiiu-read32 #x10300720) 41)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10420000
        (aref (ppu-gpr (cur-cpu)) 4) #x10300724)
  (cafe-dispatch (cur-cpu) +cafe-os-join-thread+)
  (chk "thr-join" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (chk "thr-exit-val" (wiiu-read32 #x10300724) 42)
  ;; VPAD
  (setq *vpad-hold* #x00008000)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 0
        (aref (ppu-gpr (cur-cpu)) 4) #x10300000
        (aref (ppu-gpr (cur-cpu)) 5) 1
        (aref (ppu-gpr (cur-cpu)) 6) #x10300040)
  (cafe-dispatch (cur-cpu) +cafe-vpad-read+)
  (chk "vpad-ret" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (chk "vpad-hold" (wiiu-read32 #x10300000) #x00008000)
  (chk "vpad-err" (wiiu-read32 #x10300040) 0)
  (chk "unmapped-zero" (wrap 32 *wiiu-unmapped*) 0)

  (format t "wiiu_dev: ~D failures~%" *fail*))

(run-dev-tests)
