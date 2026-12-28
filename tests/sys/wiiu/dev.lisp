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

  ;; 6. Cafe OS symbol lookup & HLE thunk installation
  (let ((saddr +stage-base+))
    (let ((bytes '(79 83 71 101 116 67 111 114 101 73 100 0))) ; "OSGetCoreId\0"
      (let ((i 0))
        (dolist (b bytes)
          (mem-write 8 (+ saddr i) b)
          (setq i (+ i 1)))))
    (chk "lookup-coreid" (cafe-lookup-import saddr) +cafe-os-get-core-id+)
    (chk "thunk-sc" (wiiu-read32 (cafe-thunk-addr +cafe-os-get-core-id+)) #x44000002)
    (chk "thunk-blr" (wiiu-read32 (+ (cafe-thunk-addr +cafe-os-get-core-id+) 4)) #x4E800020))

  ;; 7. Cafe OS allocator & VPAD HLE dispatch
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x1000
        (aref (ppu-gpr (cur-cpu)) 4) #x100)
  (cafe-dispatch (cur-cpu) +cafe-os-alloc+)
  (chk "cafe-alloc" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #x12000000)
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
