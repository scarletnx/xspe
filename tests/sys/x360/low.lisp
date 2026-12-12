;;;; low.lisp - Xbox 360 machine evaluated and lowered to C: assembled big-endian PPC64 code
;;;; invokes xboxkrnl/xam ordinal HLE thunks, paints a 64x48 XRGB8888 display buffer, swaps
;;;; via VdSwap and exits cleanly through ExTerminateThread.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.x360)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun x360-intern-ppc (forms)
    (mapcar (lambda (f)
              (if (and (consp f) (symbolp (car f)) (not (keywordp (car f))))
                  (cons (intern (symbol-name (car f)) :isa.ppc) (cdr f))
                  f))
            forms)))

(defmacro def-x360-words (name program org)
  (let ((w (ppu-assemble (x360-intern-ppc program) org)))
    `(progn
       (declaim (type (simple-array (unsigned-byte 32) (,(length w))) ,name))
       (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

;; Big-endian PPC64 program loaded at 82000000h:
;;   - Results block at 00200000h (r31)
;;   - Uses direct `sc` syscalls (r11 = (lib << 16) | ordinal) and HLE thunks:
;;       [0] KeQueryPerformanceFrequency (ord 114) -> 49875000 (02F909B8h)
;;       [4] MmAllocatePhysicalMemory(0, 12288) (ord 177) -> 01000000h (saved in r30)
;;       [8] NtAllocateVirtualMemory(&va, &sz) (ord 204) -> 40000000h
;;      [12] KeTlsAlloc / KeTlsSetValue / KeTlsGetValue (154/157/156) -> 0000A5A5h
;;      [16] XamInputGetState(0, 0, &state) (xam ord 401) -> button mask 00001000h
;;      [20] Sentinel 600D3600h
;;   - Calls DbgPrint("X360OK") (ord 3)
;;   - Configures 64x48 XRGB8888 display via VdSetDisplayMode (ord 456), paints 4 corners
;;     (red, green, blue, white) into physical framebuffer r30, and calls VdSwap(r30) (ord 461)
;;   - Returns 0 via blr -> hits LR = ExTerminateThread thunk!
(def-x360-words *x360-prog*
   ((mflr 0)
    (stdu 1 -64 1)
    (std 0 72 1)
    ;; r31 = 00200000h results buffer
    (lis 31 #x0020)
    ;; [0] KeQueryPerformanceFrequency (xboxkrnl ord 114)
    (li 11 114) (sc 0)
    (stw 3 0 31)
    ;; [4] r30 = MmAllocatePhysicalMemory(0, 12288) (ord 177)
    (li 3 0) (li 4 12288) (li 11 177) (sc 0)
    (mr 30 3)
    (stw 30 4 31)
    ;; [8] NtAllocateVirtualMemory(&[32], &[36]) (ord 204), request 0x10000
    (lis 5 #x0001)
    (stw 5 36 31)
    (addi 3 31 32) (addi 4 31 36) (li 11 204) (sc 0)
    (lwz 3 32 31)
    (stw 3 8 31)
    ;; [12] TLS alloc -> set 0xA5A5 -> get
    (li 11 154) (sc 0)
    (mr 29 3)
    (mr 3 29) (li 4 0) (ori 4 4 #xA5A5) (li 11 157) (sc 0)
    (mr 3 29) (li 11 156) (sc 0)
    (stw 3 12 31)
    ;; DbgPrint("X360") from [48]
    (lis 5 #x5833) (ori 5 5 #x3630)
    (stw 5 48 31)
    (li 5 0) (stw 5 52 31)
    (addi 3 31 48) (li 11 3) (sc 0)
    ;; VdSetDisplayMode(64, 48, 64, 0) (ord 456)
    (li 3 64) (li 4 48) (li 5 64) (li 6 0) (li 11 456) (sc 0)
    ;; Paint 4 corners in physical FB at r30 (stride 64, 4 bytes/px):
    ;; (0,0) = 0x00FF0000 (red), (63,0) = 0x0000FF00 (green)
    ;; (0,47) = 0x000000FF (blue), (63,47) = 0x00FFFFFF (white)
    (lis 5 #x00FF) (stw 5 0 30)
    (li 5 0) (ori 5 5 #xFF00) (stw 5 252 30)
    (li 5 #x00FF) (stw 5 12032 30)
    (lis 5 #x00FF) (ori 5 5 #xFFFF) (stw 5 12284 30)
    ;; VdSwap(r30) (ord 461)
    (mr 3 30) (li 11 461) (sc 0)
    ;; [16] XamInputGetState(0, 0, [64]) (lib=2, ord=401 -> r11 = 0x00020191)
    (li 3 0) (li 4 0) (addi 5 31 64)
    (lis 11 2) (ori 11 11 401) (sc 0)
    (lhz 3 68 31)
    (stw 3 16 31)
    ;; [20] Sentinel 600D3600h
    (lis 5 #x600D) (ori 5 5 #x3600)
    (stw 5 20 31)
    ;; Return 0 via blr -> jumps to LR (ExTerminateThread thunk)
    (li 3 0)
    (ld 0 72 1)
    (addi 1 1 64)
    (mtlr 0)
    (blr))
   #x82000000)

(define-entry main "main" ()
  (x360-reset)
  (setq *pad-buttons* #x1000)
  (let ((n (length *x360-prog*)))
    (declare (type u32 n))
    (dotimes (i n)
      (x360-write32 (wrap 32 (+ #x82000000 (* i 4))) (aref *x360-prog* i))))
  (setq *x360-entry* #x82000000 *frame-limit* 0 *insn-limit* 20000)
  (x360-boot)
  (loop while (= *x360-stop* 0) do (x360-run))
  (let ((sz (x360-size))
        (h (x360-frame-hash)))
    (declare (type u32 sz) (type u64 h))
    (say 0 "x360: stop " (udec *x360-stop*) " exit " (udec *exit-code*)
         " frames " (udec *frames*) " swaps " (udec *vd-swap-count*)
         " krnl " (udec *krnl-calls*))
    (say 0 "size " (udec (ldb (byte 16 0) sz)) "x" (udec (ldb (byte 16 16) sz))
         " hash " (hex h 16))
    (say 0 "freq " (hex (x360-peek32 #x00200000) 8)
         " phys " (hex (x360-peek32 #x00200004) 8)
         " virt " (hex (x360-peek32 #x00200008) 8))
    (say 0 "tls " (hex (x360-peek32 #x0020000C) 8)
         " pad " (hex (x360-peek32 #x00200010) 8)
         " sentinel " (hex (x360-peek32 #x00200014) 8)
         " dbg " (udec *dbg-len*))
    (say 0 "pixels " (hex (x360-pixel 0 0) 6) " " (hex (x360-pixel 63 0) 6) " "
         (hex (x360-pixel 0 47) 6) " " (hex (x360-pixel 63 47) 6)))
  0)
