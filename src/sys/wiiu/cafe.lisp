;;;; cafe.lisp - Cafe OS HLE (coreinit, gx2, vpad, proc_ui) via 8-byte sc;blr import thunks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each registered Cafe OS symbol gets a fixed thunk slot at (+ +hle-thunk-base+ (* id 8)):
;;;;   +0: 44000002h  (sc)
;;;;   +4: 4E800020h  (blr)
;;;; When Espresso executes sc inside [+hle-thunk-base+, +hle-thunk-base+ + +hle-thunk-size+),
;;;; loop.lisp intercepts +exc-syscall+, calls (cafe-dispatch cpu id), clears ppu-exc and
;;;; advances pc to +4 (blr) so control returns cleanly to the caller with r3/r4 set.

(in-package :sys.wiiu)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cafe-fnv32-string (s)
    (let ((h #x811C9DC5))
      (dotimes (i (length s) h)
        (setq h (logand (* (logxor h (char-code (char s i))) #x01000193) #xFFFFFFFF))))))

;; Cafe OS HLE function IDs
(defconstant +cafe-exit+ 0)
(defconstant +cafe-os-get-core-id+ 1)
(defconstant +cafe-os-get-core-count+ 2)
(defconstant +cafe-os-get-time+ 3)
(defconstant +cafe-os-get-tick+ 4)
(defconstant +cafe-os-report+ 5)
(defconstant +cafe-os-alloc+ 6)
(defconstant +cafe-os-screen-init+ 7)
(defconstant +cafe-os-screen-get-buf-size+ 8)
(defconstant +cafe-os-screen-set-buf+ 9)
(defconstant +cafe-os-screen-enable+ 10)
(defconstant +cafe-os-screen-clear+ 11)
(defconstant +cafe-os-screen-put-pixel+ 12)
(defconstant +cafe-os-screen-flip+ 13)
(defconstant +cafe-gx2-init+ 14)
(defconstant +cafe-gx2-shutdown+ 15)
(defconstant +cafe-gx2-set-tv-buf+ 16)
(defconstant +cafe-gx2-set-drc-buf+ 17)
(defconstant +cafe-gx2-set-tv-enable+ 18)
(defconstant +cafe-gx2-set-drc-enable+ 19)
(defconstant +cafe-gx2-copy-color+ 20)
(defconstant +cafe-gx2-swap+ 21)
(defconstant +cafe-gx2-flush+ 22)
(defconstant +cafe-gx2-wait-vsync+ 23)
(defconstant +cafe-gx2-get-swap-status+ 24)
(defconstant +cafe-vpad-init+ 25)
(defconstant +cafe-vpad-read+ 26)
(defconstant +cafe-procui-init+ 27)
(defconstant +cafe-procui-process+ 28)
(defconstant +cafe-procui-shutdown+ 29)
(defconstant +cafe-os-free+ 30)
(defconstant +cafe-unknown-stub+ 31)
(defconstant +cafe-max-id+ 64)

(defconstant +heap-start+ #x12000000)
(defconstant +heap-end+ #x4E000000)

(declaim (type u32 *cafe-calls* *os-report-len* *heap-ptr*)
         (type (simple-array (unsigned-byte 8) (1024)) *os-report-buf*))
(defparameter *cafe-calls* 0)
(defparameter *os-report-len* 0)
(defparameter *os-report-buf* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *heap-ptr* +heap-start+)

(defun cafe-thunk-addr (id)
  "Guest address of Cafe OS HLE thunk slot ID."
  (declare (type u32 id))
  (+ +hle-thunk-base+ (* id 8)))

(defun cafe-install-thunks ()
  "Populate 8-byte (sc; blr) stubs at +hle-thunk-base+ for all Cafe OS IDs."
  (dotimes (i +cafe-max-id+)
    (let ((a (cafe-thunk-addr i)))
      (declare (type u32 a))
      (mem-write 32 a #x44000002)        ; sc
      (mem-write 32 (+ a 4) #x4E800020))) ; blr
  nil)

(defun cafe-reset ()
  (setq *cafe-calls* 0 *os-report-len* 0 *heap-ptr* +heap-start+)
  (dotimes (i 1024) (setf (aref *os-report-buf* i) 0))
  (cafe-install-thunks)
  nil)

(defun cafe-fnv32-guest (addr)
  "32-bit FNV-1a hash of NUL-terminated ASCII string at guest backing address ADDR."
  (declare (type u32 addr))
  (let ((h #x811C9DC5) (p addr) (n 0))
    (declare (type u32 h p n))
    (loop
      (let ((b (mem-read 8 p)))
        (declare (type u8 b))
        (when (or (= b 0) (>= n 128)) (return h))
        (setq h (wrap 32 (* (logxor h b) #x01000193))
              p (wrap 32 (+ p 1))
              n (+ n 1))))))

(defmacro cafe-hash-case (h &rest clauses)
  `(case ,h
     ,@(mapcar (lambda (c)
                 (if (eq (car c) t)
                     c
                     `(,(cafe-fnv32-string (car c)) ,(second c))))
               clauses)))

(defun cafe-lookup-import (name-backing-addr)
  "Map a Cafe OS import symbol name at NAME-BACKING-ADDR to its HLE function ID."
  (declare (type u32 name-backing-addr))
  (let ((h (cafe-fnv32-guest name-backing-addr)))
    (declare (type u32 h))
    (cafe-hash-case h
      ("_Exit" +cafe-exit+)
      ("OSExitThread" +cafe-exit+)
      ("OSGetCoreId" +cafe-os-get-core-id+)
      ("OSGetCoreCount" +cafe-os-get-core-count+)
      ("OSGetTime" +cafe-os-get-time+)
      ("OSGetSystemTime" +cafe-os-get-time+)
      ("OSGetTick" +cafe-os-get-tick+)
      ("OSGetSystemTick" +cafe-os-get-tick+)
      ("OSReport" +cafe-os-report+)
      ("OSAllocFromSystem" +cafe-os-alloc+)
      ("MEMAllocFromDefaultHeap" +cafe-os-alloc+)
      ("MEMAllocFromDefaultHeapEx" +cafe-os-alloc+)
      ("OSFreeToSystem" +cafe-os-free+)
      ("MEMFreeToDefaultHeap" +cafe-os-free+)
      ("OSScreenInit" +cafe-os-screen-init+)
      ("OSScreenGetBufferSizeEx" +cafe-os-screen-get-buf-size+)
      ("OSScreenSetBufferEx" +cafe-os-screen-set-buf+)
      ("OSScreenEnableEx" +cafe-os-screen-enable+)
      ("OSScreenClearBufferEx" +cafe-os-screen-clear+)
      ("OSScreenPutPixelEx" +cafe-os-screen-put-pixel+)
      ("OSScreenFlipBuffersEx" +cafe-os-screen-flip+)
      ("GX2Init" +cafe-gx2-init+)
      ("GX2Shutdown" +cafe-gx2-shutdown+)
      ("GX2SetTVBuffer" +cafe-gx2-set-tv-buf+)
      ("GX2SetDRCBuffer" +cafe-gx2-set-drc-buf+)
      ("GX2SetTVEnable" +cafe-gx2-set-tv-enable+)
      ("GX2SetDRCEnable" +cafe-gx2-set-drc-enable+)
      ("GX2CopyColorBufferToScanBuffer" +cafe-gx2-copy-color+)
      ("GX2SwapScanBuffers" +cafe-gx2-swap+)
      ("GX2Flush" +cafe-gx2-flush+)
      ("GX2WaitForVsync" +cafe-gx2-wait-vsync+)
      ("GX2GetSwapStatus" +cafe-gx2-get-swap-status+)
      ("VPADInit" +cafe-vpad-init+)
      ("VPADRead" +cafe-vpad-read+)
      ("ProcUIInit" +cafe-procui-init+)
      ("ProcUIProcessMessages" +cafe-procui-process+)
      ("ProcUIShutdown" +cafe-procui-shutdown+)
      (t +cafe-unknown-stub+))))

(defun cafe-register-import (name-backing-addr)
  "Return the guest thunk address for Cafe OS import symbol at NAME-BACKING-ADDR."
  (declare (type u32 name-backing-addr))
  (cafe-thunk-addr (cafe-lookup-import name-backing-addr)))

;;; ---- HLE helpers ---------------------------------------------------------------------------

(defun cafe-alloc (size align)
  (declare (type u32 size align))
  (let* ((al (if (and (> align 0) (= (logand align (- align 1)) 0)) align 64))
         (p (logand (+ *heap-ptr* (- al 1)) (lognot (- al 1))))
         (sz (if (> size 0) size 4)))
    (declare (type u32 al p sz))
    (if (> (+ p sz) +heap-end+)
        0
        (progn (setq *heap-ptr* (+ p sz)) p))))

(defun cafe-capture-report (ea)
  "Copy NUL-terminated message from guest EA into *os-report-buf*."
  (declare (type u32 ea))
  (let ((p ea) (n 0))
    (declare (type u32 p n))
    (loop
      (let ((b (wiiu-read8 (translate-ea p 0))))
        (declare (type u8 b))
        (when (or (= b 0) (>= n 256)) (return))
        (when (< *os-report-len* 1024)
          (setf (aref *os-report-buf* *os-report-len*) b)
          (setq *os-report-len* (+ *os-report-len* 1)))
        (setq p (wrap 32 (+ p 1)) n (+ n 1)))))
  nil)

(defun cafe-screen-clear (disp colour)
  (declare (type u32 disp colour))
  (let* ((fb (if (= disp 0) *tv-fb-addr* *drc-fb-addr*))
         (w (if (= disp 0) *tv-fb-w* *drc-fb-w*))
         (h (if (= disp 0) *tv-fb-h* *drc-fb-h*))
         (stride (if (= disp 0) *tv-fb-stride* *drc-fb-stride*))
         (ba (ram-backing-addr fb)))
    (declare (type u32 fb w h stride ba))
    (when (and (/= fb 0) (/= ba #xFFFFFFFF))
      (dotimes (y h)
        (let ((row (+ ba (* y stride 4))))
          (declare (type u32 row))
          (dotimes (x w)
            (mem-write 32 (wrap 32 (+ row (* x 4))) colour))))))
  nil)

(defun cafe-screen-put-pixel (disp x y colour)
  (declare (type u32 disp x y colour))
  (let* ((fb (if (= disp 0) *tv-fb-addr* *drc-fb-addr*))
         (w (if (= disp 0) *tv-fb-w* *drc-fb-w*))
         (h (if (= disp 0) *tv-fb-h* *drc-fb-h*))
         (stride (if (= disp 0) *tv-fb-stride* *drc-fb-stride*))
         (ba (ram-backing-addr fb)))
    (declare (type u32 fb w h stride ba))
    (when (and (/= fb 0) (/= ba #xFFFFFFFF) (< x w) (< y h))
      (mem-write 32 (wrap 32 (+ ba (* (+ x (* y stride)) 4))) colour)))
  nil)

(defun cafe-present-flip ()
  "Commit a display flip: increment swap/flip counters, run presenter/hash hook, advance frame."
  (setq *gx2-swap-count* (+ *gx2-swap-count* 1)
        *gx2-flip-count* (+ *gx2-flip-count* 1)
        *frames* (+ *frames* 1))
  (latte-raise-vsync)
  (wiiu-frame)
  (when (and (> *frame-limit* 0) (>= *frames* *frame-limit*))
    (setq *wiiu-stop* 1))
  nil)

(defun cafe-dispatch (cpu id)
  "Execute Cafe OS HLE function ID on Espresso CPU, updating r3/r4 per PowerPC EABI."
  (declare (type ppu cpu) (type u32 id))
  (let ((r3 (wrap 32 (aref (ppu-gpr cpu) 3)))
        (r4 (wrap 32 (aref (ppu-gpr cpu) 4)))
        (r5 (wrap 32 (aref (ppu-gpr cpu) 5)))
        (r6 (wrap 32 (aref (ppu-gpr cpu) 6))))
    (declare (type u32 r3 r4 r5 r6))
    (setq *cafe-calls* (+ *cafe-calls* 1))
    (case id
      (#.+cafe-exit+
       (setq *exit-code* r3 *wiiu-stop* 2))
      (#.+cafe-os-get-core-id+
       (setf (aref (ppu-gpr cpu) 3) (aref (ppu-spr cpu) +spr-pir+)))
      (#.+cafe-os-get-core-count+
       (setf (aref (ppu-gpr cpu) 3) 3))
      (#.+cafe-os-get-time+
       (let ((tb (ppu-timebase)))
         (declare (type u64 tb))
         (setf (aref (ppu-gpr cpu) 3) (ldb (byte 32 32) tb)
               (aref (ppu-gpr cpu) 4) (ldb (byte 32 0) tb))))
      (#.+cafe-os-get-tick+
       (setf (aref (ppu-gpr cpu) 3) (wrap 32 (ppu-timebase))))
      (#.+cafe-os-report+
       (cafe-capture-report r3)
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-os-alloc+
       (setf (aref (ppu-gpr cpu) 3) (cafe-alloc r3 r4)))
      (#.+cafe-os-free+
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-os-screen-init+
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-os-screen-get-buf-size+
       (let ((sz (if (= r3 0) (* *tv-fb-stride* *tv-fb-h* 4) (* *drc-fb-stride* *drc-fb-h* 4))))
         (declare (type u32 sz))
         (setf (aref (ppu-gpr cpu) 3) sz)))
      (#.+cafe-os-screen-set-buf+
       (if (= r3 0)
           (setq *tv-fb-addr* r4 *tv-fb-fmt* +tv-fmt-rgba8888+)
           (setq *drc-fb-addr* r4))
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-os-screen-enable+
       (if (= r3 0)
           (setq *tv-enabled* (if (/= r4 0) 1 0))
           (setq *drc-enabled* (if (/= r4 0) 1 0)))
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-os-screen-clear+
       (cafe-screen-clear r3 r4)
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-os-screen-put-pixel+
       (cafe-screen-put-pixel r3 r4 r5 r6)
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-os-screen-flip+
       (when (= r3 0) (cafe-present-flip))
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-gx2-init+
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-gx2-shutdown+
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-gx2-set-tv-buf+
       (setq *tv-fb-addr* r3)
       (case r5
         (0 (setq *tv-fb-w* 640 *tv-fb-h* 480 *tv-fb-stride* 640))
         (1 (setq *tv-fb-w* 854 *tv-fb-h* 480 *tv-fb-stride* 854))
         (2 (setq *tv-fb-w* 1280 *tv-fb-h* 720 *tv-fb-stride* 1280))
         (3 (setq *tv-fb-w* 1920 *tv-fb-h* 1080 *tv-fb-stride* 1920)))
       (when (= r6 #x08) (setq *tv-fb-fmt* +tv-fmt-rgb565+))
       (when (= r6 #x1A) (setq *tv-fb-fmt* +tv-fmt-rgba8888+))
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-gx2-set-drc-buf+
       (setq *drc-fb-addr* r3)
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-gx2-set-tv-enable+
       (setq *tv-enabled* (if (/= r3 0) 1 0))
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-gx2-set-drc-enable+
       (setq *drc-enabled* (if (/= r3 0) 1 0))
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-gx2-copy-color+
       ;; GX2ColorBuffer.surface.imagePtr is at offset +0x2C in GX2Surface
       (when (/= r3 0)
         (let ((img (wiiu-read32 (translate-ea (wrap 32 (+ r3 #x2C)) 0))))
           (declare (type u32 img))
           (when (/= img 0)
             (if (= r4 1) (setq *tv-fb-addr* img) (setq *drc-fb-addr* img)))))
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-gx2-swap+
       (cafe-present-flip)
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-gx2-flush+
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-gx2-wait-vsync+
       (latte-raise-vsync)
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-gx2-get-swap-status+
       (when (/= r3 0) (wiiu-write32 (translate-ea r3 0) (wrap 32 *gx2-swap-count*)))
       (when (/= r4 0) (wiiu-write32 (translate-ea r4 0) (wrap 32 *gx2-flip-count*)))
       (when (/= r5 0) (wiiu-write32 (translate-ea r5 0) (wrap 32 (ppu-timebase))))
       (when (/= r6 0) (wiiu-write32 (translate-ea r6 0) *vbl-count*))
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-vpad-init+
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-vpad-read+
       ;; Write VPADStatus: hold at +0, trigger at +4, release at +8; error=0 at *r6
       (when (and (/= r4 0) (> r5 0))
         (wiiu-write32 (translate-ea r4 0) *vpad-hold*)
         (wiiu-write32 (translate-ea (wrap 32 (+ r4 4)) 0) 0)
         (wiiu-write32 (translate-ea (wrap 32 (+ r4 8)) 0) 0))
       (when (/= r6 0) (wiiu-write32 (translate-ea r6 0) 0))
       (setf (aref (ppu-gpr cpu) 3) 1))
      (#.+cafe-procui-init+
       (setf (aref (ppu-gpr cpu) 3) 0))
      (#.+cafe-procui-process+
       (setf (aref (ppu-gpr cpu) 3) 0)) ; PROCUI_STATUS_IN_FOREGROUND
      (#.+cafe-procui-shutdown+
       (setf (aref (ppu-gpr cpu) 3) 0))
      (t
       (setf (aref (ppu-gpr cpu) 3) 0))))
  nil)
