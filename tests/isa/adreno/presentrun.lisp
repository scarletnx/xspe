;;;; presentrun.lisp - the raw present writer on a device: a frame copied by the 2D engine into a scanout buffer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Not a ctest (no device here): ahbcheck.c, run on the phone, allocates the buffer (an AHardwareBuffer, as
;;;; android_sc does), starts this program with its dma-buf's fd, and reads the buffer back through the phone's
;;;; own Vulkan driver, comparing it with the frame (src/isa/adreno/README.md, "The raw present").
;;;;   presentrun FD W H LAYOUT PITCH     LAYOUT 1 linear (PITCH the buffer's bytes a row), 2 UBWC (PITCH unused:
;;;;                                      ubwc.lisp's layout)
;;;; It opens KGSL, checks the chip, makes a context, fills a W x H RGBA8 frame in GPU memory (byte X of row Y is
;;;; (X xor 29 Y) mod 256), imports the dma-buf, and submits the writer's init and copy; "presentrun: done" when
;;;; the GPU retired them.

(in-package :isa.adreno)

(defhost host-arg-byte ((i u32) (k u32)) s32 (declare (ignore i k)) -2)

(defun arg-num (i)
  "argument I as a decimal number (0 when it is missing or not one)"
  (declare (type (unsigned-byte 32) i))
  (let ((v 0) (k 0))
    (declare (type (unsigned-byte 32) v k))
    (loop
      (let ((c (host-arg-byte i k)))
        (declare (type (signed-byte 32) c))
        (when (or (< c 48) (> c 57)) (return v))
        (setq v (+ (* v 10) (- c 48)) k (+ k 1))))))

(defvar *dev* (make-kmd))
(declaim (type kmd *dev*))

(define-entry main "main" ()
  (let* ((k *dev*) (fd (arg-num 0)) (w (arg-num 1)) (h (arg-num 2)) (layout (arg-num 3))
         (pitch (if (= layout +apr-ubwc+) (ubwc-pitch w 4) (arg-num 4)))
         ;; the frame's rows 64-byte aligned, as turnip's buffers: an a6xx's source pitch counts 64 bytes
         (src-pitch (logand (+ (* w 4) 63) (lognot 63))))
    (declare (type (unsigned-byte 32) fd w h layout pitch src-pitch))
    (when (and (= (kmd-open-kgsl k) 1) (= (kmd-check-chip k) 1) (= (kmd-context k) 1)
               (= (kmd-alloc k 16384) 0) (= (kmd-alloc k (* src-pitch h)) 1) (= (kmd-import-dmabuf k fd) 2))
      (let ((m (aref (kmd-map k) 1)))
        (declare (type (unsigned-byte 32) m))
        (dotimes (y h)
          (dotimes (x w)
            (let ((b (* 4 x)))
              (host-adreno-map-write32 m (+ (* y src-pitch) b)
                                       (logior (logand (logxor b (* 29 y)) 255)
                                               (ash (logand (logxor (+ b 1) (* 29 y)) 255) 8)
                                               (ash (logand (logxor (+ b 2) (* 29 y)) 255) 16)
                                               (ash (logand (logxor (+ b 3) (* 29 y)) 255) 24)))))))
      ;; the a6xx's timestamped cache events write into the command buffer's last dword
      (let* ((scratch (+ (aref (kmd-iova k) 0) 16380)) (n (adreno-present-init k scratch)))
        (declare (type (unsigned-byte 32) n))
        (unless (= n 0)
          (let ((end (adreno-present-copy k n scratch (aref (kmd-iova k) 1) src-pitch w h (aref (kmd-iova k) 2) pitch layout
                                          (ubwc-flag-pitch w 4) (ubwc-flag-size w h 4))))
            (declare (type (unsigned-byte 32) end))
            (when (and (/= end 0) (= (kmd-submit k 0 end) 1) (= (kmd-wait k 2000) 1))
              (host-write-string "presentrun: done, ")
              (host-write-udec end)
              (host-write-string " dwords")
              (host-newline))))))))

#-ctil (main)
