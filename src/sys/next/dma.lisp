;;;; dma.lisp - NeXT 12-channel DMA controller (02000010h..020001F0h & 02004000h..0200421Fh).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [NEXTHW] and [MAME] (src/mame/next/next.cpp) *(unverified)*:
;;;;   12 DMA channels:
;;;;     0  SCSI         CSR 02000010h   PTRS 02004000h
;;;;     1  Sound Out    CSR 02000040h   PTRS 02004040h  (44.1 kHz 16-bit stereo -> 48 kHz f32)
;;;;     2  Disk/MO/FDC  CSR 02000050h   PTRS 02004050h
;;;;     3  Sound In     CSR 02000080h   PTRS 02004080h
;;;;     4  Printer      CSR 02000090h   PTRS 02004090h
;;;;     5  SCC          CSR 020000C0h   PTRS 020040C0h
;;;;     6  DSP          CSR 020000D0h   PTRS 020040D0h
;;;;     7  Ethernet TX  CSR 02000110h   PTRS 02004110h
;;;;     8  Ethernet RX  CSR 02000150h   PTRS 02004150h
;;;;     9  Video        CSR 02000180h   PTRS 02004180h
;;;;    10  M2R          CSR 020001D0h   PTRS 020041D0h  (Memory-to-Register copy)
;;;;    11  R2M          CSR 020001C0h   PTRS 020041C0h  (Register-to-Memory copy)

(in-package :sys.next)

(defconstant +dma-scsi+     0)
(defconstant +dma-soundout+ 1)
(defconstant +dma-disk+     2)
(defconstant +dma-soundin+  3)
(defconstant +dma-printer+  4)
(defconstant +dma-scc+      5)
(defconstant +dma-dsp+      6)
(defconstant +dma-enet-tx+  7)
(defconstant +dma-enet-rx+  8)
(defconstant +dma-video+    9)
(defconstant +dma-m2r+      10)
(defconstant +dma-r2m+      11)

;; CSR status bits (read) & command bits (write) [NEXTHW] *(unverified)*
(defconstant +csr-enable+   #x01000000) ; Read: DMA enabled
(defconstant +csr-supdate+  #x02000000) ; Read: chained buffer pending
(defconstant +csr-complete+ #x08000000) ; Read: current buffer completed
(defconstant +csr-busexc+   #x10000000) ; Read: bus exception
(defconstant +csr-set-en+   #x00010000) ; Write: set enable
(defconstant +csr-set-sup+  #x00020000) ; Write: set supdate (chain)
(defconstant +csr-set-read+ #x00040000) ; Write: direction = dev->mem
(defconstant +csr-clr-comp+ #x00080000) ; Write: clear complete
(defconstant +csr-reset+    #x00100000) ; Write: reset channel
(defconstant +csr-initbuf+  #x00200000) ; Write: init internal FIFO

;; 44.1 kHz stereo Soundbox Out -> 48 kHz stereo f32 host output
(define-sound-out next-sound-out (:rate 44100) (:full 32768))

(declaim (type (simple-array u32 (12)) *dma-csr* *dma-next* *dma-limit*
               *dma-start* *dma-stop*)
         (type u64 *dma-xfers* *next-audio-frames*))

(defparameter *dma-csr*   (make-array 12 :element-type 'u32 :initial-element 0))
(defparameter *dma-next*  (make-array 12 :element-type 'u32 :initial-element 0))
(defparameter *dma-limit* (make-array 12 :element-type 'u32 :initial-element 0))
(defparameter *dma-start* (make-array 12 :element-type 'u32 :initial-element 0))
(defparameter *dma-stop*  (make-array 12 :element-type 'u32 :initial-element 0))
(defparameter *dma-xfers* 0)
(defparameter *next-audio-frames* 0)

(declaim (type u8 *dma-copy-active*))
(defparameter *dma-copy-active* 0)

(defun dma-reset ()
  (setq *dma-copy-active* 0)
  (dotimes (i 12)
    (setf (aref *dma-csr* i) 0 (aref *dma-next* i) 0 (aref *dma-limit* i) 0
          (aref *dma-start* i) 0 (aref *dma-stop* i) 0))
  (setq *dma-xfers* 0 *next-audio-frames* 0)
  (next-sound-out-reset)
  nil)

(defun dma-ch-irq (ch)
  (declare (type u8 ch))
  (case ch
    (0 +irq-dma-scsi+)
    (1 +irq-dma-sound+)
    (2 +irq-dma-disk+)
    (6 +irq-dma-dsp+)
    ((7 8) +irq-dma-enet+)
    (t +irq-dma-scsi+)))

(defun dma-complete-buf (ch)
  "Mark channel CH buffer complete; chain START/STOP into NEXT/LIMIT if SUPDATE set."
  (declare (type u8 ch))
  (let ((csr (aref *dma-csr* ch)))
    (declare (type u32 csr))
    (setq *dma-xfers* (wrap 64 (+ *dma-xfers* 1)))
    (if (/= (logand csr +csr-supdate+) 0)
        (setf (aref *dma-next* ch)  (aref *dma-start* ch)
              (aref *dma-limit* ch) (aref *dma-stop* ch)
              (aref *dma-csr* ch)   (logior (logandc2 csr +csr-supdate+) +csr-complete+))
        (setf (aref *dma-csr* ch)   (logior (logandc2 csr +csr-enable+) +csr-complete+)))
    (next-irq-raise (dma-ch-irq ch)))
  nil)

(defun dma-try-m2r-r2m ()
  "Execute Memory-to-Memory DMA when both M2R (10) and R2M (11) channels are enabled."
  (when (and (= *dma-copy-active* 0)
             (/= (logand (aref *dma-csr* +dma-m2r+) +csr-enable+) 0)
             (/= (logand (aref *dma-csr* +dma-r2m+) +csr-enable+) 0))
    (let* ((src (aref *dma-next* +dma-m2r+))
           (slim (aref *dma-limit* +dma-m2r+))
           (dst (aref *dma-next* +dma-r2m+))
           (dlim (aref *dma-limit* +dma-r2m+))
           (slen (if (> slim src) (- slim src) 0))
           (dlen (if (> dlim dst) (- dlim dst) 0))
           (cnt (min slen dlen)))
      (declare (type u32 src slim dst dlim slen dlen cnt))
      ;; Both channels share the transfer, including writes to either CSR.
      (setq *dma-copy-active* 1)
      (dotimes (i cnt)
        (next-bus-write8 (wrap 32 (+ dst i)) (next-bus-read8 (wrap 32 (+ src i)))))
      (setf (aref *dma-next* +dma-m2r+) (wrap 32 (+ src cnt))
            (aref *dma-next* +dma-r2m+) (wrap 32 (+ dst cnt)))
      (when (>= (aref *dma-next* +dma-m2r+) slim) (dma-complete-buf +dma-m2r+))
      (when (>= (aref *dma-next* +dma-r2m+) dlim) (dma-complete-buf +dma-r2m+))
      (setq *dma-copy-active* 0)))
  nil)

(defun dma-tick-sound ()
  "Stream ~1 stereo 16-bit big-endian PCM sample per scanline (~44.1 kHz at 58.7 kHz line rate)."
  (when (/= (logand (aref *dma-csr* +dma-soundout+) +csr-enable+) 0)
    (let ((ptr (aref *dma-next* +dma-soundout+))
          (lim (aref *dma-limit* +dma-soundout+)))
      (declare (type u32 ptr lim))
      (if (< (+ ptr 3) lim)
          (let* ((ul (next-bus-read16 ptr))
                 (ur (next-bus-read16 (wrap 32 (+ ptr 2))))
                 (sl (if (>= ul 32768) (- (the s32 ul) 65536) (the s32 ul)))
                 (sr (if (>= ur 32768) (- (the s32 ur) 65536) (the s32 ur))))
            (declare (type u16 ul ur) (type s32 sl sr))
            (next-sound-out sl sr)
            (setq *next-audio-frames* (wrap 64 (+ *next-audio-frames* 1)))
            (setf (aref *dma-next* +dma-soundout+) (wrap 32 (+ ptr 4)))
            (when (>= (aref *dma-next* +dma-soundout+) lim)
              (dma-complete-buf +dma-soundout+)))
          (dma-complete-buf +dma-soundout+))))
  nil)

;;; ---- Channel Offset Decode (CSR at 02000000h+, Ptrs at 02004000h+) ---------

(defun dma-off-to-ch (off)
  "Map NeXT DMA register offset (from 02000000h or 02004000h) to channel 0..11, or 255."
  (declare (type u32 off))
  (case (logand off #x01F0)
    (#x0010 +dma-scsi+)
    (#x0040 +dma-soundout+)
    (#x0050 +dma-disk+)
    (#x0080 +dma-soundin+)
    (#x0090 +dma-printer+)
    (#x00C0 +dma-scc+)
    (#x00D0 +dma-dsp+)
    (#x0110 +dma-enet-tx+)
    (#x0150 +dma-enet-rx+)
    (#x0180 +dma-video+)
    (#x01D0 +dma-m2r+)
    (#x01C0 +dma-r2m+)
    (t 255)))

(defun dma-csr-read (off)
  (declare (type u32 off))
  (let ((ch (dma-off-to-ch off)))
    (declare (type u8 ch))
    (if (< ch 12) (aref *dma-csr* ch) 0)))

(defun dma-csr-write (off val)
  (declare (type u32 off val))
  (let ((ch (dma-off-to-ch off)))
    (declare (type u8 ch))
    (when (< ch 12)
      (let ((csr (aref *dma-csr* ch)))
        (declare (type u32 csr))
        (when (/= (logand val +csr-reset+) 0)
          (setq csr 0))
        (when (/= (logand val +csr-clr-comp+) 0)
          (setq csr (logandc2 csr +csr-complete+))
          (next-irq-clear (dma-ch-irq ch)))
        (when (/= (logand val +csr-set-en+) 0)
          (setq csr (logior csr +csr-enable+)))
        (when (/= (logand val +csr-set-sup+) 0)
          (setq csr (logior csr +csr-supdate+)))
        (setf (aref *dma-csr* ch) csr)
        (when (or (= ch +dma-m2r+) (= ch +dma-r2m+))
          (dma-try-m2r-r2m)))))
  nil)

(defun dma-ptr-read (off)
  (declare (type u32 off))
  (let ((ch (dma-off-to-ch off))
        (sub (logand off #x0C)))
    (declare (type u8 ch) (type u32 sub))
    (if (< ch 12)
        (case sub
          (#x00 (aref *dma-next* ch))
          (#x04 (aref *dma-limit* ch))
          (#x08 (aref *dma-start* ch))
          (t    (aref *dma-stop* ch)))
        0)))

(defun dma-ptr-write (off val)
  (declare (type u32 off val))
  (let ((ch (dma-off-to-ch off))
        (sub (logand off #x0C)))
    (declare (type u8 ch) (type u32 sub))
    (when (< ch 12)
      (case sub
        (#x00 (setf (aref *dma-next* ch) val))
        (#x04 (setf (aref *dma-limit* ch) val))
        (#x08 (setf (aref *dma-start* ch) val))
        (t    (setf (aref *dma-stop* ch) val)))))
  nil)
