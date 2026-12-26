;;;; dma.lisp - Sunplus SPG290 Buffer / APBDMA Controller (4 channels).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mapped at `0x08090000` (`0x88090000` KSEG0, Buffer/DMA Controller [MAME]).
;;;; Supports 4 independent memory-to-memory / peripheral DMA channels with
;;;; 8/16/32-bit transfer widths, source/destination increment modes, and
;;;; completion interrupts. Exact channel register offsets *(unverified)*.

(in-package :dev.soc.spg290)

(defconstant +spg-dma-channels+ 4)

(defstruct (spg-dma (:include dev) (:conc-name sdma-))
  (src      (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (dst      (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (len      (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (ctrl     (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (irq-sts  0 :type u32)                     ; bits 0..3 channel completion W1C
  (pending  0 :type u32)                     ; bits 0..3 channels awaiting bus transfer
  (xfers    0 :type u64))                    ; total completed transfers

(defun sdma-reset (d)
  (declare (type spg-dma d))
  (dev-reset d)
  (dotimes (k +spg-dma-channels+)
    (setf (aref (sdma-src d) k)  0
          (aref (sdma-dst d) k)  0
          (aref (sdma-len d) k)  0
          (aref (sdma-ctrl d) k) 0))
  (setf (sdma-irq-sts d) 0
        (sdma-pending d) 0
        (sdma-xfers d) 0)
  nil)

(defun sdma-ch-src  (d ch) (declare (type spg-dma d) (type u32 ch)) (aref (sdma-src d)  (logand ch 3)))
(defun sdma-ch-dst  (d ch) (declare (type spg-dma d) (type u32 ch)) (aref (sdma-dst d)  (logand ch 3)))
(defun sdma-ch-len  (d ch) (declare (type spg-dma d) (type u32 ch)) (aref (sdma-len d)  (logand ch 3)))
(defun sdma-ch-ctrl (d ch) (declare (type spg-dma d) (type u32 ch)) (aref (sdma-ctrl d) (logand ch 3)))

(defun sdma-take-pending (d)
  "Return the lowest pending channel index (0..3), or 4 if none."
  (declare (type spg-dma d))
  (let ((p (sdma-pending d)))
    (declare (type u32 p))
    (dotimes (k +spg-dma-channels+ 4)
      (when (logbitp k p)
        (return k)))))

(defun sdma-complete (d ch)
  "Mark channel CH transfer complete, clear busy/pending bits and raise IRQ if enabled."
  (declare (type spg-dma d) (type u32 ch))
  (let ((k (logand ch 3))
        (bit (wrap 32 (ash 1 (logand ch 3)))))
    (declare (type u32 k bit))
    (setf (sdma-pending d) (logand (sdma-pending d) (wrap 32 (lognot bit)))
          (aref (sdma-ctrl d) k) (logand (aref (sdma-ctrl d) k) #xFFFFFFFE)
          (aref (sdma-len d) k) 0
          (sdma-irq-sts d) (logior (sdma-irq-sts d) bit)
          (sdma-xfers d) (wrap 64 (+ (sdma-xfers d) 1)))
    (when (logbitp 1 (aref (sdma-ctrl d) k))
      (setf (dev-irq d) 1)))
  nil)

(defdevice spg-dma-regs :size #x10000 :width 32 :lanes t :state (spg-dma d :declared t)
  :rest (dev-read d off)
  :rest-write ((dev-store d off v mask)))

(defmacro def-spg-dma-channels ()
  "Declare 4 APBDMA channels at 0x0020 stride *(unverified offsets)*."
  `(progn
     (defdevreg spg-dma-regs ch-src  (#x0000 :count 4 :stride #x0020)
       :place (aref (sdma-src d) i))
     (defdevreg spg-dma-regs ch-dst  (#x0004 :count 4 :stride #x0020)
       :place (aref (sdma-dst d) i))
     (defdevreg spg-dma-regs ch-len  (#x0008 :count 4 :stride #x0020)
       :place (aref (sdma-len d) i))
     ;; ctrl: bit 0 start/busy, bit 1 irq-en, bits 3:2 width (0=8b,1=16b,2=32b), bit 4 src-inc, bit 5 dst-inc
     (defdevreg spg-dma-regs ch-ctrl (#x000C :count 4 :stride #x0020)
       :place (aref (sdma-ctrl d) i)
       :write ((when (logbitp 0 (aref (sdma-ctrl d) i))
                 (setf (sdma-pending d) (logior (sdma-pending d) (wrap 32 (ash 1 i)))))))))

(def-spg-dma-channels)

(defdevreg spg-dma-regs irq-sts #x0100 :place (sdma-irq-sts d) :reset 0
  :fields ((sts 0 32 :w1c))
  :write ((when (= (sdma-irq-sts d) 0) (setf (dev-irq d) 0))))

(define-device-access spg-dma-regs :read sdma-read :write sdma-write :reset sdma-reg-reset)
