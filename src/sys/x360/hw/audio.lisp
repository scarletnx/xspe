;;;; audio.lisp - Xbox 360 Audio Controller (0xEA001600) and XMA Hardware Decoder (0xEA001800).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Two Southbridge audio blocks ([FREE60]; XMA context kick/lock offsets *(unverified: from [XENON-EMU])*):
;;;;   1. Audio Controller at 0xEA001600 (64 bytes, +SB-IRQ-AUDIO+ / PRIO_AUDIO 0x44):
;;;;      +0x00  AUD_DMA_BASE    PCM descriptor ring base in GDDR3 RAM
;;;;      +0x04  AUD_DMA_CTRL    ring enable / sample format (48 kHz stereo/5.1)
;;;;      +0x08  AUD_CUR_IDX     active descriptor index
;;;;      +0x0C  AUD_LAST_IDX    last valid descriptor index
;;;;      +0x10  AUD_INT_STATUS  interrupt status (W1C)
;;;;      +0x14  AUD_INT_MASK    interrupt mask
;;;;   2. XMA Hardware Audio Decoder at 0xEA001800 (1024 bytes, +SB-IRQ-XMA+ / PRIO_XMA 0x40):
;;;;      +0x000  XMA_CTX_BASE     GDDR3 physical base of 320 x 64-byte XMA context array
;;;;      +0x004  XMA_CTX_COUNT    configured context count (up to 320)
;;;;      +0x008  XMA_INT_STATUS   decoder interrupt status (W1C)
;;;;      +0x00C  XMA_INT_MASK     decoder interrupt enable mask
;;;;      +0x140  XMA_KICK_0       kick contexts (bitmask / context index; 0x7FEA1940 alias)
;;;;      +0x144  XMA_KICK_1       secondary kick register (0x7FEA1944 alias)
;;;;      +0x150  XMA_KICK_CLEAR   clear / acknowledge kicked contexts (0x7FEA1950 alias)
;;;;      +0x240  XMA_LOCK         context lock / synchronization status (0x7FEA1A40 alias)
;;;;      +0x244  XMA_CLEAR        context clear / idle status

(in-package :sys.x360.hw)

(declaim (type u32 *aud-dma-base* *aud-dma-ctrl* *aud-cur-idx* *aud-last-idx*
                   *aud-int-stat* *aud-int-mask*
                   *xma-ctx-base* *xma-ctx-count* *xma-int-stat* *xma-int-mask*
                   *xma-lock* *xma-clear*)
         (type u64 *xma-kicks*))
(defparameter *aud-dma-base*  0)
(defparameter *aud-dma-ctrl*  0)
(defparameter *aud-cur-idx*   0)
(defparameter *aud-last-idx*  0)
(defparameter *aud-int-stat*  0)
(defparameter *aud-int-mask*  0)
(defparameter *xma-ctx-base*  0)
(defparameter *xma-ctx-count* 320)
(defparameter *xma-int-stat*  0)
(defparameter *xma-int-mask*  0)
(defparameter *xma-lock*      0)
(defparameter *xma-clear*     0)
(defparameter *xma-kicks*     0)

(defun audio-update-irq ()
  (if (/= (logand *aud-int-stat* *aud-int-mask*) 0)
      (pci-raise-irq +sb-irq-audio+)
      (pci-lower-irq +sb-irq-audio+))
  nil)

(defun xma-update-irq ()
  (if (/= (logand *xma-int-stat* *xma-int-mask*) 0)
      (pci-raise-irq +sb-irq-xma+)
      (pci-lower-irq +sb-irq-xma+))
  nil)

(defun xma-process-kick (val)
  "Process kicked XMA hardware decoder contexts in GDDR3 RAM (64 bytes per context)."
  (declare (type u32 val))
  (setq *xma-kicks* (wrap 64 (+ *xma-kicks* 1)))
  (let ((base (logand *xma-ctx-base* #x1FFFFFC0)))
    (declare (type u32 base))
    (when (/= base 0)
      ;; Each bit in VAL corresponds to a context bank; clear input buffer valid flags so guest
      ;; audio polling threads observe prompt consumption until full XMA2 bitstream decode is wired.
      (dotimes (b 32)
        (when (logbitp b val)
          (let ((cpa (+ base (* b 64))))
            (declare (type u32 cpa))
            (when (< (+ cpa 64) +ram-size+)
              ;; Word 5 holds input_buffer_0_valid (bit 0) and input_buffer_1_valid (bit 1) in XMA ctx
              (let ((w5 (bswap 32 (host-wmem-read32 (+ cpa 20)))))
                (declare (type u32 w5))
                (when (/= (logand w5 3) 0)
                  (host-wmem-write32 (+ cpa 20) (bswap 32 (logand w5 #xFFFFFFFC)))))))))))
  (setq *xma-int-stat* (logior *xma-int-stat* 1))
  (xma-update-irq)
  nil)

;;; ---- Audio Controller registers (0xEA001600, 64 bytes) ------------------------------------

(defdevice x360-audio :size #x40 :width 32 :order :le)
(defdevreg x360-audio dma-base #x00 :place *aud-dma-base*)
(defdevreg x360-audio dma-ctrl #x04 :place *aud-dma-ctrl*)
(defdevreg x360-audio cur-idx  #x08 :place *aud-cur-idx*)
(defdevreg x360-audio last-idx #x0C :place *aud-last-idx*)
(defdevreg x360-audio int-stat #x10 :place *aud-int-stat*
  :write ((setq *aud-int-stat* (logand old (lognot v))) (audio-update-irq)))
(defdevreg x360-audio int-mask #x14 :place *aud-int-mask* :write ((audio-update-irq)))

(define-device-access x360-audio :read audio-r32 :write audio-w32 :reset audio-regs-reset)

;;; ---- XMA Decoder registers (0xEA001800, 1024 bytes) ---------------------------------------

(defdevice x360-xma :size #x400 :width 32 :order :le)
(defdevreg x360-xma ctx-base   #x000 :place *xma-ctx-base*)
(defdevreg x360-xma ctx-count  #x004 :place *xma-ctx-count*)
(defdevreg x360-xma int-stat   #x008 :place *xma-int-stat*
  :write ((setq *xma-int-stat* (logand old (lognot v))) (xma-update-irq)))
(defdevreg x360-xma int-mask   #x00C :place *xma-int-mask* :write ((xma-update-irq)))
(defdevreg x360-xma kick0      #x140 :access :wo :write ((xma-process-kick v)))
(defdevreg x360-xma kick1      #x144 :access :wo :write ((xma-process-kick v)))
(defdevreg x360-xma kick-clear #x150 :access :wo :write ((setq *xma-clear* v)))
(defdevreg x360-xma lock       #x240 :place *xma-lock*)
(defdevreg x360-xma clear      #x244 :place *xma-clear*)

(define-device-access x360-xma :read xma-r32 :write xma-w32 :reset xma-regs-reset)

(defun audio-reset ()
  (audio-regs-reset)
  (xma-regs-reset)
  (setq *aud-dma-base* 0 *aud-dma-ctrl* 0 *aud-cur-idx* 0 *aud-last-idx* 0
        *aud-int-stat* 0 *aud-int-mask* 0
        *xma-ctx-base* 0 *xma-ctx-count* 320 *xma-int-stat* 0 *xma-int-mask* 0
        *xma-lock* 0 *xma-clear* 0 *xma-kicks* 0)
  nil)

(defun audio-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #x3F)))
         (be-w (bswap 32 (audio-r32 (logand o #x3C)))))
    (declare (type u32 o be-w))
    (case bytes
      (4 be-w)
      (2 (wrap 16 (ash be-w (- (* 8 (- 2 (logand o 2)))))))
      (t (wrap 8  (ash be-w (- (* 8 (- 3 (logand o 3))))))))))

(defun audio-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #x3F)))
         (reg (logand o #x3C))
         (le-v (if (= reg #x10)
                   (mmio-le32-w1c o bytes v)
                   (mmio-le32-merge (audio-r32 reg) o bytes v))))
    (declare (type u32 o reg le-v))
    (audio-w32 reg le-v))
  nil)

(defun xma-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #x3FF)))
         (be-w (bswap 32 (xma-r32 (logand o #x3FC)))))
    (declare (type u32 o be-w))
    (case bytes
      (4 be-w)
      (2 (wrap 16 (ash be-w (- (* 8 (- 2 (logand o 2)))))))
      (t (wrap 8  (ash be-w (- (* 8 (- 3 (logand o 3))))))))))

(defun xma-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #x3FF)))
         (reg (logand o #x3FC))
         (le-v (if (or (= reg #x008) (= reg #x140) (= reg #x144) (= reg #x150))
                   (mmio-le32-w1c o bytes v)
                   (mmio-le32-merge (xma-r32 reg) o bytes v))))
    (declare (type u32 o reg le-v))
    (xma-w32 reg le-v))
  nil)

(defun say-audio ()
  (say 1 "x360: audio: dma=" (hex *aud-dma-base* 8) " xma-ctx=" (hex *xma-ctx-base* 8)
       " xma-kicks=" (udec *xma-kicks*))
  nil)
