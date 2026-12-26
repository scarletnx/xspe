;;;; scc.lisp - Philips SCC68070 on-chip peripherals (80001000h..8000807Fh).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [SCC68070UM] *(unverified)* and [MAME] (scc68070.cpp):
;;;;   80001001h       LIR   Latched Interrupt Request (PIR1..7)
;;;;   80002001h..2009h I2C  IDR, IAR, ISR, ICR, ICCR
;;;;   80002011h..201Fh UART UMR, USR, UCSR, UCR, UTH, URH
;;;;   80002020h..2029h TMR  TSR, TCR, RR, T0, T1, T2
;;;;   80002045h..2047h PICR PICR1 (I2C/T1/T2/T0), PICR2 (UART RX/TX, DMA1/2)
;;;;   80004000h..407Fh DMA  2-channel DMA (Ch1: +00h CDIC, Ch2: +40h general)
;;;;   80008000h..807Fh MMU  Status, Control, 8 segment descriptors

(in-package :sys.cdi)

;; Interrupt source indices for internal arbitration
(defconstant +scc-irq-ext1+    0)       ; External / LIR IN2 (MCD212 VDSC)
(defconstant +scc-irq-ext2+    1)       ; External / LIR IN4 (CDIC)
(defconstant +scc-irq-ext3+    2)       ; External / LIR IN5 (SLAVE MCU)
(defconstant +scc-irq-i2c+     3)       ; On-chip I2C
(defconstant +scc-irq-timer+   4)       ; On-chip Timer T0/T1/T2
(defconstant +scc-irq-uart-rx+ 5)       ; On-chip UART RX
(defconstant +scc-irq-uart-tx+ 6)       ; On-chip UART TX
(defconstant +scc-irq-dma1+    7)       ; On-chip DMA Ch1 (CDIC)
(defconstant +scc-irq-dma2+    8)       ; On-chip DMA Ch2

(declaim (type u8 *scc-lir* *scc-picr1* *scc-picr2*
               *i2c-idr* *i2c-iar* *i2c-isr* *i2c-icr* *i2c-iccr*
               *uart-umr* *uart-usr* *uart-ucsr* *uart-ucr* *uart-rxh* *uart-rxn*
               *tmr-tsr* *tmr-tcr* *mmu-stat* *mmu-ctrl*)
         (type u16 *tmr-rr* *tmr-t0* *tmr-t1* *tmr-t2* *scc-irq-pend*)
         (type u64 *scc-tx-chars* *scc-dma-xfers*)
         (type (simple-array u8 (64)) *uart-rx-fifo*)
         ;; 2 DMA channels (0 = Ch1, 1 = Ch2)
         (type (simple-array u8 (2)) *dma-csr* *dma-cer* *dma-dcr* *dma-ocr*
               *dma-scr* *dma-ccr* *dma-cpr* *dma-mfc* *dma-dfc*)
         (type (simple-array u16 (2)) *dma-mtc*)
         (type (simple-array u32 (2)) *dma-mar* *dma-dar*)
         ;; 8 MMU segment descriptors (4 words each: attr, len, unused, seg)
         (type (simple-array u16 (32)) *mmu-desc*))

(defparameter *scc-lir* 0)
(defparameter *scc-picr1* 0)
(defparameter *scc-picr2* 0)
(defparameter *scc-irq-pend* 0)
(defparameter *scc-tx-chars* 0)
(defparameter *scc-dma-xfers* 0)

;; I2C state
(defparameter *i2c-idr* 0)
(defparameter *i2c-iar* 0)
(defparameter *i2c-isr* 0)
(defparameter *i2c-icr* 0)
(defparameter *i2c-iccr* 0)

;; UART state (USR: bit 2 TxRDY, bit 3 TxEMT)
(defparameter *uart-umr* 0)
(defparameter *uart-usr* #x0C)
(defparameter *uart-ucsr* 0)
(defparameter *uart-ucr* 0)
(defparameter *uart-rxh* 0)
(defparameter *uart-rxn* 0)
(defparameter *uart-rx-fifo* (make-array 64 :element-type 'u8 :initial-element 0))

;; Timers T0 (free-running), T1, T2 and 16-bit Reload Register
(defparameter *tmr-tsr* 0)
(defparameter *tmr-tcr* 0)
(defparameter *tmr-rr* 0)
(defparameter *tmr-t0* 0)
(defparameter *tmr-t1* 0)
(defparameter *tmr-t2* 0)

;; 2-channel DMA
(defparameter *dma-csr* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *dma-cer* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *dma-dcr* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *dma-ocr* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *dma-scr* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *dma-ccr* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *dma-cpr* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *dma-mfc* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *dma-dfc* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *dma-mtc* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *dma-mar* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *dma-dar* (make-array 2 :element-type 'u32 :initial-element 0))

;; 8-segment MMU
(defparameter *mmu-stat* 0)
(defparameter *mmu-ctrl* 0)
(defparameter *mmu-desc* (make-array 32 :element-type 'u16 :initial-element 0))

(declaim (type (simple-array u8 (2)) *dma-active*))
(defparameter *dma-active* (make-array 2 :element-type 'u8 :initial-element 0))

(defun scc-reset ()
  (setq *scc-lir* 0 *scc-picr1* 0 *scc-picr2* 0 *scc-irq-pend* 0
        *scc-tx-chars* 0 *scc-dma-xfers* 0
        *i2c-idr* 0 *i2c-iar* 0 *i2c-isr* 0 *i2c-icr* 0 *i2c-iccr* 0
        *uart-umr* 0 *uart-usr* #x0C *uart-ucsr* 0 *uart-ucr* 0
        *uart-rxh* 0 *uart-rxn* 0
        *tmr-tsr* 0 *tmr-tcr* 0 *tmr-rr* 0 *tmr-t0* 0 *tmr-t1* 0 *tmr-t2* 0
        *mmu-stat* 0 *mmu-ctrl* 0)
  (dotimes (i 2)
    (setf (aref *dma-active* i) 0 (aref *dma-csr* i) 0 (aref *dma-cer* i) 0 (aref *dma-dcr* i) 0
          (aref *dma-ocr* i) 0 (aref *dma-scr* i) 0 (aref *dma-ccr* i) 0
          (aref *dma-cpr* i) 0 (aref *dma-mfc* i) 0 (aref *dma-dfc* i) 0
          (aref *dma-mtc* i) 0 (aref *dma-mar* i) 0 (aref *dma-dar* i) 0))
  (dotimes (i 32) (setf (aref *mmu-desc* i) 0))
  (setf (m68k-irq *cpu*) 0 (m68k-ivec *cpu*) +ivec-autovector+)
  nil)

;;; ---- Interrupt Priority Arbiter (LIR + PICR1 + PICR2) ----------------------

(defmacro scc-try-irq (bit level vec best-lvl best-vec)
  `(when (logbitp ,bit *scc-irq-pend*)
     (let ((l ,level))
       (declare (type u8 l))
       (when (> l ,best-lvl)
         (setq ,best-lvl l ,best-vec ,vec)))))

(defun scc-update-irq ()
  "Select highest-priority SCC68070 internal/external IRQ and assert on CPU."
  (let ((best-lvl 0)
        (best-vec +ivec-autovector+))
    (declare (type u8 best-lvl) (type u16 best-vec))
    ;; External CD-i board IRQs: VDSC (IPL 1), CDIC (IPL 4), SLAVE (IPL 5) [MAME] *(unverified)*
    (scc-try-irq +scc-irq-ext1+ 1 +ivec-autovector+ best-lvl best-vec)
    (scc-try-irq +scc-irq-ext2+ 4 +ivec-autovector+ best-lvl best-vec)
    (scc-try-irq +scc-irq-ext3+ 5 +ivec-autovector+ best-lvl best-vec)
    ;; On-chip peripherals: levels from PICR1/PICR2, vectors 56 + level (57..63) [SCC68070UM] *(unverified)*
    (let ((lvl-i2c (ldb (byte 3 4) *scc-picr1*))
          (lvl-tmr (ldb (byte 3 0) *scc-picr1*))
          (lvl-urx (ldb (byte 3 4) *scc-picr2*))
          (lvl-utx (ldb (byte 3 0) *scc-picr2*))
          (lvl-d1  (ldb (byte 3 0) (aref *dma-cpr* 0)))
          (lvl-d2  (ldb (byte 3 0) (aref *dma-cpr* 1))))
      (declare (type u8 lvl-i2c lvl-tmr lvl-urx lvl-utx lvl-d1 lvl-d2))
      (scc-try-irq +scc-irq-i2c+     lvl-i2c (+ 56 lvl-i2c) best-lvl best-vec)
      (scc-try-irq +scc-irq-timer+   lvl-tmr (+ 56 lvl-tmr) best-lvl best-vec)
      (scc-try-irq +scc-irq-uart-rx+ lvl-urx (+ 56 lvl-urx) best-lvl best-vec)
      (scc-try-irq +scc-irq-uart-tx+ lvl-utx (+ 56 lvl-utx) best-lvl best-vec)
      (when (logbitp 3 (aref *dma-ccr* 0))
        (scc-try-irq +scc-irq-dma1+ lvl-d1 (+ 56 lvl-d1) best-lvl best-vec))
      (when (logbitp 3 (aref *dma-ccr* 1))
        (scc-try-irq +scc-irq-dma2+ lvl-d2 (+ 56 lvl-d2) best-lvl best-vec)))
    (setf (m68k-irq *cpu*) best-lvl
          (m68k-ivec *cpu*) best-vec))
  nil)

(defun scc-irq-raise (src)
  (declare (type u8 src))
  (setq *scc-irq-pend* (logior *scc-irq-pend* (ash 1 src)))
  (scc-update-irq)
  nil)

(defun scc-irq-clear (src)
  (declare (type u8 src))
  (setq *scc-irq-pend* (logandc2 *scc-irq-pend* (ash 1 src)))
  (scc-update-irq)
  nil)

;;; ---- 2-Channel On-Chip DMA (80004000h..8000407Fh) --------------------------

(declaim (notinline cdi-bus-read8 cdi-bus-read16 cdi-bus-write8 cdi-bus-write16))

(defun scc-dma-trigger (ch)
  "Execute active SCC68070 DMA channel CH (0 or 1) transfer."
  (declare (type u8 ch))
  (let ((ccr (aref *dma-ccr* ch))
        (mtc (aref *dma-mtc* ch)))
    (declare (type u8 ccr) (type u16 mtc))
    (when (and (logbitp 7 ccr) (> mtc 0) (= (aref *dma-active* ch) 0)) ; STR=1
      (let* ((ocr (aref *dma-ocr* ch))
             (scr (aref *dma-scr* ch))
             (dir (ldb (byte 1 7) ocr))   ; 0: mem->dev, 1: dev->mem
             (size (ldb (byte 2 4) ocr))  ; 0: byte, 1: word
             (step (if (= size 1) 2 1))
             (mac (ldb (byte 2 2) scr))   ; 1: inc, 2: dec
             (dac (ldb (byte 2 0) scr))
             (mar (aref *dma-mar* ch))
             (dar (aref *dma-dar* ch)))
        (declare (type u8 ocr scr dir size step mac dac) (type u32 mar dar))
        ;; A bus write can reach this channel through either DMA controller register bank.
        (setf (aref *dma-active* ch) 1)
        (dotimes (i mtc)
          (if (= size 1)
              (if (= dir 1)
                  (cdi-bus-write16 mar (cdi-bus-read16 dar))
                  (cdi-bus-write16 dar (cdi-bus-read16 mar)))
              (if (= dir 1)
                  (cdi-bus-write8 mar (cdi-bus-read8 dar))
                  (cdi-bus-write8 dar (cdi-bus-read8 mar))))
          (cond ((= mac 1) (setq mar (wrap 32 (+ mar step))))
                ((= mac 2) (setq mar (wrap 32 (- mar step)))))
          (cond ((= dac 1) (setq dar (wrap 32 (+ dar step))))
                ((= dac 2) (setq dar (wrap 32 (- dar step))))))
        (setf (aref *dma-active* ch) 0
              (aref *dma-mar* ch) mar
              (aref *dma-dar* ch) dar
              (aref *dma-mtc* ch) 0
              (aref *dma-ccr* ch) (logandc2 ccr #x80) ; clear STR
              (aref *dma-csr* ch) (logior (aref *dma-csr* ch) #x80)) ; COC
        (setq *scc-dma-xfers* (wrap 64 (+ *scc-dma-xfers* 1)))
        (scc-irq-raise (if (= ch 0) +scc-irq-dma1+ +scc-irq-dma2+)))))
  nil)

(defun scc-dma-read (ch off)
  (declare (type u8 ch) (type u32 off))
  (case off
    (#x00 (aref *dma-csr* ch))
    (#x01 (aref *dma-cer* ch))
    (#x04 (aref *dma-dcr* ch))
    (#x05 (aref *dma-ocr* ch))
    (#x06 (aref *dma-scr* ch))
    (#x07 (aref *dma-ccr* ch))
    (#x0A (ldb (byte 8 8) (aref *dma-mtc* ch)))
    (#x0B (ldb (byte 8 0) (aref *dma-mtc* ch)))
    (#x0C (ldb (byte 8 24) (aref *dma-mar* ch)))
    (#x0D (ldb (byte 8 16) (aref *dma-mar* ch)))
    (#x0E (ldb (byte 8 8) (aref *dma-mar* ch)))
    (#x0F (ldb (byte 8 0) (aref *dma-mar* ch)))
    (#x14 (ldb (byte 8 24) (aref *dma-dar* ch)))
    (#x15 (ldb (byte 8 16) (aref *dma-dar* ch)))
    (#x16 (ldb (byte 8 8) (aref *dma-dar* ch)))
    (#x17 (ldb (byte 8 0) (aref *dma-dar* ch)))
    (#x25 (aref *dma-cpr* ch))
    (#x29 (aref *dma-mfc* ch))
    (#x31 (aref *dma-dfc* ch))
    (t 0)))

(defun scc-dma-write (ch off v)
  (declare (type u8 ch v) (type u32 off))
  (case off
    (#x00 (setf (aref *dma-csr* ch) (logandc2 (aref *dma-csr* ch) v))
          (when (= (logand (aref *dma-csr* ch) #x90) 0)
            (scc-irq-clear (if (= ch 0) +scc-irq-dma1+ +scc-irq-dma2+))))
    (#x04 (setf (aref *dma-dcr* ch) v))
    (#x05 (setf (aref *dma-ocr* ch) v))
    (#x06 (setf (aref *dma-scr* ch) v))
    (#x07 (setf (aref *dma-ccr* ch) v)
          (when (logbitp 4 v) ; SAB software abort
            (setf (aref *dma-ccr* ch) (logandc2 v #x90)))
          (when (and (logbitp 7 v) (= (ldb (byte 2 0) (aref *dma-ocr* ch)) 0))
            ;; Auto-request DMA runs immediately; external-request (CDIC) waits for trigger
            (scc-dma-trigger ch))
          (scc-update-irq))
    (#x0A (setf (aref *dma-mtc* ch) (dpb v (byte 8 8) (aref *dma-mtc* ch))))
    (#x0B (setf (aref *dma-mtc* ch) (dpb v (byte 8 0) (aref *dma-mtc* ch))))
    (#x0C (setf (aref *dma-mar* ch) (dpb v (byte 8 24) (aref *dma-mar* ch))))
    (#x0D (setf (aref *dma-mar* ch) (dpb v (byte 8 16) (aref *dma-mar* ch))))
    (#x0E (setf (aref *dma-mar* ch) (dpb v (byte 8 8) (aref *dma-mar* ch))))
    (#x0F (setf (aref *dma-mar* ch) (dpb v (byte 8 0) (aref *dma-mar* ch))))
    (#x14 (setf (aref *dma-dar* ch) (dpb v (byte 8 24) (aref *dma-dar* ch))))
    (#x15 (setf (aref *dma-dar* ch) (dpb v (byte 8 16) (aref *dma-dar* ch))))
    (#x16 (setf (aref *dma-dar* ch) (dpb v (byte 8 8) (aref *dma-dar* ch))))
    (#x17 (setf (aref *dma-dar* ch) (dpb v (byte 8 0) (aref *dma-dar* ch))))
    (#x25 (setf (aref *dma-cpr* ch) v) (scc-update-irq))
    (#x29 (setf (aref *dma-mfc* ch) v))
    (#x31 (setf (aref *dma-dfc* ch) v))
    (t nil))
  nil)

;;; ---- 16-bit Timers T0, T1, T2 (80002020h..80002029h) -----------------------

(defun scc-tick-line ()
  "Advance SCC68070 T0 (96-clock prescaled -> ~10 ticks per scanline) and match T1/T2."
  (let* ((old *tmr-t0*)
         (next (+ old 10)))
    (declare (type u32 old next))
    ;; Match T1 if enabled (TCR bits 7..6 != 0)
    (when (and (/= (ldb (byte 2 6) *tmr-tcr*) 0)
               (<= old *tmr-t1*) (< *tmr-t1* next))
      (setq *tmr-tsr* (logior *tmr-tsr* #x20))
      (scc-irq-raise +scc-irq-timer+))
    ;; Match T2 if enabled (TCR bits 3..2 != 0)
    (when (and (/= (ldb (byte 2 2) *tmr-tcr*) 0)
               (<= old *tmr-t2*) (< *tmr-t2* next))
      (setq *tmr-tsr* (logior *tmr-tsr* #x08))
      (scc-irq-raise +scc-irq-timer+))
    ;; T0 overflow -> reload from RR
    (if (>= next #x10000)
        (progn
          (setq *tmr-t0* *tmr-rr*
                *tmr-tsr* (logior *tmr-tsr* #x80))
          (scc-irq-raise +scc-irq-timer+))
        (setq *tmr-t0* (wrap 16 next))))
  nil)

;;; ---- Unified SCC68070 Peripheral Register Read/Write -----------------------

(defun scc-read-byte (off)
  "Read one byte from SCC68070 internal space at offset OFF from 80000000h."
  (declare (type u32 off))
  (cond
    ((= off #x1001) *scc-lir*)
    ;; I2C (80002001h..2009h)
    ((= off #x2001) *i2c-idr*)
    ((= off #x2003) *i2c-iar*)
    ((= off #x2005) *i2c-isr*)
    ((= off #x2007) *i2c-icr*)
    ((= off #x2009) *i2c-iccr*)
    ;; UART (80002011h..201Fh)
    ((= off #x2011) *uart-umr*)
    ((= off #x2013) (logior *uart-usr* (if (> *uart-rxn* 0) 1 0)))
    ((= off #x2015) *uart-ucsr*)
    ((= off #x2017) *uart-ucr*)
    ((= off #x201B) (if (= *uart-rxn* 0) 0
                        (let ((b (aref *uart-rx-fifo* *uart-rxh*)))
                          (setq *uart-rxh* (logand (+ *uart-rxh* 1) 63)
                                *uart-rxn* (- *uart-rxn* 1))
                          (when (= *uart-rxn* 0) (scc-irq-clear +scc-irq-uart-rx+))
                          b)))
    ;; Timers (80002020h..2029h)
    ((= off #x2020) *tmr-tsr*)
    ((= off #x2021) *tmr-tcr*)
    ((= off #x2022) (ldb (byte 8 8) *tmr-rr*))
    ((= off #x2023) (ldb (byte 8 0) *tmr-rr*))
    ((= off #x2024) (ldb (byte 8 8) *tmr-t0*))
    ((= off #x2025) (ldb (byte 8 0) *tmr-t0*))
    ((= off #x2026) (ldb (byte 8 8) *tmr-t1*))
    ((= off #x2027) (ldb (byte 8 0) *tmr-t1*))
    ((= off #x2028) (ldb (byte 8 8) *tmr-t2*))
    ((= off #x2029) (ldb (byte 8 0) *tmr-t2*))
    ;; PICR1 / PICR2
    ((= off #x2045) *scc-picr1*)
    ((= off #x2047) *scc-picr2*)
    ;; 2-channel DMA (80004000h..407Fh)
    ((and (>= off #x4000) (< off #x4040)) (scc-dma-read 0 (- off #x4000)))
    ((and (>= off #x4040) (< off #x4080)) (scc-dma-read 1 (- off #x4040)))
    ;; MMU (80008000h..807Fh)
    ((= off #x8000) *mmu-stat*)
    ((= off #x8001) *mmu-ctrl*)
    ((and (>= off #x8040) (< off #x8080))
     (let* ((idx (ash (- off #x8040) -1))
            (w (aref *mmu-desc* idx)))
       (declare (type u32 idx) (type u16 w))
       (if (= (logand off 1) 0) (ldb (byte 8 8) w) (ldb (byte 8 0) w))))
    (t 0)))

(defun scc-write-byte (off v)
  "Write one byte V to SCC68070 internal space at offset OFF from 80000000h."
  (declare (type u32 off) (type u8 v))
  (cond
    ((= off #x1001) (setq *scc-lir* v) (scc-update-irq))
    ;; I2C
    ((= off #x2001) (setq *i2c-idr* v))
    ((= off #x2003) (setq *i2c-iar* v))
    ((= off #x2005) (setq *i2c-isr* (logandc2 *i2c-isr* v))
                    (when (= *i2c-isr* 0) (scc-irq-clear +scc-irq-i2c+)))
    ((= off #x2007) (setq *i2c-icr* v))
    ((= off #x2009) (setq *i2c-iccr* v))
    ;; UART
    ((= off #x2011) (setq *uart-umr* v))
    ((= off #x2015) (setq *uart-ucsr* v))
    ((= off #x2017) (setq *uart-ucr* v))
    ((= off #x2019) (host-write-char v)
                    (setq *scc-tx-chars* (wrap 64 (+ *scc-tx-chars* 1)))
                    (scc-irq-raise +scc-irq-uart-tx+))
    ;; Timers
    ((= off #x2020) (setq *tmr-tsr* (logandc2 *tmr-tsr* v))
                    (when (= (logand *tmr-tsr* #xA8) 0) (scc-irq-clear +scc-irq-timer+)))
    ((= off #x2021) (setq *tmr-tcr* v))
    ((= off #x2022) (setq *tmr-rr* (dpb v (byte 8 8) *tmr-rr*)))
    ((= off #x2023) (setq *tmr-rr* (dpb v (byte 8 0) *tmr-rr*)))
    ((= off #x2024) (setq *tmr-t0* (dpb v (byte 8 8) *tmr-t0*)))
    ((= off #x2025) (setq *tmr-t0* (dpb v (byte 8 0) *tmr-t0*)))
    ((= off #x2026) (setq *tmr-t1* (dpb v (byte 8 8) *tmr-t1*)))
    ((= off #x2027) (setq *tmr-t1* (dpb v (byte 8 0) *tmr-t1*)))
    ((= off #x2028) (setq *tmr-t2* (dpb v (byte 8 8) *tmr-t2*)))
    ((= off #x2029) (setq *tmr-t2* (dpb v (byte 8 0) *tmr-t2*)))
    ;; PICR1 / PICR2
    ((= off #x2045) (setq *scc-picr1* v) (scc-update-irq))
    ((= off #x2047) (setq *scc-picr2* v) (scc-update-irq))
    ;; DMA
    ((and (>= off #x4000) (< off #x4040)) (scc-dma-write 0 (- off #x4000) v))
    ((and (>= off #x4040) (< off #x4080)) (scc-dma-write 1 (- off #x4040) v))
    ;; MMU
    ((= off #x8000) (setq *mmu-stat* (logandc2 *mmu-stat* v)))
    ((= off #x8001) (setq *mmu-ctrl* v))
    ((and (>= off #x8040) (< off #x8080))
     (let* ((idx (ash (- off #x8040) -1))
            (w (aref *mmu-desc* idx)))
       (declare (type u32 idx) (type u16 w))
       (setf (aref *mmu-desc* idx)
             (if (= (logand off 1) 0) (dpb v (byte 8 8) w) (dpb v (byte 8 0) w)))))
    (t nil))
  nil)

(defun scc-read (off bytes)
  (declare (type u32 off bytes))
  (let ((base (+ #x1000 off)))
    (declare (type u32 base))
    (case bytes
      (1 (scc-read-byte base))
      (2 (logior (ash (scc-read-byte base) 8) (scc-read-byte (+ base 1))))
      (t (logior (ash (scc-read-byte base) 24)
                 (ash (scc-read-byte (+ base 1)) 16)
                 (ash (scc-read-byte (+ base 2)) 8)
                 (scc-read-byte (+ base 3)))))))

(defun scc-write (off bytes v)
  (declare (type u32 off bytes v))
  (let ((base (+ #x1000 off)))
    (declare (type u32 base))
    (case bytes
      (1 (scc-write-byte base (wrap 8 v)))
      (2 (scc-write-byte base (ldb (byte 8 8) v))
         (scc-write-byte (+ base 1) (ldb (byte 8 0) v)))
      (t (scc-write-byte base (ldb (byte 8 24) v))
         (scc-write-byte (+ base 1) (ldb (byte 8 16) v))
         (scc-write-byte (+ base 2) (ldb (byte 8 8) v))
         (scc-write-byte (+ base 3) (ldb (byte 8 0) v)))))
  nil)
