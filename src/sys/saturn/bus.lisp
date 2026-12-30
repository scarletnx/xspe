;;;; bus.lisp - Saturn dual SH-2 memory map and SH7604 on-chip peripherals (DIVU, FRT, INTC, DMAC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(declaim (type u64 *sat-unmapped*)
         (type u32 *sh-dmac-count*)
         (type u8 *dmac-busy*)
         (type (simple-array (unsigned-byte 32) (2)) *div-dvsr* *div-dvcr* *div-dvdnth* *div-dvdntl*)
         (type (simple-array (unsigned-byte 32) (4)) *dmac-sar* *dmac-dar* *dmac-tcr* *dmac-chcr*)
         (type (simple-array (unsigned-byte 8) (4)) *dmac-chcrm* *dmac-vcr* *dmac-drcr*)
         (type (simple-array (unsigned-byte 8) (2)) *dmac-dmaor* *dmac-dmaorm*
               *frt-tier* *frt-ftcsr* *frt-tcr* *frt-tocr*)
         (type (simple-array (unsigned-byte 16) (2)) *frt-icr* *frt-ocra* *frt-ocrb*
               *intc-ipra* *intc-iprb* *intc-vcra* *intc-vcrb* *intc-vcrc* *intc-vcrd*))

(defparameter *sat-unmapped* 0)
(defparameter *sh-dmac-count* 0)
(defparameter *dmac-busy* 0)
(defparameter *div-dvsr*   (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *div-dvcr*   (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *div-dvdnth* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *div-dvdntl* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dmac-sar*   (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dmac-dar*   (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dmac-tcr*   (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dmac-chcr*  (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dmac-chcrm* (make-array 4 :element-type '(unsigned-byte 8)  :initial-element 0))
(defparameter *dmac-vcr*   (make-array 4 :element-type '(unsigned-byte 8)  :initial-element 0))
(defparameter *dmac-drcr*  (make-array 4 :element-type '(unsigned-byte 8)  :initial-element 0))
(defparameter *dmac-dmaor* (make-array 2 :element-type '(unsigned-byte 8)  :initial-element 0))
(defparameter *dmac-dmaorm* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *frt-tier*   (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *frt-ftcsr*  (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *frt-tcr*    (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *frt-tocr*   (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *frt-icr*    (make-array 2 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *frt-ocra*   (make-array 2 :element-type '(unsigned-byte 16) :initial-element #xFFFF))
(defparameter *frt-ocrb*   (make-array 2 :element-type '(unsigned-byte 16) :initial-element #xFFFF))
(defparameter *intc-ipra*  (make-array 2 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *intc-iprb*  (make-array 2 :element-type '(unsigned-byte 16) :initial-element #x0F00))
(defparameter *intc-vcra*  (make-array 2 :element-type '(unsigned-byte 16) :initial-element #x6061))
(defparameter *intc-vcrb*  (make-array 2 :element-type '(unsigned-byte 16) :initial-element #x6263))
(defparameter *intc-vcrc*  (make-array 2 :element-type '(unsigned-byte 16) :initial-element #x6465))
(defparameter *intc-vcrd*  (make-array 2 :element-type '(unsigned-byte 16) :initial-element #x6600))

(declaim (notinline sat-read8 sat-read16 sat-read32 sat-write8 sat-write16 sat-write32))

(defun bus-reset ()
  (setq *sat-unmapped* 0 *sh-dmac-count* 0 *dmac-busy* 0)
  (dotimes (i 2)
    (setf (aref *div-dvsr* i) 0 (aref *div-dvcr* i) 0
          (aref *div-dvdnth* i) 0 (aref *div-dvdntl* i) 0
          (aref *dmac-dmaor* i) 0 (aref *dmac-dmaorm* i) 0
          (aref *frt-tier* i) 0 (aref *frt-ftcsr* i) 0
          (aref *frt-tcr* i) 0 (aref *frt-tocr* i) 0
          (aref *frt-icr* i) 0 (aref *frt-ocra* i) #xFFFF (aref *frt-ocrb* i) #xFFFF
          (aref *intc-ipra* i) 0 (aref *intc-iprb* i) #x0F00
          (aref *intc-vcra* i) #x6061 (aref *intc-vcrb* i) #x6263
          (aref *intc-vcrc* i) #x6465 (aref *intc-vcrd* i) #x6600))
  (dotimes (i 4)
    (setf (aref *dmac-sar* i) 0 (aref *dmac-dar* i) 0
          (aref *dmac-tcr* i) 0 (aref *dmac-chcr* i) 0
          (aref *dmac-chcrm* i) 0 (aref *dmac-vcr* i) 0 (aref *dmac-drcr* i) 0))
  nil)

(defun sat-frt-irq-level (c)
  (declare (type u8 c))
  (if (and (logbitp 7 (aref *frt-ftcsr* c))
           (logbitp 7 (aref *frt-tier* c)))
      (ldb (byte 4 8) (aref *intc-iprb* c))
      0))

(defun sat-frt-irq-vec (c)
  (declare (type u8 c))
  (ldb (byte 7 8) (aref *intc-vcrc* c)))

(defun sat-dmac-irq-ch (c)
  "Active SH7604 DMAC channel requesting IRQ on SH-2 core C (0 or 1; Ch0 wins ties), or 2 if none [YMIR], [MEDNAFEN-SS]."
  (declare (type u8 c))
  (let* ((base (ash c 1))
         (c0 (aref *dmac-chcr* base))
         (c1 (aref *dmac-chcr* (+ base 1))))
    (declare (type u8 base) (type u32 c0 c1))
    (cond ((= (logand c0 6) 6) 0)       ; TE=1 && IE=1 on Ch0
          ((= (logand c1 6) 6) 1)       ; TE=1 && IE=1 on Ch1
          (t 2))))

(defun sat-dmac-irq-level (c)
  (declare (type u8 c))
  (if (< (sat-dmac-irq-ch c) 2)
      (ldb (byte 4 8) (aref *intc-ipra* c))
      0))

(defun sat-dmac-irq-vec (c)
  (declare (type u8 c))
  (let ((ch (sat-dmac-irq-ch c)))
    (declare (type u8 ch))
    (if (< ch 2)
        (logand (aref *dmac-vcr* (+ (ash c 1) ch)) #x7F)
        0)))

(defun sat-update-onchip-irq (c)
  "Reflect on-chip FRT and DMAC interrupts onto SH-2 core C."
  (declare (type u8 c))
  (if (= c 1)
      (let ((flvl (sat-frt-irq-level 1))
            (dlvl (sat-dmac-irq-level 1))
            (lvl 0)
            (vec 0))
        (declare (type u8 flvl dlvl lvl vec))
        (when (> flvl lvl) (setq lvl flvl vec (sat-frt-irq-vec 1)))
        (when (> dlvl lvl) (setq lvl dlvl vec (sat-dmac-irq-vec 1)))
        (setf (sh-irq *ssh2*) lvl
              (sh-ivec *ssh2*) vec))
      (scu-update-irq))
  nil)

(defun sat-update-frt-irq (c)
  "Reflect FRT input-capture interrupt (MINIT/SINIT -> FTCSR.ICF & TIER.ICIE) onto SH-2 core C."
  (declare (type u8 c))
  (sat-update-onchip-irq c))

(defun sh7604-div32 (c dvdnt)
  "32-bit signed division DVDNT / DVSR for SH-2 core C."
  (declare (type u8 c) (type u32 dvdnt))
  (let ((dvsr (sext 32 (aref *div-dvsr* c)))
        (num (sext 32 dvdnt)))
    (declare (type (signed-byte 64) dvsr num))
    (if (= dvsr 0)
        (setf (aref *div-dvcr* c) (logior (aref *div-dvcr* c) 1)
              (aref *div-dvdntl* c) (if (< num 0) #x80000000 #x7FFFFFFF)
              (aref *div-dvdnth* c) dvdnt)
        (let ((q (truncate num dvsr))
              (r (rem num dvsr)))
          (declare (type (signed-byte 64) q r))
          (setf (aref *div-dvdntl* c) (wrap 32 q)
                (aref *div-dvdnth* c) (wrap 32 r)))))
  nil)

(defun sh7604-div64 (c dvdntl)
  "64-bit signed division (DVDNTH:DVDNTL) / DVSR for SH-2 core C."
  (declare (type u8 c) (type u32 dvdntl))
  (let ((dvsr (sext 32 (aref *div-dvsr* c)))
        (num (+ (ash (sext 32 (aref *div-dvdnth* c)) 32) dvdntl)))
    (declare (type (signed-byte 64) dvsr num))
    (if (= dvsr 0)
        (setf (aref *div-dvcr* c) (logior (aref *div-dvcr* c) 1)
              (aref *div-dvdntl* c) #x7FFFFFFF)
        (let ((q (truncate num dvsr))
              (r (rem num dvsr)))
          (declare (type (signed-byte 64) q r))
          (setf (aref *div-dvdntl* c) (wrap 32 q)
                (aref *div-dvdnth* c) (wrap 32 r)))))
  nil)

;;; ---- the SH7604's own registers, of the SH-2 that runs -----------------------------------------

;; the free-running timer, bytes: FRC counts with the clock, ICR is what the other SH-2's doorbell latched
(defdevice frt :size #x10 :width 8)
(defdevreg frt tier  #x0 :place (aref *frt-tier* *active-sh2*) :write ((sat-update-frt-irq *active-sh2*)))
(defdevreg frt ftcsr #x1 :place (aref *frt-ftcsr* *active-sh2*) :fields ((flags 0 8 :w0c))
  :write ((sat-update-frt-irq *active-sh2*)))
(defdevreg frt frc-h #x2 :access :ro :moves t :read (ldb (byte 8 11) *now*))
(defdevreg frt frc-l #x3 :access :ro :moves t :read (ldb (byte 8 3) *now*))
(defdevreg frt tcr   #x6 :place (aref *frt-tcr* *active-sh2*))
(defdevreg frt tocr  #x7 :place (aref *frt-tocr* *active-sh2*))
(defdevreg frt icr-h #x8 :access :ro :read (ldb (byte 8 8) (aref *frt-icr* *active-sh2*)))
(defdevreg frt icr-l #x9 :access :ro :read (ldb (byte 8 0) (aref *frt-icr* *active-sh2*)))
(define-device-access frt)

;; SH7604 on-chip INTC (FFFFFE60h..FFFFFE6Fh): IPRB (FRT priority) and VCRA..VCRD (FRT ICI vector)
(defdevice shintc :size #x10 :width 16)
(defdevreg shintc iprb #x0 :place (aref *intc-iprb* *active-sh2*) :write ((sat-update-frt-irq *active-sh2*)))
(defdevreg shintc vcra #x2 :place (aref *intc-vcra* *active-sh2*))
(defdevreg shintc vcrb #x4 :place (aref *intc-vcrb* *active-sh2*))
(defdevreg shintc vcrc #x6 :place (aref *intc-vcrc* *active-sh2*) :write ((sat-update-frt-irq *active-sh2*)))
(defdevreg shintc vcrd #x8 :place (aref *intc-vcrd* *active-sh2*))
(define-device-access shintc :read shintc-read16 :write shintc-write16)

;; the division unit, words: a write of the dividend divides, by 32 bits at 04h and by 64 at 14h
(defdevice divu :size #x20)
(defdevreg divu dvsr       #x00 :place (aref *div-dvsr* *active-sh2*))
(defdevreg divu dvdnt      #x04 :keep 0 :read (aref *div-dvdntl* *active-sh2*) :write ((sh7604-div32 *active-sh2* v)))
(defdevreg divu dvcr       #x08 :place (aref *div-dvcr* *active-sh2*))
(defdevreg divu dvdnth     #x10 :place (aref *div-dvdnth* *active-sh2*))
(defdevreg divu dvdntl     #x14 :keep 0 :read (aref *div-dvdntl* *active-sh2*) :write ((sh7604-div64 *active-sh2* v)))
(defdevreg divu dvdnth-too #x18 :place (aref *div-dvdnth* *active-sh2*))
(defdevreg divu dvdntl-too #x1C :place (aref *div-dvdntl* *active-sh2*))
(define-device-access divu)

;; SH7604 on-chip DMAC (FFFFFF80h..FFFFFFBFh, DRCR0/1 FFFFFE71h..72h, IPRA FFFFFEE2h)
;; Per-SH-2 core CH0/CH1 with level-sensitive trigger on CHCR.DE & DMAOR.DME, read-1-then-write-0
;; TE/AE/NMIF clearing, 1/2/4/16-byte transfers, and DMAC IRQ [YMIR], [MEDNAFEN-SS], [MAME], [LIBYAUL].

(defun sh-dmac-step-addr (addr mode step)
  (declare (type u32 addr step) (type u8 mode))
  (case mode
    (1 (wrap 32 (+ addr step)))
    (2 (wrap 32 (- addr step)))
    (t addr)))

(defun sh-dmac-run (c ch)
  "Execute synchronous auto-request SH7604 DMAC transfer on SH-2 core C, channel CH (0..1)."
  (declare (type u8 c ch))
  (when (/= *dmac-busy* 0) (return-from sh-dmac-run nil))
  (let* ((idx (+ (ash c 1) ch))
         (chcr (aref *dmac-chcr* idx))
         (dmaor (aref *dmac-dmaor* c)))
    (declare (type u8 idx dmaor) (type u32 chcr))
    ;; Level-sensitive trigger: DME=1, NMIF=0, AE=0, DE=1, TE=0, AR=1
    (unless (and (= (logand dmaor 7) 1)
                 (= (logand chcr 3) 1)
                 (logbitp 9 chcr))
      (return-from sh-dmac-run nil))
    (let* ((sar (aref *dmac-sar* idx))
           (dar (aref *dmac-dar* idx))
           (raw-tcr (logand (aref *dmac-tcr* idx) #xFFFFFF))
           (cnt (if (= raw-tcr 0) #x1000000 raw-tcr))
           (dm (ldb (byte 2 14) chcr))
           (sm (ldb (byte 2 12) chcr))
           (ts (ldb (byte 2 10) chcr))
           (align-mask (case ts (0 0) (1 1) (t 3))))
      (declare (type u32 sar dar raw-tcr cnt align-mask) (type u8 dm sm ts))
      ;; Address alignment error sets DMAOR.AE and halts DMA [MEDNAFEN-SS]
      (when (/= (logand (logior sar dar) align-mask) 0)
        (setf (aref *dmac-dmaor* c) (logior dmaor 4)
              (aref *dmac-dmaorm* c) (logior (aref *dmac-dmaorm* c) 4))
        (return-from sh-dmac-run nil))
      (setq *dmac-busy* 1)
      (case ts
        (0
         (loop while (> cnt 0) do
           (sat-write8 dar (sat-read8 sar))
           (setq sar (sh-dmac-step-addr sar sm 1)
                 dar (sh-dmac-step-addr dar dm 1)
                 cnt (- cnt 1))))
        (1
         (loop while (> cnt 0) do
           (sat-write16 dar (sat-read16 sar))
           (setq sar (sh-dmac-step-addr sar sm 2)
                 dar (sh-dmac-step-addr dar dm 2)
                 cnt (- cnt 1))))
        (2
         (loop while (> cnt 0) do
           (sat-write32 dar (sat-read32 sar))
           (setq sar (sh-dmac-step-addr sar sm 4)
                 dar (sh-dmac-step-addr dar dm 4)
                 cnt (- cnt 1))))
        (t
         ;; 16-byte burst: 4x32-bit read at SAR+0..+12 (SAR += 16), 4 writes stepping DAR by 0/+4/-4 [MEDNAFEN-SS]
         (let ((dmode (if (= dm 3) 2 dm)))
           (declare (type u8 dmode))
           (loop while (> cnt 0) do
             (let ((w0 (sat-read32 sar))
                   (w1 (sat-read32 (wrap 32 (+ sar 4))))
                   (w2 (sat-read32 (wrap 32 (+ sar 8))))
                   (w3 (sat-read32 (wrap 32 (+ sar 12)))))
               (declare (type u32 w0 w1 w2 w3))
               (setq sar (wrap 32 (+ sar 16)))
               (sat-write32 dar w0)
               (setq dar (sh-dmac-step-addr dar dmode 4) cnt (- cnt 1))
               (when (> cnt 0)
                 (sat-write32 dar w1)
                 (setq dar (sh-dmac-step-addr dar dmode 4) cnt (- cnt 1)))
               (when (> cnt 0)
                 (sat-write32 dar w2)
                 (setq dar (sh-dmac-step-addr dar dmode 4) cnt (- cnt 1)))
               (when (> cnt 0)
                 (sat-write32 dar w3)
                 (setq dar (sh-dmac-step-addr dar dmode 4) cnt (- cnt 1))))))))
      (setq *dmac-busy* 0)
      (setf (aref *dmac-sar* idx) sar
            (aref *dmac-dar* idx) dar
            (aref *dmac-tcr* idx) 0
            (aref *dmac-chcr* idx) (logior chcr 2)
            (aref *dmac-chcrm* idx) (logior (aref *dmac-chcrm* idx) 2))
      (setq *sh-dmac-count* (wrap 32 (+ *sh-dmac-count* 1)))
      (sat-update-onchip-irq c)))
  nil)

(defun sh-dmac-read32 (off)
  (declare (type u32 off))
  (let ((c *active-sh2*)
        (a (logand off #x3C)))
    (declare (type u8 c) (type u32 a))
    (case a
      (#x00 (aref *dmac-sar* (ash c 1)))
      (#x04 (aref *dmac-dar* (ash c 1)))
      (#x08 (aref *dmac-tcr* (ash c 1)))
      (#x0C (let ((idx (ash c 1)))
              (declare (type u8 idx))
              (setf (aref *dmac-chcrm* idx) 0)
              (aref *dmac-chcr* idx)))
      (#x10 (aref *dmac-sar* (+ (ash c 1) 1)))
      (#x14 (aref *dmac-dar* (+ (ash c 1) 1)))
      (#x18 (aref *dmac-tcr* (+ (ash c 1) 1)))
      (#x1C (let ((idx (+ (ash c 1) 1)))
              (declare (type u8 idx))
              (setf (aref *dmac-chcrm* idx) 0)
              (aref *dmac-chcr* idx)))
      (#x20 (aref *dmac-vcr* (ash c 1)))
      (#x28 (aref *dmac-vcr* (+ (ash c 1) 1)))
      (#x30 (setf (aref *dmac-dmaorm* c) 0)
            (aref *dmac-dmaor* c))
      (t 0))))

(defun sh-dmac-write-chcr (c ch v)
  "Write CHCRn with hardware TE rule: software cannot set TE=1, and clearing TE requires a prior read [MEDNAFEN-SS]."
  (declare (type u8 c ch) (type u32 v))
  (let* ((idx (+ (ash c 1) ch))
         (old (aref *dmac-chcr* idx))
         (keep-te (logand old (logior (logand v 2) (aref *dmac-chcrm* idx))))
         (nv (logior (logand v #xFFFD) keep-te)))
    (declare (type u8 idx) (type u32 old keep-te nv))
    (setf (aref *dmac-chcr* idx) nv)
    (sat-update-onchip-irq c)
    (sh-dmac-run c ch))
  nil)

(defun sh-dmac-write32 (off v)
  (declare (type u32 off v))
  (let ((c *active-sh2*)
        (a (logand off #x3C)))
    (declare (type u8 c) (type u32 a))
    (case a
      (#x00 (setf (aref *dmac-sar* (ash c 1)) v))
      (#x04 (setf (aref *dmac-dar* (ash c 1)) v))
      (#x08 (setf (aref *dmac-tcr* (ash c 1)) (logand v #xFFFFFF)))
      (#x0C (sh-dmac-write-chcr c 0 v))
      (#x10 (setf (aref *dmac-sar* (+ (ash c 1) 1)) v))
      (#x14 (setf (aref *dmac-dar* (+ (ash c 1) 1)) v))
      (#x18 (setf (aref *dmac-tcr* (+ (ash c 1) 1)) (logand v #xFFFFFF)))
      (#x1C (sh-dmac-write-chcr c 1 v))
      (#x20 (setf (aref *dmac-vcr* (ash c 1)) (ldb (byte 7 0) v))
            (sat-update-onchip-irq c))
      (#x28 (setf (aref *dmac-vcr* (+ (ash c 1) 1)) (ldb (byte 7 0) v))
            (sat-update-onchip-irq c))
      (#x30 (let* ((v4 (ldb (byte 4 0) v))
                   (old (aref *dmac-dmaor* c))
                   (keep-err (logand old (logior (logand v4 6) (aref *dmac-dmaorm* c))))
                   (nv (logior (logand v4 9) keep-err)))
              (declare (type u8 v4 old keep-err nv))
              (setf (aref *dmac-dmaor* c) nv)
              (sh-dmac-run c 0)
              (sh-dmac-run c 1)))))
  nil)

(defun sh-drcr-read8 (off)
  (declare (type u32 off))
  (let ((c *active-sh2*))
    (declare (type u8 c))
    (case off
      (1 (aref *dmac-drcr* (ash c 1)))
      (2 (aref *dmac-drcr* (+ (ash c 1) 1)))
      (t 0))))

(defun sh-drcr-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let ((c *active-sh2*))
    (declare (type u8 c))
    (case off
      (1 (setf (aref *dmac-drcr* (ash c 1)) (logand v 3)))
      (2 (setf (aref *dmac-drcr* (+ (ash c 1) 1)) (logand v 3)))))
  nil)

(defun sh-ipra-read8 (off)
  (declare (type u32 off))
  (let ((w (aref *intc-ipra* *active-sh2*)))
    (declare (type u16 w))
    (if (= (logand off 1) 0) (ldb (byte 8 8) w) (ldb (byte 8 0) w))))

(defun sh-ipra-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let* ((c *active-sh2*)
         (old (aref *intc-ipra* c))
         (nw (if (= (logand off 1) 0)
                 (logior (ash v 8) (logand old #x00F0))
                 (logior (logand old #xFF00) (logand v #xF0)))))
    (declare (type u8 c) (type u16 old nw))
    (setf (aref *intc-ipra* c) nw)
    (sat-update-onchip-irq c))
  nil)

(defun sat-unmapped ()
  (setq *sat-unmapped* (+ *sat-unmapped* 1))
  0)

(defun sat-doorbell (c v)
  "a write latches SH-2 C's FRT input capture flag (FTCSR bit 7) and updates its FRT ICI IRQ"
  (declare (type u8 c) (type u32 v))
  (setf (aref *frt-ftcsr* c) (logior (aref *frt-ftcsr* c) #x80)
        (aref *frt-icr* c) (ldb (byte 16 0) v))
  (sat-update-frt-irq c)
  nil)

;;; ---- the map --------------------------------------------------------------------------------
;; Below 40000000h the chips repeat every 128 MiB (the :decode lines). Each SH-2 has its own cache RAM.

(defbusmap sat (:bits 32 :sizes (8 16 32) :order :be :aligned t
                :default (:read (sat-unmapped) :write (sat-unmapped)))
  (wramh  (:decode #xC7F00000 #x06000000) :ram +wramh-base+ :mirror #x100000 :after-write (sat-note-wramh-write off))
  ;; the recompiler reads code in High Work RAM alone (DEFINE-CODE-WATCH), so the other RAM windows need no word to it
  (wraml  (:decode #xC7F00000 #x00200000) :ram +wraml-base+ :mirror #x100000 :after-write nil)
  (bios   (:decode #xC7F80000 #x00000000) :rom +bios-base+ :mirror #x80000)
  (cache0 #xC0000000 #x1000 :ram +cache-ram0+ :when (= *active-sh2* 0) :after-write nil)
  (cache1 #xC0000000 #x1000 :ram +cache-ram1+ :after-write nil)
  (vdp1-vram (:decode #xC7F80000 #x05C00000) :ram +vdp1-vram+ :mirror #x80000 :before-write (saturn-vdp-sync-vram) :after-write nil)
  (vdp2-vram (:decode #xC7F80000 #x05E00000) :ram +vdp2-vram+ :mirror #x80000 :after-write nil)
  (vdp1-fb   (:decode #xC7FC0000 #x05C80000) :ram +vdp1-fb+ :mirror #x40000 :before (saturn-vdp-sync-all) :after-write nil)
  (vdp2-cram (:decode #xC7FFF000 #x05F00000) :ram +vdp2-cram+ :mirror #x1000 :after-write nil)
  (scsp-ram  (:decode #xC7F80000 #x05A00000) :ram +scsp-ram+ :mirror #x80000 :before (saturn-scsp-sync-all) :after-write nil)
  (backup    (:decode #xC7FF0000 #x00180000) :ram +bup-ram+ :mirror #x10000 :after-write nil)
  (divu   #xFFFFFF00 #x20 :sizes (32) :read (divu-read off) :write (divu-write off v))
  (dmac   #xFFFFFF80 #x40 :sizes (32) :read (sh-dmac-read32 off) :write (sh-dmac-write32 off v))
  (bcr1-m #xFFFFFFE0 #x04 :sizes (32) :read 0 :write :ignored :when (= *active-sh2* 0))
  (bcr1-s #xFFFFFFE0 #x04 :sizes (32) :read #x8000 :write :ignored)
  (frt    #xFFFFFE10 #x10 :sizes (8 16) :width 8 :read (frt-read off) :write (frt-write off v))
  (shintc #xFFFFFE60 #x10 :sizes (16) :width 16 :read (shintc-read16 off) :write (shintc-write16 off v))
  (drcr   #xFFFFFE70 #x04 :sizes (8) :width 8 :read (sh-drcr-read8 off) :write (sh-drcr-write8 off v))
  (ipra   #xFFFFFEE2 #x02 :sizes (8 16) :width 8 :read (sh-ipra-read8 off) :write (sh-ipra-write8 off v))
  (onchip #xFFFFFE00 #x200 :read 0 :write :ignored)
  ;; a size that a chip does not take goes on to the default: it counts as unmapped and reads 0
  (scu    (:decode #xC7FFFF00 #x05FE0000) :read (scu-read32 off) :width 32 :part :read :mirror #x100)
  (scu-w  (:decode #xC7FFFF00 #x05FE0000) :write (scu-write32 off v) :sizes (32) :mirror #x100)
  (vdp2   (:decode #xC7FFFE00 #x05F80000) :read (vdp2-read16 off) :width 16 :part :read :mirror #x200)
  (vdp2-w (:decode #xC7FFFE00 #x05F80000) :write (vdp2-write16 off v) :width 16 :sizes (16 32) :mirror #x200)
  (vdp1   (:decode #xC7FFFFE0 #x05D00000) :read (vdp1-read16 off) :width 16 :part :read :mirror #x20)
  (vdp1-w (:decode #xC7FFFFE0 #x05D00000) :write (vdp1-write16 off v) :width 16 :sizes (16 32) :mirror #x20)
  (smpc   (:decode #xC7FFFF80 #x00100000) :sizes (8) :read (smpc-read8 off) :write (smpc-write8 off v) :mirror #x80)
  (minit  (:decode #xC7800000 #x01000000) :sizes (16 32) :write (sat-doorbell 1 v))
  (sinit  (:decode #xC7800000 #x01800000) :sizes (16 32) :write (sat-doorbell 0 v))
  (sound-b (:decode #xC7F00000 #x05B00000) :sizes (8) :mirror #x1000 :before (saturn-scsp-sync-all)
           :read (scsp-read8 off) :write (scsp-write8 off v))
  (sound-w (:decode #xC7F00000 #x05B00000) :width 16 :sizes (16 32) :mirror #x1000 :before (saturn-scsp-sync-all)
           :read (scsp-read16 off) :write (scsp-write16 off v))
  (cd     (:decode #xC7F00000 #x05800000) :width 16 :sizes (16 32)
          :read (cdb-read16 off) :write (cdb-write16 off v)))

(defun sat-peek32 (pa)
  "the monitor's read; it is SAT-READ32, with what that does to a device and to *SAT-UNMAPPED*"
  (declare (type u32 pa))
  (sat-read32 pa))

;;; ---- XSPE_SH_BUS hooks (redefine ISA.SH:SH-BUS-*) ------------------------------------------

(defun sh-bus-read8 (a)   (declare (type u32 a)) (sat-read8 a))
(defun sh-bus-read16 (a)  (declare (type u32 a)) (sat-read16 a))
(defun sh-bus-read32 (a)  (declare (type u32 a)) (sat-read32 a))
(defun sh-bus-write8 (a v)  (declare (type u32 a) (type u8 v))  (sat-write8 a v))
(defun sh-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (sat-write16 a v))
(defun sh-bus-write32 (a v) (declare (type u32 a v))            (sat-write32 a v))
