;;;; holly.lisp - Holly System Bus (005F6800h-005F7CFFh) and SH-4 P4 on-chip peripherals (TMU, INTC, SCIF, DMAC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Holly System Bus registers:
;;;;   005F689Ch  SB_SBREV       Holly silicon revision (0000000Bh)
;;;;   005F6900h  SB_ISTNRM      Normal interrupt status (W1C: bit 2 Render Done,
;;;;                             bit 3 VBlank-in, bit 4 VBlank-out, bit 5 HBlank-in)
;;;;   005F6904h  SB_ISTEXT      External interrupt status
;;;;   005F6908h  SB_ISTERR      Error interrupt status (W1C)
;;;;   005F6910h..38h  SB_IML2/4/6 NRM/EXT/ERR masks -> SH-4 IRL 13/11/9
;;;;                             (INTEVT 3A0h / 360h / 320h)
;;;;   005F7C00h..18h  PVR DMA (SB_PDSTAR, SB_PDSTAP, SB_PDLEN, SB_PDDIR, SB_PDTSEL,
;;;;                             SB_PDEN, SB_PDST)
;;;;
;;;; SH-4 P4 peripherals:
;;;;   FFD00000h  INTC (ICR, IPRA, IPRB, IPRC)
;;;;   FFD80000h  TMU (TOCR, TSTR, TCOR0..2, TCNT0..2, TCR0..2)
;;;;   FFE80000h  SCIF serial console (SCFTDR2 captures TX bytes; SCFSR2 reads ready)

(in-package :sys.dc)

;; Holly normal interrupt bits (SB_ISTNRM)
(defconstant +ist-render-done+ #x00000004)
(defconstant +ist-vblank-in+   #x00000008)
(defconstant +ist-vblank-out+  #x00000010)
(defconstant +ist-hblank-in+   #x00000020)
(defconstant +ist-pvr-dma+     #x00080000)

(declaim (type u32 *sb-istnrm* *sb-istext* *sb-isterr*
               *sb-iml2nrm* *sb-iml2ext* *sb-iml2err*
               *sb-iml4nrm* *sb-iml4ext* *sb-iml4err*
               *sb-iml6nrm* *sb-iml6ext* *sb-iml6err*
               *sb-pdstar* *sb-pdstap* *sb-pdlen* *sb-pddir* *sb-pdtsel* *sb-pden*
               *sb-mdstar* *sb-mdtsel* *sb-mden* *sb-mdst*)
         (type (simple-array u32 (3)) *tmu-cor* *tmu-cnt*)
         (type (simple-array u16 (3)) *tmu-cr*)
         (type (simple-array u64 (3)) *tmu-start*)
         (type u8 *tmu-tstr* *tmu-tocr*)
         (type u16 *intc-icr* *intc-ipra* *intc-iprb* *intc-iprc* *scif-scr* *scif-fsr*))

(defparameter *sb-istnrm* 0)
(defparameter *sb-istext* 0)
(defparameter *sb-isterr* 0)
(defparameter *sb-iml2nrm* 0)
(defparameter *sb-iml2ext* 0)
(defparameter *sb-iml2err* 0)
(defparameter *sb-iml4nrm* 0)
(defparameter *sb-iml4ext* 0)
(defparameter *sb-iml4err* 0)
(defparameter *sb-iml6nrm* 0)
(defparameter *sb-iml6ext* 0)
(defparameter *sb-iml6err* 0)
(defparameter *sb-pdstar* 0)
(defparameter *sb-pdstap* 0)
(defparameter *sb-pdlen* 0)
(defparameter *sb-pddir* 0)
(defparameter *sb-pdtsel* 0)
(defparameter *sb-pden* 0)
(defparameter *sb-mdstar* 0)
(defparameter *sb-mdtsel* 0)
(defparameter *sb-mden* 0)
(defparameter *sb-mdst* 0)

(defparameter *tmu-cor* (make-array 3 :element-type 'u32 :initial-element #xFFFFFFFF))
(defparameter *tmu-cnt* (make-array 3 :element-type 'u32 :initial-element #xFFFFFFFF))
(defparameter *tmu-cr* (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmu-start* (make-array 3 :element-type 'u64 :initial-element 0))
(defparameter *tmu-tstr* 0)
(defparameter *tmu-tocr* 0)
(defparameter *intc-icr* 0)
(defparameter *intc-ipra* 0)
(defparameter *intc-iprb* 0)
(defparameter *intc-iprc* 0)
(defparameter *scif-scr* 0)
(defparameter *scif-fsr* #x0060)        ; TDFE | TEND ready

(defun holly-update-irqs ()
  "drive SH-4 IRQ level and INTEVT from Holly SB_IML6 / SB_IML4 / SB_IML2 masks"
  (let ((l6 (or (/= (logand *sb-istnrm* *sb-iml6nrm*) 0)
                (/= (logand *sb-istext* *sb-iml6ext*) 0)
                (/= (logand *sb-isterr* *sb-iml6err*) 0)))
        (l4 (or (/= (logand *sb-istnrm* *sb-iml4nrm*) 0)
                (/= (logand *sb-istext* *sb-iml4ext*) 0)
                (/= (logand *sb-isterr* *sb-iml4err*) 0)))
        (l2 (or (/= (logand *sb-istnrm* *sb-iml2nrm*) 0)
                (/= (logand *sb-istext* *sb-iml2ext*) 0)
                (/= (logand *sb-isterr* *sb-iml2err*) 0))))
    (cond (l6 (setf (sh-irq *cpu*) 6 (sh-ivec *cpu*) #x320))
          (l4 (setf (sh-irq *cpu*) 4 (sh-ivec *cpu*) #x360))
          (l2 (setf (sh-irq *cpu*) 2 (sh-ivec *cpu*) #x3A0))
          (t  (setf (sh-irq *cpu*) 0 (sh-ivec *cpu*) 0))))
  nil)

(defun holly-raise-nrm (bits)
  (declare (type u32 bits))
  (setq *sb-istnrm* (logior *sb-istnrm* bits))
  (holly-update-irqs)
  nil)

(defun holly-reset ()
  (setq *sb-istnrm* 0 *sb-istext* 0 *sb-isterr* 0
        *sb-iml2nrm* 0 *sb-iml2ext* 0 *sb-iml2err* 0
        *sb-iml4nrm* 0 *sb-iml4ext* 0 *sb-iml4err* 0
        *sb-iml6nrm* 0 *sb-iml6ext* 0 *sb-iml6err* 0
        *sb-pdstar* 0 *sb-pdstap* 0 *sb-pdlen* 0 *sb-pddir* 0 *sb-pdtsel* 0 *sb-pden* 0
        *sb-mdstar* 0 *sb-mdtsel* 0 *sb-mden* 0 *sb-mdst* 0
        *tmu-tstr* 0 *tmu-tocr* 0 *intc-icr* 0 *intc-ipra* 0 *intc-iprb* 0 *intc-iprc* 0
        *scif-scr* 0 *scif-fsr* #x0060 *scif-bytes* 0)
  (dotimes (i 3)
    (setf (aref *tmu-cor* i) #xFFFFFFFF
          (aref *tmu-cnt* i) #xFFFFFFFF
          (aref *tmu-cr* i) 0
          (aref *tmu-start* i) 0))
  (holly-update-irqs)
  nil)

(defun holly-pvr-dma ()
  "synchronous PVR DMA transfer between Main RAM (*SB-PDSTAR*) and VRAM (*SB-PDSTAP*)"
  (let* ((src (logand *sb-pdstar* #x00FFFFE0))
         (dst (logand *sb-pdstap* #x007FFFE0))
         (len (logand *sb-pdlen* #x00FFFFE0)))
    (declare (type u32 src dst len))
    (when (and (= *sb-pden* 1) (> len 0))
      (loop for i of-type u32 from 0 below len by 4 do
        (let ((r (+ +ram+ (logand (+ src i) #x00FFFFFF)))
              (v (+ +vram+ (logand (+ dst i) #x007FFFFF))))
          (declare (type u32 r v))
          (if (= *sb-pddir* 0)
              (mem-write 32 v (mem-read 32 r :le) :le)
              (mem-write 32 r (mem-read 32 v :le) :le)))))
    (holly-raise-nrm +ist-pvr-dma+))
  nil)

(defun sb-read32 (pa)
  (declare (type u32 pa))
  (let ((off (logand pa #x1FFF)))
    (declare (type u32 off))
    (case off
      (#x089C #x0000000B)               ; SB_SBREV (Holly)
      (#x0900 *sb-istnrm*)
      (#x0904 *sb-istext*)
      (#x0908 *sb-isterr*)
      (#x0910 *sb-iml2nrm*)
      (#x0914 *sb-iml2ext*)
      (#x0918 *sb-iml2err*)
      (#x0920 *sb-iml4nrm*)
      (#x0924 *sb-iml4ext*)
      (#x0928 *sb-iml4err*)
      (#x0930 *sb-iml6nrm*)
      (#x0934 *sb-iml6ext*)
      (#x0938 *sb-iml6err*)
      (#x0C04 *sb-mdstar*)
      (#x0C10 *sb-mdtsel*)
      (#x0C14 *sb-mden*)
      (#x0C18 *sb-mdst*)
      (#x101C #x50)                     ; GD-ROM status: DRDY | DSC
      (#x1C00 *sb-pdstar*)
      (#x1C04 *sb-pdstap*)
      (#x1C08 *sb-pdlen*)
      (#x1C0C *sb-pddir*)
      (#x1C10 *sb-pdtsel*)
      (#x1C14 *sb-pden*)
      (#x1C18 0)                        ; SB_PDST (complete)
      (t 0))))

(defun sb-write32 (pa v)
  (declare (type u32 pa v))
  (let ((off (logand pa #x1FFF)))
    (declare (type u32 off))
    (case off
      (#x0900 (setq *sb-istnrm* (logandc2 *sb-istnrm* v)) (holly-update-irqs))
      (#x0908 (setq *sb-isterr* (logandc2 *sb-isterr* v)) (holly-update-irqs))
      (#x0910 (setq *sb-iml2nrm* v) (holly-update-irqs))
      (#x0914 (setq *sb-iml2ext* v) (holly-update-irqs))
      (#x0918 (setq *sb-iml2err* v) (holly-update-irqs))
      (#x0920 (setq *sb-iml4nrm* v) (holly-update-irqs))
      (#x0924 (setq *sb-iml4ext* v) (holly-update-irqs))
      (#x0928 (setq *sb-iml4err* v) (holly-update-irqs))
      (#x0930 (setq *sb-iml6nrm* v) (holly-update-irqs))
      (#x0934 (setq *sb-iml6ext* v) (holly-update-irqs))
      (#x0938 (setq *sb-iml6err* v) (holly-update-irqs))
      (#x0C04 (setq *sb-mdstar* v))
      (#x0C10 (setq *sb-mdtsel* v))
      (#x0C14 (setq *sb-mden* v))
      (#x0C18 (setq *sb-mdst* 0))
      (#x1C00 (setq *sb-pdstar* v))
      (#x1C04 (setq *sb-pdstap* v))
      (#x1C08 (setq *sb-pdlen* v))
      (#x1C0C (setq *sb-pddir* (logand v 1)))
      (#x1C10 (setq *sb-pdtsel* v))
      (#x1C14 (setq *sb-pden* (logand v 1)))
      (#x1C18 (when (= (logand v 1) 1) (holly-pvr-dma)))
      (t nil)))
  nil)

;;; ---- SH-4 P4 on-chip peripherals (TMU, INTC, SCIF) -------------------------------------------

(defun tmu-prescale (ch)
  "SH-4 core cycles per TMU tick (Pphi = 50 MHz, prescaler /4, /16, /64, /256, /1024)"
  (declare (type u8 ch))
  (case (logand (aref *tmu-cr* ch) 7)
    (0 16)                              ; 50 MHz / 4 = 12.5 MHz -> 200 / 12.5 = 16 cycles
    (1 64)
    (2 256)
    (3 1024)
    (t 4096)))

(defun tmu-read-cnt (ch)
  (declare (type u8 ch))
  (if (logbitp ch *tmu-tstr*)
      (let* ((elapsed (floor (- *now* (aref *tmu-start* ch)) (tmu-prescale ch)))
             (cnt (aref *tmu-cnt* ch)))
        (declare (type u64 elapsed) (type u32 cnt))
        (wrap 32 (- cnt (wrap 32 elapsed))))
      (aref *tmu-cnt* ch)))

(defun p4-periph-read (a)
  (declare (type u32 a))
  (case a
    (#xFFD00000 *intc-icr*)
    (#xFFD00004 *intc-ipra*)
    (#xFFD00008 *intc-iprb*)
    (#xFFD0000C *intc-iprc*)
    (#xFFD80000 *tmu-tocr*)
    (#xFFD80004 *tmu-tstr*)
    (#xFFD80008 (aref *tmu-cor* 0))
    (#xFFD8000C (tmu-read-cnt 0))
    (#xFFD80010 (aref *tmu-cr* 0))
    (#xFFD80014 (aref *tmu-cor* 1))
    (#xFFD80018 (tmu-read-cnt 1))
    (#xFFD8001C (aref *tmu-cr* 1))
    (#xFFD80020 (aref *tmu-cor* 2))
    (#xFFD80024 (tmu-read-cnt 2))
    (#xFFD80028 (aref *tmu-cr* 2))
    (#xFFE80008 *scif-scr*)
    (#xFFE80010 *scif-fsr*)
    (t 0)))

(defun p4-periph-write (a v)
  (declare (type u32 a v))
  (case a
    (#xFFD00000 (setq *intc-icr* (logand v #xFFFF)))
    (#xFFD00004 (setq *intc-ipra* (logand v #xFFFF)))
    (#xFFD00008 (setq *intc-iprb* (logand v #xFFFF)))
    (#xFFD0000C (setq *intc-iprc* (logand v #xFFFF)))
    (#xFFD80000 (setq *tmu-tocr* (logand v #xFF)))
    (#xFFD80004
     (dotimes (ch 3)
       (let ((was (if (logbitp ch *tmu-tstr*) 1 0))
             (now (if (logbitp ch v) 1 0)))
         (declare (type u8 was now))
         (when (and (= was 1) (= now 0))
           (setf (aref *tmu-cnt* ch) (tmu-read-cnt ch)))
         (when (and (= was 0) (= now 1))
           (setf (aref *tmu-start* ch) *now*))))
     (setq *tmu-tstr* (logand v 7)))
    (#xFFD80008 (setf (aref *tmu-cor* 0) v))
    (#xFFD8000C (setf (aref *tmu-cnt* 0) v (aref *tmu-start* 0) *now*))
    (#xFFD80010 (setf (aref *tmu-cr* 0) (logand v #xFFFF)))
    (#xFFD80014 (setf (aref *tmu-cor* 1) v))
    (#xFFD80018 (setf (aref *tmu-cnt* 1) v (aref *tmu-start* 1) *now*))
    (#xFFD8001C (setf (aref *tmu-cr* 1) (logand v #xFFFF)))
    (#xFFD80020 (setf (aref *tmu-cor* 2) v))
    (#xFFD80024 (setf (aref *tmu-cnt* 2) v (aref *tmu-start* 2) *now*))
    (#xFFD80028 (setf (aref *tmu-cr* 2) (logand v #xFFFF)))
    (#xFFE80008 (setq *scif-scr* (logand v #xFFFF)))
    (#xFFE8000C (setq *scif-bytes* (+ *scif-bytes* 1))) ; SCFTDR2 TX byte
    (#xFFE80010 (setq *scif-fsr* #x0060))
    (t nil))
  nil)
