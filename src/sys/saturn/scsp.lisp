;;;; scsp.lisp - Saturn SCSP (YMF292-F) sound processor and M68EC000 sound CPU (isa.m68k).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative description of the Saturn SCSP registers (05B00000h..05B00FFFh on SH-2,
;;;; 100000h..1FFFFFh mirrored every 4 KiB on M68EC000), 44.1 kHz Timers A/B/C, 68k SCILV0..2
;;;; IPL routing, SH-2 SCU Sound Request IRQ (bit 6, vec 46h), SCSP DMA, and the M68EC000
;;;; sound CPU bus (000000h..07FFFFh = 512 KiB Sound RAM) ([MAME], [MEDNAFEN-SS], [YMIR], [LIBYAUL]).

(in-package :sys.saturn)

(defconstant +scsp-irq-midi-in+  #x0008) ; bit 3
(defconstant +scsp-irq-dma+      #x0010) ; bit 4
(defconstant +scsp-irq-cpu+      #x0020) ; bit 5 (manual W1S in SCIPD/MCIPD)
(defconstant +scsp-irq-tima+     #x0040) ; bit 6
(defconstant +scsp-irq-timb+     #x0080) ; bit 7
(defconstant +scsp-irq-timc+     #x0100) ; bit 8
(defconstant +scsp-irq-midi-out+ #x0200) ; bit 9
(defconstant +scsp-irq-sample+   #x0400) ; bit 10 (44.1 kHz 1-Fs)

(declaim (type m68k *m68k*)
         (type u64 *m68k-insns*)
         (type u32 *scsp-samp-acc* *scsp-sample-cnt* *scsp-key-on* *scsp-dma-cnt* *scsp-dmea*)
         (type u16 *scsp-scieb* *scsp-scipd* *scsp-mcieb* *scsp-mcipd*
               *scsp-drga* *scsp-dtlg* *scsp-dma-ctl*)
         (type u8 *scsp-mslc* *scsp-scilv0* *scsp-scilv1* *scsp-scilv2* *scsp-mc-irq-line*)
         (type (simple-array (unsigned-byte 16) (2048)) *scsp-regs*)
         (type (simple-array (unsigned-byte 8) (3)) *scsp-tim-ctl* *scsp-tim-cnt*))
(declaim (notinline scsp-write16))

(defparameter *m68k* (make-m68k))
(defparameter *m68k-insns* 0)
(defparameter *scsp-samp-acc* 0)
(defparameter *scsp-sample-cnt* 0)
(defparameter *scsp-key-on* 0)
(defparameter *scsp-dma-cnt* 0)
(defparameter *scsp-dmea* 0)
(defparameter *scsp-drga* 0)
(defparameter *scsp-dtlg* 0)
(defparameter *scsp-dma-ctl* 0)
(defparameter *scsp-mslc* 0)
(defparameter *scsp-scieb* 0)
(defparameter *scsp-scipd* 0)
(defparameter *scsp-scilv0* 0)
(defparameter *scsp-scilv1* 0)
(defparameter *scsp-scilv2* 0)
(defparameter *scsp-mcieb* 0)
(defparameter *scsp-mcipd* 0)
(defparameter *scsp-mc-irq-line* 0)
(defparameter *scsp-regs* (make-array 2048 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *scsp-tim-ctl* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *scsp-tim-cnt* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))

(defun scsp-reset ()
  (setq *m68k-insns* 0 *scsp-samp-acc* 0 *scsp-sample-cnt* 0 *scsp-key-on* 0
        *scsp-dma-cnt* 0 *scsp-dmea* 0 *scsp-drga* 0 *scsp-dtlg* 0 *scsp-dma-ctl* 0
        *scsp-mslc* 0 *scsp-scieb* 0 *scsp-scipd* 0 *scsp-scilv0* 0 *scsp-scilv1* 0 *scsp-scilv2* 0
        *scsp-mcieb* 0 *scsp-mcipd* 0 *scsp-mc-irq-line* 0)
  (dotimes (i 2048) (setf (aref *scsp-regs* i) 0))
  (dotimes (i 3)
    (setf (aref *scsp-tim-ctl* i) 0 (aref *scsp-tim-cnt* i) 0))
  (setf (m68k-irq *m68k*) 0
        (m68k-ivec *m68k*) +ivec-autovector+
        (m68k-stop *m68k*) 0)
  nil)

;;; ---- Interrupt routing: SCILV0..2 -> 68k IPL (0..7) and MCIPD/MCIEB -> SCU bit 6 ----------

(defun scsp-update-irqs ()
  "Compute 68k IPL from SCIPD/SCIEB/SCILV0..2 and assert SCU Sound Request on MCIPD/MCIEB 0->1 edge."
  (let* ((pend (logand *scsp-scipd* *scsp-scieb*))
         (active8 (logior (logand pend #xFF)
                          (if (/= (logand pend #x700) 0) #x80 0)))
         (best 0))
    (declare (type u16 pend) (type u8 active8 best))
    (dotimes (k 8)
      (when (logbitp k active8)
        (let ((lvl (logior (if (logbitp k *scsp-scilv0*) 1 0)
                           (if (logbitp k *scsp-scilv1*) 2 0)
                           (if (logbitp k *scsp-scilv2*) 4 0))))
          (declare (type u8 lvl))
          (when (> lvl best) (setq best lvl)))))
    (setf (m68k-irq *m68k*) best
          (m68k-ivec *m68k*) +ivec-autovector+))
  (let ((mc-line (if (/= (logand *scsp-mcipd* *scsp-mcieb*) 0) 1 0)))
    (declare (type u8 mc-line))
    (when (and (= mc-line 1) (= *scsp-mc-irq-line* 0))
      (scu-raise-irq +scu-irq-sound+))
    (setq *scsp-mc-irq-line* mc-line))
  nil)

(defun scsp-raise-irq (mask)
  (declare (type u16 mask))
  (setq *scsp-scipd* (logior *scsp-scipd* (logand mask #x07FF))
        *scsp-mcipd* (logior *scsp-mcipd* (logand mask #x07FF)))
  (scsp-update-irqs)
  nil)

;;; ---- SCSP DMA (412h DMEA lo, 414h DMEA hi / DRGA, 416h DTLG / DGATE / DDIR / DEXE) --------

(defun scsp-run-dma ()
  "Execute synchronous SCSP DMA between Sound RAM (DMEA) and SCSP registers (DRGA) [MEDNAFEN-SS], [YMIR]."
  (let* ((dgate (if (logbitp 14 *scsp-dma-ctl*) 1 0))
         (ddir (if (logbitp 13 *scsp-dma-ctl*) 1 0))
         (ram-off (logand *scsp-dmea* #x7FFFE))
         (reg-off (logand *scsp-drga* #x0FFE))
         (words (ash (logand *scsp-dtlg* #x0FFE) -1)))
    (declare (type u8 dgate ddir) (type u32 ram-off reg-off words))
    (dotimes (i words)
      (let ((ra (+ +scsp-ram+ (logand ram-off #x7FFFE)))
            (ro (logand reg-off #x0FFE))
            (ri (ash (logand reg-off #x0FFE) -1)))
        (declare (type u32 ra ro ri))
        (if (= ddir 0)
            ;; RAM -> Reg (or zero fill if DGATE=1); route through scsp-write16 (skipping DMA regs 412h..416h)
            (let ((val (if (= dgate 1) 0 (mem-read 16 ra))))
              (declare (type u16 val))
              (unless (and (>= ro #x412) (<= ro #x416))
                (scsp-write16 ro val)))
            ;; Reg -> RAM (or zero fill if DGATE=1)
            (mem-write 16 ra (if (= dgate 1) 0 (aref *scsp-regs* ri))))
        (setq ram-off (logand (+ ram-off 2) #x7FFFE)
              reg-off (logand (+ reg-off 2) #x0FFE))))
    (setq *scsp-dmea* ram-off
          *scsp-drga* (wrap 16 reg-off)
          *scsp-dma-ctl* (logand *scsp-dma-ctl* #xEFFF)
          *scsp-dma-cnt* (+ *scsp-dma-cnt* 1))
    (scsp-raise-irq +scsp-irq-dma+))
  nil)

;;; ---- SCSP register read/write (16-bit and byte-exact 8-bit) -------------------------------

(defun scsp-key-exec ()
  "Latch KYONB (bit 11 of slot reg 00h) across all 32 slots on KYONEX write."
  (let ((mask 0))
    (declare (type u32 mask))
    (dotimes (s 32)
      (when (logbitp 11 (aref *scsp-regs* (ash s 4)))
        (setq mask (logior mask (ash 1 s)))))
    (setq *scsp-key-on* mask))
  nil)

(defun scsp-read16 (off)
  (declare (type u32 off))
  (let ((a (logand off #x0FFE)))
    (declare (type u32 a))
    (case a
      (#x400 (aref *scsp-regs* (ash a -1)))             ; MEM4MB/DAC18B/MVOL (VER bits 7..4 always 0)
      (#x402 (aref *scsp-regs* (ash a -1)))             ; RBL/RBP
      (#x404 #x0900)                                    ; MOEMP=1, MIEMP=1 (MIDI FIFOs empty)
      (#x408 (if (logbitp *scsp-mslc* *scsp-key-on*)
                 (wrap 16 (ash (logand (ash *scsp-sample-cnt* -12) #xF) 7)) ; active: CA, SGC=0, EG=0
                 #x007F))                               ; key-off: SGC=3 (Release), EG=1Fh (silent)
      (#x416 (logand *scsp-dma-ctl* #x7000))            ; DGATE/DDIR/DEXE
      (#x41E *scsp-scieb*)
      (#x420 *scsp-scipd*)
      (#x424 *scsp-scilv0*)
      (#x426 *scsp-scilv1*)
      (#x428 *scsp-scilv2*)
      (#x42A *scsp-mcieb*)
      (#x42C *scsp-mcipd*)
      (t (if (and (>= a #x400) (< a #x430))
             0
             (aref *scsp-regs* (ash a -1)))))))

(defun scsp-write16 (off v)
  (declare (type u32 off) (type u16 v))
  (let ((a (logand off #x0FFE)))
    (declare (type u32 a))
    (cond
      ((< a #x400)
       (setf (aref *scsp-regs* (ash a -1)) v)
       (when (and (= (logand a #x1E) 0) (logbitp 12 v))
         (setf (aref *scsp-regs* (ash a -1)) (logand v #xEFFF))
         (scsp-key-exec)))
      ((< a #x430)
       (case a
         (#x400 (setf (aref *scsp-regs* (ash a -1)) (logand v #x030F)))
         (#x402 (setf (aref *scsp-regs* (ash a -1)) (logand v #x01FF)))
         (#x408 (setq *scsp-mslc* (ldb (byte 5 11) v)))
         (#x412 (setq *scsp-dmea* (logior (logand *scsp-dmea* #xF0000) (logand v #xFFFE))))
         (#x414 (setq *scsp-dmea* (logior (ash (ldb (byte 4 12) v) 16) (logand *scsp-dmea* #xFFFE))
                      *scsp-drga* (logand v #x0FFE)))
         (#x416 (setq *scsp-dtlg* (logand v #x0FFE)
                      *scsp-dma-ctl* (logand v #x7000))
                (when (logbitp 12 v) (scsp-run-dma)))
         (#x418 (setf (aref *scsp-tim-ctl* 0) (ldb (byte 3 8) v)
                      (aref *scsp-tim-cnt* 0) (ldb (byte 8 0) v)))
         (#x41A (setf (aref *scsp-tim-ctl* 1) (ldb (byte 3 8) v)
                      (aref *scsp-tim-cnt* 1) (ldb (byte 8 0) v)))
         (#x41C (setf (aref *scsp-tim-ctl* 2) (ldb (byte 3 8) v)
                      (aref *scsp-tim-cnt* 2) (ldb (byte 8 0) v)))
         (#x41E (setq *scsp-scieb* (logand v #x07FF)) (scsp-update-irqs))
         (#x420 (when (logbitp 5 v)
                  (setq *scsp-scipd* (logior *scsp-scipd* +scsp-irq-cpu+))
                  (scsp-update-irqs)))
         (#x422 (setq *scsp-scipd* (logandc2 *scsp-scipd* (logand v #x07FF)))
                (scsp-update-irqs))
         (#x424 (setq *scsp-scilv0* (ldb (byte 8 0) v)) (scsp-update-irqs))
         (#x426 (setq *scsp-scilv1* (ldb (byte 8 0) v)) (scsp-update-irqs))
         (#x428 (setq *scsp-scilv2* (ldb (byte 8 0) v)) (scsp-update-irqs))
         (#x42A (setq *scsp-mcieb* (logand v #x07FF)) (scsp-update-irqs))
         (#x42C (when (logbitp 5 v)
                  (setq *scsp-mcipd* (logior *scsp-mcipd* +scsp-irq-cpu+))
                  (scsp-update-irqs)))
         (#x42E (setq *scsp-mcipd* (logandc2 *scsp-mcipd* (logand v #x07FF)))
                (scsp-update-irqs))))
      (t (setf (aref *scsp-regs* (ash a -1)) v))))
  nil)

(defun scsp-read8 (off)
  (declare (type u32 off))
  (let ((w (scsp-read16 (logand off #x0FFE))))
    (declare (type u16 w))
    (if (= (logand off 1) 0) (ldb (byte 8 8) w) (ldb (byte 8 0) w))))

(defun scsp-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let* ((a (logand off #x0FFE))
         (odd (logand off 1)))
    (declare (type u32 a odd))
    (cond
      ((and (>= a #x400) (< a #x430))
       (case a
         (#x400 (let ((old (aref *scsp-regs* #x200)))
                  (declare (type u16 old))
                  (setf (aref *scsp-regs* #x200)
                        (if (= odd 0)
                            (logior (ash (logand v #x03) 8) (logand old #x000F))
                            (logior (logand old #x0300) (logand v #x0F))))))
         (#x402 (let ((old (aref *scsp-regs* #x201)))
                  (declare (type u16 old))
                  (setf (aref *scsp-regs* #x201)
                        (if (= odd 0)
                            (logior (ash (logand v #x01) 8) (logand old #x00FF))
                            (logior (logand old #x0100) v)))))
         (#x408 (when (= odd 0) (setq *scsp-mslc* (ldb (byte 5 3) v))))
         (#x412 (if (= odd 0)
                    (setq *scsp-dmea* (logior (logand *scsp-dmea* #xF00FF) (ash v 8)))
                    (setq *scsp-dmea* (logior (logand *scsp-dmea* #xFFF00) (logand v #xFE)))))
         (#x414 (if (= odd 0)
                    (setq *scsp-dmea* (logior (ash (ldb (byte 4 4) v) 16) (logand *scsp-dmea* #xFFFF))
                          *scsp-drga* (logior (ash (logand v #x0F) 8) (logand *scsp-drga* #xFF)))
                    (setq *scsp-drga* (logior (logand *scsp-drga* #x0F00) (logand v #xFE)))))
         (#x416 (if (= odd 0)
                    (progn
                      (setq *scsp-dtlg* (logior (ash (logand v #x0F) 8) (logand *scsp-dtlg* #xFF))
                            *scsp-dma-ctl* (ash (logand v #x70) 8))
                      (when (logbitp 4 v) (scsp-run-dma)))
                    (setq *scsp-dtlg* (logior (logand *scsp-dtlg* #x0F00) (logand v #xFE)))))
         (#x418 (if (= odd 0)
                    (setf (aref *scsp-tim-ctl* 0) (logand v 7))
                    (setf (aref *scsp-tim-cnt* 0) v)))
         (#x41A (if (= odd 0)
                    (setf (aref *scsp-tim-ctl* 1) (logand v 7))
                    (setf (aref *scsp-tim-cnt* 1) v)))
         (#x41C (if (= odd 0)
                    (setf (aref *scsp-tim-ctl* 2) (logand v 7))
                    (setf (aref *scsp-tim-cnt* 2) v)))
         (#x41E (setq *scsp-scieb* (if (= odd 0)
                                       (logior (ash (logand v 7) 8) (logand *scsp-scieb* #xFF))
                                       (logior (logand *scsp-scieb* #x0700) v)))
                (scsp-update-irqs))
         (#x420 (when (and (= odd 1) (logbitp 5 v))
                  (setq *scsp-scipd* (logior *scsp-scipd* +scsp-irq-cpu+))
                  (scsp-update-irqs)))
         (#x422 (setq *scsp-scipd* (logandc2 *scsp-scipd* (if (= odd 0) (ash (logand v 7) 8) v)))
                (scsp-update-irqs))
         (#x424 (when (= odd 1) (setq *scsp-scilv0* v) (scsp-update-irqs)))
         (#x426 (when (= odd 1) (setq *scsp-scilv1* v) (scsp-update-irqs)))
         (#x428 (when (= odd 1) (setq *scsp-scilv2* v) (scsp-update-irqs)))
         (#x42A (setq *scsp-mcieb* (if (= odd 0)
                                       (logior (ash (logand v 7) 8) (logand *scsp-mcieb* #xFF))
                                       (logior (logand *scsp-mcieb* #x0700) v)))
                (scsp-update-irqs))
         (#x42C (when (and (= odd 1) (logbitp 5 v))
                  (setq *scsp-mcipd* (logior *scsp-mcipd* +scsp-irq-cpu+))
                  (scsp-update-irqs)))
         (#x42E (setq *scsp-mcipd* (logandc2 *scsp-mcipd* (if (= odd 0) (ash (logand v 7) 8) v)))
                (scsp-update-irqs))))
      (t
       (let* ((idx (ash a -1))
              (old (aref *scsp-regs* idx))
              (nw (if (= odd 0)
                      (logior (ash v 8) (logand old #xFF))
                      (logior (logand old #xFF00) v))))
         (declare (type u32 idx) (type u16 old nw))
         (scsp-write16 a nw)))))
  nil)

;;; ---- M68EC000 sound CPU 24-bit bus (XSPE_M68K_BUS) ----------------------------------------
;;; 000000h..07FFFFh: 512 KiB SCSP Sound RAM
;;; 080000h..0FFFFFh: unmapped on stock Saturn (reads 0, writes ignored)
;;; 100000h..1FFFFFh: 4 KiB SCSP registers mirrored every 4 KiB

(defbusmap s68k (:bits 24 :sizes (8 16) :order :be :aligned :even
                 :default (:read 0 :write :ignored :peek 0)
                 :peek (8 16 (16 isa.m68k::m68k-bus-peek16))
                 :for ((isa.m68k::m68k-bus :sizes (8 16 32) :width 16)))
  (sram   #x000000 #x080000 :ram +scsp-ram+)
  (scsp-b #x100000 #x100000 :sizes (8) :mirror #x1000
          :read (scsp-read8 off) :write (scsp-write8 off v))
  (scsp-w #x100000 #x100000 :sizes (16) :mirror #x1000
          :read (scsp-read16 off) :write (scsp-write16 off v)))

(defun m68k-bus-iack (level ivec)
  "Saturn SCSP always autovectors 68k IPL 1..7 (vectors 25..31) [MEDNAFEN-SS] sound.c."
  (declare (type (unsigned-byte 8) level) (type (unsigned-byte 16) ivec) (ignore level ivec))
  +ivec-autovector+)

;;; ---- SMPC SNDON / SNDOFF and 44.1 kHz timer / M68EC000 scheduler --------------------------

(defun scsp-snd-on ()
  "SMPC 06h SNDON: release M68EC000 reset (fetches SSP from 000000h and PC from 000004h)."
  (setq *smpc-snd-on* 1)
  (isa.m68k::m68000-reset *m68k*)
  (scsp-update-irqs)
  nil)

(defun scsp-snd-off ()
  "SMPC 07h SNDOFF: assert M68EC000 reset and halt sound CPU."
  (setq *smpc-snd-on* 0)
  nil)

(defun scsp-tick-sample ()
  "Advance SCSP by one 44.1 kHz sample: sample IRQ, Timers A/B/C, and ~32 M68EC000 steps."
  (setq *scsp-sample-cnt* (wrap 32 (+ *scsp-sample-cnt* 1)))
  (let ((irqs +scsp-irq-sample+))
    (declare (type u16 irqs))
    (dotimes (i 3)
      (let* ((ctl (aref *scsp-tim-ctl* i))
             (mask (wrap 32 (- (ash 1 ctl) 1))))
        (declare (type u8 ctl) (type u32 mask))
        (when (= (logand *scsp-sample-cnt* mask) 0)
          (let ((c (aref *scsp-tim-cnt* i)))
            (declare (type u8 c))
            (if (= c #xFF)
                (progn
                  (setf (aref *scsp-tim-cnt* i) 0)
                  (setq irqs (logior irqs (wrap 16 (ash +scsp-irq-tima+ i)))))
                (setf (aref *scsp-tim-cnt* i) (wrap 8 (+ c 1))))))))
    (scsp-raise-irq irqs))
  ;; Step M68EC000 (~11.29 MHz = 256 cycles/sample ~ 32 instructions/sample)
  (when (= *smpc-snd-on* 1)
    (dotimes (k 32)
      (when (>= (m68k-stop *m68k*) 2) (return))
      (let ((was-stop (= (m68k-stop *m68k*) 1)))
        (isa.m68k::m68000-step *m68k*)
        (when (and was-stop (= (m68k-stop *m68k*) 1)) (return))
        (setq *m68k-insns* (wrap 64 (+ *m68k-insns* 1))))))
  nil)

(defun scsp-scanline ()
  "Called once per scanline (15,734 Hz): emit exact 44,100 Hz SCSP samples."
  (setq *scsp-samp-acc* (+ *scsp-samp-acc* 44100))
  (loop while (>= *scsp-samp-acc* 15734) do
    (setq *scsp-samp-acc* (- *scsp-samp-acc* 15734))
    (scsp-tick-sample))
  nil)
