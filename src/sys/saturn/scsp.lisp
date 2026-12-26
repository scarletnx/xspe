;;;; scsp.lisp - Saturn SCSP (YMF292-F) 32-slot sound processor and M68EC000 sound CPU (isa.m68k).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative description of the Saturn SCSP registers (05B00000h..05B00FFFh on SH-2,
;;;; 100000h..1FFFFFh mirrored every 4 KiB on M68EC000), 32-slot PCM/FM/ADSR synthesis
;;;; (defvoice / defsoundchip), CD-DA EXTS[0..1] mixing (slots 16 & 17 EFSDL/EFPAN),
;;;; 44.1 kHz Timers A/B/C, 68k SCILV0..2 IPL routing, SH-2 SCU Sound Request IRQ (bit 6,
;;;; vec 46h), SCSP DMA, core:audio stereo output, and the M68EC000 sound CPU bus
;;;; (000000h..07FFFFh = 512 KiB Sound RAM) ([MAME], [MEDNAFEN-SS], [YMIR], [LIBYAUL]).

(in-package :sys.saturn)

(defconstant +scsp-irq-midi-in+  #x0008) ; bit 3
(defconstant +scsp-irq-dma+      #x0010) ; bit 4
(defconstant +scsp-irq-cpu+      #x0020) ; bit 5 (manual W1S in SCIPD/MCIPD)
(defconstant +scsp-irq-tima+     #x0040) ; bit 6
(defconstant +scsp-irq-timb+     #x0080) ; bit 7
(defconstant +scsp-irq-timc+     #x0100) ; bit 8
(defconstant +scsp-irq-midi-out+ #x0200) ; bit 9
(defconstant +scsp-irq-sample+   #x0400) ; bit 10 (44.1 kHz 1-Fs)
(defconstant +scsp-cdda-cap+     4096)   ; power-of-2 stereo sample ring (~92 ms)
(defconstant +scsp-cdda-mask+    4095)

(declaim (type m68k *m68k*)
         (type u64 *m68k-insns*)
         (type u32 *scsp-samp-acc* *scsp-sample-cnt* *scsp-key-on* *scsp-dma-cnt* *scsp-dmea*
               *scsp-lfsr* *scsp-cdda-rd* *scsp-cdda-wr*)
         (type u16 *scsp-scieb* *scsp-scipd* *scsp-mcieb* *scsp-mcipd*
               *scsp-drga* *scsp-dtlg* *scsp-dma-ctl*)
         (type u8 *scsp-mslc* *scsp-scilv0* *scsp-scilv1* *scsp-scilv2* *scsp-mc-irq-line*
               *audio-on* *scsp-out*)
         (type s32 *scsp-wave* *scsp-exts-l* *scsp-exts-r* *scsp-suml* *scsp-sumr*
               *scsp-last-l* *scsp-last-r*)
         (type (simple-array (unsigned-byte 16) (2048)) *scsp-regs*)
         (type (simple-array (unsigned-byte 8) (3)) *scsp-tim-ctl* *scsp-tim-cnt*)
         (type (simple-array (unsigned-byte 8) (32)) *scsp-active* *scsp-stopped* *scsp-dir*
               *scsp-eg-state*)
         (type (simple-array (unsigned-byte 16) (32)) *scsp-eg-val*)
         (type (simple-array (unsigned-byte 32) (32)) *scsp-phase* *scsp-addr*)
         (type (simple-array (signed-byte 32) (64)) *scsp-stack*)
         (type (simple-array (signed-byte 16) (4096)) *scsp-cdda-l* *scsp-cdda-r*)
         (type aud-rs *scsp-rs*))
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
(defparameter *audio-on* 1)
(defparameter *scsp-out* 0)             ; 0: unopened, 1: audio active, 2: silent/headless
(defparameter *scsp-lfsr* 1)
(defparameter *scsp-cdda-rd* 0)
(defparameter *scsp-cdda-wr* 0)
(defparameter *scsp-wave* 0)
(defparameter *scsp-exts-l* 0)
(defparameter *scsp-exts-r* 0)
(defparameter *scsp-suml* 0)
(defparameter *scsp-sumr* 0)
(defparameter *scsp-last-l* 0)
(defparameter *scsp-last-r* 0)
(defparameter *scsp-regs* (make-array 2048 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *scsp-tim-ctl* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *scsp-tim-cnt* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *scsp-active* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *scsp-stopped* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *scsp-dir* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *scsp-eg-state* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 3))
(defparameter *scsp-eg-val* (make-array 32 :element-type '(unsigned-byte 16) :initial-element #x3FF))
(defparameter *scsp-phase* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *scsp-addr* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *scsp-stack* (make-array 64 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *scsp-cdda-l* (make-array 4096 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *scsp-cdda-r* (make-array 4096 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *scsp-rs* (make-aud-rs))

(defun scsp-cdda-clear ()
  (setq *scsp-cdda-rd* 0 *scsp-cdda-wr* 0 *scsp-exts-l* 0 *scsp-exts-r* 0)
  nil)

(defun scsp-cdda-push (sector-ea)
  "Push 588 stereo little-endian s16 CD-DA frames (2352 bytes) from SECTOR-EA into SCSP EXTS ring."
  (declare (type u32 sector-ea))
  (dotimes (i 588)
    (let* ((off (+ sector-ea (ash i 2)))
           (ul (mem-read 16 off :le))
           (ur (mem-read 16 (+ off 2) :le))
           (sl (if (>= ul #x8000) (- (the s32 ul) #x10000) (the s32 ul)))
           (sr (if (>= ur #x8000) (- (the s32 ur) #x10000) (the s32 ur)))
           (nxt (logand (+ *scsp-cdda-wr* 1) +scsp-cdda-mask+)))
      (declare (type u32 off nxt) (type u16 ul ur) (type s32 sl sr))
      (when (/= nxt *scsp-cdda-rd*)
        (setf (aref *scsp-cdda-l* *scsp-cdda-wr*) sl
              (aref *scsp-cdda-r* *scsp-cdda-wr*) sr)
        (setq *scsp-cdda-wr* nxt))))
  nil)

(defun scsp-reset ()
  (setq *m68k-insns* 0 *scsp-samp-acc* 0 *scsp-sample-cnt* 0 *scsp-key-on* 0
        *scsp-dma-cnt* 0 *scsp-dmea* 0 *scsp-drga* 0 *scsp-dtlg* 0 *scsp-dma-ctl* 0
        *scsp-mslc* 0 *scsp-scieb* 0 *scsp-scipd* 0 *scsp-scilv0* 0 *scsp-scilv1* 0 *scsp-scilv2* 0
        *scsp-mcieb* 0 *scsp-mcipd* 0 *scsp-mc-irq-line* 0
        *scsp-out* 0 *scsp-lfsr* 1 *scsp-wave* 0 *scsp-suml* 0 *scsp-sumr* 0
        *scsp-last-l* 0 *scsp-last-r* 0)
  (scsp-cdda-clear)
  (dotimes (i 2048) (setf (aref *scsp-regs* i) 0))
  (dotimes (i 3)
    (setf (aref *scsp-tim-ctl* i) 0 (aref *scsp-tim-cnt* i) 0))
  (dotimes (s 32)
    (setf (aref *scsp-active* s) 0 (aref *scsp-stopped* s) 1 (aref *scsp-dir* s) 0
          (aref *scsp-eg-state* s) 3 (aref *scsp-eg-val* s) #x3FF
          (aref *scsp-phase* s) 0 (aref *scsp-addr* s) 0))
  (dotimes (i 64) (setf (aref *scsp-stack* i) 0))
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
            (let ((val (if (= dgate 1) 0 (mem-read 16 ra))))
              (declare (type u16 val))
              (unless (and (>= ro #x412) (<= ro #x416))
                (scsp-write16 ro val)))
            (mem-write 16 ra (if (= dgate 1) 0 (aref *scsp-regs* ri))))
        (setq ram-off (logand (+ ram-off 2) #x7FFFE)
              reg-off (logand (+ reg-off 2) #x0FFE))))
    (setq *scsp-dmea* ram-off
          *scsp-drga* (wrap 16 reg-off)
          *scsp-dma-ctl* (logand *scsp-dma-ctl* #xEFFF)
          *scsp-dma-cnt* (+ *scsp-dma-cnt* 1))
    (scsp-raise-irq +scsp-irq-dma+))
  nil)

;;; ---- SCSP 32-slot PCM / FM / ADSR synthesizer and CD-DA EXTS mixer ------------------------

(defun scsp-sreg (s w)
  (declare (type u32 s w))
  (aref *scsp-regs* (+ (ash s 4) w)))

(defun scsp-key-exec ()
  "Apply KYONB (bit 11 of slot reg +00h) across all 32 slots on KYONEX write [MEDNAFEN-SS], [YMIR]."
  (let ((mask 0))
    (declare (type u32 mask))
    (dotimes (s 32)
      (let* ((w0 (scsp-sreg s 0))
             (kyon (if (logbitp 11 w0) 1 0))
             (was (if (logbitp s *scsp-key-on*) 1 0)))
        (declare (type u16 w0) (type u8 kyon was))
        (when (= kyon 1) (setq mask (logior mask (ash 1 s))))
        (cond
          ((and (= kyon 1) (= was 0))
           ;; Key-On: start Attack phase from SA offset 0
           (let ((ar (logand (scsp-sreg s 4) 31)))
             (declare (type u8 ar))
             (setf (aref *scsp-active* s) 1
                   (aref *scsp-stopped* s) 0
                   (aref *scsp-dir* s) 0
                   (aref *scsp-phase* s) 0
                   (aref *scsp-addr* s) 0
                   (aref *scsp-eg-state* s) 0
                   (aref *scsp-eg-val* s) (if (= ar 31) 0 #x3FF))))
          ((and (= kyon 0) (= was 1))
           ;; Key-Off: enter Release phase
           (setf (aref *scsp-eg-state* s) 3)))))
    (setq *scsp-key-on* mask))
  nil)

(defun scsp-level-shift (sample lvl)
  "Apply 3-bit SCSP send level (DISDL/EFSDL): 0 = mute, 1..7 = -36..0 dB (6 dB/step) [MEDNAFEN-SS], [YMIR]."
  (declare (type s32 sample) (type u8 lvl))
  (if (= lvl 0) 0 (ash sample (- (the s32 lvl) 7))))

(defun scsp-pan-atten (val amt)
  "Apply 4-bit SCSP pan attenuation: 0..14 = 0..-42 dB (3 dB/step), 15 = mute [MEDNAFEN-SS], [YMIR]."
  (declare (type s32 val) (type u8 amt))
  (if (>= amt 15)
      0
      (let ((v (ash val (- (the s32 (ash amt -1))))))
        (declare (type s32 v))
        (if (logbitp 0 amt) (- v (ash v -2)) v))))

(defun scsp-pan-left (val pan)
  "Left channel pan: bit 4 = 0 attenuates Left, bit 4 = 1 leaves Left at 0 dB [MEDNAFEN-SS], [YMIR]."
  (declare (type s32 val) (type u8 pan))
  (if (logbitp 4 pan) val (scsp-pan-atten val (logand pan 15))))

(defun scsp-pan-right (val pan)
  "Right channel pan: bit 4 = 1 attenuates Right, bit 4 = 0 leaves Right at 0 dB [MEDNAFEN-SS], [YMIR]."
  (declare (type s32 val) (type u8 pan))
  (if (logbitp 4 pan) (scsp-pan-atten val (logand pan 15)) val))

(defun scsp-mvol-apply (sum mvol)
  "Apply 4-bit MVOL (0 = mute, 1..15 = -42..0 dB, 3 dB/step) and clamp to s16 [MEDNAFEN-SS], [YMIR]."
  (declare (type s32 sum) (type u8 mvol))
  (if (= mvol 0)
      0
      (let* ((inv (logxor mvol 15))
             (v (ash sum (- (the s32 (ash inv -1)))))
             (out (if (logbitp 0 inv) (- v (ash v -2)) v)))
        (declare (type u8 inv) (type s32 v out))
        (min 32767 (max -32768 out)))))

(defun scsp-slot-sample (s)
  "Compute one 44.1 kHz sample for SCSP slot S: FM offset, PCM/noise fetch, SBCTL, ADSR EG, TL, stack write."
  (declare (type u32 s))
  (let* ((w0 (scsp-sreg s 0))
         (w1 (scsp-sreg s 1))
         (w2 (scsp-sreg s 2))
         (w3 (scsp-sreg s 3))
         (w4 (scsp-sreg s 4))
         (w5 (scsp-sreg s 5))
         (w6 (scsp-sreg s 6))
         (w7 (scsp-sreg s 7))
         (w8 (scsp-sreg s 8))
         (ssctl (ldb (byte 2 7) w0))
         (lpctl (ldb (byte 2 5) w0))
         (pcm8b (if (logbitp 4 w0) 1 0))
         (sa (logior (ash (logand w0 15) 16) w1))
         (oct (ldb (byte 4 11) w8))
         (fns (ldb (byte 11 0) w8))
         (mdl (ldb (byte 4 12) w7))
         (cur-addr (aref *scsp-addr* s))
         (mod-off 0))
    (declare (type u16 w0 w1 w2 w3 w4 w5 w6 w7 w8)
             (type u8 ssctl lpctl pcm8b oct mdl)
             (type u32 sa fns cur-addr)
             (type s32 mod-off))
    ;; FM phase modulation from 64-entry sound stack (MDL 5..15) [MEDNAFEN-SS], [YMIR]
    (when (>= mdl 5)
      (let* ((mdxsl (ldb (byte 6 6) w7))
             (mdysl (ldb (byte 6 0) w7))
             (msum (ash (+ (aref *scsp-stack* mdxsl) (aref *scsp-stack* mdysl)) -1)))
        (declare (type u8 mdxsl mdysl) (type s32 msum))
        (setq mod-off (ash msum (- (the s32 mdl) 15)))))
    ;; Fetch raw 16-bit signed sample (Sound RAM, 17-bit noise LFSR, or silence)
    (let ((raw 0))
      (declare (type s32 raw))
      (cond
        ((= ssctl 0)
         (when (= (aref *scsp-stopped* s) 0)
           (let* ((eff-addr (logand (+ (the s32 cur-addr) mod-off) #xFFFF))
                  (u16v (if (= pcm8b 1)
                            (ash (mem-read 8 (+ +scsp-ram+ (logand (+ sa eff-addr) #x7FFFF))) 8)
                            (mem-read 16 (+ +scsp-ram+ (logand (+ (logand sa #x7FFFE) (ash eff-addr 1)) #x7FFFE))))))
             (declare (type u32 eff-addr) (type u16 u16v))
             ;; SBCTL bit-XOR: bit 9 XORs 7FFFh, bit 10 XORs 8000h [YMIR], [MEDNAFEN-SS]
             (when (logbitp 9 w0) (setq u16v (logxor u16v #x7FFF)))
             (when (logbitp 10 w0) (setq u16v (logxor u16v #x8000)))
             (setq raw (if (>= u16v #x8000) (- (the s32 u16v) #x10000) (the s32 u16v))))))
        ((= ssctl 1)
         (let ((bit (logand (logxor *scsp-lfsr* (ash *scsp-lfsr* -3)) 1)))
           (declare (type u32 bit))
           (setq *scsp-lfsr* (logior (ash *scsp-lfsr* -1) (ash bit 16))))
         (setq raw (if (logbitp 0 *scsp-lfsr*) 16384 -16384))))
      ;; Step 14-bit fractional phase accumulator and loop logic [MEDNAFEN-SS], [YMIR]
      (when (= (aref *scsp-stopped* s) 0)
        (let* ((pinc (ash (ash (logxor #x400 fns) (logxor oct 8)) -4))
               (pnew (+ (aref *scsp-phase* s) pinc))
               (step (ash pnew -14))
               (lsa w2)
               (lea w3))
          (declare (type u32 pinc pnew step lsa lea))
          (setf (aref *scsp-phase* s) (logand pnew #x3FFF))
          (when (> step 0)
            (let ((next-addr cur-addr)
                  (dir (aref *scsp-dir* s)))
              (declare (type u32 next-addr) (type u8 dir))
              (case lpctl
                (0
                 (setq next-addr (+ cur-addr step))
                 (when (and (> lea 0) (>= next-addr lea))
                   (setq next-addr lea)
                   (setf (aref *scsp-stopped* s) 1)))
                (1
                 (setq next-addr (+ cur-addr step))
                 (when (and (> lea lsa) (>= next-addr lea))
                   (setq next-addr (+ lsa (rem (- next-addr lsa) (- lea lsa))))))
                (2
                 (if (= dir 0)
                     (progn
                       (setq next-addr (+ cur-addr step))
                       (when (>= next-addr lsa)
                         (setq dir 1 next-addr lea)))
                     (let ((signed-a (- (the s32 cur-addr) (the s32 step))))
                       (declare (type s32 signed-a))
                       (if (and (> lea lsa) (<= signed-a (the s32 lsa)))
                           (setq next-addr (- lea (rem (- (the s32 lsa) signed-a) (- lea lsa))))
                           (setq next-addr (max 0 signed-a))))))
                (t
                 (if (= dir 0)
                     (progn
                       (setq next-addr (+ cur-addr step))
                       (when (and (> lea lsa) (>= next-addr lea))
                         (setq dir 1 next-addr lea)))
                     (let ((signed-a (- (the s32 cur-addr) (the s32 step))))
                       (declare (type s32 signed-a))
                       (if (<= signed-a (the s32 lsa))
                           (setq dir 0 next-addr lsa)
                           (setq next-addr signed-a))))))
              (setf (aref *scsp-addr* s) (logand next-addr #xFFFF)
                    (aref *scsp-dir* s) dir)
              ;; LPSLNK: Attack -> Decay 1 when crossing LSA [YMIR], [MEDNAFEN-SS]
              (when (and (logbitp 14 w5) (= (aref *scsp-eg-state* s) 0) (>= next-addr lsa))
                (setf (aref *scsp-eg-state* s) 1))))))
      ;; Step 10-bit ADSR Envelope Generator (000h loudest .. 3FFh silent)
      (let* ((st (aref *scsp-eg-state* s))
             (eg (aref *scsp-eg-val* s))
             (raw-rate (case st
                         (0 (logand w4 31))
                         (1 (ldb (byte 5 6) w4))
                         (2 (ldb (byte 5 11) w4))
                         (t (logand w5 31))))
             (krs (ldb (byte 4 10) w5))
             (ks (if (= krs 15) 0 (max 0 (min 15 (+ (logxor oct 8) (- 8 krs))))))
             (er (if (= raw-rate 0) 0 (min 63 (+ (ash raw-rate 1) ks)))))
        (declare (type u8 st raw-rate krs) (type u16 eg) (type s32 ks er))
        (when (> er 0)
          (let* ((shift (max 0 (- 11 (ash er -2))))
                 (mask (- (ash 1 shift) 1))
                 (inc (if (>= er 48) (ash 1 (- (ash er -2) 11)) 1)))
            (declare (type s32 shift inc) (type u32 mask))
            (when (= (logand *scsp-sample-cnt* mask) 0)
              (case st
                (0
                 (let ((neg (if (>= er 62) 0 (max 0 (- (the s32 eg) (+ 1 (ash (* (the s32 eg) inc) -4)))))))
                   (declare (type s32 neg))
                   (setq eg (wrap 16 neg))
                   (when (and (= eg 0) (not (logbitp 5 w4)) (not (logbitp 14 w5)))
                     (setq st 1))))
                (1
                 (setq eg (wrap 16 (min #x3FF (+ (the s32 eg) inc)))))
                (2
                 (setq eg (wrap 16 (min #x3FF (+ (the s32 eg) inc)))))
                (t
                 (setq eg (wrap 16 (min #x3FF (+ (the s32 eg) inc))))
                 (when (>= eg #x3FF) (setf (aref *scsp-active* s) 0)))))))
        ;; Decay 1 -> Decay 2 check runs even when D1R=0 (er=0, e.g. DL=0) [MEDNAFEN-SS], [YMIR]
        (when (and (= st 1) (>= eg (ash (ldb (byte 5 5) w5) 5)))
          (setq st 2))
        (setf (aref *scsp-eg-state* s) st
              (aref *scsp-eg-val* s) eg)
        ;; Hardware 10-bit piecewise-linear level attenuation (bypassed when SDIR=1)
        (let ((out raw))
          (declare (type s32 out))
          (unless (logbitp 8 w6)
            (let* ((eg-eff (if (or (logbitp 15 w5) (and (= st 0) (logbitp 5 w4))) 0 eg))
                   (tl (logand w6 #xFF))
                   (vlevel (min #x3FF (+ (the s32 eg-eff) (ash (the s32 tl) 2)))))
              (declare (type u16 eg-eff tl) (type s32 vlevel))
              (setq out (ash (* raw (logxor (logand vlevel #x3F) #x7F))
                             (- (+ (ash vlevel -6) 7))))))
          (unless (logbitp 9 w6)
            (setf (aref *scsp-stack* s) out))
          out)))))

(defun scsp-cdda-next ()
  "Pop next stereo CD-DA sample into *SCSP-EXTS-L* / *SCSP-EXTS-R* (0 when ring empty)."
  (if (/= *scsp-cdda-rd* *scsp-cdda-wr*)
      (progn
        (setq *scsp-exts-l* (aref *scsp-cdda-l* *scsp-cdda-rd*)
              *scsp-exts-r* (aref *scsp-cdda-r* *scsp-cdda-rd*)
              *scsp-cdda-rd* (logand (+ *scsp-cdda-rd* 1) +scsp-cdda-mask+)))
      (setq *scsp-exts-l* 0 *scsp-exts-r* 0))
  *scsp-exts-l*)

(defvoice scsp-slot (s 32)
  (:while (/= (aref *scsp-active* s) 0) :silent)
  (:sample *scsp-wave* (setq *scsp-wave* (scsp-slot-sample s)))
  (:level (scsp-pan-left (scsp-level-shift *scsp-wave* (ldb (byte 3 13) (scsp-sreg s 11)))
                         (ldb (byte 5 8) (scsp-sreg s 11)))
          (scsp-pan-right (scsp-level-shift *scsp-wave* (ldb (byte 3 13) (scsp-sreg s 11)))
                          (ldb (byte 5 8) (scsp-sreg s 11)))))

(defvoice scsp-cdda ()
  (:sample *scsp-exts-l* (scsp-cdda-next))
  (:level (+ (scsp-pan-left (scsp-level-shift *scsp-exts-l* (ldb (byte 3 5) (scsp-sreg 16 11)))
                            (ldb (byte 5 0) (scsp-sreg 16 11)))
             (scsp-pan-left (scsp-level-shift *scsp-exts-r* (ldb (byte 3 5) (scsp-sreg 17 11)))
                            (ldb (byte 5 0) (scsp-sreg 17 11))))
          (+ (scsp-pan-right (scsp-level-shift *scsp-exts-l* (ldb (byte 3 5) (scsp-sreg 16 11)))
                             (ldb (byte 5 0) (scsp-sreg 16 11)))
             (scsp-pan-right (scsp-level-shift *scsp-exts-r* (ldb (byte 3 5) (scsp-sreg 17 11)))
                             (ldb (byte 5 0) (scsp-sreg 17 11))))))

(defsoundchip scsp :divider 1 :step (scsp-voices-step) :out ((scsp-mix-left) (scsp-mix-right))
  :voices (scsp-slot scsp-cdda) :latch (*scsp-suml* *scsp-sumr*))

;;; ---- SCSP register read/write (16-bit and byte-exact 8-bit) -------------------------------

(defun scsp-monitor-read ()
  "408h read: CA[10:7] (Call Address), SGC[6:5] (EG phase), EG[4:0] (attenuation) [MEDNAFEN-SS], [YMIR]."
  (let* ((s *scsp-mslc*)
         (ca (if (= (aref *scsp-stopped* s) 1)
                 0
                 (logand (ash (if (= (aref *scsp-dir* s) 1)
                                  (lognot (aref *scsp-addr* s))
                                  (aref *scsp-addr* s))
                              -12)
                         15)))
         (sgc (logand (aref *scsp-eg-state* s) 3))
         (eg5 (logand (ash (aref *scsp-eg-val* s) -5) 31)))
    (declare (type u8 s ca sgc eg5))
    (wrap 16 (logior (ash ca 7) (ash sgc 5) eg5))))

(defun scsp-read16 (off)
  (declare (type u32 off))
  (let ((a (logand off #x0FFE)))
    (declare (type u32 a))
    (case a
      (#x400 (aref *scsp-regs* (ash a -1)))
      (#x402 (aref *scsp-regs* (ash a -1)))
      (#x404 #x0900)                                    ; MOEMP=1, MIEMP=1 (MIDI FIFOs empty)
      (#x408 (scsp-monitor-read))
      (#x416 (logand *scsp-dma-ctl* #x7000))            ; DGATE/DDIR/DEXE
      (#x41E *scsp-scieb*)
      (#x420 *scsp-scipd*)
      (#x424 *scsp-scilv0*)
      (#x426 *scsp-scilv1*)
      (#x428 *scsp-scilv2*)
      (#x42A *scsp-mcieb*)
      (#x42C *scsp-mcipd*)
      (#xEE0 (wrap 16 *scsp-exts-l*))
      (#xEE2 (wrap 16 *scsp-exts-r*))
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

;;; ---- SMPC SNDON / SNDOFF and 44.1 kHz timer / audio / M68EC000 scheduler ------------------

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
  "Advance SCSP by one 44.1 kHz sample: timers, M68EC000, 32-slot synth + CD-DA, MVOL, core:audio."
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
  ;; Rotate sound stack (slots 0..31 -> previous-tick slots 32..63) before stepping voices
  (dotimes (s 32)
    (setf (aref *scsp-stack* (+ s 32)) (aref *scsp-stack* s)
          (aref *scsp-stack* s) 0))
  (scsp-voices-step)
  (let ((mvol (logand (aref *scsp-regs* #x200) 15)))
    (declare (type u8 mvol))
    (setq *scsp-last-l* (scsp-mvol-apply (scsp-mix-left) mvol)
          *scsp-last-r* (scsp-mvol-apply (scsp-mix-right) mvol)))
  (when (= *scsp-out* 0)
    (setq *scsp-out* (if (and (= *audio-on* 1) (= (aout-start 44100) 1)) 1 2))
    (when (= *scsp-out* 1) (aud-rs-set *scsp-rs* 44100 (aout-rate) (aout-rule 0))))
  (when (= *scsp-out* 1)
    (aud-rs-feed (*scsp-rs* *scsp-last-l* *scsp-last-r* ol or)
      (aout-frame ol or)))
  nil)

(defun scsp-scanline ()
  "Called once per scanline (15,734 Hz): emit exact 44,100 Hz SCSP samples."
  (setq *scsp-samp-acc* (+ *scsp-samp-acc* 44100))
  (loop while (>= *scsp-samp-acc* 15734) do
    (setq *scsp-samp-acc* (- *scsp-samp-acc* 15734))
    (scsp-tick-sample))
  nil)
