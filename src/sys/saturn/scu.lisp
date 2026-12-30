;;;; scu.lisp - Saturn SCU (DMA, interrupts, timers, AIACK) and SMPC (SSHON/SSHOFF, INTBACK controller/RTC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

;; SCU interrupt bits (IST / IMS: note IMS=0 enables an interrupt, 1 masks it;
;; IMS bit 15 masks all A-Bus external IRQs in IST bits 16..31 [MEDNAFEN-SS] scu.inc, [LIBYAUL] scu/ic.h)
(defconstant +scu-irq-vbl-in+  #x00000001)  ; bit 0  -> vec 40h, level 15
(defconstant +scu-irq-vbl-out+ #x00000002)  ; bit 1  -> vec 41h, level 14
(defconstant +scu-irq-hbl-in+  #x00000004)  ; bit 2  -> vec 42h, level 13
(defconstant +scu-irq-timer0+  #x00000008)  ; bit 3  -> vec 43h, level 12
(defconstant +scu-irq-timer1+  #x00000010)  ; bit 4  -> vec 44h, level 11
(defconstant +scu-irq-dsp+     #x00000020)  ; bit 5  -> vec 45h, level 10 (SCU DSP End)
(defconstant +scu-irq-sound+   #x00000040)  ; bit 6  -> vec 46h, level 9 (SCSP Sound Request)
(defconstant +scu-irq-smpc+    #x00000080)  ; bit 7  -> vec 47h, level 8
(defconstant +scu-irq-pad+     #x00000100)  ; bit 8  -> vec 48h, level 8
(defconstant +scu-irq-dma2+    #x00000200)  ; bit 9  -> vec 49h, level 6
(defconstant +scu-irq-dma1+    #x00000400)  ; bit 10 -> vec 4Ah, level 6
(defconstant +scu-irq-dma0+    #x00000800)  ; bit 11 -> vec 4Bh, level 5
(defconstant +scu-irq-vdp1+    #x00002000)  ; bit 13 -> vec 4Dh, level 2
(defconstant +scu-irq-abus0+   #x00010000)  ; bit 16 -> vec 50h, level 7 (CD Block / A-Bus Ext0)

;; what no register keeps: DMA transfers done, SMPC battery SMEM (4 bytes), INTBACK phase and pad1
(declaim (type u32 *scu-dma-count* *smpc-pad1*)
         (type u8 *smpc-snd-on* *smpc-cd-on* *smpc-res-en* *smpc-dotsel*
               *smpc-ib-phase* *smpc-ib-pen* *smpc-ib-p1md* *smpc-ib-p2md* *smpc-ib-cont*
               *smpc-pad1-analog* *smpc-pad1-x* *smpc-pad1-y* *smpc-pad1-r* *smpc-pad1-l*)
         (type (simple-array (unsigned-byte 32) (3)) *dma-cnt*)
         (type (simple-array (unsigned-byte 8) (4)) *smpc-smem*)
         (type (simple-array (unsigned-byte 8) (7)) *smpc-ireg*)
         (type (simple-array (unsigned-byte 8) (32)) *smpc-oreg*))
(defparameter *scu-dma-count* 0)
(defparameter *smpc-pad1* #xFFFF)
(defparameter *smpc-pad1-analog* 0)     ; 0: Standard Pad (02h), 1: 3D Control Pad analog mode (16h)
(defparameter *smpc-pad1-x* #x80)
(defparameter *smpc-pad1-y* #x80)
(defparameter *smpc-pad1-r* 0)
(defparameter *smpc-pad1-l* 0)
(defparameter *smpc-snd-on* 0)
(defparameter *smpc-cd-on* 1)
(defparameter *smpc-res-en* 0)
(defparameter *smpc-dotsel* 0)
(defparameter *smpc-ib-phase* 0)        ; 0: idle, 1: after status waiting for continue/break
(defparameter *smpc-ib-pen* 0)
(defparameter *smpc-ib-p1md* 0)
(defparameter *smpc-ib-p2md* 0)
(defparameter *smpc-ib-cont* 0)         ; last continue toggle bit (bit 7 of IREG0)
(defparameter *dma-cnt* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *smpc-smem* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *smpc-ireg* (make-array 7 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *smpc-oreg* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))

;; Forward declarations
(declaim (notinline sat-read8 sat-write8 sat-read32 sat-write32
                    cdb-update-irq smpc-ireg0-write saturn-slave-on
                    scsp-snd-on scsp-snd-off
                    scudsp-reset scudsp-ppaf-read scudsp-ppaf-write scudsp-ppd-write
                    scudsp-pda-write scudsp-pdd-read scudsp-pdd-write scudsp-step
                    sat-frt-irq-level sat-frt-irq-vec
                    sat-dmac-irq-level sat-dmac-irq-vec))

;;; ---- SCU registers (05FE0000h): three DMA channels of 20h bytes, the timers and interrupts -----

(defdevice scu :size #x100)
(defdevreg scu dma-src (#x00 :count 3 :stride #x20) :var *dma-src* :keep #x07FFFFFF)
(defdevreg scu dma-dst (#x04 :count 3 :stride #x20) :var *dma-dst* :keep #x07FFFFFF)
(defdevreg scu dma-count0 #x08 :place (aref *dma-cnt* 0) :reset 0 :keep #xFFFFF)   ; channel 0 counts 20 bits
(defdevreg scu dma-count (#x28 :count 2 :stride #x20) :place (aref *dma-cnt* (+ i 1)) :reset 0 :keep #xFFF)
(defdevreg scu dma-add (#x0C :count 3 :stride #x20) :var *dma-add* :reset #x101)
(defdevreg scu dma-enable (#x10 :count 3 :stride #x20) :var *dma-en*
  :write ((when (and (/= (logand v #x100) 0) (/= (logand v 1) 0)) (scu-run-dma (wrap 8 i)))))
(defdevreg scu dma-mode (#x14 :count 3 :stride #x20) :var *dma-md*)
;; DSTA (7Ch) reads 0: all DMA channels are idle
(defdevreg scu dsp-ppaf #x80 :keep 0 :read (scudsp-ppaf-read) :read-acts t :write ((scudsp-ppaf-write v)))
(defdevreg scu dsp-ppd  #x84 :keep 0 :access :wo :write ((scudsp-ppd-write v)))
(defdevreg scu dsp-pda  #x88 :keep 0 :access :wo :write ((scudsp-pda-write v)))
(defdevreg scu dsp-pdd  #x8C :keep 0 :read (scudsp-pdd-read) :read-acts t :write ((scudsp-pdd-write v)))
(defdevreg scu timer0-compare #x90 :var *scu-t0c* :keep #x3FF)
(defdevreg scu timer1-set #x94 :var *scu-t1s* :keep #x1FF)
(defdevreg scu timer1-mode #x98 :var *scu-t1md*)
(defdevreg scu int-mask #xA0 :var *scu-ims* :keep #x0000BFFF :reset #x0000BFFF   ; 1 masks; all masked at reset
  :write ((scu-update-irq)))
(defdevreg scu int-status #xA4 :var *scu-ist* :fields ((pending 0 32 :w0c))       ; writing 0 clears
  :write ((scu-update-irq)))
(defdevreg scu abus-ack #xA8 :keep 0 :access :wo
  :write ((when (/= (logand v 1) 0)
            (setq *scu-ist* (logand *scu-ist* #x0000FFFF))
            (scu-update-irq)
            (cdb-update-irq))))
(defdevreg scu version #xC8 :access :ro :read 4)                                  ; SCU hardware revision 4
(define-device-access scu :read scu-word-read :write scu-word-write)

;;; ---- SMPC (00100000h..0010007Fh, odd byte addresses) ----------------------------------------

(defdevice smpc :size #x80 :width 8)
(defdevreg smpc input0 #x01 :place (aref *smpc-ireg* 0) :reset 0 :access :wo :write ((smpc-ireg0-write v)))
(defdevreg smpc input (#x03 :count 6 :stride 2) :place (aref *smpc-ireg* (+ i 1)) :reset 0 :access :wo)
(defdevreg smpc command #x1F :var *smpc-comreg* :access :wo :write ((smpc-exec v)))
(defdevreg smpc output (#x21 :count 32 :stride 2) :place (aref *smpc-oreg* i) :reset 0 :access :ro)
(defdevreg smpc status #x61 :var *smpc-sr* :reset #x80 :access :ro)
(defdevreg smpc status-flag #x63 :var *smpc-sf* :keep 1)
(define-device-access smpc :read smpc-read8 :write smpc-write8)

(defun scu-reset ()
  (scu-registers-reset)
  (smpc-registers-reset)
  (scudsp-reset)
  (setq *scu-dma-count* 0 *smpc-pad1* #xFFFF *smpc-pad1-analog* 0
        *smpc-pad1-x* #x80 *smpc-pad1-y* #x80 *smpc-pad1-r* 0 *smpc-pad1-l* 0
        *smpc-snd-on* 0 *smpc-cd-on* 1 *smpc-res-en* 0 *smpc-dotsel* 0
        *smpc-ib-phase* 0 *smpc-ib-pen* 0 *smpc-ib-p1md* 0 *smpc-ib-p2md* 0 *smpc-ib-cont* 0)
  (dotimes (i 4) (setf (aref *smpc-smem* i) 0))
  nil)

(defun scu-update-irq ()
  "Reflect highest-priority unmasked SCU interrupt onto Master SH-2 sh-irq / sh-ivec [MAME], [MEDNAFEN-SS]."
  (let* ((eff-mask (logior (logand *scu-ims* #x00003FFF)
                           (if (logbitp 15 *scu-ims*) #xFFFF0000 0)))
         (pend (logandc2 *scu-ist* eff-mask))
         (lvl 0)
         (vec 0))
    (declare (type u32 eff-mask pend) (type u8 lvl vec))
    (cond ((/= (logand pend +scu-irq-vbl-in+) 0)  (setq lvl 15 vec #x40))
          ((/= (logand pend +scu-irq-vbl-out+) 0) (setq lvl 14 vec #x41))
          ((/= (logand pend +scu-irq-hbl-in+) 0)  (setq lvl 13 vec #x42))
          ((/= (logand pend +scu-irq-timer0+) 0)  (setq lvl 12 vec #x43))
          ((/= (logand pend +scu-irq-timer1+) 0)  (setq lvl 11 vec #x44))
          ((/= (logand pend +scu-irq-dsp+) 0)     (setq lvl 10 vec #x45))
          ((/= (logand pend +scu-irq-sound+) 0)   (setq lvl 9  vec #x46))
          ((/= (logand pend +scu-irq-smpc+) 0)    (setq lvl 8  vec #x47))
          ((/= (logand pend +scu-irq-pad+) 0)     (setq lvl 8  vec #x48))
          ((/= (logand pend +scu-irq-abus0+) 0)   (setq lvl 7  vec #x50))
          ((/= (logand pend +scu-irq-dma2+) 0)    (setq lvl 6  vec #x49))
          ((/= (logand pend +scu-irq-dma1+) 0)    (setq lvl 6  vec #x4A))
          ((/= (logand pend +scu-irq-dma0+) 0)    (setq lvl 5  vec #x4B))
          ((/= (logand pend +scu-irq-vdp1+) 0)    (setq lvl 2  vec #x4D)))
    (let ((flvl (sat-frt-irq-level 0))
          (dlvl (sat-dmac-irq-level 0)))
      (declare (type u8 flvl dlvl))
      (when (> flvl lvl)
        (setq lvl flvl vec (sat-frt-irq-vec 0)))
      (when (> dlvl lvl)
        (setq lvl dlvl vec (sat-dmac-irq-vec 0))))
    (setf (sh-irq *msh2*) lvl
          (sh-ivec *msh2*) vec))
  nil)

(defun scu-raise-irq (mask)
  (declare (type u32 mask))
  (setq *scu-ist* (logior *scu-ist* mask))
  (scu-update-irq)
  nil)

(defun scu-raise-sound-irq ()
  "Raise SCU Sound Request IRQ (bit 6); invoked directly or from SATURN-SCSP deferred :LEAVES."
  (scu-raise-irq +scu-irq-sound+)
  nil)

(defun scu-dma-copy (ch src dst n sstep dstep)
  (declare (type u8 ch) (type u32 src dst n sstep dstep))
  (let ((left n))
    (declare (type u32 left))
    (loop while (>= left 4) do
      (sat-write32 dst (sat-read32 src))
      (setq src (wrap 32 (+ src sstep))
            dst (wrap 32 (+ dst (if (= dstep 2) 4 dstep)))
            left (- left 4)))
    (loop while (> left 0) do
      (sat-write8 dst (sat-read8 src))
      (setq src (wrap 32 (+ src 1))
            dst (wrap 32 (+ dst 1))
            left (- left 1))))
  (setf (aref *dma-src* ch) src
        (aref *dma-dst* ch) dst)
  nil)

(defun scu-run-dma (ch)
  "Execute synchronous direct- or indirect-mode SCU DMA transfer on channel CH (0..2) [MAME saturn.cpp]."
  (declare (type u8 ch))
  (let* ((add (aref *dma-add* ch))
         (md (aref *dma-md* ch))
         (sstep (if (/= (logand (ash add -8) 1) 0) 4 0))
         (dcode (logand add 7))
         (dstep (case dcode (0 0) (1 2) (2 4) (3 8) (4 16) (5 32) (6 64) (t 128))))
    (declare (type u32 add md sstep dcode dstep))
    (if (logbitp 24 md)
        ;; Indirect mode: 3-word descriptors (cnt, dst, src) at DXW (*DMA-DST*), bit 31 of src ends table
        (let ((tbl (logand (aref *dma-dst* ch) #x07FFFFFC)))
          (declare (type u32 tbl))
          (dotimes (iter 256)
            (let* ((dcnt (logand (sat-read32 tbl) (if (= ch 0) #xFFFFF #xFFF)))
                   (ddst (logand (sat-read32 (wrap 32 (+ tbl 4))) #x07FFFFFF))
                   (dsrc-raw (sat-read32 (wrap 32 (+ tbl 8))))
                   (dsrc (logand dsrc-raw #x07FFFFFF))
                   (n (if (= dcnt 0) (if (= ch 0) #x100000 #x1000) dcnt)))
              (declare (type u32 dcnt ddst dsrc-raw dsrc n))
              (scu-dma-copy ch dsrc ddst n sstep dstep)
              (setq tbl (wrap 32 (+ tbl 12)))
              (when (logbitp 31 dsrc-raw) (return))))
          (setf (aref *dma-dst* ch) tbl
                (aref *dma-cnt* ch) 0))
        ;; Direct mode
        (let* ((src (aref *dma-src* ch))
               (dst (aref *dma-dst* ch))
               (cnt (aref *dma-cnt* ch))
               (n (if (= cnt 0) (if (= ch 0) #x100000 #x1000) cnt)))
          (declare (type u32 src dst cnt n))
          (scu-dma-copy ch src dst n sstep dstep)
          (setf (aref *dma-cnt* ch) 0)))
    (setq *scu-dma-count* (+ *scu-dma-count* 1))
    (scu-raise-irq (ash +scu-irq-dma0+ (- 0 ch))))
  nil)

;; the SCU's registers are words: an access that is not at a multiple of 4 reads 0 and writes nothing
(defun scu-read32 (off)
  (declare (type u32 off))
  (when (= (logand off 3) 0)
    (when (= off #xA4)
      (saturn-scsp-sync-all))
    (return-from scu-read32 (scu-word-read off)))
  0)

(defun scu-write32 (off v)
  (declare (type u32 off v))
  (when (= (logand off 3) 0)
    (when (and (or (= off #xA0) (= off #xA4)) (not (logbitp 6 v)))
      (saturn-scsp-sync-all))
    (scu-word-write off v))
  nil)

;;; ---- SMPC INTBACK protocol (Phase A status + Phase B peripheral stream) ------------------

(defun smpc-emit-status ()
  "Populate OREG0..15 with SMPC status, RTC, area code, system flags and SMEM [MAME], [LIBYAUL]."
  (dotimes (i 31) (setf (aref *smpc-oreg* i) #xFF))
  (let ((st0 (logior #x80 (if (= *smpc-res-en* 0) #x40 0)))
        (sys1 (logior (ash (logand *smpc-dotsel* 1) 6)
                      #x24
                      (ash (logand *ssh2-on* 1) 4)
                      (logand *smpc-snd-on* 1)))
        (sys2 (logior (ash (logand *smpc-cd-on* 1) 6) #x02)))
    (declare (type u8 st0 sys1 sys2))
    (setf (aref *smpc-oreg* 0)  st0
          (aref *smpc-oreg* 1)  #x19 (aref *smpc-oreg* 2) #x96  ; BCD 1996
          (aref *smpc-oreg* 3)  #x11 (aref *smpc-oreg* 4) #x01  ; Mon, Jan 01
          (aref *smpc-oreg* 5)  #x12 (aref *smpc-oreg* 6) #x00 (aref *smpc-oreg* 7) #x00
          (aref *smpc-oreg* 8)  #x00                            ; cart code
          (aref *smpc-oreg* 9)  (machine-model-value saturnhw :area-code)
          (aref *smpc-oreg* 10) sys1
          (aref *smpc-oreg* 11) sys2
          (aref *smpc-oreg* 12) (aref *smpc-smem* 0)
          (aref *smpc-oreg* 13) (aref *smpc-smem* 1)
          (aref *smpc-oreg* 14) (aref *smpc-smem* 2)
          (aref *smpc-oreg* 15) (aref *smpc-smem* 3)))
  ;; SR: bit7=0 (status), bit6=1 (PDL), bit5=PEN (NPE), bits3:0=Fh
  (setq *smpc-sr* (logior #x4F (if (= *smpc-ib-pen* 1) #x20 0))
        *smpc-ib-phase* (if (= *smpc-ib-pen* 1) 1 0)
        *smpc-ib-cont* 0)
  (scu-raise-irq +scu-irq-smpc+)
  nil)

(defun smpc-emit-peripherals ()
  "Populate OREG0..31 with Port 1 (Standard 02h or 3D Analog 16h) and Port 2 (F0h unconnected)."
  (dotimes (i 32) (setf (aref *smpc-oreg* i) #xFF))
  (let ((idx 0)
        (b0 (ldb (byte 8 8) *smpc-pad1*))
        (b1 (logior (ldb (byte 8 0) *smpc-pad1*) #x07)))
    (declare (type u32 idx) (type u8 b0 b1))
    ;; Port 1 (disabled if P1MD == 3)
    (when (/= *smpc-ib-p1md* 3)
      (setf (aref *smpc-oreg* idx) #xF1) (setq idx (+ idx 1))
      (if (= *smpc-pad1-analog* 1)
          (progn
            (setf (aref *smpc-oreg* idx) #x16) (setq idx (+ idx 1))
            (setf (aref *smpc-oreg* idx) b0)   (setq idx (+ idx 1))
            (setf (aref *smpc-oreg* idx) b1)   (setq idx (+ idx 1))
            (setf (aref *smpc-oreg* idx) *smpc-pad1-x*) (setq idx (+ idx 1))
            (setf (aref *smpc-oreg* idx) *smpc-pad1-y*) (setq idx (+ idx 1))
            (setf (aref *smpc-oreg* idx) *smpc-pad1-r*) (setq idx (+ idx 1))
            (setf (aref *smpc-oreg* idx) *smpc-pad1-l*) (setq idx (+ idx 1)))
          (progn
            (setf (aref *smpc-oreg* idx) #x02) (setq idx (+ idx 1))
            (setf (aref *smpc-oreg* idx) b0)   (setq idx (+ idx 1))
            (setf (aref *smpc-oreg* idx) b1)   (setq idx (+ idx 1)))))
    ;; Port 2: unconnected (F0h)
    (when (/= *smpc-ib-p2md* 3)
      (setf (aref *smpc-oreg* idx) #xF0)))
  ;; SR: bit7=1 (peripheral), bit6=1 (PDL=1st block), bit5=0 (NPE=final), bits3:0=P2MD:P1MD
  (setq *smpc-sr* (wrap 8 (logior #xC0 (ash *smpc-ib-p2md* 2) *smpc-ib-p1md*))
        *smpc-ib-phase* 0
        *smpc-sf* 0)
  (scu-raise-irq +scu-irq-smpc+)
  nil)

(defun smpc-ireg0-write (v)
  "Handle IREG0 write: CONTINUE (bit 7) or BREAK (bit 6) during an active INTBACK."
  (declare (type u8 v))
  (when (= *smpc-ib-phase* 1)
    (cond
      ((logbitp 6 v) ; BREAK: abort INTBACK
       (setq *smpc-ib-phase* 0 *smpc-sf* 0))
      ((/= (logand v #x80) *smpc-ib-cont*) ; CONTINUE: toggle bit 7 (accepts 80h on 1st continue)
       (setq *smpc-ib-cont* (logand v #x80))
       (smpc-emit-peripherals))))
  nil)

(defhid-pad saturn-pad
  (l     :button :place (-30 -30) :bit 3  :low t)
  (z     :button :place (40 -10)  :bit 4  :low t)
  (y     :button :place (30 -10)  :bit 5  :low t)
  (x     :button :place (20 -10)  :bit 6  :low t)
  (r     :button :place (30 -30)  :bit 7  :low t)
  (b     :button :place (30 10)   :bit 8  :low t)
  (c     :button :place (40 10)   :bit 9  :low t)
  (a     :button :place (20 10)   :bit 10 :low t)
  (start :button :place (0 0)     :bit 11 :low t :role :start)
  (up    :button :place (-30 -10) :bit 12 :low t)
  (down  :button :place (-30 10)  :bit 13 :low t)
  (left  :button :place (-40 0)   :bit 14 :low t)
  (right :button :place (-20 0)   :bit 15 :low t)
  (lx    :axis   :axis :x :place (-15 -15) :form :u8)
  (ly    :axis   :axis :y :place (-15 -15) :form :u8)
  (lt    :axis   :axis :z :place (-30 -30) :form :u8)
  (rt    :axis   :axis :z :place (30 -30)  :form :u8))

(defun saturn-pad-set (s)
  "Apply abstract HID sample S to SMPC Port 1 buttons and 3D Control Pad axes."
  (declare (type u64 s))
  (setq *smpc-pad1*   (logior (hid-pad-buttons saturn-pad s 0) #x0007)
        *smpc-pad1-x* (hid-pad-axis saturn-pad lx 0 s)
        *smpc-pad1-y* (hid-pad-axis saturn-pad ly 0 s)
        *smpc-pad1-r* (hid-pad-axis saturn-pad rt 0 s)
        *smpc-pad1-l* (hid-pad-axis saturn-pad lt 0 s))
  nil)

(defun smpc-vblank ()
  "Hardware timeout: clear any stalled INTBACK phase at VBlank-IN."
  (when (/= *smpc-ib-phase* 0)
    (setq *smpc-ib-phase* 0 *smpc-sf* 0))
  nil)

;;; ---- the SMPC's commands -----------------------------------------------------------------

(defcommands smpc :width 8 :doc "the SMPC's commands, the byte written to COMREG")

(definsn smpc master-on "00000000" (:doc "00h MSHON: it already runs")
  nil)
(definsn smpc slave-on "00000010" (:doc "02h SSHON: release Slave SH-2 reset [ERINGS], [YABAUSE]")
  (saturn-slave-on))
(definsn smpc slave-off "00000011" (:doc "03h SSHOFF: the Slave SH-2 halts")
  (setq *ssh2-on* 0))
(definsn smpc snd-on "00000110" (:doc "06h SNDON: release M68EC000 sound CPU reset [YMIR], [MEDNAFEN-SS]")
  (scsp-snd-on))
(definsn smpc snd-off "00000111" (:doc "07h SNDOFF: assert M68EC000 sound CPU reset [YMIR], [MEDNAFEN-SS]")
  (scsp-snd-off))
(definsn smpc cd-on "00001000" (:doc "08h CDON: power on CD block")
  (setq *smpc-cd-on* 1))
(definsn smpc cd-off "00001001" (:doc "09h CDOFF: power off CD block")
  (setq *smpc-cd-on* 0))
(definsn smpc sysres "00001101" (:doc "0Dh SYSRES: system reset")
  (setq *ssh2-on* 0)
  (scsp-snd-off))
(definsn smpc ckchg352 "00001110" (:doc "0Eh CKCHG352: switch master clock to 352-dot mode")
  (setq *smpc-dotsel* 1)
  (scu-raise-irq +scu-irq-smpc+))
(definsn smpc ckchg320 "00001111" (:doc "0Fh CKCHG320: switch master clock to 320-dot mode")
  (setq *smpc-dotsel* 0)
  (scu-raise-irq +scu-irq-smpc+))
(definsn smpc intback "00010000" (:doc "10h INTBACK: status report and/or peripheral data [MAME], [MEDNAFEN-SS]")
  (let* ((ir0 (aref *smpc-ireg* 0))
         (ir1 (aref *smpc-ireg* 1))
         (want-stat (if (/= (logand ir0 #x0F) 0) 1 0))
         (pen (if (logbitp 3 ir1) 1 0)))
    (declare (type u8 ir0 ir1 want-stat pen))
    (setq *smpc-ib-pen* pen
          *smpc-ib-p1md* (logand (ash ir1 -4) 3)
          *smpc-ib-p2md* (logand (ash ir1 -6) 3))
    (cond
      ((= want-stat 1) (smpc-emit-status))
      ((= pen 1)       (smpc-emit-peripherals))
      (t               (smpc-emit-status)))))
(definsn smpc setsmem "00010111" (:doc "17h SETSMEM: store 4 bytes from IREG0..3 into battery SMEM")
  (dotimes (i 4) (setf (aref *smpc-smem* i) (aref *smpc-ireg* i))))
(definsn smpc resenab "00011010" (:doc "1Ah RESENAB: enable reset button NMI")
  (setq *smpc-res-en* 1))
(definsn smpc resdisa "00011011" (:doc "1Bh RESDISA: disable reset button NMI")
  (setq *smpc-res-en* 0))
(define-commands smpc :run smpc-command)

(defun smpc-exec (cmd)
  (declare (type u8 cmd))
  (smpc-command cmd)
  (unless (and (= cmd #x10) (logbitp 7 *smpc-sr*))
    (setf (aref *smpc-oreg* 31) cmd))
  (when (= *smpc-ib-phase* 0)
    (setq *smpc-sf* 0))
  nil)
