;;;; dev.lisp - Renesas RX62N peripherals: ICU, CMT0/1, TPU0..5 and SCI0..2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [RX62NHW] (Ch. 11 ICU, Ch. 20 TPU, Ch. 22 CMT, Ch. 28 SCI).

(in-package :sys.rxgdb)

(defconstant +sram-backing+   #x00000000) ; up to 96 KiB internal SRAM
(defconstant +dflash-backing+ #x00100000) ; 32 KiB Data Flash
(defconstant +sdram-backing+  #x08000000) ; 16 MiB GDBSim SDRAM
(defconstant +rom-backing+    #x09000000) ; up to 512 KiB ROM

(declaim (type rx *cpu*)
         (type u64 *rx-cycles* *rx-insns* *rx-frames* *rx-tx-chars*)
         (type u32 *rx-status* *rx-unmapped* *rx-entry*)
         (type u8 *rx-stop*))

(defparameter *cpu* (make-rx))
(defparameter *rx-cycles* 0)
(defparameter *rx-insns* 0)
(defparameter *rx-frames* 0)
(defparameter *rx-tx-chars* 0)
(defparameter *rx-status* 0)
(defparameter *rx-unmapped* 0)
(defparameter *rx-entry* 0)
(defparameter *rx-stop* 0)

;;; ---- RX62N Interrupt Control Unit (ICU #x00087000) [RX62NHW] Ch. 11 --------

(declaim (type (simple-array u8 (256)) *icu-ir*)
         (type (simple-array u8 (32)) *icu-ier*)
         (type (simple-array u8 (144)) *icu-ipr*)
         (type u16 *icu-fir*))

(defparameter *icu-ir*  (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *icu-ier* (make-array 32  :element-type 'u8 :initial-element 0))
(defparameter *icu-ipr* (make-array 144 :element-type 'u8 :initial-element 0))
(defparameter *icu-fir* 0)

(defun icu-ipr-index (vec)
  "Map RX62N interrupt vector VEC (0..255) to its IPR register index [RX62NHW] Table 11.3."
  (declare (type u8 vec))
  (cond
    ((= vec 27) 3)   ; SWINT
    ((= vec 28) 4)   ; CMT0 CMI0
    ((= vec 29) 5)   ; CMT1 CMI1
    ((= vec 30) 6)   ; CMT2 CMI2
    ((= vec 31) 7)   ; CMT3 CMI3
    ((and (>= vec 214) (<= vec 217)) 128) ; SCI0
    ((and (>= vec 218) (<= vec 221)) 129) ; SCI1
    ((and (>= vec 222) (<= vec 225)) 130) ; SCI2
    (t (min (ash vec -1) 143))))

(defun icu-raise (vec)
  (declare (type u8 vec))
  (setf (aref *icu-ir* vec) 1)
  nil)

(defun icu-enabled-p (vec)
  (declare (type u8 vec))
  (logbitp (logand vec 7) (aref *icu-ier* (ash vec -3))))

(defun icu-poll-deliver ()
  "Deliver highest-priority pending enabled RX62N interrupt if PSW.I=1 and prio > PSW.IPL."
  (let* ((cpu *cpu*)
         (psw (rx-psw cpu))
         (ipl (ldb (byte 4 24) psw)))
    (declare (type rx cpu) (type u32 psw) (type u8 ipl))
    (when (logbitp 16 psw) ; PSW.I = 1
      (let ((best-vec 0) (best-prio 0))
        (declare (type u8 best-vec best-prio))
        (dotimes (v 256)
          (when (and (/= (aref *icu-ir* v) 0) (icu-enabled-p v))
            (let ((pr (logand (aref *icu-ipr* (icu-ipr-index v)) #x0F)))
              (declare (type u8 pr))
              (when (and (> pr ipl) (> pr best-prio))
                (setq best-vec v best-prio pr)))))
        (when (/= best-vec 0)
          (setf (aref *icu-ir* best-vec) 0)
          ;; Wake from WAIT
          (when (= (rx-stop cpu) 2)
            (setf (rx-stop cpu) 0))
          ;; Switch to ISP if PSW.U=1
          (when (logbitp 17 psw)
            (setf (rx-usp cpu) (aref (rx-r cpu) 0)
                  (aref (rx-r cpu) 0) (rx-isp cpu)))
          ;; Push PSW, then PC onto ISP
          (let ((sp (wrap 32 (- (aref (rx-r cpu) 0) 4))))
            (declare (type u32 sp))
            (isa.rx::rx-bus-write32 sp psw)
            (setq sp (wrap 32 (- sp 4)))
            (isa.rx::rx-bus-write32 sp (rx-pc cpu))
            (setf (aref (rx-r cpu) 0) sp
                  (rx-isp cpu) sp))
          ;; Update PSW: clear I, U, PM; set IPL = best-prio
          (let ((new-psw (logior (logandc2 psw (logior +psw-i+ +psw-u+ +psw-pm+ #x0F000000))
                                 (ash best-prio 24)))
                (handler (isa.rx::rx-bus-read32 (wrap 32 (+ (rx-intb cpu) (ash best-vec 2))))))
            (declare (type u32 new-psw handler))
            (setf (rx-psw cpu) new-psw
                  (rx-pc cpu) handler
                  (rx-npc cpu) handler))))))
  nil)

(defun icu-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (cond
    ((< off #x100) (aref *icu-ir* off))
    ((and (>= off #x200) (< off #x220)) (aref *icu-ier* (- off #x200)))
    ((= off #x2F0) *icu-fir*)
    ((and (>= off #x300) (< off #x390)) (aref *icu-ipr* (- off #x300)))
    (t 0)))

(defun icu-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (cond
    ((< off #x100) (setf (aref *icu-ir* off) (logand v 1)))
    ((and (>= off #x200) (< off #x220)) (setf (aref *icu-ier* (- off #x200)) (logand v #xFF)))
    ((= off #x2E0) (when (logbitp 0 v) (icu-raise 27))) ; SWINTR
    ((= off #x2F0) (setq *icu-fir* (logand v #x80FF)))
    ((and (>= off #x300) (< off #x390)) (setf (aref *icu-ipr* (- off #x300)) (logand v #x0F)))
    (t nil))
  nil)

;;; ---- RX62N Compare Match Timer CMT0/1 (#x00088000) [RX62NHW] Ch. 22 --------

(declaim (type u16 *cmt-str0*)
         (type (simple-array u16 (2)) *cmt-cr* *cmt-cnt* *cmt-cor* *cmt-pre*))
(defparameter *cmt-str0* 0)
(defparameter *cmt-cr*  (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *cmt-cnt* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *cmt-cor* (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *cmt-pre* (make-array 2 :element-type 'u16 :initial-element 0))

(defun cmt-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x0E)
    (#x00 *cmt-str0*)
    (#x02 (aref *cmt-cr* 0))
    (#x04 (aref *cmt-cnt* 0))
    (#x06 (aref *cmt-cor* 0))
    (#x08 (aref *cmt-cr* 1))
    (#x0A (aref *cmt-cnt* 1))
    (#x0C (aref *cmt-cor* 1))
    (t 0)))

(defun cmt-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (let ((w (logand v #xFFFF)))
    (declare (type u16 w))
    (case (logand off #x0E)
      (#x00 (setq *cmt-str0* (logand w 3)))
      (#x02 (setf (aref *cmt-cr* 0) w))
      (#x04 (setf (aref *cmt-cnt* 0) w))
      (#x06 (setf (aref *cmt-cor* 0) w))
      (#x08 (setf (aref *cmt-cr* 1) w))
      (#x0A (setf (aref *cmt-cnt* 1) w))
      (#x0C (setf (aref *cmt-cor* 1) w))
      (t nil)))
  nil)

(defun cmt-tick (cycles)
  (declare (type u32 cycles))
  (dotimes (ch 2)
    (when (logbitp ch *cmt-str0*)
      (let* ((cr (aref *cmt-cr* ch))
             (div (case (logand cr 3) (0 8) (1 32) (2 128) (t 512)))
             (acc (+ (aref *cmt-pre* ch) cycles))
             (steps (floor acc div)))
        (declare (type u16 cr) (type u32 div acc steps))
        (setf (aref *cmt-pre* ch) (wrap 16 (mod acc div)))
        (when (> steps 0)
          (let ((cnt (wrap 16 (+ (aref *cmt-cnt* ch) steps)))
                (cor (aref *cmt-cor* ch)))
            (declare (type u16 cnt cor))
            (if (>= cnt cor)
                (progn
                  (setf (aref *cmt-cnt* ch) 0)
                  (when (logbitp 6 cr) ; CMIE
                    (icu-raise (+ 28 ch))))
                (setf (aref *cmt-cnt* ch) cnt)))))))
  nil)

;;; ---- RX62N Timer Pulse Unit TPU0..5 (#x00088100) [RX62NHW] Ch. 20 ----------

(declaim (type u8 *tpu-tstr* *tpu-tsyr*)
         (type (simple-array u16 (48)) *tpu-regs*))
(defparameter *tpu-tstr* 0)
(defparameter *tpu-tsyr* 0)
(defparameter *tpu-regs* (make-array 48 :element-type 'u16 :initial-element 0))

(defun tpu-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (cond
    ((= off #x00) *tpu-tstr*)
    ((= off #x01) *tpu-tsyr*)
    ((and (>= off #x10) (< off #x70))
     (let ((idx (ash (- off #x10) -1)))
       (if (< idx 48) (aref *tpu-regs* idx) 0)))
    (t 0)))

(defun tpu-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (cond
    ((= off #x00) (setq *tpu-tstr* (logand v #x3F)))
    ((= off #x01) (setq *tpu-tsyr* (logand v #x3F)))
    ((and (>= off #x10) (< off #x70))
     (let ((idx (ash (- off #x10) -1)))
       (when (< idx 48) (setf (aref *tpu-regs* idx) (logand v #xFFFF)))))
    (t nil))
  nil)

;;; ---- RX62N Serial Communications Interface SCI0..2 (#x00088240) ------------

(declaim (type (simple-array u8 (3)) *sci-smr* *sci-brr* *sci-scr* *sci-ssr* *sci-scmr*))
(defparameter *sci-smr*  (make-array 3 :element-type 'u8 :initial-element 0))
(defparameter *sci-brr*  (make-array 3 :element-type 'u8 :initial-element #xFF))
(defparameter *sci-scr*  (make-array 3 :element-type 'u8 :initial-element 0))
(defparameter *sci-ssr*  (make-array 3 :element-type 'u8 :initial-element #x84)) ; TDRE | TEND
(defparameter *sci-scmr* (make-array 3 :element-type 'u8 :initial-element #xF2))

(defun sci-read (ch off bytes)
  (declare (type u8 ch) (type u32 off bytes) (ignorable bytes))
  (case (logand off 7)
    (0 (aref *sci-smr* ch))
    (1 (aref *sci-brr* ch))
    (2 (aref *sci-scr* ch))
    (3 0)
    (4 (aref *sci-ssr* ch))
    (5 0) ; RDR
    (6 (aref *sci-scmr* ch))
    (t 0)))

(defun sci-write (ch off bytes v)
  (declare (type u8 ch) (type u32 off bytes v) (ignorable bytes))
  (let ((b (logand v #xFF)))
    (declare (type u8 b))
    (case (logand off 7)
      (0 (setf (aref *sci-smr* ch) b))
      (1 (setf (aref *sci-brr* ch) b))
      (2 (setf (aref *sci-scr* ch) b))
      (3 (host-write-char b)
         (setq *rx-tx-chars* (wrap 64 (+ *rx-tx-chars* 1)))
         (setf (aref *sci-ssr* ch) (logior (aref *sci-ssr* ch) #x84))
         (when (logbitp 7 (aref *sci-scr* ch)) ; TIE
           (icu-raise (+ 216 (* ch 4)))))
      (4 (setf (aref *sci-ssr* ch) (logior #x84 (logand (aref *sci-ssr* ch) b))))
      (6 (setf (aref *sci-scmr* ch) b))
      (t nil)))
  nil)

(defun rxg-dev-reset ()
  (dotimes (i 256) (setf (aref *icu-ir* i) 0))
  (dotimes (i 32)  (setf (aref *icu-ier* i) 0))
  (dotimes (i 144) (setf (aref *icu-ipr* i) 0))
  (setq *icu-fir* 0 *cmt-str0* 0 *tpu-tstr* 0 *tpu-tsyr* 0
        *rx-tx-chars* 0 *rx-unmapped* 0)
  (dotimes (i 2)
    (setf (aref *cmt-cr* i) 0 (aref *cmt-cnt* i) 0
          (aref *cmt-cor* i) #xFFFF (aref *cmt-pre* i) 0))
  (dotimes (i 48) (setf (aref *tpu-regs* i) 0))
  (dotimes (i 3)
    (setf (aref *sci-smr* i) 0 (aref *sci-brr* i) #xFF (aref *sci-scr* i) 0
          (aref *sci-ssr* i) #x84 (aref *sci-scmr* i) #xF2))
  nil)
