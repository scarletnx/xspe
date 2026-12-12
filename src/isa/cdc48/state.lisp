;;;; state.lisp - the CDC 1604's state: A, Q, B1-B6, P with its half, the fault indicators; addressing and the adders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [C1604RM] chapter 1 and 2-1 to 2-5:
;;;;
;;;;   r       A (r 0) and Q (r 1), 48 bits, one's complement
;;;;   b       the index registers B1-B6, 15 bits (B0 reads 0; b = 7 is
;;;;           indirect addressing, not a register)
;;;;   pc npc  the program step and its half: word * 2 + 0 for the upper
;;;;           instruction (bits 47-24), + 1 for the lower (23-0)
;;;;   fault   the fault indicators: overflow, divide, shift, exponent
;;;;   keys    the console's jump keys 1-3 (bits 0-2) and stop keys 1-3
;;;;           (bits 3-5), set by a machine
;;;;   stop    0 running; a fault stop (00, 77), a selective stop (SLS: npc
;;;;           holds where the run goes on)
;;;;
;;;; Storage is the flat memory's 64-bit big-endian words at 8 times the
;;;; address, as the 60-bit line keeps them (src/isa/cdc60/README.md); a
;;;; model's :mwords of them, the address wrapping at 15 bits.
;;;;
;;;; Exits ([C1604RM] 1-7): a half exit goes to the lower instruction of
;;;; the step (from the lower one, to itself), a full exit to the upper
;;;; instruction of the next step, a jump exit to the upper instruction of
;;;; step m. An instruction ends with a half exit from the upper position
;;;; and a full exit from the lower, which is P + 1 in the half-step count.

(in-package :isa.cdc48)

(defstruct (cdc48 (:conc-name cdc48-))
  (r (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (2)))
  (b (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (ob 0 :type (unsigned-byte 8))
  (ib 0 :type (unsigned-byte 8))
  (protect 0 :type (unsigned-byte 8))
  (bounds-lo 0 :type (unsigned-byte 32))
  (bounds-hi 0 :type (unsigned-byte 32))
  (fault 0 :type (unsigned-byte 8))
  (keys 0 :type (unsigned-byte 8))
  (stop 0 :type (unsigned-byte 8))
  (exc 0 :type (unsigned-byte 8))
  (refused 0 :type (unsigned-byte 8))
  (clock 0 :type (unsigned-byte 64)))

(defconstant +stop-run+ 0)
(defconstant +stop-fault+ 1)              ; the codes 00 and 77
(defconstant +stop-sls+ 2)                ; a selective stop

(defconstant +fault-overflow+ 1)
(defconstant +fault-divide+ 2)
(defconstant +fault-shift+ 4)
(defconstant +fault-exponent+ 8)
(defconstant +fault-bounds+ 16)

(defconstant +exc-refused+ 1)
(defconstant +refused-float+ 1)           ; FAD FSB FMU FDV: not described yet
(defconstant +refused-io+ 2)              ; a buffer channel's transfer with no machine

(defexceptions cdc48 :place (cdc48-exc cpu)
  :exit (return-from c48-sem 0)
  :kinds ((:not-described +exc-refused+)))

(defmacro refuse (what)
  `(progn (setf (cdc48-refused cpu) ,what) (raise :not-described)))

(defregs cdc48
  (gpr :count 2 :width 48 :storage 64 :role :gpr :slot cdc48-r :doc "A, Q")
  (breg :count 8 :width 15 :storage 32 :zero 0 :slot cdc48-b :doc "B0 (0), B1-B6, B7 (not used)"))

(defcontrol cdc48 :pc (cdc48-pc cpu) :npc (cdc48-npc cpu) :addr-width 16 :insn-bytes :variable
  :rel-base :pc)

;;; ---- the adders ------------------------------------------------------------------

;; A - B in N bits, one's complement, the subtractive adder (end-around borrow)
(defmacro oc-sub (n a b)
  (let ((x (gensym "A")) (y (gensym "B")))
    `(let ((,x ,a) (,y ,b))
       (wrap ,n (- ,x ,y (b2i (< ,x ,y)))))))
(defmacro oc-add (n a b) `(oc-sub ,n ,a (logxor ,b (ones ,n))))

(defmacro neg48-p (v) `(= (bit-at ,v 47) 1))
(defmacro zero48-p (v) `(let ((z ,v)) (or (= z 0) (= z (ones 48)))))
;; one's complement 15 to 48 bits: bit 14 copied up
(defmacro sx48 (v) `(wrap 48 (sext 15 ,v)))

;; overflow of A + B = S (the same signs in, another out)
(defmacro add-overflow-p (a b s)
  `(and (= (bit-at ,a 47) (bit-at ,b 47)) (/= (bit-at ,s 47) (bit-at ,a 47))))

(defmacro ar () `(reg gpr 0))
(defmacro qr () `(reg gpr 1))
(defmacro set-ar (v) `(set-reg gpr 0 (wrap 48 ,v)))
(defmacro set-qr (v) `(set-reg gpr 1 (wrap 48 ,v)))
(defmacro br (i) `(reg breg ,i))
(defmacro set-br (i v) `(set-reg breg ,i (wrap 15 ,v)))

(defmacro fault (f) `(setf (cdc48-fault cpu) (logior (cdc48-fault cpu) ,f)))

;;; ---- storage ---------------------------------------------------------------------

(defmacro mwords () `(model-value :mwords))
(defmacro pword (a)
  `(feature-case
     (:banked (wrap 48 (mem-read 64 (* 8 (logior (ash (logand (cdc48-ib cpu) 7) 15) (wrap 15 ,a))) :be)))
     (t       (wrap 48 (mem-read 64 (* 8 (mod (wrap 15 ,a) (mwords))) :be)))))
(defmacro set-pword (a v)
  `(feature-case
     (:banked (mem-write 64 (* 8 (logior (ash (logand (cdc48-ib cpu) 7) 15) (wrap 15 ,a))) (wrap 48 ,v) :be))
     (t       (mem-write 64 (* 8 (mod (wrap 15 ,a) (mwords))) (wrap 48 ,v) :be))))
(defmacro word (a)
  `(feature-case
     (:banked (wrap 48 (mem-read 64 (* 8 (logior (ash (logand (cdc48-ob cpu) 7) 15) (wrap 15 ,a))) :be)))
     (t       (wrap 48 (mem-read 64 (* 8 (mod (wrap 15 ,a) (mwords))) :be)))))
(defmacro set-word (a v)
  (let ((pa (gensym "PA")) (val (gensym "V")))
    `(feature-case
       (:banked
        (let ((,pa (logior (ash (logand (cdc48-ob cpu) 7) 15) (wrap 15 ,a)))
              (,val (wrap 48 ,v)))
          (declare (type (unsigned-byte 32) ,pa) (type (unsigned-byte 64) ,val))
          (if (and (/= (cdc48-protect cpu) 0)
                   (or (< ,pa (cdc48-bounds-lo cpu)) (>= ,pa (cdc48-bounds-hi cpu))))
              (progn
                (setf (cdc48-fault cpu) (logior (cdc48-fault cpu) +fault-bounds+)
                      (cdc48-stop cpu) +stop-fault+)
                nil)
              (mem-write 64 (* 8 ,pa) ,val :be))))
       (t (mem-write 64 (* 8 (mod (wrap 15 ,a) (mwords))) (wrap 48 ,v) :be)))))

;;; ---- P and the exits -------------------------------------------------------------

(defmacro p-step () `(ash (insn-pc) -1))
(defmacro lower-p () `(= (logand (insn-pc) 1) 1))
(defmacro done () `(return-from c48-sem 0))
(defmacro jump (m) `(branch-to (ash (wrap 15 ,m) 1)))
(defmacro full-exit () `(branch-to (ash (wrap 15 (+ (p-step) 1)) 1)))
(defmacro half-exit () `(branch-to (logior (ash (p-step) 1) 1)))
;; a return jump to m: the address P + 1 into the upper address of m, then m + 1
(defmacro return-jump (m)
  (let ((x (gensym "M")))
    `(let ((,x (wrap 15 ,m)))
       (set-pword ,x (logior (logand (pword ,x) (lognot (ash #o77777 24))) (ash (wrap 15 (+ (p-step) 1)) 24)))
       (jump (+ ,x 1)))))

;;; ---- address modification ([C1604RM] 2-2, 2-3) ------------------------------------
;;;
;;; b = 7 reads the word at m: its low 18 bits are the new b and m, again
;;; and again while b is 7 (CDC48-INDIRECT, a function: the common forms
;;; stay plain for the host's tiles). b 1-6 adds Bb by the one's complement
;;; adder; b 0 leaves m. A chain of indirect words that never ends is cut
;;; after 32768 steps (the machine would run on; a test must not).

(defun cdc48-indirect (cpu m)
  "the final b and m of an indirect chain from word M: b * 2^15 + m"
  (declare (type cdc48 cpu) (type (unsigned-byte 32) m))
  (let ((bv 7) (mv m) (n 0) (bank (ash (logand (cdc48-ob cpu) 7) 15)))
    (declare (type (unsigned-byte 32) bv mv n bank))
    (loop
      (when (or (/= bv 7) (> n 32767)) (return))
      (let ((w (wrap 48 (mem-read 64 (* 8 (logior bank mv)) :be))))
        (setq bv (ldb (byte 3 15) w) mv (ldb (byte 15 0) w) n (+ n 1))))
    (the (unsigned-byte 32) (logior (ash bv 15) mv))))

(defmacro with-indirect ((bv mv) &body body)
  (let ((r (gensym "R")))
    `(let* ((,r (if (= b 7) (cdc48-indirect cpu m) (logior (ash b 15) m)))
            (,bv (ash ,r -15)) (,mv (logand ,r #o77777)))
       (declare (type (unsigned-byte 32) ,r ,bv ,mv))
       ,@body)))

(defmacro with-m ((mm) &body body)
  `(let ((,mm (if (= b 7)
                  (let ((r (cdc48-indirect cpu m)))
                    (if (or (= (ash r -15) 0) (= (ash r -15) 7))
                        (logand r #o77777)
                        (oc-add 15 (logand r #o77777) (reg breg (ash r -15)))))
                  (if (= b 0) m (oc-add 15 m (reg breg b))))))
     (declare (type (unsigned-byte 32) ,mm))
     ,@body))
