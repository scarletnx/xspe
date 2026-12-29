;;;; lbt.lisp - the binary translation extension (LBT), and what is refused by name: the rest of LBT, LVZ, XVHSELI.D.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loongson has not published the volumes of LBT and LVZ ([LAREF] Vol. 1, 1.3 only names them). The encodings
;;;; are binutils'. A body here has a public source, and an instruction or a case without one is UNSOURCED:
;;;;   [LNXLBT]  the kernel's save and restore: scratch registers of 64 bits, X86MFFLAG and X86MTFLAG with the
;;;;             mask 3Fh for all flags, X86MFTOP, X86MTTOP and a top of 3 bits;
;;;;   [BOX64LA] FCSR0 bit 6 is the stack mode, "these instructions only affect the LBT4.eflags", SETX86J's 16
;;;;             conditions, the plain ADC, SBC and RCR take the carry of the flags;
;;;;   [LAT]     Loongson's translator: the bits of the flag masks (1 CF, 2 PF, 4 AF, 8 ZF, 10h SF, 20h OF; the
;;;;             register has them where x86's EFLAGS has), and which x86 instruction each X86 one stands for.
;;;; The flags of an X86 instruction are those of that x86 instruction ([SDM] Vol. 2): what x86 leaves undefined is
;;;; (undefined 1). What LBT does then is not known, and [BOX64LA] writes those flags itself after such an
;;;; instruction. It does the same with the AF of X86SBC, which x86 defines: so X86SBC is refused.

(in-package :isa.loongarch)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *la-x86-flags* '((:cf 0) (:pf 2) (:af 4) (:zf 6) (:sf 7) (:of 11))
    "(flag bit): the places in EFLAGS")

  (defun la-lbt-name (fmt &rest args)
    (intern (string-upcase (apply #'format nil fmt args)) :isa.loongarch))

  (defparameter *la-lbt-widths* '((8 "b") (16 "h") (32 "w") (64 "d"))))

(defmacro la-x86-set (&rest flags)
  "write FLAGS (:cf bit ...) of the emulated EFLAGS, and keep the others"
  `(setf (loongarch-eflags cpu)
         (logior (logand (loongarch-eflags cpu)
                         ,(logxor #xFFFFFFFF (loop for (f nil) on flags by #'cddr
                                                   sum (ash 1 (second (assoc f *la-x86-flags*))))))
                 ,@(loop for (f v) on flags by #'cddr
                         collect `(ash (the (unsigned-byte 32) ,v) ,(second (assoc f *la-x86-flags*)))))))

(defmacro la-x86-cf () `(logand (loongarch-eflags cpu) 1))

(defun la-parity-even (v)
  "PF: 1 when the low 8 bits of V have an even number of ones"
  (declare (type (unsigned-byte 64) v))
  (let* ((a (logand v #xFF)) (b (logxor a (ash a -4))) (c (logxor b (ash b -2))) (d (logxor c (ash c -1))))
    (declare (type (unsigned-byte 32) a b c d))
    (logxor (logand d 1) 1)))

(defmacro la-x86-result (w r &rest flags)
  "SF, ZF and PF of the W-bit result R, and FLAGS"
  `(la-x86-set :sf (bit-at ,r ,(1- w)) :zf (if (= ,r 0) 1 0) :pf (la-parity-even ,r) ,@flags))

(defmacro def-la-x86 (fmt (w args) &body body)
  "one DEFLA for each element size, B H W D: FMT names it. BODY is made for the width W, with ARGS (variable field)
   bound to the low W bits of the registers"
  `(progn
     ,@(loop for (width letter) in *la-lbt-widths*
             collect `(defla ,(la-lbt-name fmt letter) (:doc "Flags of x86 ([LAT], [SDM])")
                        (let ,(loop for (var field) in args collect `(,var (ldb (byte ,width 0) (reg gpr ,field))))
                          ,@(subst width w body))))))

;;; ---- the extension's registers --------------------------------------------

(defla movgr2scr (:doc "Move GPR to Scratch Register ([LNXLBT])")
  (setf (aref (loongarch-scr cpu) sd) (reg gpr rj)))
(defla movscr2gr (:doc "Move Scratch Register to GPR ([LNXLBT])")
  (set-reg gpr rd (aref (loongarch-scr cpu) sj)))

(defla x86mftop (:doc "Read the x87 Stack Top ([LNXLBT], [LAT])")
  (set-reg gpr rd (loongarch-ftop cpu)))
(defla x86mttop (:doc "Write the x87 Stack Top ([LNXLBT])")
  (setf (loongarch-ftop cpu) imm))
(defla x86inctop (:doc "Increment the x87 Stack Top modulo 8 ([BOX64LA], [LAT])")
  (setf (loongarch-ftop cpu) (logand (+ (loongarch-ftop cpu) 1) 7)))
(defla x86dectop (:doc "Decrement the x87 Stack Top modulo 8 ([BOX64LA], [LAT])")
  (setf (loongarch-ftop cpu) (logand (+ (loongarch-ftop cpu) 7) 7)))
(defla x86clrtm (:doc "Stack Mode off: FCSR0 bit 6 is 0 ([BOX64LA])")
  (setf (loongarch-fcsr cpu) (logand (loongarch-fcsr cpu) #xFFFFFFBF)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun la-x86-mask-form (imm)
    "the EFLAGS bits that the mask IMM names"
    `(logior ,@(loop for (nil bit) in *la-x86-flags* for k from 0
                     collect `(ash (logand (ash ,imm ,(- k)) 1) ,bit)))))

(defmacro la-x86-mask (imm) (la-x86-mask-form imm))

(defla x86mfflag (:doc "Read Emulated EFLAGS under a mask ([LNXLBT], [LAT])")
  (if (> imm #x3F)
      (unsourced "[LAT], [LNXLBT]: mask bits 6 and 7 are never used")
      (set-reg gpr rd (logand (loongarch-eflags cpu) (la-x86-mask imm)))))
(defla x86mtflag (:doc "Write Emulated EFLAGS under a mask ([LNXLBT], [LAT])")
  (if (> imm #x3F)
      (unsourced "[LAT], [LNXLBT]: mask bits 6 and 7 are never used")
      (let ((m (la-x86-mask imm)))
        (setf (loongarch-eflags cpu)
              (logior (logand (loongarch-eflags cpu) (logxor m #xFFFFFFFF))
                      (logand (wrap 32 (reg gpr rd)) m))))))

(defla setx86j (:doc "Set on an x86 condition ([BOX64LA]: the numbers are not x86's)")
  (let* ((e (loongarch-eflags cpu))
         (cf (bit-at e 0)) (pf (bit-at e 2)) (zf (bit-at e 6)) (sf (bit-at e 7)) (of (bit-at e 11))
         (lt (logxor sf of)))
    (set-reg gpr rd
             (case imm
               (0 (logxor (logior cf zf) 1)) (1 (logxor cf 1)) (2 cf) (3 (logior cf zf))
               (4 zf) (5 (logxor zf 1)) (6 (logxor (logior zf lt) 1)) (7 (logxor lt 1))
               (8 lt) (9 (logior zf lt)) (10 sf) (11 (logxor sf 1))
               (12 of) (13 (logxor of 1)) (14 pf) (t (logxor pf 1))))))

;;; ---- arithmetic with the flags' carry, 64 bits ----------------------------
;;; The .b, .h and .w forms are refused below: no source gives the bits of rd above the result.

(defla adc.d (:doc "Add with the emulated carry ([BOX64LA], [LAT])")
  (set-reg gpr rd (wrap 64 (+ (reg gpr rj) (reg gpr rk) (la-x86-cf)))))
(defla sbc.d (:doc "Subtract with the emulated carry as borrow ([BOX64LA], [LAT])")
  (set-reg gpr rd (wrap 64 (- (reg gpr rj) (reg gpr rk) (la-x86-cf)))))

(defun la-rcr64 (x n cf)
  "X rotated right by N (0 to 63) through the carry CF, 65 bits"
  (declare (type (unsigned-byte 64) x cf) (type (unsigned-byte 32) n))
  (if (= n 0)
      x
      (logior (ash x (- n)) (wrap 64 (ash cf (- 64 n)))
              (if (= n 1) 0 (wrap 64 (ash x (- 65 n)))))))

(defla rcr.d (:doc "Rotate Right through the emulated carry ([BOX64LA])")
  (set-reg gpr rd (la-rcr64 (reg gpr rj) (wrap 32 (logand (reg gpr rk) 63)) (la-x86-cf))))
(defla rcri.d (:doc "Rotate Right through the emulated carry, immediate ([BOX64LA])")
  (set-reg gpr rd (la-rcr64 (reg gpr rj) imm (la-x86-cf))))

;;; ---- the flags of x86 arithmetic and logic --------------------------------

(defmacro la-x86-sum (w a b c &optional (cf t))
  "the flags of A + B + C, W bits; CF only when CF is true"
  `(let ((r (wrap ,w (+ ,a ,b ,c))))
     (la-x86-result ,w r
                    ,@(when cf `(:cf (bit-at (logior (logand ,a ,b) (logand (logior ,a ,b) (logxor r ,(1- (ash 1 w)))))
                                             ,(1- w))))
                    :af (bit-at (logxor ,a ,b r) 4)
                    :of (bit-at (logand (logxor ,a r) (logxor ,b r)) ,(1- w)))))

(defmacro la-x86-difference (w a b &optional (cf t))
  "the flags of A - B, W bits; CF, the borrow, only when CF is true"
  `(let ((r (wrap ,w (- ,a ,b))))
     (la-x86-result ,w r
                    ,@(when cf `(:cf (if (< ,a ,b) 1 0)))
                    :af (bit-at (logxor ,a ,b r) 4)
                    :of (bit-at (logand (logxor ,a ,b) (logxor ,a r)) ,(1- w)))))

(def-la-x86 "x86add.~A" (w ((a rj) (b rk))) (la-x86-sum w a b 0))
(def-la-x86 "x86adc.~A" (w ((a rj) (b rk))) (let ((c (la-x86-cf))) (la-x86-sum w a b c)))
(def-la-x86 "x86sub.~A" (w ((a rj) (b rk))) (la-x86-difference w a b))
(def-la-x86 "x86inc.~A" (w ((a rj))) (la-x86-sum w a 1 0 nil))
(def-la-x86 "x86dec.~A" (w ((a rj))) (la-x86-difference w a 1 nil))

(defmacro la-x86-logic (w op a b)
  `(let ((r (,op ,a ,b)))
     (la-x86-result ,w r :cf 0 :of 0 :af (undefined 1))))

(def-la-x86 "x86and.~A" (w ((a rj) (b rk))) (la-x86-logic w logand a b))
(def-la-x86 "x86or.~A" (w ((a rj) (b rk))) (la-x86-logic w logior a b))
(def-la-x86 "x86xor.~A" (w ((a rj) (b rk))) (la-x86-logic w logxor a b))

(defmacro la-x86-product (over)
  "CF and OF of a product: 1 when it does not fit (OVER)"
  `(let ((o (if ,over 1 0)))
     (la-x86-set :cf o :of o :sf (undefined 1) :zf (undefined 1) :af (undefined 1) :pf (undefined 1))))

(defmacro la-x86-imul (w a b)
  (if (= w 64)
      `(let ((lo (wrap 64 (* ,a ,b))))
         (la-x86-product (/= (la-mulh64-s ,a ,b) (if (= (bit-at lo 63) 1) #xFFFFFFFFFFFFFFFF 0))))
      `(let ((p (* (sext ,w ,a) (sext ,w ,b))))
         (la-x86-product (/= (sext ,w (wrap ,w p)) p)))))

(defmacro la-x86-umul (w a b)
  (if (= w 64)
      `(la-x86-product (/= (la-mulh64-u ,a ,b) 0))
      `(la-x86-product (/= (ash (wrap 64 (* ,a ,b)) ,(- w)) 0))))

(def-la-x86 "x86mul.~A" (w ((a rj) (b rk))) (la-x86-imul w a b))
(def-la-x86 "x86mul.~Au" (w ((a rj) (b rk))) (la-x86-umul w a b))

;;; ---- the flags of x86 shifts and rotates ----------------------------------
;;; The count is modulo 64 for D, modulo 32 for the others, as in x86: [LAT] gives the register unmasked, and jumps
;;; over the instruction when the masked count is 0. x86 keeps the flags then; no source says that LBT does.

(defmacro la-x86-count ((n w count) &body body)
  `(let ((,n (wrap 32 (logand ,count ,(if (= w 64) 63 31)))))
     (if (= ,n 0)
         (unsourced "[LAT]: never run with a count of 0")
         (progn ,@body))))

(defmacro la-x86-shift (kind w a count)
  "KIND :shl, :shr or :sar of A, W bits"
  `(la-x86-count (n ,w ,count)
     ,(ecase kind
        (:shl `(let* ((r (wrap ,w (ash ,a n)))
                      (c (if (< n ,w) (logand (ash ,a (- (- ,w n))) 1) (undefined 1))))
                 (la-x86-result ,w r :cf c :of (if (= n 1) (logxor (bit-at r ,(1- w)) c) (undefined 1))
                                :af (undefined 1))))
        (:shr `(let* ((r (ash ,a (- n)))
                      (c (if (< n ,w) (logand (ash ,a (- (- n 1))) 1) (undefined 1))))
                 (la-x86-result ,w r :cf c :of (if (= n 1) (bit-at ,a ,(1- w)) (undefined 1))
                                :af (undefined 1))))
        (:sar `(let* ((s (sext ,w ,a))
                      (r (wrap ,w (ash s (- n))))
                      (c (logand (wrap 64 (ash s (- (- n 1)))) 1)))
                 (la-x86-result ,w r :cf c :of (if (= n 1) 0 (undefined 1)) :af (undefined 1)))))))

(defmacro la-x86-rotate (kind w a count)
  "KIND :rol, :ror, :rcl or :rcr of A, W bits: CF and OF alone"
  `(la-x86-count (n ,w ,count)
     ,(ecase kind
        ;; ROL's CF is the bit that arrives in bit 0, ROR's the one that arrives in the top bit
        (:rol `(let* ((k (logand n ,(1- w)))
                      (c (logand (ash ,a (- (logand (- ,w k) ,(1- w)))) 1)))
                 (la-x86-set :cf c :of (if (= n 1) (logxor (bit-at ,a ,(- w 2)) c) (undefined 1)))))
        (:ror `(let* ((k (logand n ,(1- w)))
                      (c (logand (ash ,a (- (logand (+ k ,(1- w)) ,(1- w)))) 1)))
                 (la-x86-set :cf c :of (if (= n 1) (logxor (bit-at ,a ,(1- w)) c) (undefined 1)))))
        ;; through the carry, W + 1 bits: a count of W + 1 (B and H only) moves nothing
        ((:rcl :rcr)
         `(let* ((k ,(if (< w 32) `(mod n ,(1+ w)) 'n))
                 (old (la-x86-cf))
                 (c (if (= k 0) old (logand (ash ,a (- ,(if (eq kind :rcl) `(- ,w k) `(- k 1)))) 1))))
            (la-x86-set :cf c
                        :of (if (= n 1)
                                ,(if (eq kind :rcl)
                                     `(logxor (bit-at ,a ,(- w 2)) c)
                                     `(logxor (bit-at ,a ,(1- w)) old))
                                (undefined 1))))))))

(defmacro def-la-x86-shifts (macro &rest rows)
  "for each (name kind) the register and the immediate forms"
  `(progn
     ,@(loop for (name kind) in rows
             collect `(def-la-x86 ,(format nil "x86~A.~~A" name) (w ((a rj) (count rk))) (,macro ,kind w a count))
             collect `(def-la-x86 ,(format nil "x86~Ai.~~A" name) (w ((a rj))) (,macro ,kind w a imm)))))

(def-la-x86-shifts la-x86-shift ("sll" :shl) ("srl" :shr) ("sra" :sar))
(def-la-x86-shifts la-x86-rotate ("rotl" :rol) ("rotr" :ror) ("rcl" :rcl) ("rcr" :rcr))

;;; ---- refused by name ------------------------------------------------------

(defmacro la-refuse (why &rest names)
  `(progn ,@(loop for n in names collect `(defla ,n (unsourced ,why)))))

(defmacro la-refuse-all (why &rest formats)
  "each of FORMATS at B, H, W and D"
  `(la-refuse ,why ,@(loop for f in formats
                           append (loop for (nil letter) in *la-lbt-widths* collect (la-lbt-name f letter)))))

(la-refuse "binutils 2.44: name and encoding only"
           jiscr0 jiscr1 addu12i.w addu12i.d ldl.w ldl.d ldr.w ldr.d stl.w stl.d str.w str.d
           x86add.wu x86add.du x86sub.wu x86sub.du setx86loope setx86loopne x86settag
           armadd.w armsub.w armadc.w armsbc.w armand.w armor.w armxor.w armnot.w
           armsll.w armsrl.w armsra.w armrotr.w armslli.w armsrli.w armsrai.w armrotri.w armrrx.w
           armmove armmov.w armmov.d armmfflag armmtflag setarmj xvhseli.d)
(la-refuse "[BOX64LA]: the bits of rd above the result are not said"
           adc.b adc.h adc.w sbc.b sbc.h sbc.w rcr.b rcr.h rcr.w rcri.b rcri.h rcri.w rotr.b rotr.h rotri.b rotri.h)
(la-refuse-all "[BOX64LA]: the AF is not x86's, and what it is is not said" "x86sbc.~A")
(la-refuse "[BOX64LA]: every access to an FP register adds the top, and which registers do so is not said" x86settm)
(la-refuse "[LAT]: to and from x87's 80 bits; NaNs, denormals and FCSR0 are not said" fcvt.ud.d fcvt.ld.d fcvt.d.ld)
(la-refuse "[LNXKVM]: the guest's CSRs and TLB; the guest mode itself is not published"
           gcsrrd gcsrwr gcsrxchg gtlbflush hvcl)
