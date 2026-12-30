;;;; vu0.lisp - the R5900's coprocessor 2: VU0 in macro mode (its upper and lower instructions issued by the EE core), moves to and from it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [VUUM] (VU User's Manual: "Macro Mode", the FMAC/FDIV/IALU/RANDU
;;;; instructions, "Flags") and [EECORE] (COP2 instructions QMFC2 QMTC2 CFC2
;;;; CTC2 LQC2 SQC2 BC2*); PCSX2 [PCSX2] (pcsx2/VU0.cpp, VUops.cpp,
;;;; VUflags.cpp, COP2.cpp at commit 2d5faa6) where it settles a detail. The
;;;; arithmetic is the EE's single precision of eefloat.lisp (no infinities
;;;; or NaNs, truncation, +-MAX, denormals as zero). Sums and differences
;;;; (ADD, SUB, their ACC forms, the sum of MADD, MSUB and OPMSUB) are its
;;;; adder's, one guard bit (EE-SUM, EE-DIFF: what rests on PCSX2 and what
;;;; is an inference is said there); the square root of a zero is +0
;;;; (EE-FSQRT-POS). The FPU's rounding of its quotient and root to
;;;; nearest and its multiply-add's kept product are not the VUs': DIV,
;;;; SQRT and RSQRT truncate (PCSX2 has a rounding mode of its own for the
;;;; FPU's divider, FPUDivFPCR, nearest, and none for a VU's, which runs
;;;; in the VU's own mode: pcsx2/Pcsx2Config.cpp), and MADD adds ACC to
;;;; the clamped product.
;;;;
;;;; State:
;;;;  - mips-vflo, mips-vfhi: vf0..vf31, 128-bit vectors split into low 64 bits
;;;;    (x y) and high 64 bits (z w), joined as :join view vf (lanes x y z w
;;;;    from bit 0, the order in memory and in a GPR after QMFC2). vf0 holds
;;;;    (0, 0, 0, 1.0) in vflo[0]/vfhi[0] and writes to it are dropped.
;;;;  - mips-vacc: ACC, 128-bit vector, lanes x y z w from bit 0.
;;;;  - mips-cop2c, by CFC2 number: 0-15 vi0..vi15 (16 bits; vi0 reads 0),
;;;;;    16 Status, 17 MAC, 18 Clipping, 20 R, 21 I, 22 Q, 26 TPC, 27 CMSAR0,
;;;;    28 FBRST, 29 VPU-STAT, 31 CMSAR1; 19, 23, 24, 25 as a console reads
;;;;    them (CTC2, below).
;;;;  - VU0's data memory (4 KiB) is the EE's physical #x11004000 [EEUM]
;;;;    "Memory map"; VLQI, VSQI, VILWR ... address it by quadword (vi * 16,
;;;;    modulo 4 KiB) through the core's guest memory, little-endian, x at
;;;;    the lowest address. The machine maps that range.
;;;;
;;;; Flags [VUUM] "MAC Flags", "Status Flags": an FMAC instruction (add, sub,
;;;; mul, madd, msub, their ACC forms, opmula, opmsub) sets the MAC flag's
;;;; four bits per lane, Z (bit 3-lane), S (4 + 3-lane), U (8 + ...), O (12 +
;;;; ...), x the highest of each group, for the lanes it writes, and clears
;;;; them for the others; then Status bits 0-3 (Z S U O: any lane) and their
;;;; sticky copies 6-9. FDIV (vdiv, vsqrt, vrsqrt) sets Status I (4) and D
;;;; (5) and the sticky 10, 11. In macro mode every result is available to
;;;; the next instruction (VWAITQ does nothing); the flags are those of the
;;;; last instruction, as PCSX2's macro mode keeps them.
;;;;
;;;; Out of scope: VCALLMS and VCALLMSR start a VU0 micro program, which
;;;; this file does not run. Their recorded effect is the state they leave
;;;; for a machine's micro-mode interpreter: TPC (26) <- the start address
;;;; (imm15, or CMSAR0), VPU-STAT (29) bit 0 (VU0 busy) <- 1. CTC2 to
;;;; CMSAR1 (which starts VU1) and FBRST's resets are likewise the
;;;; machine's: the values are only stored. BC2F/BC2T test CPCOND[2], which
;;;; is VPU-STAT bit 8 (VU1 busy) as PCSX2's COP2.cpp wires it.
;;;;
;;;; Field names are the generator's: in vdiv, vsqrt and vrsqrt the field called
;;;; fsf (bits 24..23) selects ft's lane (the manual's ftf) and bc (bits
;;;; 22..21) fs's lane (the manual's fsf); binutils' +7+M and +6+L.

(in-package :isa.mips)

;;; ---- registers ------------------------------------------------------------------

(defconstant +vu-status+ 16)
(defconstant +vu-mac+ 17)
(defconstant +vu-clip+ 18)
(defconstant +vu-r+ 20)
(defconstant +vu-i+ 21)
(defconstant +vu-q+ 22)
(defconstant +vu-tpc+ 26)
(defconstant +vu-cmsar0+ 27)
(defconstant +vu-stat+ 29)
(defconstant +vu0-mem+ #x11004000)

;; vf R as a 128-bit vector (lane L, x y z w for 0-3, is bits 32 L + 31 .. 32 L); vf0 holds (0, 0, 0, 1.0)
;; in vflo[0] = 0, vfhi[0] = #x3F80000000000000 and writes to it are dropped (as gprq/set-gprq in ee.lisp)
(defmacro vfv (r) `(logior (ash (reg vfhi ,r) 64) (reg vflo ,r)))
(defmacro set-vfv (r v)
  (let ((x (gensym "V")))
    `(let ((,x ,v))
       (unless (= ,r 0)
         (set-reg vflo ,r (wrap 64 ,x))
         (set-reg vfhi ,r (wrap 64 (ash ,x -64)))))))
(defmacro vf (r l) `(lane-le 32 (vfv ,r) ,l))
(defmacro set-vf (r l v)
  `(set-vfv ,r (set-lane-le 32 (vfv ,r) ,l (wrap 32 ,v))))
(defmacro vacc (l) `(lane-le 32 (reg vacc) ,l))
(defmacro set-vacc (l v) `(set-reg vacc (set-lane-le 32 (reg vacc) ,l (wrap 32 ,v))))
(defmacro vc2 (n) `(aref (mips-cop2c cpu) ,n))
;; vi N, 16 bits; vi0 is 0
(defmacro vi (n) `(if (= ,n 0) 0 (bit-field (vc2 ,n) 0 16)))
(defmacro set-vi (n v) `(unless (= ,n 0) (setf (vc2 ,n) (wrap 16 ,v))))
;; is lane L in the dest mask (bit 3 x .. bit 0 w)?
(defmacro dest-p (l) `(= (bit-at dest ,(- 3 l)) 1))

;; the address in guest memory of lane L of VU0 data memory quadword Q
(defmacro vu0-addr (q l) `(+ +vu0-mem+ (* 16 (wrap 8 ,q)) ,(* 4 l)))

;; Quadwords 400h to 43Fh of VU0's data memory are VU1's registers: VF0 to VF31, then VI0 to VI15 and the control
;; registers by CFC2's numbers (16 status, 17 MAC, 18 clipping ...), one in each quadword [PCSX2] (VUops.cpp,
;; GET_VU_MEM: any address with bit 14 set, modulo 400h bytes). Macro mode here and VU0's programs (src/isa/vu/
;; micro.lisp) reach them by these two, which the machine gives (it has VU1's state; src/isa/vu/window.lisp)
(defmacro vu0-window-p (q) "is quadword Q of VU0's data memory a register of VU1?" `(logbitp 10 ,q))
(declaim (notinline vu0-window-read vu0-window-write vu0-window-lane))
(defun vu0-window-read (n)
  "the quadword of VU1's register N (0-63, the window's order), lane x in bits 0-31 (the machine's)"
  (declare (type (unsigned-byte 8) n) (ignore n))
  (the (unsigned-byte 128) 0))
(defun vu0-window-write (n dest v)
  "the lanes DEST (bit 3 x .. bit 0 w) of V into VU1's register N (the machine's)"
  (declare (type (unsigned-byte 8) n dest) (type (unsigned-byte 128) v) (ignore n dest v))
  nil)
(defun vu0-window-lane (q l)
  "lane L of the window's quadword Q"
  (declare (type (unsigned-byte 16) q) (type (unsigned-byte 8) l))
  (ldb (byte 32 (* 32 l)) (vu0-window-read (logand q 63))))
(define-guest-left-call r5900 vu0-window-read)
(define-guest-left-call r5900 vu0-window-write)
(define-guest-left-call r5900 vu0-window-lane)

;;; ---- flags ----------------------------------------------------------------------

(defmacro vu0-set-fdiv (flags)
  "Status I and D from eefloat FLAGS (EF-I, EF-D), and their sticky bits"
  (let ((f (gensym "FLAGS")) (new (gensym "NEW")))
    `(let* ((,f ,flags)
            (,new (logior (ash (bit-at ,f 3) 4) (ash (bit-at ,f 2) 5))))
       (setf (vc2 +vu-status+) (logior (logand (vc2 +vu-status+) #xFCF) ,new (ash ,new 6))))))

;;; ---- the FMAC instructions ([VUUM] ADD SUB MUL MADD MSUB, with bc/i/q and ACC forms)
;;; (vu-fmac kind op src): every lane L of the dest mask gets (op fs.L src) as a VMAP 32
;;; over exact doubles (eefloat.lisp's VU-OP-VALUE and VU-OP-FLAGS, shared with VU micro mode).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vu-srcv (src)
    (case src
      (:ft '(vfv ft))
      (:i '(vsplat 32 (vc2 +vu-i+)))
      (:q '(vsplat 32 (vc2 +vu-q+)))
      (t (let ((x (gensym "X")))
           `(let ((,x (vf ft ,src)))
              (logior ,x (ash ,x 32) (ash ,x 64) (ash ,x 96))))))))

;; dest's lanes of N, the others of O (dest's bit 3 - l is lane l)
(defmacro vu-dest-merge (n o &optional (mask 'dest))
  (let ((nv (gensym "N")) (ov (gensym "O")) (l (gensym "L")))
    `(let ((,nv ,n) (,ov ,o))
       (vlanes-le 32 4 (,l) (if (= (ldb (byte 1 (- 3 ,l)) ,mask) 1) (lane-le 32 ,nv ,l) (lane-le 32 ,ov ,l))))))

(defmacro vu-fmac (kind op src)
  (let ((to (if (eq kind :acc) '(reg vacc) '(vfv fd)))
        (acc-p (member op '(madd msub)))
        (opm (eq src :opm))
        (mask (if (eq src :opm) 14 'dest)))
    (flet ((lanes (form)
             `(vmap 32 (lambda (a b ,@(and acc-p '(c))) ,form) fs-v src-v ,@(and acc-p '((reg vacc)))))
           (swiz (v i0 i1 i2 i3)
             (let ((s (gensym "V")))
               `(let ((,s ,v))
                  (logior (lane-le 32 ,s ,i0) (ash (lane-le 32 ,s ,i1) 32)
                          (ash (lane-le 32 ,s ,i2) 64) (ash (lane-le 32 ,s ,i3) 96))))))
      `(let ((fs-v ,(if opm (swiz '(vfv fs) 1 2 0 3) '(vfv fs)))
             (src-v ,(if opm (swiz '(vfv ft) 2 0 1 3) (vu-srcv src))))
         (let* ((v ,(lanes (vu-op-value op 'a 'b 'c)))
                (fl ,(lanes (vu-op-flags op 'a 'b 'c)))
                (m (logand (logior ,mask (ash ,mask 4) (ash ,mask 8) (ash ,mask 12))
                           (logior ,@(loop for k below 4
                                           append (loop for l below 4
                                                        for pos = (+ (* 4 k) (- 3 l))
                                                        for bit = `(bit-at (lane-le 32 fl ,l) ,(+ (* 8 k) 7))
                                                        collect (if (= pos 0) bit `(ash ,bit ,pos))))))))
           (let ((r (vu-dest-merge v ,to ,mask))
                 (g0 (logand m #x000F)) (g1 (logand m #x00F0))
                 (g2 (logand m #x0F00)) (g3 (logand m #xF000)))
             ,(if (eq kind :acc) '(set-reg vacc r) '(set-vfv fd r))
             (setf (vc2 +vu-mac+) m)
             (let ((f (logior (b2i (/= g0 0)) (ash (b2i (/= g1 0)) 1)
                              (ash (b2i (/= g2 0)) 2) (ash (b2i (/= g3 0)) 3))))
               (setf (vc2 +vu-status+) (logior (logand (vc2 +vu-status+) #xFF0) f (ash f 6))))))))))

;; (vu-fmac-family vadd add): vadd vaddi vaddq vaddx..w, vadda vaddai vaddaq vaddax..w
(defmacro vu-fmac-family (base op docname)
  (flet ((name (suffix) (intern (format nil "~A~A" (symbol-name base) suffix) :isa.mips)))
    `(progn
       ,@(loop for (suffix kind src what) in
               '(("" :fd :ft "") ("I" :fd :i " by I") ("Q" :fd :q " by Q")
                 ("X" :fd 0 " by ft.x") ("Y" :fd 1 " by ft.y") ("Z" :fd 2 " by ft.z") ("W" :fd 3 " by ft.w")
                 ("A" :acc :ft " to ACC") ("AI" :acc :i " by I to ACC") ("AQ" :acc :q " by Q to ACC")
                 ("AX" :acc 0 " by ft.x to ACC") ("AY" :acc 1 " by ft.y to ACC")
                 ("AZ" :acc 2 " by ft.z to ACC") ("AW" :acc 3 " by ft.w to ACC"))
               collect `(defmips ,(name suffix)
                          (:asm ,(string-downcase (symbol-name (name suffix)))
                                dest ,@(if (eq kind :fd) '(fd) nil) fs ,@(if (member src '(:i :q)) nil '(ft)))
                          (:doc ,(format nil "VU0 ~A~A" docname what))
                          (vu-fmac ,kind ,op ,src))))))

(vu-fmac-family vadd add "Add")
(vu-fmac-family vsub sub "Subtract")
(vu-fmac-family vmul mul "Multiply")
(vu-fmac-family vmadd madd "Multiply-Add")
(vu-fmac-family vmsub msub "Multiply-Subtract")

;; OPMULA: "ACC.x <- fs.y * ft.z, ACC.y <- fs.z * ft.x, ACC.z <- fs.x * ft.y"
;; (the first half of a cross product; w untouched, its MAC bits cleared)
(defmips vopmula.xyz (:asm "vopmula.xyz" fs ft) (:doc "VU0 Outer Product Multiply to ACC")
  (vu-fmac :acc mul :opm))

;; OPMSUB: "fd.x <- ACC.x - fs.y * ft.z, fd.y <- ACC.y - fs.z * ft.x, fd.z <- ACC.z - fs.x * ft.y"
(defmips vopmsub.xyz (:asm "vopmsub.xyz" fd fs ft) (:doc "VU0 Outer Product Multiply-Subtract")
  (vu-fmac :fd msub :opm))

;;; ---- lane-wise without flags (MAX MINI ABS MOVE MR32 FTOI ITOF) ---------------------------

;; dest's lanes of TO <- VMAP of FN over VECS, the other lanes kept
(defmacro vu-vmap (to fn &rest vecs)
  (let ((o (gensym "O")) (v (gensym "V")))
    `(let ((,o (vfv ,to))
           (,v (vmap 32 ,fn ,@vecs)))
       (set-vfv ,to (vu-dest-merge ,v ,o)))))

;; DEST lanes of register TO <- FORM, with L bound to the lane number; all
;; lanes read before any is written
(defmacro vu-lanes (to form)
  (let ((o (gensym "O")) (v (gensym "V")))
    `(let ((,o (vfv ,to))
           (,v (vlanes-le 32 4 (l) ,form)))
       (set-vfv ,to (vu-dest-merge ,v ,o)))))

;; DEST lanes of register TO <- scalar 32-bit FORM broadcast to every lane
(defmacro vu-splat (to form)
  (let ((o (gensym "O")) (v (gensym "V")))
    `(let ((,o (vfv ,to))
           (,v (vsplat 32 (wrap 32 ,form))))
       (set-vfv ,to (vu-dest-merge ,v ,o)))))

(defmacro vu-minmax-family (base fn docname)
  (flet ((name (suffix) (intern (format nil "~A~A" (symbol-name base) suffix) :isa.mips)))
    `(progn
       ,@(loop for (suffix src) in '(("" :ft) ("I" :i) ("X" 0) ("Y" 1) ("Z" 2) ("W" 3))
               collect `(defmips ,(name suffix)
                          (:asm ,(string-downcase (symbol-name (name suffix)))
                                dest fd fs ,@(if (eq src :i) nil '(ft)))
                          (:doc ,(format nil "VU0 ~A" docname))
                          (vu-vmap fd (lambda (a b) (,fn a b)) (vfv fs) ,(vu-srcv src)))))))

;; MAX, MINI: compared as the FPU's max.s and min.s (sign and magnitude)
(vu-minmax-family vmax ee-fmax-form "Maximum")
(vu-minmax-family vmini ee-fmin-form "Minimum")

(defmips vabs (:asm "vabs" dest ft fs) (:doc "VU0 Absolute")
  (vu-vmap ft (lambda (a) (logand a #x7FFFFFFF)) (vfv fs)))
(defmips vmove (:asm "vmove" dest ft fs) (:doc "VU0 Move Floating-Point Registers")
  (vu-vmap ft (lambda (a) a) (vfv fs)))
;; MR32: "ft.x <- fs.y, ft.y <- fs.z, ft.z <- fs.w, ft.w <- fs.x"
(defmips vmr32 (:asm "vmr32" dest ft fs) (:doc "VU0 Move and Rotate per Word")
  (vu-lanes ft (vf fs (wrap 2 (+ l 1)))))

;; FTOIn, ITOFn: eefloat.lisp's EE-FTOI-FORM, EE-ITOF-FORM
(defmacro vu-cvt-family (base fn docname)
  `(progn
     ,@(loop for n in '(0 4 12 15)
             collect (let ((name (intern (format nil "~A~D" (symbol-name base) n) :isa.mips)))
                       `(defmips ,name (:asm ,(string-downcase (symbol-name name)) dest ft fs)
                          (:doc ,(format nil "VU0 ~A ~D" docname n))
                          (vu-vmap ft (lambda (a) (,fn a ,n)) (vfv fs)))))))

(vu-cvt-family vftoi ee-ftoi-form "Float to Integer Fixed Point")
(vu-cvt-family vitof ee-itof-form "Integer to Float Fixed Point")

;;; ---- clipping ([VUUM] CLIP) --------------------------------------------------------
;;; "the clipping flag shifts left 6 bits and its low 6 bits judge fs.xyz
;;; against +-|ft.w|": +x, -x, +y, -y, +z, -z (bit 0 x > |w| ... bit 5 z <
;;; -|w|), 24 bits kept

(defmips vclipw.xyz (:asm "vclipw.xyz" fs ft) (:doc "VU0 Clipping Judgment")
  (let* ((w0 (logand (vf ft 3) #x7FFFFFFF))
         (we (if (< w0 #x00800000) #x007FFFFF w0))
         (fl (vmap 32 (lambda (x b)
                        (logior (ash (b2i (> (sext 32 x) (sext 32 b))) 7)
                                (ash (b2i (> (sext 32 (logxor x #x80000000)) (sext 32 b))) 15)))
                   (vfv fs) (vsplat 32 we)))
         (flags (logior (bit-at (lane-le 32 fl 0) 7) (ash (bit-at (lane-le 32 fl 0) 15) 1)
                        (ash (bit-at (lane-le 32 fl 1) 7) 2) (ash (bit-at (lane-le 32 fl 1) 15) 3)
                        (ash (bit-at (lane-le 32 fl 2) 7) 4) (ash (bit-at (lane-le 32 fl 2) 15) 5))))
    (setf (vc2 +vu-clip+) (logand (logior (ash (vc2 +vu-clip+) 6) flags) #xFFFFFF))))

;;; ---- FDIV: DIV SQRT RSQRT WAITQ ------------------------------------------------------

;; DIV: "Q <- fs.fsf / ft.ftf"; x/0 is +-MAX with D, 0/0 +-MAX with I
(defmips vdiv (:asm "vdiv" fs bc ft fsf) (:doc "VU0 Divide")
  (let ((a (vf fs bc)) (b (vf ft fsf)))
    (setf (vc2 +vu-q+) (ee-fdiv-value-form a b))
    (vu0-set-fdiv (if (ef-zero-p b) (if (ef-zero-p a) +ef-i+ +ef-d+) 0))))

;; SQRT: "Q <- sqrt(ft.ftf)", of the magnitude with I when negative; +0
;; for a zero of either sign (eefloat.lisp, EE-FSQRT-FORM POS=T)
;; VSQRT reads ft's lane only: the R5900 decodes COP2 macro instructions by
;; their low 11 bits (PCSX2's COP2 special2 table [PCSX2] (pcsx2/COP2.cpp,
;; VU0.cpp at commit 2d5faa6), as the VU's own lower table, pcsx2/VUops.cpp
;; LowerOP_T3_01); binutils' encoding requires bits 22-21 = 01 and fs = 0,
;; which compiled code does not always set (Vib-Ripple's has 00 there).
(defmipsenc vsqrt "0100101 fsf:2 .. ft:5 ..... 01110111101" :in (:r5900)
  :args "+q,+7+M" :pinfo (:cp))

(defmips vsqrt (:asm "vsqrt" ft fsf) (:doc "VU0 Square Root")
  (let ((b (vf ft fsf)))
    (setf (vc2 +vu-q+) (ee-fsqrt-value-form b))
    (vu0-set-fdiv (if (ef-zero-p b) 0 (* (ef-sign b) +ef-i+)))))

;; RSQRT: "Q <- fs.fsf / sqrt(ft.ftf)"; ft = 0: +-MAX (the signs' xor) with
;; D, or 0 / 0 a zero of that sign with D and I (PCSX2 _vuRSQRT); ft < 0:
;; of its magnitude with I
(defmips vrsqrt (:asm "vrsqrt" fs bc ft fsf) (:doc "VU0 Reciprocal Square Root")
  (let* ((a (vf fs bc)) (b (vf ft fsf)) (s (logxor (ef-sign a) (ef-sign b))))
    (setf (vc2 +vu-q+) (cond ((not (ef-zero-p b)) (ee-frsqrt-value-form a b))
                             ((ef-zero-p a) (ash s 31))
                             (t (logior (ash s 31) +ee-max+))))
    (vu0-set-fdiv (cond ((not (ef-zero-p b)) (* (ef-sign b) +ef-i+))
                        ((ef-zero-p a) (logior +ef-d+ +ef-i+))
                        (t +ef-d+)))))

;; WAITQ: wait for Q; in macro mode Q is ready at once
(defmips vwaitq (:asm "vwaitq") (:doc "VU0 Wait Q Operation End")
  nil)
(defmips vnop (:asm "vnop") (:doc "VU0 No Operation")
  nil)

;;; ---- the integer unit ([VUUM] IADD ISUB IADDI IAND IOR MFIR MTIR) ----------------------

(defmips viadd (:asm "viadd" id is it) (:doc "VU0 Integer Add")
  (set-vi id (+ (vi is) (vi it))))
(defmips visub (:asm "visub" id is it) (:doc "VU0 Integer Subtract")
  (set-vi id (- (vi is) (vi it))))
;; IADDI: "it <- is + imm5", imm5 signed
(defmips viaddi (:asm "viaddi" it is sa) (:doc "VU0 Integer Add Immediate")
  (set-vi it (+ (vi is) (sext 5 sa))))
(defmips viand (:asm "viand" id is it) (:doc "VU0 Integer And")
  (set-vi id (logand (vi is) (vi it))))
(defmips vior (:asm "vior" id is it) (:doc "VU0 Integer Or")
  (set-vi id (logior (vi is) (vi it))))

;; MFIR: "ft <- sign_extend(is)" in the dest lanes, as integers
(defmips vmfir (:asm "vmfir" dest ft is) (:doc "VU0 Move from Integer Register")
  (vu-splat ft (sext 16 (vi is))))
;; MTIR: "it <- fs.fsf15..0"
(defmips vmtir (:asm "vmtir" it fs bc) (:doc "VU0 Move to Integer Register")
  (set-vi it (vf fs bc)))

;;; ---- VU0 data memory ([VUUM] LQI LQD SQI SQD ILWR ISWR) -------------------------------

;; LQI: "ft <- VuMem(is); is <- is + 1" (vi0 not incremented)
;; LQD: "is <- is - 1; ft <- VuMem(is)"
(defmips vlqi (:asm "vlqi" dest ft is) (:doc "VU0 Load Quadword with Post-Increment")
  (let* ((q (vi is))
         (v (if (vu0-window-p q) (vu0-window-read (logand q 63)) (mem-read 128 (vu0-addr q 0) :le))))
    (vu-lanes ft (lane-le 32 v l))
    (set-vi is (+ q 1))))
(defmips vlqd (:asm "vlqd" dest ft is) (:doc "VU0 Load Quadword with Pre-Decrement")
  (let* ((q (if (= is 0) 0 (wrap 16 (- (vi is) 1))))
         (v (if (vu0-window-p q) (vu0-window-read (logand q 63)) (mem-read 128 (vu0-addr q 0) :le))))
    (vu-lanes ft (lane-le 32 v l))
    (set-vi is q)))

;; SQI: "VuMem(it) <- fs; it <- it + 1"; SQD: "it <- it - 1; VuMem(it) <- fs"
(defmacro vu-store-lanes (q)
  `(if (vu0-window-p ,q)
       (vu0-window-write (logand ,q 63) dest (vfv fs))
       (if (= dest 15)
           (mem-write 128 (vu0-addr ,q 0) (vfv fs) :le)
           (progn ,@(loop for l below 4
                          collect `(when (dest-p ,l) (mem-write 32 (vu0-addr ,q ,l) (vf fs ,l) :le)))))))
(defmips vsqi (:asm "vsqi" dest fs it) (:doc "VU0 Store Quadword with Post-Increment")
  (let ((q (vi it)))
    (vu-store-lanes q)
    (set-vi it (+ q 1))))
(defmips vsqd (:asm "vsqd" dest fs it) (:doc "VU0 Store Quadword with Pre-Decrement")
  (let ((q (if (= it 0) 0 (wrap 16 (- (vi it) 1)))))
    (vu-store-lanes q)
    (set-vi it q)))

;; ILWR.f: "it <- VuMem(is).f15..0"; ISWR.f: "VuMem(is).f <- 0^16 || it"
(defmacro vu-ilwr (l)
  `(let* ((q (vi is))
          (v (if (vu0-window-p q) (vu0-window-lane q ,l) (mem-read 32 (vu0-addr q ,l) :le))))
     (set-vi it v)))
(defmacro vu-iswr (l)
  `(let ((q (vi is)))
     (if (vu0-window-p q)
         (vu0-window-write (logand q 63) ,(ash 8 (- l)) (ash (vi it) ,(* 32 l)))
         (mem-write 32 (vu0-addr q ,l) (vi it) :le))))
(defmips vilwr.x (:asm "vilwr.x" it is) (:doc "VU0 Integer Load Word Register x") (vu-ilwr 0))
(defmips vilwr.y (:asm "vilwr.y" it is) (:doc "VU0 Integer Load Word Register y") (vu-ilwr 1))
(defmips vilwr.z (:asm "vilwr.z" it is) (:doc "VU0 Integer Load Word Register z") (vu-ilwr 2))
(defmips vilwr.w (:asm "vilwr.w" it is) (:doc "VU0 Integer Load Word Register w") (vu-ilwr 3))
(defmips viswr.x (:asm "viswr.x" it is) (:doc "VU0 Integer Store Word Register x") (vu-iswr 0))
(defmips viswr.y (:asm "viswr.y" it is) (:doc "VU0 Integer Store Word Register y") (vu-iswr 1))
(defmips viswr.z (:asm "viswr.z" it is) (:doc "VU0 Integer Store Word Register z") (vu-iswr 2))
(defmips viswr.w (:asm "viswr.w" it is) (:doc "VU0 Integer Store Word Register w") (vu-iswr 3))

;;; ---- the random number unit ([VUUM] RINIT RGET RNEXT RXOR) -----------------------------
;;; R is 23 bits, kept as the single 1.R (#x3F800000 | R) that RGET reads.
;;; RNEXT steps R's 23-bit LFSR: shift left one, bit 0 <- bit 4 xor bit 22
;;; of the old R (PCSX2 AdvanceLFSR).

(defmips vrinit (:asm "vrinit" fs bc) (:doc "VU0 Random-Unit Init R Register")
  (setf (vc2 +vu-r+) (logior #x3F800000 (bit-field (vf fs bc) 0 23))))
(defmips vrxor (:asm "vrxor" fs bc) (:doc "VU0 Random-Unit XOR R Register")
  (setf (vc2 +vu-r+) (logior #x3F800000 (bit-field (logxor (vc2 +vu-r+) (vf fs bc)) 0 23))))
(defmips vrget (:asm "vrget" dest ft) (:doc "VU0 Random-Unit Get R Register")
  (vu-splat ft (vc2 +vu-r+)))
(defmips vrnext (:asm "vrnext" dest ft) (:doc "VU0 Random-Unit Next M-Series")
  (let* ((r (vc2 +vu-r+))
         (nr (logior #x3F800000 (bit-field (logior (ash r 1) (logxor (bit-at r 4) (bit-at r 22))) 0 23))))
    (setf (vc2 +vu-r+) nr)
    (vu-splat ft nr)))

;;; ---- micro subroutines ([VUUM] VCALLMS VCALLMSR): recorded, not run (header) --------

(defmips vcallms (:asm "vcallms" imm15) (:doc "VU0 Start Micro Subroutine")
  (setf (vc2 +vu-tpc+) imm15
        (vc2 +vu-stat+) (logior (vc2 +vu-stat+) 1)))
(defmips vcallmsr (:asm "vcallmsr" is) (:doc "VU0 Start Micro Subroutine by Register")
  (setf (vc2 +vu-tpc+) (bit-field (vc2 +vu-cmsar0+) 0 16)
        (vc2 +vu-stat+) (logior (vc2 +vu-stat+) 1)))

;;; ---- moves between the EE and VU0 ([EECORE] QMFC2 QMTC2 CFC2 CTC2 LQC2 SQC2) ---------
;;; the .i forms interlock with a running micro program; with none running
;;; (this file runs none) they are the plain moves

(defmacro qmfc2-body () '(set-gprq rt (vfv fs)))
(defmacro qmtc2-body () '(set-vfv fs (gprq rt)))
(defmips qmfc2 (:asm "qmfc2" rt fs) (:doc "Move Quadword from VU0 Floating-Point Register") (qmfc2-body))
(defmips qmfc2.i (:asm "qmfc2.i" rt fs) (:doc "Move Quadword from VU0, Interlocked") (qmfc2-body))
(defmips qmtc2 (:asm "qmtc2" rt fs) (:doc "Move Quadword to VU0 Floating-Point Register") (qmtc2-body))
(defmips qmtc2.i (:asm "qmtc2.i" rt fs) (:doc "Move Quadword to VU0, Interlocked") (qmtc2-body))

;; CFC2: "rt <- sign_extend(the control register)"; R reads its 23 bits
;; (PCSX2 CFC2); vi registers their 16 bits zero-extended; register 19,
;; reserved, reads #x2E30 whatever was written to it [PS2AUTOTESTS]
;; (cpu/vu0_macro/transfer)
(defmacro cfc2-body ()
  '(set-reg gpr rt (reg32 (cond ((= is 0) 0)
                            ((= is +vu-r+) (bit-field (vc2 +vu-r+) 0 23))
                            ((= is 19) #x2E30)
                            (t (vc2 is))))))
;; CTC2: vi0, MAC, TPC, VPU-STAT are read-only; vi1-15 16 bits; Status
;; keeps its flags and takes the sticky bits 11..6; Clipping 24 bits; R as
;; RINIT; FBRST keeps its bits 11, 10, 3, 2, and its reset bits clear the
;; byte of the unit they reset, VU0's (bit 1) bits 7..0 and VU1's (bit 9)
;; bits 15..8, in FBRST and VPU-STAT (PCSX2 CTC2, vu0ResetRegs,
;; vu1ResetRegs; the rest of a reset and CMSAR1's VU1 start are the
;; machine's). A console after CTC2 of -1 [PS2AUTOTESTS]
;; (cpu/vu0_macro/transfer) reads FBRST 0, as those resets leave it, the
;; reserved 19, 23 and 25 as before (#x2E30, 0, 0), the reserved 24 #x0C0C
;; (FBRST's kept bits, with no reset: no source says why), CMSAR0 and
;; CMSAR1 #xFFFF (16 bits).
(defmacro ctc2-body ()
  '(let ((v (wrap 32 (reg gpr rt))))
     (case is
       ((0 17 19 23 25 26 29) nil)
       (16 (setf (vc2 16) (logior (logand (vc2 16) #x3F) (logand v #xFC0))))
       (18 (setf (vc2 18) (wrap 24 v)))
       (20 (setf (vc2 20) (logior #x3F800000 (bit-field v 0 23))))
       (24 (setf (vc2 24) (logand v #x0C0C)))
       ((27 31) (setf (vc2 is) (wrap 16 v)))
       (28 (let ((keep (logior (if (logbitp 1 v) 0 #x00FF) (if (logbitp 9 v) 0 #xFF00))))
             (setf (vc2 28) (logand v #x0C0C keep)
                   (vc2 +vu-stat+) (logand (vc2 +vu-stat+) (logior keep (wrap 32 (lognot #xFFFF)))))))
       (t (setf (vc2 is) (if (< is 16) (wrap 16 v) v))))))
(defmips cfc2 (:only :r5900) (:asm "cfc2" rt is) (:doc "Move Control from VU0") (cfc2-body))
(defmips cfc2.i (:asm "cfc2.i" rt is) (:doc "Move Control from VU0, Interlocked") (cfc2-body))
(defmips ctc2 (:only :r5900) (:asm "ctc2" rt is) (:doc "Move Control to VU0") (ctc2-body))
(defmips ctc2.i (:asm "ctc2.i" rt is) (:doc "Move Control to VU0, Interlocked") (ctc2-body))

;; LQC2, SQC2: "vAddr <- sign_extend(offset) + GPR[base]", a quadword; the
;; low four address bits are ignored as for LQ (PCSX2's memRead128 aligns)
(defmips lqc2 (:asm "lqc2" ft (simm imm) rs) (:doc "Load Quadword to VU0")
  (set-vfv ft (mem 128 (logand (vaddr rs imm) #xFFFFFFF0))))
(defmips sqc2 (:asm "sqc2" ft (simm imm) rs) (:doc "Store Quadword from VU0")
  (set-mem 128 (logand (vaddr rs imm) #xFFFFFFF0) (vfv ft)))

;;; ---- BC2 ([EECORE] BC2F BC2T BC2FL BC2TL): CPCOND[2] = VPU-STAT bit 8 ----------------

(defmacro cpcond2 () `(bit-at (vc2 +vu-stat+) 8))
(defmips bc2f (:only :r5900) (:asm "bc2f" (b-rel offset)) (:doc "Branch on COP2 False")
  (when (= (cpcond2) 0) (branch-to (branch-target offset))))
(defmips bc2t (:only :r5900) (:asm "bc2t" (b-rel offset)) (:doc "Branch on COP2 True")
  (when (= (cpcond2) 1) (branch-to (branch-target offset))))
(defmips bc2fl (:only :r5900) (:asm "bc2fl" (b-rel offset)) (:doc "Branch on COP2 False Likely")
  (if (= (cpcond2) 0) (branch-to (branch-target offset)) (nullify)))
(defmips bc2tl (:only :r5900) (:asm "bc2tl" (b-rel offset)) (:doc "Branch on COP2 True Likely")
  (if (= (cpcond2) 1) (branch-to (branch-target offset)) (nullify)))
