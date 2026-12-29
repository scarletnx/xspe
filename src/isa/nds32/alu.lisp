;;;; alu.lisp - NDS32 32-bit and 16-bit ALU, shift-ALU, mul/div/MAC, Perf, String and Sat semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [GDB-NDS32] interp.c gives the operations of the base, 16-bit, performance
;;;; and string instructions, [RVP-0911] those of the saturating ones, which
;;;; that extension took over with their names.

(in-package :isa.nds32)

;;; ---- 32-bit immediate ALU -------------------------------------------------

(defnds movi (:doc "Move 20-bit Signed Immediate")
  (set-reg gpr rt (wrap 32 (sext 20 i20s))))

(defnds sethi (:doc "Set High 20-bit Immediate")
  (set-reg gpr rt (wrap 32 (ash i20u 12))))

(defnds addi (:doc "Add 15-bit Signed Immediate")
  (set-reg gpr rt (wrap 32 (+ (reg gpr ra) (sext 15 i15s)))))

(defnds addi.gp (:doc "Add 19-bit Signed Immediate to GP (r29)")
  (set-reg gpr rt (wrap 32 (+ (reg gpr 29) (sext 19 i19s)))))

(defnds subri (:doc "Reverse Subtract Immediate (imm15s - ra)")
  (set-reg gpr rt (wrap 32 (- (sext 15 i15s) (reg gpr ra)))))

(defnds neg (:doc "Negate (0 - ra)")
  (set-reg gpr rt (wrap 32 (- (reg gpr ra)))))

(defnds andi (:doc "Bitwise AND Immediate")
  (set-reg gpr rt (logand (reg gpr ra) i15u)))

(defnds zeb (:doc "Zero-Extend Byte")
  (set-reg gpr rt (wrap 8 (reg gpr ra))))

(defnds xori (:doc "Bitwise XOR Immediate")
  (set-reg gpr rt (logxor (reg gpr ra) i15u)))

(defnds ori (:doc "Bitwise OR Immediate")
  (set-reg gpr rt (logior (reg gpr ra) i15u)))

(defnds bitci (:doc "Bit Clear Immediate (ra & ~i15u)")
  (set-reg gpr rt (logand (reg gpr ra) (lognot i15u))))

(defnds slti (:doc "Set Less Than Immediate Unsigned")
  (set-reg gpr rt (b2i (< (reg gpr ra) (wrap 32 (sext 15 i15s))))))

(defnds sltsi (:doc "Set Less Than Immediate Signed")
  (set-reg gpr rt (b2i (< (sext 32 (reg gpr ra)) (sext 15 i15s)))))

;;; ---- 32-bit register-register ALU and shifts ------------------------------

(defnds add (:doc "Add")
  (set-reg gpr rt (wrap 32 (+ (reg gpr ra) (reg gpr rb)))))

(defnds sub (:doc "Subtract")
  (set-reg gpr rt (wrap 32 (- (reg gpr ra) (reg gpr rb)))))

(defnds and (:doc "Bitwise AND")
  (set-reg gpr rt (logand (reg gpr ra) (reg gpr rb))))

(defnds xor (:doc "Bitwise XOR")
  (set-reg gpr rt (logxor (reg gpr ra) (reg gpr rb))))

(defnds or (:doc "Bitwise OR")
  (set-reg gpr rt (logior (reg gpr ra) (reg gpr rb))))

(defnds nor (:doc "Bitwise NOR")
  (set-reg gpr rt (wrap 32 (lognot (logior (reg gpr ra) (reg gpr rb))))))

(defnds bitc (:doc "Bit Clear (ra & ~rb)")
  (set-reg gpr rt (logand (reg gpr ra) (lognot (reg gpr rb)))))

(defnds slt (:doc "Set Less Than Unsigned")
  (set-reg gpr rt (b2i (< (reg gpr ra) (reg gpr rb)))))

(defnds slts (:doc "Set Less Than Signed")
  (set-reg gpr rt (b2i (< (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb))))))

(defnds slli (:doc "Shift Left Logical Immediate")
  (set-reg gpr rt (wrap 32 (ash (reg gpr ra) ib5u))))

(defnds srli (:doc "Shift Right Logical Immediate")
  (set-reg gpr rt (ash (reg gpr ra) (- ib5u))))

(defnds srai (:doc "Shift Right Arithmetic Immediate")
  (set-reg gpr rt (wrap 32 (ash (sext 32 (reg gpr ra)) (- ib5u)))))

(defnds rotri (:doc "Rotate Right Immediate")
  (let ((v (reg gpr ra)))
    (set-reg gpr rt (if (= ib5u 0) v (logior (ash v (- ib5u)) (wrap 32 (ash v (- 32 ib5u))))))))

(defnds sll (:doc "Shift Left Logical")
  (let ((s (logand (reg gpr rb) 31)))
    (set-reg gpr rt (wrap 32 (ash (reg gpr ra) s)))))

(defnds srl (:doc "Shift Right Logical")
  (let ((s (logand (reg gpr rb) 31)))
    (set-reg gpr rt (ash (reg gpr ra) (- s)))))

(defnds sra (:doc "Shift Right Arithmetic")
  (let ((s (logand (reg gpr rb) 31)))
    (set-reg gpr rt (wrap 32 (ash (sext 32 (reg gpr ra)) (- s))))))

(defnds rotr (:doc "Rotate Right")
  (let ((v (reg gpr ra))
        (s (logand (reg gpr rb) 31)))
    (set-reg gpr rt (if (= s 0) v (logior (ash v (- s)) (wrap 32 (ash v (- 32 s))))))))

(defnds seb (:doc "Sign-Extend Byte")
  (set-reg gpr rt (wrap 32 (sext 8 (reg gpr ra)))))

(defnds seh (:doc "Sign-Extend Halfword")
  (set-reg gpr rt (wrap 32 (sext 16 (reg gpr ra)))))

(defnds zeh (:doc "Zero-Extend Halfword")
  (set-reg gpr rt (wrap 16 (reg gpr ra))))

(defnds wsbh (:doc "Word Swap Bytes within Halfwords")
  (let ((v (reg gpr ra)))
    (set-reg gpr rt (logior (ash (ldb (byte 8 0) v) 8)
                            (ldb (byte 8 8) v)
                            (ash (ldb (byte 8 16) v) 24)
                            (ash (ldb (byte 8 24) v) 16)))))

(defnds sva (:doc "Set Overflow on Signed Add")
  (let* ((a (reg gpr ra)) (b (reg gpr rb))
         (r (wrap 32 (+ a b))))
    (set-reg gpr rt (b2i (and (= (bit-at a 31) (bit-at b 31))
                              (/= (bit-at r 31) (bit-at a 31)))))))

(defnds svs (:doc "Set Overflow on Signed Subtract")
  (let* ((a (reg gpr ra)) (b (reg gpr rb))
         (r (wrap 32 (- a b))))
    (set-reg gpr rt (b2i (and (/= (bit-at a 31) (bit-at b 31))
                              (/= (bit-at r 31) (bit-at a 31)))))))

(defnds cmovz (:doc "Conditional Move if Zero (rb == 0)")
  (when (= (reg gpr rb) 0) (set-reg gpr rt (reg gpr ra))))

(defnds cmovn (:doc "Conditional Move if Nonzero (rb != 0)")
  (when (/= (reg gpr rb) 0) (set-reg gpr rt (reg gpr ra))))

;;; ---- V3 Shift-ALU instructions --------------------------------------------

(defnds add_slli (:doc "Add with Left Shift")
  (set-reg gpr rt (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sh))))))

(defnds sub_slli (:doc "Subtract with Left Shift")
  (set-reg gpr rt (wrap 32 (- (reg gpr ra) (wrap 32 (ash (reg gpr rb) sh))))))

(defnds and_slli (:doc "AND with Left Shift")
  (set-reg gpr rt (logand (reg gpr ra) (wrap 32 (ash (reg gpr rb) sh)))))

(defnds xor_slli (:doc "XOR with Left Shift")
  (set-reg gpr rt (logxor (reg gpr ra) (wrap 32 (ash (reg gpr rb) sh)))))

(defnds or_slli (:doc "OR with Left Shift")
  (set-reg gpr rt (logior (reg gpr ra) (wrap 32 (ash (reg gpr rb) sh)))))

(defnds add_srli (:doc "Add with Logical Right Shift")
  (set-reg gpr rt (wrap 32 (+ (reg gpr ra) (ash (reg gpr rb) (- sh))))))

(defnds sub_srli (:doc "Subtract with Logical Right Shift")
  (set-reg gpr rt (wrap 32 (- (reg gpr ra) (ash (reg gpr rb) (- sh))))))

(defnds and_srli (:doc "AND with Logical Right Shift")
  (set-reg gpr rt (logand (reg gpr ra) (ash (reg gpr rb) (- sh)))))

(defnds xor_srli (:doc "XOR with Logical Right Shift")
  (set-reg gpr rt (logxor (reg gpr ra) (ash (reg gpr rb) (- sh)))))

(defnds or_srli (:doc "OR with Logical Right Shift")
  (set-reg gpr rt (logior (reg gpr ra) (ash (reg gpr rb) (- sh)))))

;;; ---- Multiply, MAC and Divide ---------------------------------------------

(defnds mul (:doc "Multiply 32x32 -> 32")
  (set-reg gpr rt (wrap 32 (* (reg gpr ra) (reg gpr rb)))))

(defnds mult32 (:doc "Multiply 32x32 -> d[dt].lo, d[dt].hi stays")
  (let ((p (wrap 32 (* (reg gpr ra) (reg gpr rb)))))
    (if (= dt 0) (setf (nds32-d0lo cpu) p) (setf (nds32-d1lo cpu) p))))

(defnds mults64 (:doc "Multiply Signed 32x32 -> d[dt]")
  (nds-d-write cpu dt (wrap 64 (* (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb))))))

(defnds mult64 (:doc "Multiply Unsigned 32x32 -> d[dt]")
  (nds-d-write cpu dt (wrap 64 (* (reg gpr ra) (reg gpr rb)))))

(defnds mulsr64 (:doc "Multiply Signed 32x32 -> GPR pair")
  (nds-pair-write cpu rt (wrap 64 (* (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb))))))

(defnds mulr64 (:doc "Multiply Unsigned 32x32 -> GPR pair")
  (nds-pair-write cpu rt (wrap 64 (* (reg gpr ra) (reg gpr rb)))))

(defnds madd32 (:doc "Multiply-Add 32-bit into d[dt].lo")
  (let ((lo (if (= dt 0) (nds32-d0lo cpu) (nds32-d1lo cpu)))
        (p (wrap 32 (* (reg gpr ra) (reg gpr rb)))))
    (if (= dt 0)
        (setf (nds32-d0lo cpu) (wrap 32 (+ lo p)))
        (setf (nds32-d1lo cpu) (wrap 32 (+ lo p))))))

(defnds msub32 (:doc "Multiply-Subtract 32-bit into d[dt].lo")
  (let ((lo (if (= dt 0) (nds32-d0lo cpu) (nds32-d1lo cpu)))
        (p (wrap 32 (* (reg gpr ra) (reg gpr rb)))))
    (if (= dt 0)
        (setf (nds32-d0lo cpu) (wrap 32 (- lo p)))
        (setf (nds32-d1lo cpu) (wrap 32 (- lo p))))))

(defnds maddr32 (:doc "Multiply-Add 32-bit into GPR rt")
  (set-reg gpr rt (wrap 32 (+ (reg gpr rt) (wrap 32 (* (reg gpr ra) (reg gpr rb)))))))

(defnds msubr32 (:doc "Multiply-Subtract 32-bit into GPR rt")
  (set-reg gpr rt (wrap 32 (- (reg gpr rt) (wrap 32 (* (reg gpr ra) (reg gpr rb)))))))

(defnds madds64 (:doc "Multiply-Add Signed 64-bit into d[dt]")
  (let ((acc (nds-d-read cpu dt))
        (p (* (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb)))))
    (nds-d-write cpu dt (wrap 64 (+ acc p)))))

(defnds madd64 (:doc "Multiply-Add Unsigned 64-bit into d[dt]")
  (let ((acc (nds-d-read cpu dt))
        (p (* (reg gpr ra) (reg gpr rb))))
    (nds-d-write cpu dt (wrap 64 (+ acc p)))))

(defnds msubs64 (:doc "Multiply-Subtract Signed 64-bit into d[dt]")
  (let ((acc (nds-d-read cpu dt))
        (p (* (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb)))))
    (nds-d-write cpu dt (wrap 64 (- acc p)))))

(defnds msub64 (:doc "Multiply-Subtract Unsigned 64-bit into d[dt]")
  (let ((acc (nds-d-read cpu dt))
        (p (* (reg gpr ra) (reg gpr rb))))
    (nds-d-write cpu dt (wrap 64 (- acc p)))))

;;; A division by zero raises the arithmetic exception with INT_MASK.IDIVZE (bit
;;; 30) set ([LINUX-NDS32]); without it the destination keeps its value here, and
;;; -2^31 / -1 gives -2^31 *(unverified: no public source says what either gives)*.

(defmacro nds-divide ((q r) signed-p write)
  "WRITE with Q and R the 32-bit quotient and remainder of ra / rb"
  `(let ((a ,(if signed-p '(sext 32 (reg gpr ra)) '(reg gpr ra)))
         (b ,(if signed-p '(sext 32 (reg gpr rb)) '(reg gpr rb))))
     (if (= b 0)
         (when (/= (bit-at (aref (nds32-sr cpu) +sr-int-mask+) 30) 0) (raise :divide-error))
         (let ((,q ,(if signed-p '(if (= b -1) (wrap 32 (- a)) (wrap 32 (truncate a b))) '(wrap 32 (truncate a b))))
               (,r ,(if signed-p '(if (= b -1) 0 (wrap 32 (rem a b))) '(wrap 32 (rem a b)))))
           ,write))))

(defnds divs (:doc "Divide Signed -> d[dt].lo=quot, d[dt].hi=rem")
  (nds-divide (q r) t (nds-d-write cpu dt (logior q (ash r 32)))))

(defnds div (:doc "Divide Unsigned -> d[dt].lo=quot, d[dt].hi=rem")
  (nds-divide (q r) nil (nds-d-write cpu dt (logior q (ash r 32)))))

;; With rt = rd the quotient is what stays.
(defnds divsr (:doc "Divide Signed -> rt=quot, rd=rem")
  (nds-divide (q r) t (progn (set-reg gpr rd r) (set-reg gpr rt q))))

(defnds divr (:doc "Divide Unsigned -> rt=quot, rd=rem")
  (nds-divide (q r) nil (progn (set-reg gpr rd r) (set-reg gpr rt q))))

;;; ---- Performance Extensions (PERF & PERF2) --------------------------------

(defnds max (:doc "Signed Maximum")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (set-reg gpr rt (if (> (sext 32 a) (sext 32 b)) a b))))

(defnds min (:doc "Signed Minimum")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (set-reg gpr rt (if (< (sext 32 a) (sext 32 b)) a b))))

(defnds ave (:doc "Signed Average ((ra + rb + 1) >> 1)")
  (set-reg gpr rt (wrap 32 (ash (+ (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb)) 1) -1))))

(defnds abs (:doc "Absolute Value (saturating INT_MIN -> INT_MAX)")
  (let ((a (sext 32 (reg gpr ra))))
    (set-reg gpr rt (wrap 32 (cond ((= a -2147483648) 2147483647) ((< a 0) (- a)) (t a))))))

(defnds clips (:doc "Clip Signed Value to [-2^imm, 2^imm - 1]")
  (let* ((a (sext 32 (reg gpr ra)))
         (hi (- (ash 1 ib5u) 1))
         (lo (- (ash 1 ib5u))))
    (cond ((> a hi) (nds-set-ov cpu) (set-reg gpr rt (wrap 32 hi)))
          ((< a lo) (nds-set-ov cpu) (set-reg gpr rt (wrap 32 lo)))
          (t (set-reg gpr rt (wrap 32 a))))))

(defnds clip (:doc "Clip Signed Value to [0, 2^imm - 1]")
  (let* ((a (sext 32 (reg gpr ra)))
         (hi (- (ash 1 ib5u) 1)))
    (cond ((> a hi) (nds-set-ov cpu) (set-reg gpr rt (wrap 32 hi)))
          ((< a 0) (nds-set-ov cpu) (set-reg gpr rt 0))
          (t (set-reg gpr rt (wrap 32 a))))))

(defnds clo (:doc "Count Leading Ones")
  (set-reg gpr rt (nds-clz32 (wrap 32 (lognot (reg gpr ra))))))

(defnds clz (:doc "Count Leading Zeros")
  (set-reg gpr rt (nds-clz32 (reg gpr ra))))

(defnds bset (:doc "Bit Set")
  (set-reg gpr rt (logior (reg gpr ra) (ash 1 ib5u))))

(defnds bclr (:doc "Bit Clear")
  (set-reg gpr rt (logand (reg gpr ra) (lognot (ash 1 ib5u)))))

(defnds btgl (:doc "Bit Toggle")
  (set-reg gpr rt (logxor (reg gpr ra) (ash 1 ib5u))))

(defnds btst (:doc "Bit Test (rt = (ra >> ib5u) & 1)")
  (set-reg gpr rt (bit-at (reg gpr ra) ib5u)))

(defnds pbsad (:doc "Parallel Byte Sum of Absolute Differences")
  (let ((a (reg gpr ra)) (b (reg gpr rb)) (sum 0))
    (declare (type (unsigned-byte 32) sum))
    (dotimes (i 4)
      (let ((ba (ldb (byte 8 (* i 8)) a))
            (bb (ldb (byte 8 (* i 8)) b)))
        (setf sum (+ sum (if (>= ba bb) (- ba bb) (- bb ba))))))
    (set-reg gpr rt sum)))

(defnds pbsada (:doc "Parallel Byte Sum of Absolute Differences Accumulate")
  (let ((a (reg gpr ra)) (b (reg gpr rb)) (sum (reg gpr rt)))
    (declare (type (unsigned-byte 32) sum))
    (dotimes (i 4)
      (let ((ba (ldb (byte 8 (* i 8)) a))
            (bb (ldb (byte 8 (* i 8)) b)))
        (setf sum (wrap 32 (+ sum (if (>= ba bb) (- ba bb) (- bb ba)))))))
    (set-reg gpr rt sum)))

;;; The bit stream starts at bit 31. rb holds the position N (4:0, from the left),
;;; the length less one M (12:8), and, across a word boundary, the whole field's M
;;; (20:16), the underflow bit 30 (the field goes on in the next word) and the
;;; refill bit 31 (the next word is wanted). With D = N + M: D < 31 the field is in
;;; the word; D = 31 it ends it; D > 31 its first 32 - N bits are in the word.

(defun nds-low-mask (n)
  "N ones, N 0 to 32"
  (declare (type (unsigned-byte 8) n))
  (- (ash 1 n) 1))

(defun nds-bs-next (spec)
  "rb after BSE or BSP took a field at SPEC"
  (declare (type (unsigned-byte 32) spec))
  (let* ((n (ldb (byte 5 0) spec))
         (m (ldb (byte 5 8) spec))
         (d (+ n m)))
    (cond ((< d 31)
           (let ((s (if (/= (bit-at spec 30) 0)
                        (dpb (ldb (byte 5 16) spec) (byte 8 8) spec)
                        spec)))
             (logior (logand s #x3FFFFFE0) (+ d 1))))
          ((= d 31) (logior (logand spec #x3FFFFFE0) #x80000000))
          (t (logior #xC0000000 (logand spec #x3FE0E0E0) (ash m 16) (ash (- d 32) 8))))))

(defnds bse (:doc "Bit Stream Extraction")
  (let* ((spec (reg gpr rb))
         (n (ldb (byte 5 0) spec))
         (len (+ (ldb (byte 5 8) spec) 1))
         (end (+ n len))
         (src (reg gpr ra))
         (field (nds-low-mask len))
         (bits (if (> end 32)
                   (logand (ash (logand src (nds-low-mask (- 32 n))) (- end 32)) field)
                   (logand (ash src (- (- 32 end))) field)))
         (old (if (/= (bit-at spec 30) 0) (reg gpr rt) 0)))
    (declare (type (unsigned-byte 32) old))
    ;; after an underflow the bits of the field's first part stay
    (set-reg gpr rt (logior (logand old (logxor field #xFFFFFFFF)) bits))
    (set-reg gpr rb (nds-bs-next spec))))

(defnds bsp (:doc "Bit Stream Packing")
  (let* ((spec (reg gpr rb))
         (n (ldb (byte 5 0) spec))
         (len (+ (ldb (byte 5 8) spec) 1))
         (end (+ n len))
         (src (logand (reg gpr ra) (nds-low-mask len)))
         (pos (if (> end 32) 0 (- 32 end)))
         (field (ash (nds-low-mask (if (> end 32) (- 32 n) len)) pos))
         (bits (if (> end 32) (ash src (- (- end 32))) (ash src pos))))
    (set-reg gpr rt (logior (logand (reg gpr rt) (logxor field #xFFFFFFFF)) bits))
    (set-reg gpr rb (nds-bs-next spec))))

;;; ---- String Extension (STR) -----------------------------------------------

;;; The bytes are numbered as memory has them, so by PSW.BE: byte 0 is bits 7:0 of
;;; a little-endian word, bits 31:24 of a big-endian one ([GDB-NDS32]). The result
;;; is the byte's number less 4, 0 with none found.

(defun nds-mem-byte (cpu word i)
  "byte I of WORD in memory order"
  (declare (type nds32 cpu) (type (unsigned-byte 32) word) (type (unsigned-byte 8) i))
  (wrap 8 (ash word (- (if (nds-be-p cpu) (- 24 (* 8 i)) (* 8 i))))))

(defmacro nds-find-byte ((x y) (a b) order test)
  "rt = the number less 4 of the first byte, in ORDER, where TEST holds of the bytes X of A and Y of B"
  `(let ((a ,a) (b ,b) (res 0))
     (declare (type (signed-byte 32) res))
     (nds-do-bytes (i ,order)
       (let ((,x (nds-mem-byte cpu a i)) (,y (nds-mem-byte cpu b i)))
         (declare (ignorable ,y))
         (when (and (= res 0) ,test) (setf res (- i 4)))))
     (set-reg gpr rt (wrap 32 res))))

(defmacro nds-do-bytes ((i order) &body body)
  `(dotimes (k 4)
     (let ((,i ,(if (eq order :up) 'k '(- 3 k)))) ,@body)))

(defnds ffb (:doc "Find First Byte Equal to rb[7:0]")
  (nds-find-byte (x y) ((reg gpr ra) (reg gpr rb)) :up (= x (wrap 8 b))))

(defnds ffbi (:doc "Find First Byte Equal to ib8u")
  (nds-find-byte (x y) ((reg gpr ra) 0) :up (= x ib8u)))

(defnds ffmism (:doc "Find First Mismatch Byte")
  (nds-find-byte (x y) ((reg gpr ra) (reg gpr rb)) :up (/= x y)))

(defnds flmism (:doc "Find Last Mismatch Byte")
  (nds-find-byte (x y) ((reg gpr ra) (reg gpr rb)) :down (/= x y)))

(defnds ffzmism (:doc "Find First Zero or Mismatch Byte")
  (nds-find-byte (x y) ((reg gpr ra) (reg gpr rb)) :up (or (= x 0) (/= x y))))

;;; ---- Saturating Extension (SAT) -------------------------------------------

(defnds kaddw (:doc "Signed Saturating Add Word")
  (set-reg gpr rt (nds-sat32 cpu (+ (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb))))))

(defnds ksubw (:doc "Signed Saturating Subtract Word")
  (set-reg gpr rt (nds-sat32 cpu (- (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb))))))

(defnds kaddh (:doc "Signed Saturating Add Halfword")
  (set-reg gpr rt (nds-sat16 cpu (+ (sext 16 (reg gpr ra)) (sext 16 (reg gpr rb))))))

(defnds ksubh (:doc "Signed Saturating Subtract Halfword")
  (set-reg gpr rt (nds-sat16 cpu (- (sext 16 (reg gpr ra)) (sext 16 (reg gpr rb))))))

(defmacro define-nds-kdm (name ah bh scale doc)
  `(defnds ,name (:doc ,doc)
     (let* ((a (sext 16 (ldb (byte 16 ,(if ah 16 0)) (reg gpr ra))))
            (b (sext 16 (ldb (byte 16 ,(if bh 16 0)) (reg gpr rb))))
            (p ,(if scale `(* 2 (* a b)) `(ash (* a b) -15))))
       ;; -1 x -1 is the one product to saturate: at 2^31 - 1 doubled, at 2^15 - 1 halved
       (set-reg gpr rt (,(if scale 'nds-sat32 'nds-sat16) cpu p)))))

(define-nds-kdm kdmbb nil nil t   "Saturating Double Multiply Bottom x Bottom")
(define-nds-kdm kdmbt nil t   t   "Saturating Double Multiply Bottom x Top")
(define-nds-kdm kdmtb t   nil t   "Saturating Double Multiply Top x Bottom")
(define-nds-kdm kdmtt t   t   t   "Saturating Double Multiply Top x Top")
(define-nds-kdm khmbb nil nil nil "Saturating Half Multiply Bottom x Bottom")
(define-nds-kdm khmbt nil t   nil "Saturating Half Multiply Bottom x Top")
(define-nds-kdm khmtb t   nil nil "Saturating Half Multiply Top x Bottom")
(define-nds-kdm khmtt t   t   nil "Saturating Half Multiply Top x Top")

(defnds kslraw (:doc "Saturating Shift Left/Right Arithmetic Word")
  (let ((a (sext 32 (reg gpr ra)))
        (sh (sext 6 (logand (reg gpr rb) 63))))
    (set-reg gpr rt
             (if (< sh 0)
                 (wrap 32 (ash a sh))
                 (nds-sat32 cpu (ash a (min sh 31)))))))

(defnds kslraw.u (:doc "Saturating Shift Left/Right Arithmetic Word with Rounding")
  (let ((a (sext 32 (reg gpr ra)))
        (sh (sext 6 (logand (reg gpr rb) 63))))
    (set-reg gpr rt
             (if (< sh 0)
                 (let ((r (min (- sh) 31)))    ; a count of 32 shifts 31
                   (wrap 32 (ash (+ a (ash 1 (- r 1))) (- r))))
                 (nds-sat32 cpu (ash a (min sh 31)))))))

(defnds rdov (:doc "Read PSW.OV Saturation Flag")
  (set-reg gpr rt (bit-at (aref (nds32-sr cpu) +sr-psw+) 20)))

(defnds clrov (:doc "Clear PSW.OV Saturation Flag")
  (setf (aref (nds32-sr cpu) +sr-psw+)
        (logand (aref (nds32-sr cpu) +sr-psw+) (lognot #x00100000))))

;;; ---- 16-bit Compressed ALU (NDS16) ----------------------------------------

(defnds mov55 (:doc "16-bit Move 5-bit Reg to 5-bit Reg")
  (set-reg gpr rt5 (reg gpr ra5)))

(defnds movi55 (:doc "16-bit Move 5-bit Signed Immediate")
  (set-reg gpr rt5 (wrap 32 (sext 5 i5s))))

(defnds movpi45 (:doc "16-bit Move Positive Immediate (pi5 + 16)")
  (set-reg gpr (nds-r45 rt4) (+ pi5 16)))

(defnds movd44 (:doc "16-bit Move Double Register Pair")
  (let ((d (ash rt5e 1)) (s (ash ra5e 1)))
    (set-reg gpr d (reg gpr s))
    (set-reg gpr (+ d 1) (reg gpr (+ s 1)))))

(defnds add45 (:doc "16-bit Add rt4 += ra5")
  (let ((d (nds-r45 rt4)))
    (set-reg gpr d (wrap 32 (+ (reg gpr d) (reg gpr ra5))))))

(defnds sub45 (:doc "16-bit Sub rt4 -= ra5")
  (let ((d (nds-r45 rt4)))
    (set-reg gpr d (wrap 32 (- (reg gpr d) (reg gpr ra5))))))

(defnds addi45 (:doc "16-bit Add Immediate rt4 += i5u")
  (let ((d (nds-r45 rt4)))
    (set-reg gpr d (wrap 32 (+ (reg gpr d) i5u)))))

(defnds subi45 (:doc "16-bit Sub Immediate rt4 -= i5u")
  (let ((d (nds-r45 rt4)))
    (set-reg gpr d (wrap 32 (- (reg gpr d) i5u)))))

(defnds srai45 (:doc "16-bit Shift Right Arithmetic Immediate")
  (let ((d (nds-r45 rt4)))
    (set-reg gpr d (wrap 32 (ash (sext 32 (reg gpr d)) (- i5u))))))

(defnds srli45 (:doc "16-bit Shift Right Logical Immediate")
  (let ((d (nds-r45 rt4)))
    (set-reg gpr d (ash (reg gpr d) (- i5u)))))

(defnds slli333 (:doc "16-bit Shift Left Logical Immediate")
  (set-reg gpr rt3 (wrap 32 (ash (reg gpr ra3) i3u))))

(defnds add333 (:doc "16-bit 3-Operand Add")
  (set-reg gpr rt3 (wrap 32 (+ (reg gpr ra3) (reg gpr rb3)))))

(defnds sub333 (:doc "16-bit 3-Operand Subtract")
  (set-reg gpr rt3 (wrap 32 (- (reg gpr ra3) (reg gpr rb3)))))

(defnds addi333 (:doc "16-bit 3-Operand Add Immediate")
  (set-reg gpr rt3 (wrap 32 (+ (reg gpr ra3) i3u))))

(defnds subi333 (:doc "16-bit 3-Operand Sub Immediate")
  (set-reg gpr rt3 (wrap 32 (- (reg gpr ra3) i3u))))

(defnds addri36.sp (:doc "16-bit Add SP + (i6u2 << 2)")
  (set-reg gpr rt3 (wrap 32 (+ (reg gpr 31) (ash i6u2 2)))))

(defnds addi10.sp (:doc "16-bit Adjust SP by Signed 10-bit Immediate")
  (set-reg gpr 31 (wrap 32 (+ (reg gpr 31) (sext 10 i10s)))))

(defnds slts45 (:doc "16-bit Set r15 = (rt4 <s ra5)")
  (set-reg gpr 15 (b2i (< (sext 32 (reg gpr (nds-r45 rt4))) (sext 32 (reg gpr ra5))))))

(defnds slt45 (:doc "16-bit Set r15 = (rt4 <u ra5)")
  (set-reg gpr 15 (b2i (< (reg gpr (nds-r45 rt4)) (reg gpr ra5)))))

(defnds sltsi45 (:doc "16-bit Set r15 = (rt4 <s i5u)")
  (set-reg gpr 15 (b2i (< (sext 32 (reg gpr (nds-r45 rt4))) i5u))))

(defnds slti45 (:doc "16-bit Set r15 = (rt4 <u i5u)")
  (set-reg gpr 15 (b2i (< (reg gpr (nds-r45 rt4)) i5u))))

(defnds zeb33 (:doc "16-bit Zero-Extend Byte")
  (set-reg gpr rt3 (wrap 8 (reg gpr ra3))))

(defnds zeh33 (:doc "16-bit Zero-Extend Halfword")
  (set-reg gpr rt3 (wrap 16 (reg gpr ra3))))

(defnds seb33 (:doc "16-bit Sign-Extend Byte")
  (set-reg gpr rt3 (wrap 32 (sext 8 (reg gpr ra3)))))

(defnds seh33 (:doc "16-bit Sign-Extend Halfword")
  (set-reg gpr rt3 (wrap 32 (sext 16 (reg gpr ra3)))))

(defnds xlsb33 (:doc "16-bit Extract Bit 0")
  (set-reg gpr rt3 (logand (reg gpr ra3) 1)))

(defnds x11b33 (:doc "16-bit Extract Low 11 Bits")
  (set-reg gpr rt3 (logand (reg gpr ra3) #x7FF)))

(defnds bmski33 (:doc "16-bit Bit Mask: Keep Only Bit ia3u")
  (set-reg gpr rt3 (logand (reg gpr rt3) (ash 1 ia3u))))

(defnds fexti33 (:doc "16-bit Extract Low (ia3u + 1) Bits")
  (set-reg gpr rt3 (logand (reg gpr rt3) (- (ash 1 (+ ia3u 1)) 1))))

(defnds neg33 (:doc "16-bit Negate")
  (set-reg gpr rt3 (wrap 32 (- (reg gpr ra3)))))

(defnds not33 (:doc "16-bit Bitwise NOT")
  (set-reg gpr rt3 (wrap 32 (lognot (reg gpr ra3)))))

(defnds mul33 (:doc "16-bit Multiply rt3 *= ra3")
  (set-reg gpr rt3 (wrap 32 (* (reg gpr rt3) (reg gpr ra3)))))

(defnds xor33 (:doc "16-bit XOR rt3 ^= ra3")
  (set-reg gpr rt3 (logxor (reg gpr rt3) (reg gpr ra3))))

(defnds and33 (:doc "16-bit AND rt3 &= ra3")
  (set-reg gpr rt3 (logand (reg gpr rt3) (reg gpr ra3))))

(defnds or33 (:doc "16-bit OR rt3 |= ra3")
  (set-reg gpr rt3 (logior (reg gpr rt3) (reg gpr ra3))))
