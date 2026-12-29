;;;; alu.lisp - CEVA XpertTeak 40-bit ALU, logic, bit-field, shift, and normalization ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defmacro ceva-set-acc-flags-inline (val)
  "Emit pure core flag updates (fz, fm, fe, fn) on st0 from 40-bit expression VAL."
  `(let* ((v40 (wrap 40 ,val))
          (fz (if (= v40 0) 1 0))
          (fm (if (logbitp 39 v40) 1 0))
          (fe (if (/= (ldb (byte 9 31) v40) (if (logbitp 31 v40) #x1FF 0)) 1 0))
          (fn (if (or (= fz 1)
                      (and (= fe 0) (/= (if (logbitp 31 v40) 1 0) (if (logbitp 30 v40) 1 0))))
                  1 0)))
     (set-reg-field st0 fe fe)
     (set-reg-field st0 fn fn)
     (set-reg-field st0 fm fm)
     (set-reg-field st0 fz fz)))

(defmacro ceva-sat-set-a0-inline (val)
  `(let ((v40 (wrap 40 ,val)))
     (ceva-set-acc-flags-inline v40)
     (if (= (reg-field mod0 sata) 0)
         (if (/= (ldb (byte 9 31) v40) (if (logbitp 31 v40) #x1FF 0))
             (progn
               (set-reg-field st0 flm 1)
               (set-reg a0 (if (logbitp 39 v40) #xFF80000000 #x007FFFFFFF)))
             (set-reg a0 v40))
         (set-reg a0 v40))))

(defmacro ceva-sat-set-a1-inline (val)
  `(let ((v40 (wrap 40 ,val)))
     (ceva-set-acc-flags-inline v40)
     (if (= (reg-field mod0 sata) 0)
         (if (/= (ldb (byte 9 31) v40) (if (logbitp 31 v40) #x1FF 0))
             (progn
               (set-reg-field st0 flm 1)
               (set-reg a1 (if (logbitp 39 v40) #xFF80000000 #x007FFFFFFF)))
             (set-reg a1 v40))
         (set-reg a1 v40))))

(defun ceva-alm-extend (op u16val)
  (declare (type (unsigned-byte 8) op) (type (unsigned-byte 16) u16val))
  (case op
    ((3 6 7) (ceva-sext16-40 u16val))
    ((9 11)  (ceva-sext32-40 (ash u16val 16)))
    (t       u16val)))

(defun ceva-do-alm (cpu op val40 ax)
  "Execute Alm/Alu operation OP (0..15) with 40-bit operand VAL40 and Ax (0=a0, 1=a1)."
  (declare (type ceva cpu) (type (unsigned-byte 8) op ax) (type (unsigned-byte 64) val40))
  (let ((acc (ceva-get-ax cpu ax))
        (a (logand val40 #xFFFFFFFFFF)))
    (case (logand op #xF)
      (0  (let ((r (logior acc a))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r)))
      (1  (let ((r (logand acc a))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r)))
      (2  (let ((r (logxor acc a))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r)))
      ((3 9 10)
       (let ((r (ceva-addsub40 cpu acc a 0)))
         (ceva-sat-and-set-ax cpu ax r)))
      (4  (ceva-set-st0-bit cpu 11 (if (= (logand acc a #xFFFF) 0) 1 0)))
      (5  (ceva-set-st0-bit cpu 11 (if (= (logand acc (lognot a) #xFFFF) 0) 1 0)))
      ((6 15)
       (let ((r (ceva-addsub40 cpu acc a 1)))
         (ceva-set-acc-flags cpu r)))
      ((7 11 12)
       (let ((r (ceva-addsub40 cpu acc a 1)))
         (ceva-sat-and-set-ax cpu ax r)))
      (8
       (let* ((prod (ceva-product-bus40 cpu 0))
              (r (ceva-addsub40 cpu acc prod 1)))
         (ceva-sat-and-set-ax cpu ax r)
         (setf (ceva-x0 cpu) (logand a #xFFFF))
         (ceva-do-mul cpu 0 1 1)))
      (13
       (setf (ceva-x0 cpu) (logand a #xFFFF)
             (ceva-y0 cpu) (logand a #xFFFF))
       (ceva-do-mul cpu 0 1 1))
      (14
       (let* ((prod (ceva-product-bus40 cpu 0))
              (r (ceva-addsub40 cpu acc prod 0)))
         (ceva-sat-and-set-ax cpu ax r)
         (setf (ceva-x0 cpu) (logand a #xFFFF)
               (ceva-y0 cpu) (logand a #xFFFF))
         (ceva-do-mul cpu 0 1 1)))
      (t 0))))

(defun ceva-do-alb (cpu op imm16 bv)
  "Execute Alb bit/word op OP (0..7) on 16-bit BV with IMM16 -> (values result modified-p)."
  (declare (type ceva cpu) (type (unsigned-byte 8) op) (type (unsigned-byte 16) imm16 bv))
  (let ((res 0) (modp t))
    (case (logand op 7)
      (0 (setq res (logior imm16 bv)) (ceva-set-st0-bit cpu 10 (logand (ash res -15) 1)))
      (1 (setq res (logand (lognot imm16) bv)) (ceva-set-st0-bit cpu 10 (logand (ash res -15) 1)))
      (2 (setq res (logxor imm16 bv)) (ceva-set-st0-bit cpu 10 (logand (ash res -15) 1)))
      (3 (let* ((sum (+ imm16 bv))
                (s16 (+ (if (logbitp 15 bv) (- bv #x10000) bv)
                        (if (logbitp 15 imm16) (- imm16 #x10000) imm16))))
           (ceva-set-st0-bit cpu 7 (if (>= sum #x10000) 1 0))
           (ceva-set-st0-bit cpu 10 (if (< s16 0) 1 0))
           (setq res (logand sum #xFFFF))))
      (4 (setq res (if (/= (logand imm16 bv) 0) 1 0) modp nil))
      (5 (setq res (if (/= (logand imm16 (lognot bv)) 0) 1 0) modp nil))
      (t (let* ((diff (logand (- bv imm16) #x1FFFF))
                (s16 (- (if (logbitp 15 bv) (- bv #x10000) bv)
                        (if (logbitp 15 imm16) (- imm16 #x10000) imm16))))
           (ceva-set-st0-bit cpu 7 (logand (ash diff -16) 1))
           (ceva-set-st0-bit cpu 10 (if (< s16 0) 1 0))
           (setq res (logand diff #xFFFF))
           (when (= (logand op 7) 6) (setq modp nil)))))
    (ceva-set-st0-bit cpu 11 (if (= res 0) 1 0))
    (values res modp)))

(defun ceva-do-moda (cpu op ab-idx cond)
  "Execute Moda4/Moda3 operation OP on Ab accumulator AB-IDX when COND passes."
  (declare (type ceva cpu) (type (unsigned-byte 8) op ab-idx cond))
  (when (ceva-cond-p cpu cond)
    (let ((v (ceva-get-ab cpu ab-idx)))
      (case (logand op #xF)
        (0  (ceva-shift-bus40 cpu v #xFFFF ab-idx))
        (1  (ceva-shift-bus40 cpu v #xFFFC ab-idx))
        (2  (ceva-shift-bus40 cpu v 1 ab-idx))
        (3  (ceva-shift-bus40 cpu v 4 ab-idx))
        (4  (let ((c (logand (ash (ceva-st0 cpu) -7) 1))
                  (nc (logand v 1)))
              (ceva-set-st0-bit cpu 7 nc)
              (let ((r (logior (ash v -1) (ash c 39))))
                (ceva-set-acc-flags cpu r) (ceva-set-ab cpu ab-idx r))))
        (5  (let ((c (logand (ash (ceva-st0 cpu) -7) 1))
                  (nc (logand (ash v -39) 1)))
              (ceva-set-st0-bit cpu 7 nc)
              (let ((r (logior (logand (ash v 1) #xFFFFFFFFFF) c)))
                (ceva-set-acc-flags cpu r) (ceva-set-ab cpu ab-idx r))))
        (6  (ceva-sat-and-set-ab cpu ab-idx 0))
        (8  (let ((r (logand (lognot v) #xFFFFFFFFFF)))
              (ceva-set-acc-flags cpu r) (ceva-set-ab cpu ab-idx r)))
        (9  (ceva-set-st0-bit cpu 7 (if (/= v 0) 1 0))
            (ceva-set-fv cpu (if (= v #x8000000000) 1 0))
            (ceva-sat-and-set-ab cpu ab-idx (logand (- #x10000000000 v) #xFFFFFFFFFF)))
        (10 (let ((r (ceva-addsub40 cpu v #x8000 0))) (ceva-sat-and-set-ab cpu ab-idx r)))
        (11 (let ((r (ceva-addsub40 cpu (ceva-product-bus40 cpu 0) #x8000 0)))
              (ceva-sat-and-set-ab cpu ab-idx r)))
        (12 (ceva-sat-and-set-ab cpu ab-idx #x8000))
        (13 (let ((r (ceva-addsub40 cpu v 1 0))) (ceva-sat-and-set-ab cpu ab-idx r)))
        (14 (let ((r (ceva-addsub40 cpu v 1 1))) (ceva-sat-and-set-ab cpu ab-idx r)))
        (15 (ceva-sat-and-set-ab cpu ab-idx (ceva-get-ab cpu (logxor ab-idx 1))))
        (t  0)))))

(defun ceva-exp40 (v40)
  "Leading sign-bit count minus 8 (teakra Exp) -> 16-bit unsigned SV."
  (declare (type (unsigned-byte 64) v40))
  (let* ((v (logand v40 #xFFFFFFFFFF))
         (sign (logand (ash v -39) 1))
         (bit 38)
         (count 0))
    (declare (type (signed-byte 16) bit count))
    (loop while (and (>= bit 0) (= (logand (ash v (- bit)) 1) sign))
          do (setq count (+ count 1) bit (- bit 1)))
    (logand (- count 8) #xFFFF)))

;;; Pure core a0/a1 1-word ALU/MOV ops for automatic host tile extraction (src/isel/ceva.lisp)
(defceva or_imm8_a0 (:asm imm8)
  (let ((r (logior (reg a0) imm8)))
    (ceva-set-acc-flags-inline r)
    (set-reg a0 r)))

(defceva xor_imm8_a0 (:asm imm8)
  (let ((r (logxor (reg a0) imm8)))
    (ceva-set-acc-flags-inline r)
    (set-reg a0 r)))

(defceva and_imm8_a0 (:asm imm8)
  (let ((r-flag (logand (reg a0) imm8))
        (r-acc (logior (logand (reg a0) #xFF00) (logand (reg a0) imm8))))
    (ceva-set-acc-flags-inline r-flag)
    (set-reg a0 r-acc)))

(defceva add_imm8_a0 (:asm imm8)
  (let* ((ua (reg a0))
         (sum (+ ua imm8))
         (r (wrap 40 sum))
         (fc0 (if (logbitp 40 sum) 1 0))
         (fv (if (logbitp 39 (logand (lognot (logxor ua imm8)) (logxor ua r))) 1 0)))
    (set-reg-field st0 fc0 fc0)
    (set-reg-field st0 fv fv)
    (ceva-sat-set-a0-inline r)))

(defceva sub_imm8_a0 (:asm imm8)
  (let* ((ua (reg a0))
         (diff (- ua imm8))
         (r (wrap 40 diff))
         (fc0 (if (< ua imm8) 1 0))
         (nb (logxor imm8 #xFFFFFFFFFF))
         (fv (if (logbitp 39 (logand (lognot (logxor ua nb)) (logxor ua r))) 1 0)))
    (set-reg-field st0 fc0 fc0)
    (set-reg-field st0 fv fv)
    (ceva-sat-set-a0-inline r)))

(defceva cmp_imm8_a0 (:asm imm8)
  (let* ((ua (reg a0))
         (diff (- ua imm8))
         (r (wrap 40 diff))
         (fc0 (if (< ua imm8) 1 0))
         (nb (logxor imm8 #xFFFFFFFFFF))
         (fv (if (logbitp 39 (logand (lognot (logxor ua nb)) (logxor ua r))) 1 0)))
    (set-reg-field st0 fc0 fc0)
    (set-reg-field st0 fv fv)
    (ceva-set-acc-flags-inline r)))

(defceva mov_imm8_a0l (:asm imm8)
  (ceva-sat-set-a0-inline imm8))

(defceva clr_a0 (:asm)
  (ceva-sat-set-a0-inline 0))

(defceva not_a0 (:asm)
  (let ((r (wrap 40 (lognot (reg a0)))))
    (ceva-set-acc-flags-inline r)
    (set-reg a0 r)))

(defceva neg_a0 (:asm)
  (let* ((ua (reg a0))
         (r (wrap 40 (- 0 ua))))
    (set-reg-field st0 fc0 (if (/= ua 0) 1 0))
    (set-reg-field st0 fv (if (= ua #x8000000000) 1 0))
    (ceva-sat-set-a0-inline r)))

(defceva inc_a0 (:asm)
  (let* ((ua (reg a0))
         (sum (+ ua 1))
         (r (wrap 40 sum))
         (fv (if (= ua #x7FFFFFFFFF) 1 0)))
    (set-reg-field st0 fc0 (if (logbitp 40 sum) 1 0))
    (set-reg-field st0 fv fv)
    (ceva-sat-set-a0-inline r)))

(defceva dec_a0 (:asm)
  (let* ((ua (reg a0))
         (r (wrap 40 (- ua 1)))
         (fv (if (= ua #x8000000000) 1 0)))
    (set-reg-field st0 fc0 (if (= ua 0) 1 0))
    (set-reg-field st0 fv fv)
    (ceva-sat-set-a0-inline r)))

(defceva or_imm8_a1  (:asm imm8) (let ((r (logior (reg a1) imm8))) (ceva-set-acc-flags-inline r) (set-reg a1 r)))
(defceva xor_imm8_a1 (:asm imm8) (let ((r (logxor (reg a1) imm8))) (ceva-set-acc-flags-inline r) (set-reg a1 r)))
(defceva and_imm8_a1 (:asm imm8)
  (let ((rf (logand (reg a1) imm8)) (ra (logior (logand (reg a1) #xFF00) (logand (reg a1) imm8))))
    (ceva-set-acc-flags-inline rf) (set-reg a1 ra)))
(defceva add_imm8_a1 (:asm imm8) (ceva-sat-set-a1-inline (ceva-addsub40 cpu (reg a1) imm8 0)))
(defceva cmp_imm8_a1 (:asm imm8) (ceva-set-acc-flags cpu (ceva-addsub40 cpu (reg a1) imm8 1)))
(defceva sub_imm8_a1 (:asm imm8) (ceva-sat-set-a1-inline (ceva-addsub40 cpu (reg a1) imm8 1)))
(defceva mov_imm8_a1l (:asm imm8) (ceva-sat-set-a1-inline imm8))

(defun ceva-read-alm-reg5 (cpu op r5)
  (declare (type ceva cpu) (type (unsigned-byte 8) op r5))
  (let ((i (logand r5 #x1F))
        (logic-p (or (= op 0) (= op 1) (= op 2) (= op 4) (= op 5))))
    (cond
      ((and (= i 11) logic-p) (ceva-product-bus40 cpu 0))
      ((= i 11) (logand (ceva-product-bus40 cpu 0) #xFFFFFFFFFF))
      ((and (= i 24) logic-p) (ceva-a0 cpu))
      ((and (= i 25) logic-p) (ceva-a1 cpu))
      ((= i 24) (ceva-a0 cpu))
      ((= i 25) (ceva-a1 cpu))
      (t (ceva-alm-extend op (ceva-read-reg5-raw cpu r5))))))

(defun ceva-read-exp-reg5 (cpu r5)
  (declare (type ceva cpu) (type (unsigned-byte 8) r5))
  (let ((i (logand r5 #x1F)))
    (cond ((= i 24) (ceva-a0 cpu))
          ((= i 25) (ceva-a1 cpu))
          (t (ceva-sext32-40 (ash (ceva-read-reg5-raw cpu r5) 16))))))

(defun ceva-do-divs (cpu da ax)
  (declare (type ceva cpu) (type (unsigned-byte 16) da) (type (unsigned-byte 8) ax))
  (let* ((db (ceva-get-ax cpu ax))
         (sub40 (logand (- db (ash da 15)) #xFFFFFFFFFF)))
    (if (logbitp 39 sub40)
        (let ((r (logand (ash db 1) #xFFFFFFFFFF)))
          (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r))
        (let ((r (logand (+ (ash sub40 1) 1) #xFFFFFFFFFF)))
          (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r)))))

(defceva norm (:asm ax rn stepzids)
  ;; one step of a normalization, while fn is clear
  (when (= (logand (ceva-st0 cpu) #x200) 0)
    (let ((v (ceva-get-ax cpu ax)))
      (ceva-set-fv cpu (if (= (logand (ash v -38) 1) (logand (ash v -39) 1)) 0 1))
      (ceva-set-st0-bit cpu 7 (logand (ash v -39) 1))
      (let ((r (logand (ash v 1) #xFFFFFFFFFF)))
        (ceva-set-acc-flags cpu r)
        (ceva-set-ax cpu ax r)))
    (ceva-rn-modify cpu rn stepzids 0)
    (ceva-set-st0-bit cpu 4 (if (= (aref (ceva-r cpu) rn) 0) 1 0))))

(defceva alm (:asm alm memimm8 ax) 
  (ceva-do-alm cpu alm (ceva-alm-extend alm (ceva-read-memimm8 cpu memimm8)) ax))

(defceva alm_1 (:asm alm rn stepzids ax) 
  (ceva-do-alm cpu alm (ceva-alm-extend alm (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids))) ax))

(defceva alm_2 (:asm alm register ax) 
  (ceva-do-alm cpu alm (ceva-read-alm-reg5 cpu alm register) ax))

(defceva alm_r6 (:asm ax) 
  (ceva-do-alm cpu 0 (ceva-alm-extend 0 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_1 (:asm ax) 
  (ceva-do-alm cpu 1 (ceva-alm-extend 1 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_2 (:asm ax) 
  (ceva-do-alm cpu 2 (ceva-alm-extend 2 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_3 (:asm ax) 
  (ceva-do-alm cpu 3 (ceva-alm-extend 3 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_4 (:asm ax) 
  (ceva-do-alm cpu 4 (ceva-alm-extend 4 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_5 (:asm ax) 
  (ceva-do-alm cpu 5 (ceva-alm-extend 5 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_6 (:asm ax) 
  (ceva-do-alm cpu 6 (ceva-alm-extend 6 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_7 (:asm ax) 
  (ceva-do-alm cpu 7 (ceva-alm-extend 7 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_8 (:asm ax) 
  (ceva-do-alm cpu 8 (ceva-alm-extend 8 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_9 (:asm ax) 
  (ceva-do-alm cpu 9 (ceva-alm-extend 9 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_10 (:asm ax) 
  (ceva-do-alm cpu 10 (ceva-alm-extend 10 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_11 (:asm ax) 
  (ceva-do-alm cpu 11 (ceva-alm-extend 11 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_12 (:asm ax) 
  (ceva-do-alm cpu 12 (ceva-alm-extend 12 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_13 (:asm) 
  (ceva-do-alm cpu 13 (ceva-alm-extend 13 (aref (ceva-r cpu) 6)) 0))

(defceva alm_r6_14 (:asm ax) 
  (ceva-do-alm cpu 14 (ceva-alm-extend 14 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_15 (:asm ax) 
  (ceva-do-alm cpu 15 (ceva-alm-extend 15 (aref (ceva-r cpu) 6)) ax))

(defceva alu (:asm alu word2 ax) 
  (ceva-do-alm cpu alu (ceva-alm-extend alu (ceva-dmem-read cpu word2)) ax))

(defceva alu_1 (:asm alu word2 ax) 
  (ceva-do-alm cpu (logior 6 alu) (ceva-alm-extend (logior 6 alu) (ceva-dmem-read cpu word2)) ax))

(defceva alu_2 (:asm alu word2 ax) 
  (ceva-do-alm cpu alu (ceva-alm-extend alu (ceva-read-memr7imm16 cpu word2)) ax))

(defceva alu_3 (:asm alu word2 ax) 
  (ceva-do-alm cpu (logior 6 alu) (ceva-alm-extend (logior 6 alu) (ceva-read-memr7imm16 cpu word2)) ax))

(defceva alu_4 (:asm alu word2 ax) 
  (ceva-do-alm cpu alu (ceva-alm-extend alu word2) ax))

(defceva alu_5 (:asm alu word2 ax) 
  (ceva-do-alm cpu (logior 6 alu) (ceva-alm-extend (logior 6 alu) word2) ax))

(defceva alu_6 (:asm alu memr7imm7s ax) 
  (ceva-do-alm cpu alu (ceva-alm-extend alu (ceva-read-memr7imm7s cpu memr7imm7s)) ax))

(defceva alu_7 (:asm alu memr7imm7s ax) 
  (ceva-do-alm cpu (logior 6 alu) (ceva-alm-extend (logior 6 alu) (ceva-read-memr7imm7s cpu memr7imm7s)) ax))

(defceva or (:asm ab ax ax1) 
  (let ((r (logior (ceva-get-ab cpu ab) (ceva-get-ax cpu ax)))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax1 r)))

(defceva or_1 (:asm ax bx ax1) 
  (let ((r (logior (ceva-get-ax cpu ax) (ceva-get-ab cpu bx)))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax1 r)))

(defceva or_2 (:asm bx bx1 ax) 
  (let ((r (logior (ceva-get-ab cpu bx) (ceva-get-ab cpu bx1)))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r)))

(defceva alb (:asm alb word2 memimm8) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu alb word2 (ceva-read-memimm8 cpu memimm8)) (when modp (ceva-write-memimm8 cpu memimm8 res))))

(defceva alb_1 (:asm alb word2 rn stepzids) 
  (let ((addr (ceva-rn-step cpu rn stepzids))) (multiple-value-bind (res modp) (ceva-do-alb cpu alb word2 (ceva-dmem-read cpu addr)) (when modp (ceva-dmem-write cpu addr res)))))

(defceva alb_2 (:asm alb word2 register)
  (let ((bv (if (= register 11)
                (logand (ash (ceva-product-bus40 cpu 0) -16) #xFFFF)
                (ceva-read-reg5-raw cpu register))))
    (if (or (= register 24) (= register 25))
        ;; a whole accumulator here has no known behaviour
        (raise :undescribed)
        (multiple-value-bind (res modp) (ceva-do-alb cpu alb word2 bv)
          (when modp (ceva-write-reg5-raw cpu register res))))))

(defceva alb_r6 (:asm alb word2) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu alb word2 (aref (ceva-r cpu) 6)) (when modp (setf (aref (ceva-r cpu) 6) res))))

(defceva alb_3 (:asm word2 sttmod) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu 0 word2 (ceva-read-sttmod cpu sttmod)) (when modp (ceva-write-sttmod cpu sttmod res))))

(defceva alb_4 (:asm word2 sttmod) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu 1 word2 (ceva-read-sttmod cpu sttmod)) (when modp (ceva-write-sttmod cpu sttmod res))))

(defceva alb_5 (:asm word2 sttmod) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu 2 word2 (ceva-read-sttmod cpu sttmod)) (when modp (ceva-write-sttmod cpu sttmod res))))

(defceva alb_6 (:asm word2 sttmod) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu 4 word2 (ceva-read-sttmod cpu sttmod)) (when modp (ceva-write-sttmod cpu sttmod res))))

(defceva alb_7 (:asm word2 sttmod) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu 5 word2 (ceva-read-sttmod cpu sttmod)) (when modp (ceva-write-sttmod cpu sttmod res))))

(defceva add (:asm ab bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-addsub40 cpu (ceva-get-ab cpu bx) (ceva-get-ab cpu ab) 0)))

(defceva add_1 (:asm bx ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-get-ab cpu bx) 0)))

(defceva add_p1 (:asm ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 1) 0)))

(defceva add_2 (:asm px bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-addsub40 cpu (ceva-get-ab cpu bx) (ceva-product-bus40 cpu px) 0)))

(defceva sub (:asm ab bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-addsub40 cpu (ceva-get-ab cpu bx) (ceva-get-ab cpu ab) 1)))

(defceva sub_1 (:asm bx ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-get-ab cpu bx) 1)))

(defceva sub_p1 (:asm ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 1) 1)))

(defceva sub_2 (:asm px bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-addsub40 cpu (ceva-get-ab cpu bx) (ceva-product-bus40 cpu px) 1)))

(defceva moda4 (:asm moda4 cond) 
  (ceva-do-moda cpu moda4 (+ 2 0) cond))

(defceva moda4_1 (:asm moda4 cond) 
  (ceva-do-moda cpu (logior 4 moda4) (+ 2 0) cond))

(defceva moda4_2 (:asm) 
  (ceva-do-moda cpu 6 (+ 2 0) 1))

(defceva moda4_3 (:asm cond) 
  (ceva-do-moda cpu 6 (+ 2 0) (logior 2 cond)))

(defceva moda4_4 (:asm cond) 
  (ceva-do-moda cpu 6 (+ 2 0) (logior 4 cond)))

(defceva moda4_5 (:asm cond) 
  (ceva-do-moda cpu 6 (+ 2 0) (logior 8 cond)))

(defceva moda4_6 (:asm) 
  (ceva-do-moda cpu 8 (+ 2 0) 1))

(defceva moda4_7 (:asm cond) 
  (ceva-do-moda cpu 8 (+ 2 0) (logior 2 cond)))

(defceva moda4_8 (:asm cond) 
  (ceva-do-moda cpu 8 (+ 2 0) (logior 4 cond)))

(defceva moda4_9 (:asm cond) 
  (ceva-do-moda cpu 8 (+ 2 0) (logior 8 cond)))

(defceva moda4_10 (:asm) 
  (ceva-do-moda cpu 9 (+ 2 0) 1))

(defceva moda4_11 (:asm cond) 
  (ceva-do-moda cpu 9 (+ 2 0) (logior 2 cond)))

(defceva moda4_12 (:asm cond) 
  (ceva-do-moda cpu 9 (+ 2 0) (logior 4 cond)))

(defceva moda4_13 (:asm cond) 
  (ceva-do-moda cpu 9 (+ 2 0) (logior 8 cond)))

(defceva moda4_14 (:asm moda4 cond) 
  (ceva-do-moda cpu (logior 10 moda4) (+ 2 0) cond))

(defceva moda4_15 (:asm cond) 
  (ceva-do-moda cpu 12 (+ 2 0) cond))

(defceva moda4_16 (:asm) 
  (ceva-do-moda cpu 13 (+ 2 0) 1))

(defceva moda4_17 (:asm cond) 
  (ceva-do-moda cpu 13 (+ 2 0) (logior 2 cond)))

(defceva moda4_18 (:asm cond) 
  (ceva-do-moda cpu 13 (+ 2 0) (logior 4 cond)))

(defceva moda4_19 (:asm cond) 
  (ceva-do-moda cpu 13 (+ 2 0) (logior 8 cond)))

(defceva moda4_20 (:asm) 
  (ceva-do-moda cpu 14 (+ 2 0) 1))

(defceva moda4_21 (:asm cond) 
  (ceva-do-moda cpu 14 (+ 2 0) (logior 2 cond)))

(defceva moda4_22 (:asm cond) 
  (ceva-do-moda cpu 14 (+ 2 0) (logior 4 cond)))

(defceva moda4_23 (:asm cond) 
  (ceva-do-moda cpu 14 (+ 2 0) (logior 8 cond)))

(defceva moda4_24 (:asm cond) 
  (ceva-do-moda cpu 15 (+ 2 0) cond))

(defceva moda4_25 (:asm moda4 cond) 
  (ceva-do-moda cpu moda4 (+ 2 1) cond))

(defceva moda4_26 (:asm moda4 cond) 
  (ceva-do-moda cpu (logior 4 moda4) (+ 2 1) cond))

(defceva moda4_27 (:asm cond) 
  (ceva-do-moda cpu 6 (+ 2 1) cond))

(defceva moda4_28 (:asm moda4 cond) 
  (ceva-do-moda cpu (logior 8 moda4) (+ 2 1) cond))

(defceva moda3 (:asm moda3 bx cond)
  ;; Moda3 is the first seven of Moda4 and then clrr
  (ceva-do-moda cpu (if (= moda3 7) 12 moda3) bx cond))

(defun ceva-do-clear-pair (cpu a b v)
  "V into two accumulators.  b0 and b1 as the first take the other b; a0 twice takes a1; a1 takes b1 when
named and b0 otherwise."
  (declare (type ceva cpu) (type (unsigned-byte 8) a b) (type (unsigned-byte 16) v))
  (let ((second (case a
                  (0 1)
                  (1 0)
                  (2 (if (= b 2) 3 b))
                  (t (if (= b 1) 1 0)))))
    (ceva-sat-and-set-ab cpu a v)
    (ceva-sat-and-set-ab cpu second v)))

(defceva clr (:asm ab ab1) 
  (ceva-do-clear-pair cpu ab ab1 0))

(defceva clrr (:asm ab ab1) 
  (ceva-do-clear-pair cpu ab ab1 #x8000))

(defceva bitrev (:asm rn) 
  (setf (aref (ceva-r cpu) rn) (ceva-bitrev16 (aref (ceva-r cpu) rn))))

(defceva shfc (:asm ab ab1 cond) 
  (when (ceva-cond-p cpu cond) (ceva-shift-bus40 cpu (ceva-get-ab cpu ab) (ceva-sv cpu) ab1)))

(defceva shfi (:asm ab ab1 imm6s) 
  (ceva-shift-bus40 cpu (ceva-get-ab cpu ab) (ceva-sext6-16 imm6s) ab1))

(defceva tstb (:asm memimm8 imm4) 
  (ceva-set-st0-bit cpu 11 (logand (ash (ceva-read-memimm8 cpu memimm8) (- imm4)) 1)))

(defceva tstb_1 (:asm rn stepzids imm4) 
  (ceva-set-st0-bit cpu 11 (logand (ash (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)) (- imm4)) 1)))

(defceva tstb_2 (:asm register imm4) 
  (ceva-set-st0-bit cpu 11 (logand (ash (ceva-read-reg5-raw cpu register) (- imm4)) 1)))

(defceva tstb_3 (:asm register imm4) 
  (ceva-set-st0-bit cpu 11 (logand (ash (ceva-read-reg5-raw cpu (logior 16 register)) (- imm4)) 1)))

(defceva tstb_4 (:asm imm4) 
  (ceva-set-st0-bit cpu 11 (logand (ash (ceva-read-reg5-raw cpu 25) (- imm4)) 1)))

(defceva tstb_5 (:asm register imm4) 
  (ceva-set-st0-bit cpu 11 (logand (ash (ceva-read-reg5-raw cpu (logior 26 register)) (- imm4)) 1)))

(defceva tstb_6 (:asm register imm4) 
  (ceva-set-st0-bit cpu 11 (logand (ash (ceva-read-reg5-raw cpu (logior 28 register)) (- imm4)) 1)))

(defceva tstb_r6 (:asm imm4) 
  (ceva-set-st0-bit cpu 11 (logand (ash (aref (ceva-r cpu) 6) (- imm4)) 1)))

(defceva tstb_7 (:asm sttmod word2)
  ;; a bit number above 15 has no known behaviour
  (if (> word2 15)
      (raise :undescribed)
      (ceva-set-st0-bit cpu 11 (logand (ash (ceva-read-sttmod cpu sttmod) (- word2)) 1))))

(defceva exp (:asm bx) 
  (progn (setf (ceva-sv cpu) (ceva-exp40 (ceva-get-ab cpu bx)))))

(defceva exp_1 (:asm bx ax) 
  (let ((sv (ceva-exp40 (ceva-get-ab cpu bx)))) (setf (ceva-sv cpu) sv) (ceva-set-ax cpu ax (ceva-sext16-40 sv))))

(defceva exp_2 (:asm rn stepzids) 
  (progn (setf (ceva-sv cpu) (ceva-exp40 (ceva-sext32-40 (ash (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)) 16))))))

(defceva exp_3 (:asm rn stepzids ax) 
  (let ((sv (ceva-exp40 (ceva-sext32-40 (ash (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)) 16))))) (setf (ceva-sv cpu) sv) (ceva-set-ax cpu ax (ceva-sext16-40 sv))))

(defceva exp_4 (:asm register) 
  (progn (setf (ceva-sv cpu) (ceva-exp40 (ceva-read-exp-reg5 cpu register)))))

(defceva exp_5 (:asm register ax) 
  (let ((sv (ceva-exp40 (ceva-read-exp-reg5 cpu register)))) (setf (ceva-sv cpu) sv) (ceva-set-ax cpu ax (ceva-sext16-40 sv))))

(defceva exp_r6 (:asm) 
  (progn (setf (ceva-sv cpu) (ceva-exp40 (ceva-sext32-40 (ash (aref (ceva-r cpu) 6) 16))))))

(defceva exp_r6_1 (:asm ax) 
  (let ((sv (ceva-exp40 (ceva-sext32-40 (ash (aref (ceva-r cpu) 6) 16))))) (setf (ceva-sv cpu) sv) (ceva-set-ax cpu ax (ceva-sext16-40 sv))))

(defceva lim (:asm ax ax1) 
  (let ((v (ceva-sat40 cpu (ceva-get-ax cpu ax)))) (ceva-set-acc-flags cpu v) (ceva-set-ax cpu ax1 v)))

(defceva divs (:asm memimm8 ax) 
  (ceva-do-divs cpu (ceva-read-memimm8 cpu memimm8) ax))

(defceva cmp (:asm ax bx) 
  (ceva-set-acc-flags cpu (ceva-addsub40 cpu (ceva-get-ab cpu bx) (ceva-get-ax cpu ax) 1)))

(defceva cmp_b0_b1 (:asm) 
  (ceva-set-acc-flags cpu (ceva-addsub40 cpu (ceva-b1 cpu) (ceva-b0 cpu) 1)))

(defceva cmp_b1_b0 (:asm) 
  (ceva-set-acc-flags cpu (ceva-addsub40 cpu (ceva-b0 cpu) (ceva-b1 cpu) 1)))

(defceva cmp_1 (:asm bx ax) 
  (ceva-set-acc-flags cpu (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-get-ab cpu bx) 1)))

(defceva cmp_p1_to (:asm ax) 
  (ceva-set-acc-flags cpu (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 1) 1)))

;;; ---------------------------------------------------------------------------
;;; Paired 16-bit add/sub over two memory operands or one and sv
;;; ---------------------------------------------------------------------------

(defun ceva-counter-ab (ab)
  "The other accumulator of the pair: a0 and a1, b0 and b1."
  (declare (type (unsigned-byte 8) ab))
  (logxor ab 1))

(defun ceva-op16 (x y sub)
  (declare (type (unsigned-byte 16) x y) (type (unsigned-byte 8) sub))
  (logand (if (= sub 1) (- (+ x #x10000) y) (+ x y)) #xFFFF))

(defun ceva-op-high (x y sub)
  "The upper half of a paired result: the sign-extended halves added or subtracted, placed at bit 16."
  (declare (type (unsigned-byte 16) x y) (type (unsigned-byte 8) sub))
  (let* ((a (ceva-sext16-40 x))
         (b (ceva-sext16-40 y))
         (r (ceva-mask40 (if (= sub 1) (- (+ a #x10000000000) b) (+ a b)))))
    (ceva-mask40 (ash r 16))))

(defun ceva-do-pair (cpu ap si sj ab hsub lsub)
  "Both operands from memory, i at Rn of the ArpRn and j at its pair, the low halves at their offsets."
  (declare (type ceva cpu) (type (unsigned-byte 8) ap si sj ab hsub lsub))
  (let* ((ui (ceva-arp-rn cpu ap 0))
         (uj (ceva-arp-rn cpu ap 1))
         (i (ceva-rn-step-ex cpu ui (ceva-arp-step cpu si 0)))
         (j (ceva-rn-step-ex cpu uj (ceva-arp-step cpu sj 1)))
         (hi (ceva-op-high (ceva-dmem-read cpu j) (ceva-dmem-read cpu i) hsub))
         (xj (ceva-dmem-read cpu (ceva-offset-address cpu uj j (ceva-arp-offset cpu sj 1) 0)))
         (xi (ceva-dmem-read cpu (ceva-offset-address cpu ui i (ceva-arp-offset cpu si 0) 0))))
    (ceva-set-ab cpu ab (logior hi (ceva-op16 xj xi lsub)))))

(defun ceva-do-pair-sv (cpu arrn arstep ab hsub lsub)
  "One operand from memory and its offset, the other sv."
  (declare (type ceva cpu) (type (unsigned-byte 8) arrn arstep ab hsub lsub))
  (let* ((u (ceva-arrn-unit cpu arrn))
         (address (ceva-rn-step-ex cpu u (ceva-arstep-val cpu arstep)))
         (hi (ceva-op-high (ceva-dmem-read cpu address) (ceva-sv cpu) hsub))
         (x (ceva-dmem-read cpu (ceva-offset-address cpu u address (ceva-aroffset cpu arstep) 0))))
    (ceva-set-ab cpu ab (logior hi (ceva-op16 x (ceva-sv cpu) lsub)))))

(defun ceva-do-pair-mov-sv (cpu ap si sj ab side)
  "Subtract/add with sv from the operand of SIDE (0 i, 1 j), then load sv from the other side."
  (declare (type ceva cpu) (type (unsigned-byte 8) ap si sj ab side))
  (let* ((ui (ceva-arp-rn cpu ap 0))
         (uj (ceva-arp-rn cpu ap 1))
         (i (ceva-rn-step-ex cpu ui (ceva-arp-step cpu si 0)))
         (j (ceva-rn-step-ex cpu uj (ceva-arp-step cpu sj 1)))
         (from (if (= side 0) i j))
         (hi (ceva-op-high (ceva-dmem-read cpu from) (ceva-sv cpu) 1))
         (x (ceva-dmem-read cpu (ceva-offset-address cpu (if (= side 0) ui uj) from
                                                     (ceva-arp-offset cpu (if (= side 0) si sj) side) 0))))
    (ceva-set-ab cpu ab (logior hi (ceva-op16 x (ceva-sv cpu) 0)))
    (setf (ceva-sv cpu) (ceva-dmem-read cpu (if (= side 0) j i)))))

(defun ceva-do-pair-sv-mov (cpu ap si sj ab side)
  "Add/subtract sv to the operand of SIDE, then store the old low half of AB at the other side."
  (declare (type ceva cpu) (type (unsigned-byte 8) ap si sj ab side))
  (let* ((ui (ceva-arp-rn cpu ap 0))
         (uj (ceva-arp-rn cpu ap 1))
         (i (ceva-rn-step-ex cpu ui (ceva-arp-step cpu si 0)))
         (j (ceva-rn-step-ex cpu uj (ceva-arp-step cpu sj 1)))
         (from (if (= side 0) i j))
         (hi (ceva-op-high (ceva-dmem-read cpu from) (ceva-sv cpu) 0))
         (x (ceva-dmem-read cpu (ceva-offset-address cpu (if (= side 0) ui uj) from
                                                     (ceva-arp-offset cpu (if (= side 0) si sj) side) 0)))
         (old (logand (ceva-get-sat-ab-noflag cpu ab) #xFFFF)))
    (ceva-set-ab cpu ab (logior hi (ceva-op16 x (ceva-sv cpu) 1)))
    (ceva-dmem-write cpu (if (= side 0) j i) old)))

(defceva add_add (:asm ab arprn1 arpstep1 arpstep11)
  (ceva-do-pair cpu arprn1 arpstep11 arpstep1 ab 0 0))

(defceva add_sub (:asm ab arprn1 arpstep1 arpstep11)
  (ceva-do-pair cpu arprn1 arpstep11 arpstep1 ab 0 1))

(defceva sub_add (:asm ab arprn1 arpstep1 arpstep11)
  (ceva-do-pair cpu arprn1 arpstep11 arpstep1 ab 1 0))

(defceva sub_sub (:asm ab arprn1 arpstep1 arpstep11)
  (ceva-do-pair cpu arprn1 arpstep11 arpstep1 ab 1 1))

(defceva add_sub_sv (:asm ab arrn1 arstep1)
  (ceva-do-pair-sv cpu arrn1 arstep1 ab 0 1))

(defceva sub_add_sv (:asm ab arrn1 arstep1)
  (ceva-do-pair-sv cpu arrn1 arstep1 ab 1 0))

(defceva sub_add_i_mov_j_sv (:asm arprn1 ab arpstep1 arpstep11)
  (ceva-do-pair-mov-sv cpu arprn1 arpstep11 arpstep1 ab 0))

(defceva sub_add_j_mov_i_sv (:asm ab arprn1 arpstep1 arpstep11)
  (ceva-do-pair-mov-sv cpu arprn1 arpstep11 arpstep1 ab 1))

(defceva add_sub_i_mov_j (:asm arprn1 ab arpstep1 arpstep11)
  (ceva-do-pair-sv-mov cpu arprn1 arpstep11 arpstep1 ab 0))

(defceva add_sub_j_mov_i (:asm arprn1 ab arpstep1 arpstep11)
  (ceva-do-pair-sv-mov cpu arprn1 arpstep11 arpstep1 ab 1))

(defceva and (:asm ax ab ab1)
  (let ((v (logand (ceva-get-ab cpu ab) (ceva-get-ab cpu ab1))))
    (ceva-set-acc-flags cpu v)
    (ceva-set-ax cpu ax v)))

;;; ---------------------------------------------------------------------------
;;; Minimum, maximum and the Viterbi forms
;;; ---------------------------------------------------------------------------

(defun ceva-do-minmax (cpu ax step kind mem)
  "Compare a[AX] with the other a (MEM 0) or the word at r0 (MEM 1), step r0, and on a hit take the other
value and keep r0 in mixp.  KIND: 0 max >=, 1 max >, 2 min <=, 3 min <."
  (declare (type ceva cpu) (type (unsigned-byte 8) ax step kind mem))
  (let* ((u (ceva-get-ax cpu ax))
         (other (ceva-get-ax cpu (logxor ax 1)))
         (r0 (ceva-rn-modify cpu 0 (logand step 3) 0))
         (v (if (= mem 1)
                (ceva-sext16-40 (ceva-dmem-read cpu (ceva-rn-address cpu 0 r0)))
                other))
         ;; flipping the sign bit orders 40-bit two's complement values as unsigned ones
         (su (logxor u #x8000000000))
         (sv (logxor v #x8000000000))
         (hit (case kind
                (0 (>= sv su))
                (1 (> sv su))
                (2 (<= sv su))
                (t (< sv su)))))
    (if hit
        (progn
          (ceva-set-st0-bit cpu 10 1)
          (setf (ceva-mixp cpu) r0)
          (ceva-set-ax cpu ax v))
        (ceva-set-st0-bit cpu 10 0))))

(defceva max_ge (:asm ax stepzids) (ceva-do-minmax cpu ax stepzids 0 0))
(defceva max_gt (:asm ax stepzids) (ceva-do-minmax cpu ax stepzids 1 0))
(defceva min_le (:asm ax stepzids) (ceva-do-minmax cpu ax stepzids 2 0))
(defceva min_lt (:asm ax stepzids) (ceva-do-minmax cpu ax stepzids 3 0))
(defceva max_ge_r0 (:asm ax stepzids) (ceva-do-minmax cpu ax stepzids 0 1))
(defceva max_gt_r0 (:asm ax stepzids) (ceva-do-minmax cpu ax stepzids 1 1))
(defceva min_le_r0 (:asm ax stepzids) (ceva-do-minmax cpu ax stepzids 2 1))
(defceva min_lt_r0 (:asm ax stepzids) (ceva-do-minmax cpu ax stepzids 3 1))

(defun ceva-vtr-shift (cpu)
  "Shift the two Viterbi trace registers right and take fc0 into vtr0, fc1 into vtr1."
  (declare (type ceva cpu))
  (let ((c0 (logand (ash (ceva-st0 cpu) -7) 1))
        (c1 (logand (ash (ceva-stt0 cpu) -11) 1)))
    (setf (ceva-vtr0 cpu) (logior (ash (ceva-vtr0 cpu) -1) (ash c0 15))
          (ceva-vtr1 cpu) (logior (ash (ceva-vtr1 cpu) -1) (ash c1 15)))
    0))

(defun ceva-do-minmax-vtr (cpu a b least)
  "Per half minimum (LEAST 1) or maximum of accumulators A and B, into A.  fc0 and fc1 say that the high
(24-bit) and low (16-bit) half came from B; both go into the trace registers."
  (declare (type ceva cpu) (type (unsigned-byte 8) a b least))
  (let* ((u (ceva-get-ab cpu a))
         (v (ceva-get-ab cpu b))
         (uh (logxor (logand (ash u -16) #xFFFFFF) #x800000))
         (vh (logxor (logand (ash v -16) #xFFFFFF) #x800000))
         (ul (logxor (logand u #xFFFF) #x8000))
         (vl (logxor (logand v #xFFFF) #x8000))
         (c0 (if (if (= least 1) (>= uh vh) (>= vh uh)) 1 0))
         (c1 (if (if (= least 1) (>= ul vl) (>= vl ul)) 1 0))
         (wh (logand (ash (if (= c0 1) v u) -16) #xFFFFFF))
         (wl (logand (if (= c1 1) v u) #xFFFF)))
    (ceva-set-st0-bit cpu 7 c0)
    (setf (ceva-stt0 cpu) (logior (logand (ceva-stt0 cpu) #xF7FF) (ash c1 11)))
    (ceva-set-ab cpu a (logior (ash wh 16) wl))
    (ceva-vtr-shift cpu)))

(defun ceva-do-minmax-vtr-store (cpu a b least high arrn arstep)
  "CEVA-DO-MINMAX-VTR, then store one half of the other accumulator of A's pair."
  (declare (type ceva cpu) (type (unsigned-byte 8) a b least high arrn arstep))
  (ceva-do-minmax-vtr cpu a b least)
  (let ((v (ceva-get-sat-ab-noflag cpu (ceva-counter-ab a)))
        (address (ceva-arrn-addr cpu arrn arstep)))
    (ceva-dmem-write cpu address (logand (ash v (if (= high 1) -16 0)) #xFFFF))))

(defun ceva-do-minmax-vtr-pair (cpu a b least swap ap si sj)
  "CEVA-DO-MINMAX-VTR, then store both halves of the other accumulator: high at i and low at j, or SWAPped."
  (declare (type ceva cpu) (type (unsigned-byte 8) a b least swap ap si sj))
  (ceva-do-minmax-vtr cpu a b least)
  (let ((v (ceva-get-sat-ab-noflag cpu (ceva-counter-ab a))))
    (multiple-value-bind (i j) (ceva-arp-addr-pair cpu ap si sj)
      (ceva-dmem-write cpu i (logand (ash v (if (= swap 1) 0 -16)) #xFFFF))
      (ceva-dmem-write cpu j (logand (ash v (if (= swap 1) -16 0)) #xFFFF)))))

;; Ax is a0/a1 (Ab 2 and 3), Bx is b0/b1 (Ab 0 and 1)
(defceva max2_vtr (:asm ax) (ceva-do-minmax-vtr cpu (+ 2 ax) (+ 2 (logxor ax 1)) 0))
(defceva min2_vtr (:asm ax) (ceva-do-minmax-vtr cpu (+ 2 ax) (+ 2 (logxor ax 1)) 1))
(defceva max2_vtr_1 (:asm ax bx) (ceva-do-minmax-vtr cpu (+ 2 ax) bx 0))
(defceva min2_vtr_1 (:asm ax bx) (ceva-do-minmax-vtr cpu (+ 2 ax) bx 1))

(defceva max2_vtr_movl (:asm bx ax arrn1 arstep1)
  (ceva-do-minmax-vtr-store cpu (+ 2 ax) bx 0 0 arrn1 arstep1))
(defceva max2_vtr_movh (:asm bx ax arrn1 arstep1)
  (ceva-do-minmax-vtr-store cpu (+ 2 ax) bx 0 1 arrn1 arstep1))
(defceva max2_vtr_movl_1 (:asm bx ax arrn1 arstep1)
  (ceva-do-minmax-vtr-store cpu bx (+ 2 ax) 0 0 arrn1 arstep1))
(defceva max2_vtr_movh_1 (:asm bx ax arrn1 arstep1)
  (ceva-do-minmax-vtr-store cpu bx (+ 2 ax) 0 1 arrn1 arstep1))
(defceva min2_vtr_movl (:asm bx ax arrn1 arstep1)
  (ceva-do-minmax-vtr-store cpu (+ 2 ax) bx 1 0 arrn1 arstep1))
(defceva min2_vtr_movh (:asm bx ax arrn1 arstep1)
  (ceva-do-minmax-vtr-store cpu (+ 2 ax) bx 1 1 arrn1 arstep1))
(defceva min2_vtr_movl_1 (:asm bx ax arrn1 arstep1)
  (ceva-do-minmax-vtr-store cpu bx (+ 2 ax) 1 0 arrn1 arstep1))
(defceva min2_vtr_movh_1 (:asm bx ax arrn1 arstep1)
  (ceva-do-minmax-vtr-store cpu bx (+ 2 ax) 1 1 arrn1 arstep1))

(defceva max2_vtr_movij (:asm ax bx arprn1 arpstep1 arpstep11)
  (ceva-do-minmax-vtr-pair cpu (+ 2 ax) bx 0 0 arprn1 arpstep11 arpstep1))
(defceva max2_vtr_movji (:asm ax bx arprn1 arpstep1 arpstep11)
  (ceva-do-minmax-vtr-pair cpu (+ 2 ax) bx 0 1 arprn1 arpstep11 arpstep1))
(defceva min2_vtr_movij (:asm ax bx arprn1 arpstep1 arpstep11)
  (ceva-do-minmax-vtr-pair cpu (+ 2 ax) bx 1 0 arprn1 arpstep11 arpstep1))
(defceva min2_vtr_movji (:asm ax bx arprn1 arpstep1 arpstep11)
  (ceva-do-minmax-vtr-pair cpu (+ 2 ax) bx 1 1 arprn1 arpstep11 arpstep1))

(defceva vtrclr0 (:asm) (setf (ceva-vtr0 cpu) 0))
(defceva vtrclr1 (:asm) (setf (ceva-vtr1 cpu) 0))
(defceva vtrclr (:asm) (setf (ceva-vtr0 cpu) 0 (ceva-vtr1 cpu) 0))
(defceva vtrmov0 (:asm axl) (ceva-sat-and-set-ax cpu axl (ceva-vtr0 cpu)))
(defceva vtrmov1 (:asm axl) (ceva-sat-and-set-ax cpu axl (ceva-vtr1 cpu)))
(defceva vtrmov (:asm axl)
  (ceva-sat-and-set-ax cpu axl (logior (logand (ceva-vtr1 cpu) #xFF00) (ash (ceva-vtr0 cpu) -8))))
;; on hardware vtr0 changes one cycle late; the delay is not modelled
(defceva vtrshr (:asm) (ceva-vtr-shift cpu))

(defceva tst4b (:asm arrn2 arstep2)
  (let* ((value (ceva-dmem-read cpu (ceva-arrn-addr cpu arrn2 arstep2)))
         (bit (logand (ash value (- (logand (ceva-a0 cpu) #xF))) 1)))
    (ceva-set-st0-bit cpu 11 bit)
    (ceva-set-st0-bit cpu 7 bit)))

(defceva tst4b_1 (:asm ax arrn2 arstep2)
  (let* ((a (ceva-a0 cpu))
         (fvl (logand (ceva-stt0 cpu) 2))
         (kept (logand (ceva-st0 cpu) #x0740))) ; fe, fv, fn, fm
    (ceva-shift-bus40 cpu a (ceva-sv cpu) (+ 2 ax))
    (let ((carry (logand (ash (ceva-st0 cpu) -7) 1)))
      (setf (ceva-st0 cpu) (logior (logand (ceva-st0 cpu) #xF8BF) kept))
      (setf (ceva-stt0 cpu) (logior (logand (ceva-stt0 cpu) #xF7FD) fvl (ash carry 11))))
    (let* ((value (ceva-dmem-read cpu (ceva-arrn-addr cpu arrn2 arstep2)))
           (bit (logand (ash value (- (logand a #xF))) 1)))
      (ceva-set-st0-bit cpu 11 bit)
      (ceva-set-st0-bit cpu 7 bit))))
