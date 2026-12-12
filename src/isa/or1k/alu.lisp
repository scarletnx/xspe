;;;; alu.lisp - OpenRISC 1000 ORBIS32 integer ALU, shifts, mul/div, MAC, ext, cmov and set-flag.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [OR1KARCH] chapter 5 (ORBIS32) and GNU binutils cpu/or1korbis.cpu [BINUTILS].

(in-package :isa.or1k)

(defmacro or1k-check-range (flag)
  `(when (and (/= ,flag 0) (/= (reg-field sr ove) 0))
     (raise :range)))

;;; ---- arithmetic (add, addc, sub, addi, addic) -----------------------------

(defor1k l-add (:asm "l.add" rd ra rb) (:doc "Add Signed")
  (let* ((a (reg gpr ra))
         (b (reg gpr rb))
         (cy (carry-out 32 a b))
         (ov (add-overflow 32 a b)))
    (set-reg-fields sr cy cy ov ov)
    (set-reg gpr rd (wrap 32 (+ a b)))
    (or1k-check-range ov)))

(defor1k l-addc (:asm "l.addc" rd ra rb) (:doc "Add Signed with Carry")
  (let* ((a (reg gpr ra))
         (b (reg gpr rb))
         (cin (reg-field sr cy))
         (cy (carry-out 32 a b cin))
         (ov (add-overflow 32 a b cin)))
    (set-reg-fields sr cy cy ov ov)
    (set-reg gpr rd (wrap 32 (+ a b cin)))
    (or1k-check-range ov)))

(defor1k l-sub (:asm "l.sub" rd ra rb) (:doc "Subtract Signed")
  (let* ((a (reg gpr ra))
         (b (reg gpr rb))
         (cy (borrow-out 32 a b))
         (ov (sub-overflow 32 a b)))
    (set-reg-fields sr cy cy ov ov)
    (set-reg gpr rd (wrap 32 (- a b)))
    (or1k-check-range ov)))

(defor1k l-addi (:asm "l.addi" rd ra (simm simm16)) (:doc "Add Immediate Signed")
  (let* ((a (reg gpr ra))
         (b (wrap 32 (sext 16 simm16)))
         (cy (carry-out 32 a b))
         (ov (add-overflow 32 a b)))
    (set-reg-fields sr cy cy ov ov)
    (set-reg gpr rd (wrap 32 (+ a b)))
    (or1k-check-range ov)))

(defor1k l-addic (:asm "l.addic" rd ra (simm simm16)) (:doc "Add Immediate Signed with Carry")
  (let* ((a (reg gpr ra))
         (b (wrap 32 (sext 16 simm16)))
         (cin (reg-field sr cy))
         (cy (carry-out 32 a b cin))
         (ov (add-overflow 32 a b cin)))
    (set-reg-fields sr cy cy ov ov)
    (set-reg gpr rd (wrap 32 (+ a b cin)))
    (or1k-check-range ov)))

;;; ---- bitwise logic --------------------------------------------------------

(defor1k l-and (:asm "l.and" rd ra rb) (:doc "And")
  (set-reg gpr rd (wrap 32 (logand (reg gpr ra) (reg gpr rb)))))

(defor1k l-or (:asm "l.or" rd ra rb) (:doc "Or")
  (set-reg gpr rd (wrap 32 (logior (reg gpr ra) (reg gpr rb)))))

(defor1k l-xor (:asm "l.xor" rd ra rb) (:doc "Exclusive Or")
  (set-reg gpr rd (wrap 32 (logxor (reg gpr ra) (reg gpr rb)))))

(defor1k l-andi (:asm "l.andi" rd ra uimm16) (:doc "And with Immediate Half Word")
  (set-reg gpr rd (wrap 32 (logand (reg gpr ra) uimm16))))

(defor1k l-ori (:asm "l.ori" rd ra uimm16) (:doc "Or with Immediate Half Word")
  (set-reg gpr rd (wrap 32 (logior (reg gpr ra) uimm16))))

(defor1k l-xori (:asm "l.xori" rd ra (simm simm16)) (:doc "Exclusive Or with Immediate Half Word")
  (set-reg gpr rd (wrap 32 (logxor (reg gpr ra) (wrap 32 (sext 16 simm16))))))

;;; ---- shifts and rotates (32-bit mask = low 5 bits) ------------------------

(defor1k l-sll (:asm "l.sll" rd ra rb) (:doc "Shift Left Logical")
  (set-reg gpr rd (wrap 32 (ash (reg gpr ra) (logand (reg gpr rb) 31)))))

(defor1k l-slli (:asm "l.slli" rd ra uimm6) (:doc "Shift Left Logical Immediate")
  (set-reg gpr rd (wrap 32 (ash (reg gpr ra) (logand uimm6 31)))))

(defor1k l-srl (:asm "l.srl" rd ra rb) (:doc "Shift Right Logical")
  (set-reg gpr rd (wrap 32 (ash (reg gpr ra) (- (logand (reg gpr rb) 31))))))

(defor1k l-srli (:asm "l.srli" rd ra uimm6) (:doc "Shift Right Logical Immediate")
  (set-reg gpr rd (wrap 32 (ash (reg gpr ra) (- (logand uimm6 31))))))

(defor1k l-sra (:asm "l.sra" rd ra rb) (:doc "Shift Right Arithmetic")
  (set-reg gpr rd (wrap 32 (ash (sext 32 (reg gpr ra)) (- (logand (reg gpr rb) 31))))))

(defor1k l-srai (:asm "l.srai" rd ra uimm6) (:doc "Shift Right Arithmetic Immediate")
  (set-reg gpr rd (wrap 32 (ash (sext 32 (reg gpr ra)) (- (logand uimm6 31))))))

(defor1k l-ror (:asm "l.ror" rd ra rb) (:doc "Rotate Right")
  (set-reg gpr rd (rotr 32 (reg gpr ra) (logand (reg gpr rb) 31))))

(defor1k l-rori (:asm "l.rori" rd ra uimm6) (:doc "Rotate Right Immediate")
  (set-reg gpr rd (rotr 32 (reg gpr ra) (logand uimm6 31))))

;;; ---- multiply, divide, bit-find, sign/zero extend, cmov -------------------

(defor1k l-mul (:asm "l.mul" rd ra rb) (:doc "Multiply Signed")
  (let* ((a (sext 32 (reg gpr ra)))
         (b (sext 32 (reg gpr rb)))
         (p (* a b))
         (lo (wrap 32 p))
         (ov (b2i (/= p (sext 32 lo)))))
    (set-reg-field sr ov ov)
    (set-reg gpr rd lo)
    (or1k-check-range ov)))

(defor1k l-muli (:asm "l.muli" rd ra (simm simm16)) (:doc "Multiply Immediate Signed")
  (let* ((a (sext 32 (reg gpr ra)))
         (b (sext 16 simm16))
         (p (* a b))
         (lo (wrap 32 p))
         (ov (b2i (/= p (sext 32 lo)))))
    (set-reg-field sr ov ov)
    (set-reg gpr rd lo)
    (or1k-check-range ov)))

(defor1k l-mulu (:asm "l.mulu" rd ra rb) (:doc "Multiply Unsigned")
  (let* ((p (* (reg gpr ra) (reg gpr rb)))
         (lo (wrap 32 p))
         (cy (b2i (/= (ash p -32) 0))))
    (set-reg-field sr cy cy)
    (set-reg gpr rd lo)
    (or1k-check-range cy)))

(defor1k l-muld (:asm "l.muld" ra rb) (:doc "Multiply Signed to 64-bit MAC")
  (let* ((p (wrap 64 (* (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb))))))
    (set-reg machi (bit-field p 32 32))
    (set-reg maclo (bit-field p 0 32))))

(defor1k l-muldu (:asm "l.muldu" ra rb) (:doc "Multiply Unsigned to 64-bit MAC")
  (let* ((p (wrap 64 (* (reg gpr ra) (reg gpr rb)))))
    (set-reg machi (bit-field p 32 32))
    (set-reg maclo (bit-field p 0 32))))

(defor1k l-div (:asm "l.div" rd ra rb) (:doc "Divide Signed")
  (let ((a (sext 32 (reg gpr ra)))
        (b (sext 32 (reg gpr rb))))
    (if (or (= b 0) (and (= a -2147483648) (= b -1)))
        (progn (set-reg-field sr ov 1)
               (or1k-check-range 1))
        (progn (set-reg-field sr ov 0)
               (set-reg gpr rd (wrap 32 (truncate a b)))))))

(defor1k l-divu (:asm "l.divu" rd ra rb) (:doc "Divide Unsigned")
  (let ((a (reg gpr ra))
        (b (reg gpr rb)))
    (if (= b 0)
        (progn (set-reg-field sr ov 1)
               (or1k-check-range 1))
        (progn (set-reg-field sr ov 0)
               (set-reg gpr rd (wrap 32 (truncate a b)))))))

(defor1k l-ff1 (:asm "l.ff1" rd ra) (:doc "Find First 1 (LSB-first 1..32, 0 if zero)")
  (let ((a (reg gpr ra)))
    (set-reg gpr rd (if (= a 0) 0 (wrap 32 (+ 1 (ctz 32 a)))))))

(defor1k l-fl1 (:asm "l.fl1" rd ra) (:doc "Find Last 1 (MSB-first 32..1, 0 if zero)")
  (let ((a (reg gpr ra)))
    (set-reg gpr rd (if (= a 0) 0 (wrap 32 (- 32 (clz 32 a)))))))

(defor1k l-exths (:asm "l.exths" rd ra) (:doc "Extend Half Word with Sign")
  (set-reg gpr rd (wrap 32 (sext 16 (reg gpr ra)))))

(defor1k l-extbs (:asm "l.extbs" rd ra) (:doc "Extend Byte with Sign")
  (set-reg gpr rd (wrap 32 (sext 8 (reg gpr ra)))))

(defor1k l-exthz (:asm "l.exthz" rd ra) (:doc "Extend Half Word with Zero")
  (set-reg gpr rd (wrap 16 (reg gpr ra))))

(defor1k l-extbz (:asm "l.extbz" rd ra) (:doc "Extend Byte with Zero")
  (set-reg gpr rd (wrap 8 (reg gpr ra))))

(defor1k l-extws (:asm "l.extws" rd ra) (:doc "Extend Word with Sign (32-bit copy)")
  (set-reg gpr rd (wrap 32 (reg gpr ra))))

(defor1k l-extwz (:asm "l.extwz" rd ra) (:doc "Extend Word with Zero (32-bit copy)")
  (set-reg gpr rd (wrap 32 (reg gpr ra))))

(defor1k l-cmov (:asm "l.cmov" rd ra rb) (:doc "Conditional Move (SR.F ? rA : rB)")
  (set-reg gpr rd (if (/= (reg-field sr f) 0) (reg gpr ra) (reg gpr rb))))

;;; ---- 64-bit MAC instructions (l.mac, l.maci, l.macu, l.msb, l.msbu, l.macrc)

(defmacro or1k-mac-acc () `(logior (ash (reg machi) 32) (reg maclo)))
(defmacro or1k-set-mac (v)
  `(let ((val ,v))
     (set-reg machi (bit-field val 32 32))
     (set-reg maclo (bit-field val 0 32))))

(defor1k l-mac (:asm "l.mac" ra rb) (:doc "Multiply and Accumulate Signed")
  (let* ((prod (wrap 64 (* (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb)))))
         (mac (or1k-mac-acc))
         (ov (add-overflow 64 prod mac)))
    (or1k-set-mac (wrap 64 (+ mac prod)))
    (set-reg-field sr ov ov)
    (or1k-check-range ov)))

(defor1k l-maci (:asm "l.maci" ra (simm simm16)) (:doc "Multiply Immediate and Accumulate Signed")
  (let* ((prod (wrap 64 (* (sext 32 (reg gpr ra)) (sext 16 simm16))))
         (mac (or1k-mac-acc))
         (ov (add-overflow 64 prod mac)))
    (or1k-set-mac (wrap 64 (+ mac prod)))
    (set-reg-field sr ov ov)
    (or1k-check-range ov)))

(defor1k l-macu (:asm "l.macu" ra rb) (:doc "Multiply and Accumulate Unsigned")
  (let* ((prod (wrap 64 (* (reg gpr ra) (reg gpr rb))))
         (mac (or1k-mac-acc))
         (cy (carry-out 64 mac prod)))
    (or1k-set-mac (wrap 64 (+ mac prod)))
    (set-reg-field sr cy cy)
    (or1k-check-range cy)))

(defor1k l-msb (:asm "l.msb" ra rb) (:doc "Multiply and Subtract Signed")
  (let* ((prod (wrap 64 (* (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb)))))
         (mac (or1k-mac-acc))
         (ov (sub-overflow 64 mac prod)))
    (or1k-set-mac (wrap 64 (- mac prod)))
    (set-reg-field sr ov ov)
    (or1k-check-range ov)))

(defor1k l-msbu (:asm "l.msbu" ra rb) (:doc "Multiply and Subtract Unsigned")
  (let* ((prod (wrap 64 (* (reg gpr ra) (reg gpr rb))))
         (mac (or1k-mac-acc))
         (cy (borrow-out 64 mac prod)))
    (or1k-set-mac (wrap 64 (- mac prod)))
    (set-reg-field sr cy cy)
    (or1k-check-range cy)))

(defor1k l-macrc (:asm "l.macrc" rd) (:doc "MAC Read and Clear")
  (set-reg gpr rd (reg maclo))
  (set-reg maclo 0)
  (set-reg machi 0))

;;; ---- set-flag integer comparisons (write SR.F) ----------------------------

(defor1k l-sfeq (:asm "l.sfeq" ra rb) (:doc "Set Flag if Equal")
  (set-reg-field sr f (b2i (= (reg gpr ra) (reg gpr rb)))))

(defor1k l-sfeqi (:asm "l.sfeqi" ra (simm simm16)) (:doc "Set Flag if Equal Immediate")
  (set-reg-field sr f (b2i (= (reg gpr ra) (wrap 32 (sext 16 simm16))))))

(defor1k l-sfne (:asm "l.sfne" ra rb) (:doc "Set Flag if Not Equal")
  (set-reg-field sr f (b2i (/= (reg gpr ra) (reg gpr rb)))))

(defor1k l-sfnei (:asm "l.sfnei" ra (simm simm16)) (:doc "Set Flag if Not Equal Immediate")
  (set-reg-field sr f (b2i (/= (reg gpr ra) (wrap 32 (sext 16 simm16))))))

(defor1k l-sfgts (:asm "l.sfgts" ra rb) (:doc "Set Flag if Greater Than Signed")
  (set-reg-field sr f (b2i (> (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb))))))

(defor1k l-sfgtsi (:asm "l.sfgtsi" ra (simm simm16)) (:doc "Set Flag if Greater Than Immediate Signed")
  (set-reg-field sr f (b2i (> (sext 32 (reg gpr ra)) (sext 16 simm16)))))

(defor1k l-sfgtu (:asm "l.sfgtu" ra rb) (:doc "Set Flag if Greater Than Unsigned")
  (set-reg-field sr f (b2i (> (reg gpr ra) (reg gpr rb)))))

(defor1k l-sfgtui (:asm "l.sfgtui" ra (simm simm16)) (:doc "Set Flag if Greater Than Immediate Unsigned")
  (set-reg-field sr f (b2i (> (reg gpr ra) (wrap 32 (sext 16 simm16))))))

(defor1k l-sfges (:asm "l.sfges" ra rb) (:doc "Set Flag if Greater or Equal Signed")
  (set-reg-field sr f (b2i (>= (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb))))))

(defor1k l-sfgesi (:asm "l.sfgesi" ra (simm simm16)) (:doc "Set Flag if Greater or Equal Immediate Signed")
  (set-reg-field sr f (b2i (>= (sext 32 (reg gpr ra)) (sext 16 simm16)))))

(defor1k l-sfgeu (:asm "l.sfgeu" ra rb) (:doc "Set Flag if Greater or Equal Unsigned")
  (set-reg-field sr f (b2i (>= (reg gpr ra) (reg gpr rb)))))

(defor1k l-sfgeui (:asm "l.sfgeui" ra (simm simm16)) (:doc "Set Flag if Greater or Equal Immediate Unsigned")
  (set-reg-field sr f (b2i (>= (reg gpr ra) (wrap 32 (sext 16 simm16))))))

(defor1k l-sflts (:asm "l.sflts" ra rb) (:doc "Set Flag if Less Than Signed")
  (set-reg-field sr f (b2i (< (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb))))))

(defor1k l-sfltsi (:asm "l.sfltsi" ra (simm simm16)) (:doc "Set Flag if Less Than Immediate Signed")
  (set-reg-field sr f (b2i (< (sext 32 (reg gpr ra)) (sext 16 simm16)))))

(defor1k l-sfltu (:asm "l.sfltu" ra rb) (:doc "Set Flag if Less Than Unsigned")
  (set-reg-field sr f (b2i (< (reg gpr ra) (reg gpr rb)))))

(defor1k l-sfltui (:asm "l.sfltui" ra (simm simm16)) (:doc "Set Flag if Less Than Immediate Unsigned")
  (set-reg-field sr f (b2i (< (reg gpr ra) (wrap 32 (sext 16 simm16))))))

(defor1k l-sfles (:asm "l.sfles" ra rb) (:doc "Set Flag if Less or Equal Signed")
  (set-reg-field sr f (b2i (<= (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb))))))

(defor1k l-sflesi (:asm "l.sflesi" ra (simm simm16)) (:doc "Set Flag if Less or Equal Immediate Signed")
  (set-reg-field sr f (b2i (<= (sext 32 (reg gpr ra)) (sext 16 simm16)))))

(defor1k l-sfleu (:asm "l.sfleu" ra rb) (:doc "Set Flag if Less or Equal Unsigned")
  (set-reg-field sr f (b2i (<= (reg gpr ra) (reg gpr rb)))))

(defor1k l-sfleui (:asm "l.sfleui" ra (simm simm16)) (:doc "Set Flag if Less or Equal Immediate Unsigned")
  (set-reg-field sr f (b2i (<= (reg gpr ra) (wrap 32 (sext 16 simm16))))))
