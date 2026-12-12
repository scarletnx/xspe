;;;; alu.lisp - LoongArch integer arithmetic, logic, shift, bit-field and CRC semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LAREF] Vol. 1 v1.10 sections 2.2.1 (Arithmetic), 2.2.2 (Shift),
;;;; 2.2.3 (Bit-Manipulation) and 2.2.8 (CRC Check).

(in-package :isa.loongarch)

;;; ---- Basic arithmetic ([LAREF] 2.2.1) -------------------------------------

(defla add.w (:doc "Add Word")
  (set-reg gpr rd (la-word-res (+ (wrap 32 (reg gpr rj)) (wrap 32 (reg gpr rk))))))

(defla add.d (:doc "Add Doubleword")
  (set-reg gpr rd (wrap 64 (+ (reg gpr rj) (reg gpr rk)))))

(defla sub.w (:doc "Subtract Word")
  (set-reg gpr rd (la-word-res (- (wrap 32 (reg gpr rj)) (wrap 32 (reg gpr rk))))))

(defla sub.d (:doc "Subtract Doubleword")
  (set-reg gpr rd (wrap 64 (- (reg gpr rj) (reg gpr rk)))))

(defla addi.w (:doc "Add Immediate Word")
  (set-reg gpr rd (la-word-res (+ (wrap 32 (reg gpr rj)) imm))))

(defla addi.d (:doc "Add Immediate Doubleword")
  (set-reg gpr rd (wrap 64 (+ (reg gpr rj) imm))))

(defla addu16i.d (:doc "Add Shifted 16-bit Immediate Doubleword")
  (set-reg gpr rd (wrap 64 (+ (reg gpr rj) (ash imm 16)))))

(defla alsl.w (:doc "Shift Left and Add Word")
  (set-reg gpr rd (la-word-res (+ (wrap 32 (ash (wrap 32 (reg gpr rj)) sa))
                                  (wrap 32 (reg gpr rk))))))

(defla alsl.wu (:doc "Shift Left and Add Word Unsigned")
  (set-reg gpr rd (wrap 32 (+ (wrap 32 (ash (wrap 32 (reg gpr rj)) sa))
                              (wrap 32 (reg gpr rk))))))

(defla alsl.d (:doc "Shift Left and Add Doubleword")
  (set-reg gpr rd (wrap 64 (+ (wrap 64 (ash (reg gpr rj) sa)) (reg gpr rk)))))

(defla lu12i.w (:doc "Load Upper 20-bit Immediate Word")
  (set-reg gpr rd (la-word-res (ash imm 12))))

(defla lu32i.d (:doc "Load Upper 20-bit Immediate Doubleword (bits 51:32)")
  (set-reg gpr rd (logior (wrap 64 (ash imm 32))
                          (wrap 32 (reg gpr rd)))))

(defla lu52i.d (:doc "Load Upper 12-bit Immediate Doubleword (bits 63:52)")
  (set-reg gpr rd (logior (wrap 64 (ash (wrap 12 imm) 52))
                          (logand (reg gpr rj) #x000FFFFFFFFFFFFF))))

(defla slt (:doc "Set Less Than Signed")
  (set-reg gpr rd (b2i (< (la-reg-s rj) (la-reg-s rk)))))

(defla sltu (:doc "Set Less Than Unsigned")
  (set-reg gpr rd (b2i (< (la-reg-u rj) (la-reg-u rk)))))

(defla slti (:doc "Set Less Than Immediate Signed")
  (set-reg gpr rd (b2i (< (la-reg-s rj) imm))))

(defla sltui (:doc "Set Less Than Immediate Unsigned")
  (set-reg gpr rd (b2i (< (la-reg-u rj) (la-wrap imm)))))

(defla pcaddi (:doc "PC-Relative Add Word-Aligned Immediate")
  (set-reg gpr rd (la-addr (+ (loongarch-pc cpu) (ash imm 2)))))

(defla pcaddu12i (:doc "PC-Relative Add Shifted 12-bit Immediate")
  (set-reg gpr rd (la-addr (+ (loongarch-pc cpu) (ash imm 12)))))

(defla pcaddu18i (:doc "PC-Relative Add Shifted 18-bit Immediate")
  (set-reg gpr rd (wrap 64 (+ (loongarch-pc cpu) (ash imm 18)))))

(defla pcalau12i (:doc "PC-Aligned Add Shifted 12-bit Immediate")
  (set-reg gpr rd (logand (la-addr (+ (loongarch-pc cpu) (ash imm 12))) (lognot #xFFF))))

;;; ---- Bitwise logic ([LAREF] 2.2.1.6) --------------------------------------

(defla and (:doc "Bitwise AND")
  (set-reg gpr rd (la-wrap (logand (la-reg-u rj) (la-reg-u rk)))))

(defla or (:doc "Bitwise OR")
  (set-reg gpr rd (la-wrap (logior (la-reg-u rj) (la-reg-u rk)))))

(defla nor (:doc "Bitwise NOR")
  (set-reg gpr rd (la-wrap (lognot (logior (la-reg-u rj) (la-reg-u rk))))))

(defla xor (:doc "Bitwise XOR")
  (set-reg gpr rd (la-wrap (logxor (la-reg-u rj) (la-reg-u rk)))))

(defla andn (:doc "Bitwise AND-NOT (rj & ~rk)")
  (set-reg gpr rd (la-wrap (logand (la-reg-u rj) (lognot (la-reg-u rk))))))

(defla orn (:doc "Bitwise OR-NOT (rj | ~rk)")
  (set-reg gpr rd (la-wrap (logior (la-reg-u rj) (lognot (la-reg-u rk))))))

(defla andi (:doc "Bitwise AND Immediate")
  (set-reg gpr rd (la-wrap (logand (la-reg-u rj) imm))))

(defla ori (:doc "Bitwise OR Immediate")
  (set-reg gpr rd (la-wrap (logior (la-reg-u rj) imm))))

(defla xori (:doc "Bitwise XOR Immediate")
  (set-reg gpr rd (la-wrap (logxor (la-reg-u rj) imm))))

;;; ---- Multiply and divide ([LAREF] 2.2.1.7-8) ------------------------------

(defla mul.w (:doc "Multiply Word Low")
  (set-reg gpr rd (la-word-res (* (sext 32 (reg gpr rj)) (sext 32 (reg gpr rk))))))

(defla mulh.w (:doc "Multiply Word High Signed")
  (set-reg gpr rd (la-word-res (ash (* (sext 32 (reg gpr rj)) (sext 32 (reg gpr rk))) -32))))

(defla mulh.wu (:doc "Multiply Word High Unsigned")
  (set-reg gpr rd (la-word-res (ash (* (wrap 32 (reg gpr rj)) (wrap 32 (reg gpr rk))) -32))))

(defla mul.d (:doc "Multiply Doubleword Low")
  (set-reg gpr rd (wrap 64 (* (reg gpr rj) (reg gpr rk)))))

(defla mulh.d (:doc "Multiply Doubleword High Signed")
  (set-reg gpr rd (la-mulh64-s (reg gpr rj) (reg gpr rk))))

(defla mulh.du (:doc "Multiply Doubleword High Unsigned")
  (set-reg gpr rd (la-mulh64-u (reg gpr rj) (reg gpr rk))))

(defla mulw.d.w (:doc "Multiply Signed Words to Doubleword")
  (set-reg gpr rd (wrap 64 (* (sext 32 (reg gpr rj)) (sext 32 (reg gpr rk))))))

(defla mulw.d.wu (:doc "Multiply Unsigned Words to Doubleword")
  (set-reg gpr rd (wrap 64 (* (wrap 32 (reg gpr rj)) (wrap 32 (reg gpr rk))))))

(defla div.w (:doc "Divide Word Signed")
  (let ((a (sext 32 (reg gpr rj)))
        (b (sext 32 (reg gpr rk))))
    (set-reg gpr rd
             (la-word-res
              (cond ((= b 0) 0)
                    ((and (= a -2147483648) (= b -1)) -2147483648)
                    (t (truncate a b)))))))

(defla mod.w (:doc "Modulo Word Signed")
  (let ((a (sext 32 (reg gpr rj)))
        (b (sext 32 (reg gpr rk))))
    (set-reg gpr rd
             (la-word-res
              (cond ((= b 0) 0)
                    ((and (= a -2147483648) (= b -1)) 0)
                    (t (rem a b)))))))

(defla div.wu (:doc "Divide Word Unsigned")
  (let ((a (wrap 32 (reg gpr rj)))
        (b (wrap 32 (reg gpr rk))))
    (set-reg gpr rd (la-word-res (if (= b 0) 0 (truncate a b))))))

(defla mod.wu (:doc "Modulo Word Unsigned")
  (let ((a (wrap 32 (reg gpr rj)))
        (b (wrap 32 (reg gpr rk))))
    (set-reg gpr rd (la-word-res (if (= b 0) 0 (rem a b))))))

(defla div.d (:doc "Divide Doubleword Signed")
  (let ((a (sext 64 (reg gpr rj)))
        (b (sext 64 (reg gpr rk))))
    (set-reg gpr rd
             (wrap 64
              (cond ((= b 0) 0)
                    ((and (= a -9223372036854775808) (= b -1)) -9223372036854775808)
                    (t (truncate a b)))))))

(defla mod.d (:doc "Modulo Doubleword Signed")
  (let ((a (sext 64 (reg gpr rj)))
        (b (sext 64 (reg gpr rk))))
    (set-reg gpr rd
             (wrap 64
              (cond ((= b 0) 0)
                    ((and (= a -9223372036854775808) (= b -1)) 0)
                    (t (rem a b)))))))

(defla div.du (:doc "Divide Doubleword Unsigned")
  (let ((a (reg gpr rj))
        (b (reg gpr rk)))
    (set-reg gpr rd (wrap 64 (if (= b 0) 0 (truncate a b))))))

(defla mod.du (:doc "Modulo Doubleword Unsigned")
  (let ((a (reg gpr rj))
        (b (reg gpr rk)))
    (set-reg gpr rd (wrap 64 (if (= b 0) 0 (rem a b))))))

;;; ---- Shifts and rotates ([LAREF] 2.2.2) -----------------------------------

(defla sll.w (:doc "Shift Left Logical Word")
  (let ((sh (logand (reg gpr rk) 31)))
    (set-reg gpr rd (la-word-res (wrap 32 (ash (wrap 32 (reg gpr rj)) sh))))))

(defla srl.w (:doc "Shift Right Logical Word")
  (let ((sh (logand (reg gpr rk) 31)))
    (set-reg gpr rd (la-word-res (ash (wrap 32 (reg gpr rj)) (- sh))))))

(defla sra.w (:doc "Shift Right Arithmetic Word")
  (let ((sh (logand (reg gpr rk) 31)))
    (set-reg gpr rd (la-word-res (ash (sext 32 (reg gpr rj)) (- sh))))))

(defla rotr.w (:doc "Rotate Right Word")
  (let ((v (wrap 32 (reg gpr rj)))
        (sh (logand (reg gpr rk) 31)))
    (set-reg gpr rd
             (la-word-res
              (if (= sh 0)
                  v
                  (logior (ash v (- sh)) (wrap 32 (ash v (- 32 sh)))))))))

(defla sll.d (:doc "Shift Left Logical Doubleword")
  (let ((sh (logand (reg gpr rk) 63)))
    (set-reg gpr rd (wrap 64 (ash (reg gpr rj) sh)))))

(defla srl.d (:doc "Shift Right Logical Doubleword")
  (let ((sh (logand (reg gpr rk) 63)))
    (set-reg gpr rd (ash (reg gpr rj) (- sh)))))

(defla sra.d (:doc "Shift Right Arithmetic Doubleword")
  (let ((sh (logand (reg gpr rk) 63)))
    (set-reg gpr rd (wrap 64 (ash (sext 64 (reg gpr rj)) (- sh))))))

(defla rotr.d (:doc "Rotate Right Doubleword")
  (let ((v (reg gpr rj))
        (sh (logand (reg gpr rk) 63)))
    (set-reg gpr rd
             (if (= sh 0)
                 v
                 (logior (ash v (- sh)) (wrap 64 (ash v (- 64 sh))))))))

(defla slli.w (:doc "Shift Left Logical Immediate Word")
  (set-reg gpr rd (la-word-res (wrap 32 (ash (wrap 32 (reg gpr rj)) imm)))))

(defla srli.w (:doc "Shift Right Logical Immediate Word")
  (set-reg gpr rd (la-word-res (ash (wrap 32 (reg gpr rj)) (- imm)))))

(defla srai.w (:doc "Shift Right Arithmetic Immediate Word")
  (set-reg gpr rd (la-word-res (ash (sext 32 (reg gpr rj)) (- imm)))))

(defla rotri.w (:doc "Rotate Right Immediate Word")
  (let ((v (wrap 32 (reg gpr rj))))
    (set-reg gpr rd
             (la-word-res
              (if (= imm 0)
                  v
                  (logior (ash v (- imm)) (wrap 32 (ash v (- 32 imm)))))))))

(defla slli.d (:doc "Shift Left Logical Immediate Doubleword")
  (set-reg gpr rd (wrap 64 (ash (reg gpr rj) imm))))

(defla srli.d (:doc "Shift Right Logical Immediate Doubleword")
  (set-reg gpr rd (ash (reg gpr rj) (- imm))))

(defla srai.d (:doc "Shift Right Arithmetic Immediate Doubleword")
  (set-reg gpr rd (wrap 64 (ash (sext 64 (reg gpr rj)) (- imm)))))

(defla rotri.d (:doc "Rotate Right Immediate Doubleword")
  (let ((v (reg gpr rj)))
    (set-reg gpr rd
             (if (= imm 0)
                 v
                 (logior (ash v (- imm)) (wrap 64 (ash v (- 64 imm))))))))

;;; ---- Bit manipulation ([LAREF] 2.2.3) -------------------------------------

(defla ext.w.b (:doc "Sign-Extend Byte to Word")
  (set-reg gpr rd (la-word-res (sext 8 (reg gpr rj)))))

(defla ext.w.h (:doc "Sign-Extend Halfword to Word")
  (set-reg gpr rd (la-word-res (sext 16 (reg gpr rj)))))

(defla clo.w (:doc "Count Leading Ones Word")
  (set-reg gpr rd (la-clz32 (wrap 32 (lognot (wrap 32 (reg gpr rj)))))))

(defla clz.w (:doc "Count Leading Zeros Word")
  (set-reg gpr rd (la-clz32 (wrap 32 (reg gpr rj)))))

(defla cto.w (:doc "Count Trailing Ones Word")
  (set-reg gpr rd (la-ctz32 (wrap 32 (lognot (wrap 32 (reg gpr rj)))))))

(defla ctz.w (:doc "Count Trailing Zeros Word")
  (set-reg gpr rd (la-ctz32 (wrap 32 (reg gpr rj)))))

(defla clo.d (:doc "Count Leading Ones Doubleword")
  (set-reg gpr rd (la-clz64 (wrap 64 (lognot (reg gpr rj))))))

(defla clz.d (:doc "Count Leading Zeros Doubleword")
  (set-reg gpr rd (la-clz64 (reg gpr rj))))

(defla cto.d (:doc "Count Trailing Ones Doubleword")
  (set-reg gpr rd (la-ctz64 (wrap 64 (lognot (reg gpr rj))))))

(defla ctz.d (:doc "Count Trailing Zeros Doubleword")
  (set-reg gpr rd (la-ctz64 (reg gpr rj))))

(defla revb.2h (:doc "Reverse Bytes in 2 Halfwords")
  (let ((v (wrap 32 (reg gpr rj))))
    (set-reg gpr rd
             (la-word-res
              (logior (ash (ldb (byte 8 0) v) 8)
                      (ldb (byte 8 8) v)
                      (ash (ldb (byte 8 16) v) 24)
                      (ash (ldb (byte 8 24) v) 16))))))

(defla revb.4h (:doc "Reverse Bytes in 4 Halfwords")
  (let ((v (reg gpr rj)))
    (set-reg gpr rd
             (logior (ash (ldb (byte 8 0) v) 8)
                     (ldb (byte 8 8) v)
                     (ash (ldb (byte 8 16) v) 24)
                     (ash (ldb (byte 8 24) v) 16)
                     (ash (ldb (byte 8 32) v) 40)
                     (ash (ldb (byte 8 40) v) 32)
                     (ash (ldb (byte 8 48) v) 56)
                     (ash (ldb (byte 8 56) v) 48)))))

(defla revb.2w (:doc "Reverse Bytes in 2 Words")
  (let ((v (reg gpr rj)))
    (set-reg gpr rd
             (logior (ash (ldb (byte 8 0) v) 24)
                     (ash (ldb (byte 8 8) v) 16)
                     (ash (ldb (byte 8 16) v) 8)
                     (ldb (byte 8 24) v)
                     (ash (ldb (byte 8 32) v) 56)
                     (ash (ldb (byte 8 40) v) 48)
                     (ash (ldb (byte 8 48) v) 40)
                     (ash (ldb (byte 8 56) v) 32)))))

(defla revb.d (:doc "Reverse Bytes in Doubleword")
  (let ((v (reg gpr rj)))
    (set-reg gpr rd
             (logior (ash (ldb (byte 8 0) v) 56)
                     (ash (ldb (byte 8 8) v) 48)
                     (ash (ldb (byte 8 16) v) 40)
                     (ash (ldb (byte 8 24) v) 32)
                     (ash (ldb (byte 8 32) v) 24)
                     (ash (ldb (byte 8 40) v) 16)
                     (ash (ldb (byte 8 48) v) 8)
                     (ldb (byte 8 56) v)))))

(defla revh.2w (:doc "Reverse Halfwords in 2 Words")
  (let ((v (reg gpr rj)))
    (set-reg gpr rd
             (logior (ash (ldb (byte 16 0) v) 16)
                     (ldb (byte 16 16) v)
                     (ash (ldb (byte 16 32) v) 48)
                     (ash (ldb (byte 16 48) v) 32)))))

(defla revh.d (:doc "Reverse Halfwords in Doubleword")
  (let ((v (reg gpr rj)))
    (set-reg gpr rd
             (logior (ash (ldb (byte 16 0) v) 48)
                     (ash (ldb (byte 16 16) v) 32)
                     (ash (ldb (byte 16 32) v) 16)
                     (ldb (byte 16 48) v)))))

(defla bitrev.4b (:doc "Reverse Bits in 4 Bytes")
  (let ((v (wrap 32 (reg gpr rj))))
    (set-reg gpr rd
             (la-word-res
              (logior (la-bitrev8 (ldb (byte 8 0) v))
                      (ash (la-bitrev8 (ldb (byte 8 8) v)) 8)
                      (ash (la-bitrev8 (ldb (byte 8 16) v)) 16)
                      (ash (la-bitrev8 (ldb (byte 8 24) v)) 24))))))

(defla bitrev.8b (:doc "Reverse Bits in 8 Bytes")
  (let ((v (reg gpr rj)))
    (set-reg gpr rd
             (logior (la-bitrev8 (ldb (byte 8 0) v))
                     (ash (la-bitrev8 (ldb (byte 8 8) v)) 8)
                     (ash (la-bitrev8 (ldb (byte 8 16) v)) 16)
                     (ash (la-bitrev8 (ldb (byte 8 24) v)) 24)
                     (ash (la-bitrev8 (ldb (byte 8 32) v)) 32)
                     (ash (la-bitrev8 (ldb (byte 8 40) v)) 40)
                     (ash (la-bitrev8 (ldb (byte 8 48) v)) 48)
                     (ash (la-bitrev8 (ldb (byte 8 56) v)) 56)))))

(defla bitrev.w (:doc "Reverse Bits in Word")
  (set-reg gpr rd (la-word-res (la-bitrev32 (wrap 32 (reg gpr rj))))))

(defla bitrev.d (:doc "Reverse Bits in Doubleword")
  (set-reg gpr rd (la-bitrev64 (reg gpr rj))))

(defla bytepick.w (:doc "Byte Pick Word")
  (let ((lo (wrap 32 (reg gpr rj)))
        (hi (wrap 32 (reg gpr rk)))
        (sh (* sa 8)))
    (set-reg gpr rd
             (la-word-res
              (if (= sh 0)
                  lo
                  (logior (ash lo (- sh)) (wrap 32 (ash hi (- 32 sh)))))))))

(defla bytepick.d (:doc "Byte Pick Doubleword")
  (let ((lo (reg gpr rj))
        (hi (reg gpr rk))
        (sh (* sa 8)))
    (set-reg gpr rd
             (if (= sh 0)
                 lo
                 (logior (ash lo (- sh)) (wrap 64 (ash hi (- 64 sh))))))))

(defla maskeqz (:doc "Mask to Zero if rk Equal Zero")
  (set-reg gpr rd (if (= (la-reg-u rk) 0) 0 (la-reg-u rj))))

(defla masknez (:doc "Mask to Zero if rk Not Equal Zero")
  (set-reg gpr rd (if (/= (la-reg-u rk) 0) 0 (la-reg-u rj))))

(defla bstrins.w (:doc "Bit-String Insert Word")
  (when (>= ms ls)
    (let ((w (+ (- ms ls) 1))
          (src (wrap 32 (reg gpr rj)))
          (dst (wrap 32 (reg gpr rd))))
      (set-reg gpr rd
               (la-word-res
                (if (= w 32)
                    src
                    (let* ((m (- (ash 1 w) 1))
                           (mask (wrap 32 (ash m ls))))
                      (logior (logand dst (lognot mask))
                              (wrap 32 (ash (logand src m) ls))))))))))

(defla bstrpick.w (:doc "Bit-String Pick Word")
  (when (>= ms ls)
    (let ((w (+ (- ms ls) 1))
          (src (wrap 32 (reg gpr rj))))
      (set-reg gpr rd
               (la-word-res
                (if (= w 32)
                    src
                    (logand (ash src (- ls)) (- (ash 1 w) 1))))))))

(defla bstrins.d (:doc "Bit-String Insert Doubleword")
  (when (>= ms ls)
    (let ((w (+ (- ms ls) 1))
          (src (reg gpr rj))
          (dst (reg gpr rd)))
      (set-reg gpr rd
               (if (= w 64)
                   src
                   (let* ((m (- (ash 1 w) 1))
                          (mask (wrap 64 (ash m ls))))
                     (logior (logand dst (lognot mask))
                             (wrap 64 (ash (logand src m) ls)))))))))

(defla bstrpick.d (:doc "Bit-String Pick Doubleword")
  (when (>= ms ls)
    (let ((w (+ (- ms ls) 1))
          (src (reg gpr rj)))
      (set-reg gpr rd
               (if (= w 64)
                   src
                   (logand (ash src (- ls)) (- (ash 1 w) 1)))))))

;;; ---- CRC check instructions ([LAREF] 2.2.8) -------------------------------

(defla crc.w.b.w (:doc "IEEE CRC-32 Byte")
  (set-reg gpr rd (la-word-res (la-crc32 (wrap 32 (reg gpr rk)) (reg gpr rj) 1))))

(defla crc.w.h.w (:doc "IEEE CRC-32 Halfword")
  (set-reg gpr rd (la-word-res (la-crc32 (wrap 32 (reg gpr rk)) (reg gpr rj) 2))))

(defla crc.w.w.w (:doc "IEEE CRC-32 Word")
  (set-reg gpr rd (la-word-res (la-crc32 (wrap 32 (reg gpr rk)) (reg gpr rj) 4))))

(defla crc.w.d.w (:doc "IEEE CRC-32 Doubleword")
  (set-reg gpr rd (la-word-res (la-crc32 (wrap 32 (reg gpr rk)) (reg gpr rj) 8))))

(defla crcc.w.b.w (:doc "Castagnoli CRC-32C Byte")
  (set-reg gpr rd (la-word-res (la-crcc32 (wrap 32 (reg gpr rk)) (reg gpr rj) 1))))

(defla crcc.w.h.w (:doc "Castagnoli CRC-32C Halfword")
  (set-reg gpr rd (la-word-res (la-crcc32 (wrap 32 (reg gpr rk)) (reg gpr rj) 2))))

(defla crcc.w.w.w (:doc "Castagnoli CRC-32C Word")
  (set-reg gpr rd (la-word-res (la-crcc32 (wrap 32 (reg gpr rk)) (reg gpr rj) 4))))

(defla crcc.w.d.w (:doc "Castagnoli CRC-32C Doubleword")
  (set-reg gpr rd (la-word-res (la-crcc32 (wrap 32 (reg gpr rk)) (reg gpr rj) 8))))
