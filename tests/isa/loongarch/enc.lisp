;;;; enc.lisp - LoongArch encoding coverage and encoder-to-decoder round-trip.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.loongarch)

(let ((ok t))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~S want ~S~%" label got want))))
    ;; 1. All 1,723 generated encodings present; all 357 scalar instructions defined on la64
    (check "gen-total" (length (la-encodings)) 1723)
    (check "scalar-total" (length (la-scalar-encodings)) 357)
    (let ((want-names (mapcar #'first (la-model-encodings)))
          (got-names (mapcar #'insn-name (isa-insn-list 'loongarch))))
      (check "la64-count" (length got-names) 357)
      (dolist (n want-names)
        (unless (member n got-names)
          (check (format nil "missing/~A" n) nil t))))

    ;; 2. Hand-checked canonical encodings ([LAREF] Vol. 1)
    ;; add.w $r4, $r5, $r6: opcode=0x00100000 | rk=6<<10 | rj=5<<5 | rd=4 = #x001018A4
    (check "enc/add.w" (la-asm "add.w $r4, $r5, $r6") #x001018A4)
    ;; addi.d $r4, $r5, -1: 0000001011 111111111111 00101 00100 = #x02FFFC A4 -> #x02FFFCA4
    (check "enc/addi.d" (la-asm "addi.d $r4, $r5, -1") #x02FFFCA4)
    ;; lu12i.w $r4, 1: 0001010 00000000000000000001 00100 = #x14000024
    (check "enc/lu12i.w" (la-asm "lu12i.w $r4, 1") #x14000024)
    ;; alsl.w $r4, $r5, $r6, 2: sa stored = 2 - 1 = 1
    (check "enc/alsl.w" (la-asm "alsl.w $r4, $r5, $r6, 2") #x000498A4)
    ;; b +16: offs=16 -> stored=4 -> offshi=0, offslo=4 -> 010100 0000000000000100 0000000000 = #x50001000
    (check "enc/b" (la-asm "b 16") #x50001000)
    ;; csrrd $r4, 6: 00000100 00000000000110 00000 00100 = #x04001804
    (check "enc/csrrd" (la-asm "csrrd $r4, 6") #x04001804)
    ;; csrwr $r4, 6: 00000100 00000000000110 00001 00100 = #x04001824
    (check "enc/csrwr" (la-asm "csrwr $r4, 6") #x04001824)
    ;; csrxchg $r4, $r5, 6: 00000100 00000000000110 00101 00100 = #x040018A4
    (check "enc/csrxchg" (la-asm "csrxchg $r4, $r5, 6") #x040018A4)

    ;; 3. Full 357-instruction encoder-to-decoder round-trip
    (let ((rt-ok 0))
      (dolist (i (isa-insn-list 'loongarch))
        (let* ((name (insn-name i))
               (fn (symbol-function (la-encoder-name name)))
               (args (loop for f in (insn-fields i)
                           for fname = (first f)
                           for width = (third f)
                           collect (cond
                                     ;; csrxchg requires rj >= 2 (0=csrrd, 1=csrwr)
                                     ((and (eq name 'csrxchg) (eq fname 'rj)) 2)
                                     ((>= width 3) 3)
                                     (t 1))))
               (word (apply fn args))
               (idx (la-decode word)))
          (if (= idx (insn-index i))
              (incf rt-ok)
              (check (format nil "rt/~A" name) idx (insn-index i)))))
      (check "roundtrip-all" rt-ok 357)))
  (format t "~A (357/357 LoongArch64 scalar encodings verified)~%" (if ok "PASS" "FAIL"))
  (unless ok (error "loongarch_enc failed")))
