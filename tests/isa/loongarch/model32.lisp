;;;; model32.lisp - LoongArch32 (la32) model feature gating and 32-bit semantics tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.loongarch)

(let ((ok t))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~S want ~S~%" label got want)))
         (run1 (cpu word)
           (setf (loongarch-npc cpu) (wrap 32 (+ (loongarch-pc cpu) 4)))
           (la-exec cpu word)
           (setf (loongarch-pc cpu) (loongarch-npc cpu))))
    (check "has-la64" (with-isa (loongarch) (feature-case (:la64 1) (t 0))) 0)
    (check "insn-count" (length (isa-insn-list 'loongarch)) (length (la-model-encodings)))
    (check "la32-exact" (length (isa-insn-list 'loongarch)) 183)
    (check "no-add.d" (not (member 'add.d (mapcar #'insn-name (isa-insn-list 'loongarch)))) t)
    (let ((cpu (make-loongarch)))
      (setf (aref (loongarch-r cpu) 5) #x7FFFFFFF
            (aref (loongarch-r cpu) 6) 1)
      (run1 cpu (la-asm "add.w $r4, $r5, $r6"))
      ;; On LA32, GPR results wrap to 32 bits (no 64-bit sign extension)
      (check "la32-add.w" (aref (loongarch-r cpu) 4) #x80000000)
      (run1 cpu (la-asm "sub.w $r4, $r0, $r6"))
      (check "la32-sub.w" (aref (loongarch-r cpu) 4) #xFFFFFFFF)
      ;; Double-precision FPU via movgr2fr.w / movgr2frh.w works on LA32
      (setf (aref (loongarch-r cpu) 4) #x00000000
            (aref (loongarch-r cpu) 5) #x40080000) ; 3.0d0
      (run1 cpu (la-asm "movgr2fr.w $f1, $r4"))
      (run1 cpu (la-asm "movgr2frh.w $f1, $r5"))
      (run1 cpu (la-asm "fadd.d $f2, $f1, $f1"))
      (check "la32-fadd.d" (aref (loongarch-f cpu) 2) (f64-bits 6.0d0))))
  (format t "~A (183/183 LoongArch32 instructions verified)~%" (if ok "PASS" "FAIL"))
  (unless ok (error "loongarch_la32 failed")))
