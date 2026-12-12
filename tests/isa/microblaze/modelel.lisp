;;;; modelel.lisp - MicroBlaze little-endian model (mbel) verification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.microblaze)

(let ((ok t) (checked 0))
  (flet ((check (label got want)
           (incf checked)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got #x~X want #x~X~%" label got want))))
    (check "has-le" (with-isa (microblaze) (feature-case (:little-endian 1) (t 0))) 1)
    (check "insn-count" (length (isa-insn-list 'microblaze)) 146)

    (let ((cpu (make-microblaze)))
      (let ((end (mb-load-program
                  '((addik 1 0 #x4000)
                    (imm #x1122)
                    (addik 2 0 #x3344)
                    (swi 2 1 0)          ; LE native store: [4000]=44, 33, 22, 11
                    (lbui 3 1 0)         ; #x44
                    (lhui 4 1 0)         ; #x3344
                    (lwr 5 1 0)          ; reversed (BE) load -> #x44332211
                    (addik 7 0 4)        ; offset 4 in r7
                    (swr 2 1 7)          ; reversed (BE) store at #x4004
                    (lwi 6 1 4))         ; native LE load -> #x44332211
                  #x1000)))
        (mb-reset-pc cpu #x1000)
        (mb-run cpu end 100)
        (check "le-lbu0" (aref (mb-r cpu) 3) #x44)
        (check "le-lhu0" (aref (mb-r cpu) 4) #x3344)
        (check "le-lwr" (aref (mb-r cpu) 5) #x44332211)
        (check "le-swr-lwi" (aref (mb-r cpu) 6) #x44332211))))
  (format t "~A (~D checks)~%" (if ok "PASS" "FAIL") checked)
  (unless ok (error "microblaze_el failed")))
