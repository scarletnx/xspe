;;;; rv32enc.lisp - RV32G encoding completeness, 5-bit shamt validation and round-trips.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rv64)

(let ((ok t) (checked 0))
  (flet ((check (label got want)
           (incf checked)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~S want ~S~%" label got want))))
    (let ((all (rv64-encodings))
          (sem (isa-insn-list 'rv64)))
      (check "xlen-32" *rv-xlen* 32)
      (check "rv32g-gen-count" (length all) 118)
      (check "rv32g-def-count" (length sem) 118)
      ;; Every RV32G instruction round-trips through isa-encode -> rv64-decode.
      (let ((rt 0))
        (dolist (i sem)
          (let* ((plist (loop for (f pos w) in (insn-fields i)
                              for k from 1
                              append (list (intern (symbol-name f) :keyword)
                                           (logand k (1- (ash 1 w))))))
                 (w (apply #'isa-encode 'rv64 (insn-name i) plist)))
            (if (= (rv64-decode w) (insn-index i))
                (incf rt)
                (check (format nil "rt/~A" (insn-name i)) (rv64-decode w) (insn-index i)))))
        (check "rv32g-roundtrips" rt 118))
      ;; RV32 slli with shamt[5]=1 (bit 25=1, #x02009093) MUST be illegal on RV32!
      (check "rv32-slli-bit25-illegal" (rv64-decode #x02009093) -1)
      ;; RV64-only ld (#x00013083) MUST be illegal on RV32!
      (check "rv32-ld-illegal" (rv64-decode #x00013083) -1)))
  (format t "~A (~D checks)~%" (if ok "PASS" "FAIL") checked)
  (unless ok (error "rv32_enc failed")))
