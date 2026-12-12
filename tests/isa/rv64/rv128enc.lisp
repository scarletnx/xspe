;;;; rv128enc.lisp - RV128G encoding completeness (173 insns), 7-bit shamtq and round-trips.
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
      (check "xlen-128" *rv-xlen* 128)
      (check "rv128g-gen-count" (length all) 173)
      (check "rv128g-def-count" (length sem) 173)
      ;; Every RV128G instruction round-trips through isa-encode -> rv64-decode.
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
        (check "rv128g-roundtrips" rt 173))
      ;; Verify 7-bit shamtq (>= 64) decodes cleanly as slli on RV128!
      (let ((w-slli96 (rv64-enc/slli 96 1 2)))
        (check "rv128-slli-96-dec" (rv64-decode w-slli96) (insn-index (find-insn 'rv64 'slli))))
      ;; Hand-verify RV128I/RV128M encodings against QEMU target/riscv/insn32.decode:
      ;; lq x3, 16(x4): imm12=16, rs1=4, funct3=010, rd=3, opcode=0001111 = #x0102218F
      (check "rv128-enc-lq" (rv64-enc/lq 16 4 3) #x0102218F)
      ;; sq x3, 16(x4): imm12hi=0, rs2=3, rs1=4, funct3=100, imm12lo=16, opcode=0100011 = #x00324823
      (check "rv128-enc-sq" (rv64-enc/sq 0 3 4 16) #x00324823)
      ;; ldu x3, 8(x4): imm12=8, rs1=4, funct3=111, rd=3, opcode=0000011 = #x00827183
      (check "rv128-enc-ldu" (rv64-enc/ldu 8 4 3) #x00827183)
      ;; addd x5, x6, x7: funct7=0, rs2=7, rs1=6, funct3=0, rd=5, opcode=1111011 = #x007302FB
      (check "rv128-enc-addd" (rv64-enc/addd 7 6 5) #x007302FB)
      ;; muld x5, x6, x7: funct7=1, rs2=7, rs1=6, funct3=0, rd=5, opcode=1111011 = #x027302FB
      (check "rv128-enc-muld" (rv64-enc/muld 7 6 5) #x027302FB)))
  (format t "~A (~D checks)~%" (if ok "PASS" "FAIL") checked)
  (unless ok (error "rv128_enc failed")))
