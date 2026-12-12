;;;; enc.lisp - MicroBlaze encoding coverage, bit patterns and encoder round-trips.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.microblaze)

(let ((ok t) (checked 0))
  (flet ((check (label got want)
           (incf checked)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~S want ~S~%" label got want))))
    ;; 1. Every generated encoding in gen/opcodes.lisp has a DEFMB semantics body.
    (let ((gen-names (mapcar #'first (mb-encodings)))
          (def-names (mapcar #'insn-name (isa-insn-list 'microblaze))))
      (check "gen-count" (length gen-names) 146)
      (check "def-count" (length def-names) 146)
      (dolist (n gen-names)
        (check (format nil "defined/~A" n) (not (null (member n def-names))) t)))

    ;; 2. Hand-verified canonical 32-bit encodings against [MBREF] / [QEMU].
    (let ((cases `((add   #x00611000 ,(mb-enc/add 3 1 2))
                   (rsub  #x04811000 ,(mb-enc/rsub 4 1 2))
                   (addik #x30A01234 ,(mb-enc/addik 5 0 #x1234))
                   (imm   #xB000ABCD ,(mb-enc/imm #xABCD))
                   (lwi   #xE8C70010 ,(mb-enc/lwi 6 7 #x0010))
                   (swi   #xF8C70010 ,(mb-enc/swi 6 7 #x0010))
                   (brlid #xB9F40020 ,(mb-enc/brlid 15 #x0020))
                   (rtsd  #xB60F0008 ,(mb-enc/rtsd 15 8))
                   (bneid #xBE23FFF8 ,(mb-enc/bneid 3 #xFFF8))
                   (fadd  #x59063800 ,(mb-enc/fadd 8 6 7))
                   (bsefi #x64644204 ,(mb-enc/bsefi 3 4 8 4))
                   (nop   #x80000000 ,(mb-enc/or 0 0 0)))))
      (dolist (c cases)
        (check (format nil "enc/~A" (first c)) (third c) (second c))))

    ;; 3. Every one of the 146 run-time encoders round-trips through mb-decode.
    (let ((rt-ok 0))
      (dolist (i (isa-insn-list 'microblaze))
        (let* ((fn (symbol-function (mb-encoder-name (insn-name i))))
               (args (loop for f in (insn-fields i)
                           for k from 1
                           collect (logand k (1- (ash 1 (third f))))))
               (w (apply fn args))
               (d (mb-decode w)))
          (if (eql d (insn-index i))
              (incf rt-ok)
              (check (format nil "rt/~A" (insn-name i)) d (insn-index i)))))
      (check "roundtrip-all" rt-ok 146))

    ;; 4. An unassigned opcode decodes as illegal (-1).
    (check "illegal-decode" (mb-decode #xFC000000) -1))
  (format t "~A (~D checks)~%" (if ok "PASS" "FAIL") checked)
  (unless ok (error "microblaze_enc failed")))
