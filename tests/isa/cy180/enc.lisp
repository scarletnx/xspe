;;;; enc.lisp - CDC Cyber 180 encode/decode round-trip test for every instruction.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy180)

(let ((insns (isa-insn-list 'cy180))
      (ok 0)
      (bad 0))
  (dolist (i insns)
    (let* ((name (insn-name i))
           (enc-fn (cy180-encoder-name name))
           (fvals (loop for (f pos w) in (insn-fields i)
                        for idx from 1
                        collect (logand (+ (* idx 5) 3) (1- (ash 1 w)))))
           (plist (loop for (f pos w) in (insn-fields i)
                        for v in fvals
                        append (list (intern (symbol-name f) :keyword) v)))
           (w-isa (apply #'isa-encode 'cy180 name plist))
           (w-enc (apply (symbol-function enc-fn) fvals))
           (dec (cy180-decode w-enc)))
      (if (and (= w-isa w-enc) (= dec (insn-index i)))
          (incf ok)
          (progn
            (incf bad)
            (format t "FAIL ~A: isa=~8,'0X enc=~8,'0X dec=~D want=~D~%"
                    name w-isa w-enc dec (insn-index i))))))
  (let ((ill (cy180-decode #x7F000000)))
    (format t "cy180_enc ~D/~D bad=~D ill=~D~%" ok (length insns) bad ill)))
