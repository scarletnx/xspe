;;;; model_am33.lisp - verify AM33 model (677 encodings, extended regs/MAC/parallel DSP, no AM33-2 FPU).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mn10300)

(let ((insns (isa-insn-list 'am33))
      (cpu (make-mn10300)))
  (mn-check "am33-count" (length insns) 677)
  (mn-check "am33-no-fpu" (am33-decode (mn-u32-be (enc-fpu-3op #x60 0 1 2))) -1)
  (mn-check "am33-has-par" (>= (am33-decode (mn-u32-be (enc-am33-par #x20 0 1 2 3))) 0) t)

  (am33-start cpu #x1000 #x4000)
  (mn-load-bytes #x1000
                 (append (enc-am33-mov-simm8-rn 9 0)
                         (enc-am33-mov-simm8-rn 8 1)
                         (enc-am33-mac 0 1)
                         (enc-am33-mov-xrm-rn 4 2)
                         (enc-break)))
  (am33-run cpu 32)
  (mn-check "am33-mac" (aref (mn10300-r cpu) 2) 72))

(mn-report "mn10300_am33_model")
