;;;; model_am30.lisp - verify base MN10300 / AM30 model (231 encodings, AM30 extensions, no AM33/FPU).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mn10300)

(let ((insns (isa-insn-list 'mn10300))
      (cpu (make-mn10300)))
  (mn-check "am30-count" (length insns) 231)
  (mn-check "am30-no-fpu" (mn10300-decode (mn-u32-be (enc-fpu-3op #x60 0 1 2))) -1)
  (mn-check "am30-no-par" (mn10300-decode (mn-u32-be (enc-am33-par #x20 0 1 2 3))) -1)

  ;; Execute AM30-specific putx/getx, mulq, sat16, sat24, bsch
  (mn10300-start cpu #x1000 #x4000)
  (mn-load-bytes #x1000
                 (append (enc-mov-imm32-dn #x00012345 0)
                         (enc-am30-putx 0)
                         (enc-am30-getx 1)
                         (enc-am30-sat16 0 2)
                         (enc-am30-bsch 0 3)
                         (enc-break)))
  (mn10300-run cpu 32)
  (mn-check "am30-putx-getx" (aref (mn10300-r cpu) 13) #x00012345)
  (mn-check "am30-sat16" (aref (mn10300-r cpu) 14) 32767)
  (mn-check "am30-bsch" (aref (mn10300-r cpu) 15) 16))

(mn-report "mn10300_am30_model")
