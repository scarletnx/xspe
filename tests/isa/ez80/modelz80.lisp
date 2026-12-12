;;;; modelz80.lisp - Zilog eZ80 16-bit Z80-mode model (ez80z80) verification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ez80)

(let ((ok t) (checked 0))
  (flet ((check (label got want)
           (incf checked)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got #x~X want #x~X~%" label got want))))
    (let ((cpu (make-ez80)))
      (ez80-reset cpu #x021000)
      (check "z80-adl-0" (ez80-adl cpu) 0)
      (check "z80-mbase-02" (ez80-mbase cpu) #x02)
      (setf (ez80-sps cpu) #xE000)
      ;; Program at #x021000 in Z80 mode (16-bit immediates/addresses under MBASE=#x02),
      ;; then .LIL escape writes a 24-bit value directly to #x030000!
      (let ((end (ez80-load-program
                  '((ld hl #x1234)             ; 2-byte immediate in Z80 mode
                    (ld (#x2000) hl)           ; writes to {MBASE=#x02, #x2000} = #x022000
                    (ld bc (#x2000))           ; reads back #x1234 from #x022000
                    (:lil ld de #x0355AA)      ; 3-byte 24-bit load via .LIL suffix!
                    (:lil ld (#x030000) de)    ; 3-byte 24-bit store to #x030000!
                    (:lil ld ix (#x030000)))   ; 3-byte 24-bit load into IX
                  #x021000 :adl 0)))
        (ez80-run cpu end 100)
        (check "z80-bc-mbase" (ez80-bc cpu) #x1234)
        (check "z80-lil-de" (ez80-de cpu) #x0355AA)
        (check "z80-lil-ix" (ez80-ix cpu) #x0355AA)
        (check "z80-still-z80" (ez80-adl cpu) 0))))
  (format t "~A (~D checks)~%" (if ok "PASS" "FAIL") checked)
  (unless ok (error "ez80_z80 failed")))
