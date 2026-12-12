;;;; score3.lisp - Sunplus S+core 3 model coverage (387/387), 16/32/48-bit round-trip and execution test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

(defun s3-check (label got want)
  (unless (eql got want)
    (error "score3_model ~A: got ~S, want ~S" label got want)))

(let* ((encs (score-encodings :score3))
       (s32 (isa-insn-list 'score32))
       (s16 (isa-insn-list 'score16))
       (s48 (isa-insn-list 'score48))
       (total (+ (length s32) (length s16) (length s48)))
       (missing 0))
  (s3-check "canonical-count" (length encs) 387)
  (s3-check "total-insns" total 387)
  (dolist (e encs)
    (let ((i (find-insn (score-width-isa (second e)) (first e))))
      (unless (and i (insn-body i))
        (setq missing (+ missing 1))
        (format t "MISSING: ~A (~Db)~%" (first e) (second e)))))
  (s3-check "missing" missing 0)
  (dolist (i s32) (s3-check (format nil "rt32-~A" (insn-name i)) (score32-decode (insn-match i)) (insn-index i)))
  (dolist (i s16) (s3-check (format nil "rt16-~A" (insn-name i)) (score16-decode (insn-match i)) (insn-index i)))
  (dolist (i s48) (s3-check (format nil "rt48-~A" (insn-name i)) (score48-decode (insn-match i)) (insn-index i)))

  ;; Execute a mixed 16/32/48-bit Score3 program (ldi48, andri48, orri48, sw48, lw48, mulr, ltbw, mbitset, bcmpeq)
  (let ((cpu (make-score)))
    (let ((end (score-load-program
                '((ldi48 4 #x12345678)
                  (andri48 5 4 #x00FF00FF)      ; r5 = #x00340078
                  (orri48 5 5 #xAB00CD00)       ; r5 = #xAB34CD78
                  (sw48 5 #x800)                ; store at addr #x800*4 = #x2000
                  (lw48 6 #x800)                ; load back into r6
                  (s3-ldiu16 7 7)
                  (s3-ldiu16 8 9)
                  (mulr 9 7 8)                  ; r9 = 63
                  (ldi 10 #x2000)
                  (mbitset 10 0 0)              ; set bit 0 at mem[#x2000] -> #xAB34CD79
                  (s3-ldiu16 11 0)
                  (ltbw 12 10 11)               ; r12 = mem[#x2000 + 0*4]
                  (bcmpeq 11 0 done)            ; rb=0 -> compare r11 == 0 -> taken!
                  (ldi 9 999)
                  done
                  (s3-nop16))
                #x1000)))
      (setf (score-pc cpu) #x1000 (score-exc cpu) 0 (score-halted cpu) 0)
      (score-run cpu end 50)
      (s3-check "lw48" (score-r-read cpu 6) #xAB34CD78)
      (s3-check "mulr" (score-r-read cpu 9) 63)
      (s3-check "mbitset+ltbw" (score-r-read cpu 12) #xAB34CD79)))
  (format t "score3 canonical ~D/387 (32b=~D 16b=~D 48b=~D) coverage 100% ok~%"
          (length encs) (length s32) (length s16) (length s48)))
