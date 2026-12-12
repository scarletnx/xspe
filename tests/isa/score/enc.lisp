;;;; enc.lisp - Sunplus S+core 7 encoding coverage (424/424) and round-trip decode tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

(defun score-check (label got want)
  (unless (eql got want)
    (error "score_enc ~A: got ~S, want ~S" label got want)))

(defun run-enc-tests ()
  (let* ((encs (score-encodings :score7))
         (s32 (isa-insn-list 'score32))
         (s16 (isa-insn-list 'score16))
         (total (+ (length s32) (length s16)))
         (missing 0))
    (score-check "canonical-count" (length encs) 424)
    (score-check "total-insns" total 424)
    (dolist (e encs)
      (let ((i (find-insn (score-width-isa (second e)) (first e))))
        (unless (and i (insn-body i))
          (setq missing (+ missing 1))
          (format t "MISSING: ~A (~Db)~%" (first e) (second e)))))
    (score-check "missing" missing 0)
    (dolist (i s32)
      (score-check (format nil "rt32-~A" (insn-name i)) (score32-decode (insn-match i)) (insn-index i)))
    (dolist (i s16)
      (score-check (format nil "rt16-~A" (insn-name i)) (score16-decode (insn-match i)) (insn-index i)))
    (format t "score7 canonical ~D/424 (32b=~D 16b=~D) coverage 100%~%" (length encs) (length s32) (length s16))
    (format t "ok~%")))

(run-enc-tests)
