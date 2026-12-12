;;;; enc.lisp - Tilera TILE-Gx encoding, 100% coverage and 549-slot round-trip tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tile)

(defun tile-check (label got want)
  (unless (eql got want)
    (error "tile_enc ~A: got ~S, want ~S" label got want)))

(defun run-enc-tests ()
  (let* ((encs (tile-encodings :tilegx))
         (x0 (isa-insn-list 'tile-x0))
         (x1 (isa-insn-list 'tile-x1))
         (y0 (isa-insn-list 'tile-y0))
         (y1 (isa-insn-list 'tile-y1))
         (y2 (isa-insn-list 'tile-y2))
         (total (+ (length x0) (length x1) (length y0) (length y1) (length y2)))
         (missing 0))
    (tile-check "canonical-count" (length encs) 313)
    (tile-check "pipe-total" total 549)
    ;; Every generated TILE-Gx instruction has semantics on every one of its pipes
    (dolist (e encs)
      (let ((nm (first e)) (pipes (fourth e)))
        (dolist (pe pipes)
          (let ((i (find-insn (tile-pipe-isa (first pe)) nm)))
            (unless (and i (insn-body i))
              (setq missing (+ missing 1))
              (format t "MISSING: ~A on ~A~%" nm (first pe)))))))
    (tile-check "missing" missing 0)

    ;; Round-trip encode -> decode on ALL 549 pipe encodings across all 5 pipes
    (dolist (pair (list (list x0 #'tile-x0-decode "x0")
                        (list x1 #'tile-x1-decode "x1")
                        (list y0 #'tile-y0-decode "y0")
                        (list y1 #'tile-y1-decode "y1")
                        (list y2 #'tile-y2-decode "y2")))
      (let ((insns (first pair)) (dec (second pair)) (tag (third pair)))
        (dolist (i insns)
          (tile-check (format nil "rt-~A-~A" tag (insn-name i))
                      (funcall dec (insn-match i))
                      (insn-index i)))))

    (format t "tilegx canonical ~D/313 pipes ~D/549 (x0=~D x1=~D y0=~D y1=~D y2=~D) coverage 100%~%"
            (length encs) total (length x0) (length x1) (length y0) (length y1) (length y2))
    (format t "ok~%")))

(run-enc-tests)
