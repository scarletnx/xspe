;;;; recsecond.lisp - rec_second: a kit's two recompilers, the Mega Drive's 68000 and beside it the Z80.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after m68kdiff.lisp (the package REC) and z80diff.lisp (loaded as REC-Z80, src/rec/files.cmake's
;;;; xspe_rec_second_guest). Both have a REC-FETCH, a DEFINE-REC-PREFIX-RUN and an entry "main" of their own. Their
;;;; programs run in turn against their interpreters, with blocks in one region that is so small that the second fills
;;;; it, which its owner, the first, then empties.

(in-package :rec)

(define-entry main "main" ()
  (let ((bad 0) (blocks 0))
    (declare (type u32 bad blocks))
    (dotimes (round 3)
      (setq bad (+ bad (m68k-diff-test)))
      (setq *rec-region-limit* (+ (host-code-used) #x2000) rec-z80::*rec-region-limit* *rec-region-limit*)
      (let ((resets *rec-resets-region*))
        (declare (type u32 resets))
        (setq bad (+ bad (rec-z80::z80-diff-test)))
        (host-write-string "the 68000's recompiler emptied the region for the Z80's: ")
        (host-write-udec (if (> *rec-resets-region* resets) 1 0)) (host-newline))
      (setq *rec-region-limit* +code-size+ blocks *rec-blocks*))
    ;; what each keeps by itself
    (host-write-string "blocks made and native instructions counted by each: ")
    (host-write-udec (if (and (> blocks 0) (> rec-z80::*rec-blocks* 0) (/= (rec-ran) (rec-z80::rec-ran))
                              (> (rec-ran-native) 0) (> (rec-z80::rec-ran-native) 0))
                         1 0))
    (host-newline)
    ;; --interp turns off both
    (setq *rec-enabled* 0)
    (host-write-string "the Z80's switch after the 68000's is off: ") (host-write-udec rec-z80::*rec-enabled*)
    (host-newline)
    (if (= bad 0) 0 1)))
