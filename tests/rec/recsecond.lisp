;;;; recsecond.lisp - rec_second: a kit's two recompilers, the Mega Drive's 68000 and beside it the Z80.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after m68kdiff.lisp (the package REC) and z80diff.lisp (loaded as REC-Z80, src/rec/files.cmake's
;;;; xspe_rec_second_guest). Both have a REC-FETCH, a DEFINE-REC-PREFIX-RUN and an entry "main" of their own. Their
;;;; programs run in turn against their interpreters, with blocks in one region that is so small that the second fills
;;;; it. The second may run from inside a block of the first (a device's access), so it never empties the region: it
;;;; interprets what does not fit, and the first empties it before its own next block.

(in-package :rec)

(define-entry main "main" ()
  (let ((bad 0) (blocks 0))
    (declare (type u32 bad blocks))
    (dotimes (round 2)
      (setq bad (+ bad (m68k-diff-test)))
      (setq *rec-region-limit* (+ (host-code-used) #x2000) rec-z80::*rec-region-limit* *rec-region-limit*)
      (let ((resets *rec-resets-region*) (emptied (host-code-resets)))
        (declare (type u32 resets emptied))
        (setq bad (+ bad (rec-z80::z80-diff-test)))
        ;; the 68000's blocks are there still, and the code of each
        (host-write-string "the region while the Z80's blocks did not fit: emptied ")
        (host-write-udec (if (= (host-code-resets) emptied) 0 1))
        (host-write-string ", its owner asked to ") (host-write-udec rec-kit:*region-full*) (host-newline)
        ;; no translation in vain while the wish waits
        (let ((made rec-z80::*rec-blocks*) (native rec-z80::*rec-native*))
          (declare (type u32 made native))
          (setq bad (+ bad (rec-z80::z80-diff-test)))
          (host-write-string "translated for nothing while it waits: ")
          (host-write-udec (if (and (= rec-z80::*rec-blocks* made) (= rec-z80::*rec-native* native)) 0 1)))
        (host-newline)
        (setq *rec-region-limit* +code-size+ rec-z80::*rec-region-limit* +code-size+)
        ;; the owner's next lookup, the program's start, empties it and makes the block; then the Z80's fit again
        (let ((slot (rec-lookup #x200)) (made rec-z80::*rec-blocks*))
          (declare (type u32 slot made))
          (host-write-string "emptied at the owner's next lookup: ")
          (host-write-udec (if (and (= *rec-resets-region* (+ resets 1)) (= rec-kit:*region-full* 0) (> (aref *rec-len* slot) 0))
                               1 0))
          (host-newline)
          (setq bad (+ bad (rec-z80::z80-diff-test)))
          (host-write-string "and the Z80's blocks are made again: ")
          (host-write-udec (if (> rec-z80::*rec-blocks* made) 1 0)) (host-newline)))
      (setq blocks *rec-blocks*))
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
