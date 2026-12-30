;;;; ctrlle.lisp - the Nintendo 3DS's ARM11 recompiled in lle runs: its blocks by physical page, and their run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The machine's loop (src/sys/ctr/lle/loop.lisp) says when the first core may run blocks and for how long, and what
;;;; ends one; a32.lisp's glue asks it. Here is the table (sys.lisp) and the run. Blocks do not link: an exit would have
;;;; to translate the next pc.

(in-package :rec)

(define-rec-sys-table :pages #x10080 :threads 1
  :dirty (sys.ctr.lle::*code-stored* sys.ctr.lle::*code-overflow* sys.ctr.lle::*code-ndirty*
          sys.ctr.lle::*code-dirty* 4))

;; one host thread runs the machine, and it does not enter SCHED-LOOP (as a32.lisp's board)
(defun sys.ctr.lle::lle-arm11-blocks (until)
  (declare (type u64 until))
  (if (or (= *rec-enabled* 0) (not (sys.ctr.lle::lle-blocks-run-p)))
      0
      (let ((cpu sys.ctr.lle::*arm11-0*) (left (sys.ctr.lle::lle-quiet-insns until)) (total 0))
        (declare (type arm cpu) (type u32 left total))
        (setq sys.ctr.lle::*bus-master* 0)
        (loop
          (rec-sys-check-dirty)
          (let* ((pc (arm-pc cpu)) (page (sys.ctr.lle::lle-code-page pc)))
            (declare (type u32 pc page))
            ;; the step says what a pc is that is no word's (A32) or halfword's (Thumb)
            (when (or (= page #xFFFFFFFF) (/= (logand pc (if (logbitp 5 (arm-cpsr cpu)) 1 3)) 0))
              (return total))
            ;; the page above the pc and what REC-KEY has with it (41 bits): one key for one block. The page counts from
            ;; 1, as no key is 0 (sys.lisp): the first page mapped at address 0 has a pc of 0 too
            (let* ((slot (rec-sys-lookup pc (logior (rec-key cpu) (ash (the u64 (+ page 1)) 41)) page))
                   (len (aref *rec-len* slot)))
              (declare (type u32 slot len))
              (when (or (= len 0) (> len left)) (return total))
              (sys.ctr.lle::lle-block-begin)
              (let ((ran (rec-count-run slot (host-code-run (aref *rec-entry* slot) cpu))))
                (declare (type u32 ran))
                (sys.ctr.lle::lle-block-end ran)
                (setq total (+ total ran) left (- left ran))
                (when (or (/= (arm-exc cpu) 0) (= sys.ctr.lle::*lle-leave* 1) (not (sys.ctr.lle::lle-blocks-run-p)))
                  (return total)))))))))
