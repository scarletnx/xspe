;;;; faultmap.lisp - the side table of a page fault in a PPU block (src/rec/block.lisp, DEFINE-REC-FAULT-MAP): what it keeps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A block without a memory access has no entry; one with two among other instructions has an entry for each, found from
;;;; the places of their code. The block table then takes as many blocks as it says, and nothing is dropped. Last, the
;;;; side table full: every block goes, and the summary names it. What a fault itself finds there is pgfault.lisp's.
(in-package :rec)

;; the HLE hooks, stubbed (src/sys/ps3/lv2 defines the real ones)
(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +org+ #x10000)
  (defconstant +mem+ #x10100)
  (defconstant +many+ #x100000)
  (defconstant +blr+ #x4E800020))

(defmacro write-program (at insns)
  `(progn ,@(loop for w across (coerce (ppu-assemble insns (symbol-value at)) 'vector) for k from 0
                  collect `(mem-write 32 (+ ,at ,(* 4 k)) ,w))))

(defun say-counts (label)
  (host-write-string label)
  (host-write-string ": blocks ") (host-write-udec *rec-held*)
  (host-write-string ", with an access ") (host-write-udec *rec-fm-n*)
  (host-write-string ", accesses ") (host-write-udec *rec-fm-in-used*)
  (host-write-string ", drops for the table ") (host-write-udec *rec-resets-table*)
  (host-write-string ", for the side table ") (host-write-udec *rec-resets-fault-map*)
  (host-newline))

;; the PS3's capture reads the pc and the general registers (ppc.lisp, DEFINE-PPC-PAGE-FAULT-CAPTURE)
(defmacro say-vector-place ()
  `(progn (host-write-string ,(format nil "vector registers have a place: ~:[no~;yes~]" (boundp '*rec-fm-vreg*)))
          (host-newline)))

(define-entry main "main" ()
  (rec-reset)
  (write-program +org+ ((addi 3 3 1) (add 4 4 3) (rlwinm 5 4 3 0 28) (blr)))
  (write-program +mem+ ((addi 4 4 1) (lwz 5 0 31) (add 5 5 4) (stw 5 4 31) (addi 6 5 1) (blr)))
  (rec-lookup +org+)
  (say-counts "registers alone")
  (rec-lookup +mem+)
  (say-counts "a load and a store")
  (say-vector-place)
  (dotimes (k *rec-fm-in-used*)
    (let* ((off (aref *rec-fm-ioff* k)) (b (rec-fm-find off)))
      (declare (type u32 off b))
      (host-write-string "  its code is of the instruction at ")
      (host-write-hex (rec-fm-block-pc b off) 8)
      (host-write-string ", in its block ") (host-write-udec (rec-fm-block-insn b off))
      (host-newline)))
  ;; blocks of one instruction, as many as the table takes with the two above
  (dotimes (k (- +rec-held-max+ 2))
    (mem-write 32 (+ +many+ (* 4 k)) +blr+)
    (rec-lookup (+ +many+ (* 4 k))))
  (say-counts "the block table filled")
  (rec-reset)
  (rec-lookup +org+)
  (setq *rec-fm-in-used* +rec-fm-insns+)
  (rec-lookup +mem+)
  (say-counts "the side table full")
  0)

#-ctil (main)
