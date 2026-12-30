;;;; main.lisp - Nios II board family executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nios2b)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :run))

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-regs*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-regs* 0)

(define-machine-options "IMAGE: little-endian ELF32 (EM_ALTERA_NIOS2) or raw binary"
  (:number "--model" *opt-model* "N" "select subscribed board revision index (default 0)")
  (:number "--entry" *opt-entry* "ADDR" "override start address (decimal or #x hex)")
  (:flag "--regs" *opt-regs* "print R0..R31, STATUS and PC at exit"))

(define-state :packages (:sys.nios2b))

(defconstant +n2-slice+ 100000)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index nios2b (wrap 8 *opt-model*))
  nil)

(defun n2-clock-usec ()
  (let ((hz (with-machine-model (nios2b) (model-value :clock-hz))))
    (declare (type u32 hz))
    (floor (* *n2-cycles* 1000000) hz)))

(define-machine-counters :frames *n2-frames* :insns *n2-insns* :clock (n2-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (n2b-peek32 address))

(defun n2b-reset ()
  (n2b-dev-reset)
  (let ((ram-sz (with-machine-model (nios2b) (model-value :ram-size))))
    (declare (type u32 ram-sz))
    (dotimes (i (ash ram-sz -3))
      (mem-write 64 (+ +ram-backing+ (* i 8)) 0 :le)))
  (setf (nios2-mmu-en *cpu*) (with-machine-model (nios2b) (model-value :mmu-en))
        (nios2-reset-vec *cpu*) (with-machine-model (nios2b) (model-value :reset-vec))
        (nios2-exc-vec *cpu*) (with-machine-model (nios2b) (model-value :exc-vec))
        (nios2-tlb-vec *cpu*) (with-machine-model (nios2b) (model-value :tlb-vec)))
  (n2-reset *cpu* 0)
  (setq *n2-cycles* 0 *n2-insns* 0 *n2-frames* 0 *n2-stop* 0 *n2-status* 0
        *n2-entry* (with-machine-model (nios2b) (model-value :default-entry)))
  nil)

(defun machine-boot ()
  (apply-options)
  (n2b-reset)
  (let ((r (if (= *opt-image* arg-none) fmt-ok (n2b-load-image *opt-image*))))
    (declare (type s32 r))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *n2-entry* (wrap 32 *opt-entry*)))
      (r1-start *cpu* *n2-entry*)
      (say 1 "nios2b: start PC=" (hex (nios2-pc *cpu*) 8)))
    r))

(defun n2b-step ()
  (let ((cpu *cpu*))
    (declare (type nios2 cpu))
    (r1-step-sys cpu)
    (setq *n2-insns* (wrap 64 (+ *n2-insns* 1))
          *n2-cycles* (wrap 64 (+ *n2-cycles* 1)))
    (atmr-tick 1)
    (when (/= (nios2-stop cpu) 0)
      (setq *n2-stop* (nios2-stop cpu)
            *n2-status* (aref (nios2-r cpu) 2))))
  nil)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *n2-frames* (wrap 64 (+ *n2-frames* 1)))
  (let ((k 0))
    (declare (type u32 k))
    (loop while (and (< k +n2-slice+) (= *n2-stop* 0)) do
      (n2b-step)
      (setq k (+ k 1))))
  (cond
    ((= *n2-stop* 0) +run-go+)
    ((= *n2-stop* 1) +run-exit+)
    (t +run-fault+)))

(defun machine-exit-status () *n2-status*)

(defun machine-status ()
  (say 0 "ok frame " (udec *n2-frames*) " insns " (udec *n2-insns*)
       " pc " (hex (nios2-pc *cpu*) 8) " st " (hex (aref (nios2-ctl *cpu*) +ctl-status+) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: insns " (udec *n2-insns*) " cycles " (udec *n2-cycles*)
       " tx " (udec (+ *n2-tx-chars* (uart-chars *n2-16550*))) " pc " (hex (nios2-pc *cpu*) 8))
  (when (= *opt-regs* 1)
    (dotimes (i 32)
      (host-write-string "r") (host-write-udec i) (host-write-string " ")
      (host-write-udec (aref (nios2-r *cpu*) i)) (host-newline))
    (host-write-string "status ") (host-write-udec (aref (nios2-ctl *cpu*) +ctl-status+)) (host-newline)
    (host-write-string "pc ") (host-write-udec (nios2-pc *cpu*)) (host-newline))
  nil)

(define-machine-entry)
