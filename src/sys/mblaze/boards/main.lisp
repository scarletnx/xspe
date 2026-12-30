;;;; main.lisp - MicroBlaze board family executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.mblaze)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :run))

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-regs*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-regs* 0)

(define-machine-options "IMAGE: MicroBlaze ELF32 (EM_MICROBLAZE) or raw binary"
  (:number "--model" *opt-model* "N" "select subscribed board revision index (default 0)")
  (:number "--entry" *opt-entry* "ADDR" "override start address (decimal or #x hex)")
  (:flag "--regs" *opt-regs* "print R0..R31, MSR and PC at exit"))

(define-state :packages (:sys.mblaze))

(defconstant +mbz-slice+ 100000)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index mblaze (wrap 8 *opt-model*))
  nil)

(defun mbz-clock-usec ()
  (let ((hz (with-machine-model (mblaze) (model-value :clock-hz))))
    (declare (type u32 hz))
    (floor (* *mbz-cycles* 1000000) hz)))

(define-machine-counters :frames *mbz-frames* :insns *mbz-insns* :clock (mbz-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (mbz-peek32 address))

(defun mbz-reset ()
  (mbz-dev-reset)
  (dotimes (i (ash #x20000 -3))
    (mem-write 64 (+ +bram-backing+ (* i 8)) 0 :be))
  (let ((ram-sz (with-machine-model (mblaze) (model-value :ram-size))))
    (declare (type u32 ram-sz))
    (when (with-machine-model (mblaze) (model-has :xps))
      (dotimes (i (ash ram-sz -3))
        (mem-write 64 (+ +ddr-backing+ (* i 8)) 0 :be))))
  (setf (mb-vec-base *cpu*) (with-machine-model (mblaze) (model-value :vec-base)))
  (mb-reset *cpu*)
  (setq *mbz-cycles* 0 *mbz-insns* 0 *mbz-frames* 0 *mbz-stop* 0 *mbz-status* 0
        *mbz-entry* (with-machine-model (mblaze) (model-value :default-entry)))
  nil)

(defun machine-boot ()
  (apply-options)
  (mbz-reset)
  (let ((r (if (= *opt-image* arg-none) fmt-ok (mbz-load-image *opt-image*))))
    (declare (type s32 r))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *mbz-entry* (wrap 32 *opt-entry*)))
      (mb-reset-pc *cpu* *mbz-entry*)
      (say 1 "mblaze: start PC=" (hex (mb-pc *cpu*) 8)))
    r))

(defun mbz-step ()
  (let ((cpu *cpu*))
    (declare (type microblaze cpu))
    (mb-step-sys cpu)
    (setq *mbz-insns* (wrap 64 (+ *mbz-insns* 1))
          *mbz-cycles* (wrap 64 (+ *mbz-cycles* 1)))
    (with-machine-model (mblaze)
      (feature-case
        (:iom (iom-tick 1))
        (t (xtmr-tick 1)))))
  nil)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *mbz-frames* (wrap 64 (+ *mbz-frames* 1)))
  (let ((k 0))
    (declare (type u32 k))
    (loop while (and (< k +mbz-slice+) (= *mbz-stop* 0)) do
      (mbz-step)
      (setq k (+ k 1))))
  (cond
    ((= *mbz-stop* 0) +run-go+)
    ((= *mbz-stop* 1) +run-exit+)
    (t +run-fault+)))

(defun machine-exit-status () *mbz-status*)

(defun machine-status ()
  (say 0 "ok frame " (udec *mbz-frames*) " insns " (udec *mbz-insns*)
       " pc " (hex (mb-pc *cpu*) 8) " msr " (hex (mb-msr *cpu*) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: insns " (udec *mbz-insns*) " cycles " (udec *mbz-cycles*)
       " tx " (udec (+ *mbz-tx-chars* (uart-chars *axi-uart*))) " pc " (hex (mb-pc *cpu*) 8))
  (when (= *opt-regs* 1)
    (dotimes (i 32)
      (host-write-string "r") (host-write-udec i) (host-write-string " ")
      (host-write-udec (aref (mb-r *cpu*) i)) (host-newline))
    (host-write-string "msr ") (host-write-udec (mb-msr *cpu*)) (host-newline)
    (host-write-string "pc ") (host-write-udec (mb-pc *cpu*)) (host-newline))
  nil)

(define-machine-entry)
