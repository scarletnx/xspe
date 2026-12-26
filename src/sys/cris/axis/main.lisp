;;;; main.lisp - Axis CRIS DevBoard executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.axisb)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :run))

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-regs*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-regs* 0)

(define-machine-options "IMAGE: little-endian ELF32 (EM_CRIS) or raw binary"
  (:number "--model" *opt-model* "N" "select subscribed board revision index (default 0)")
  (:number "--entry" *opt-entry* "ADDR" "override start address (decimal or #x hex)")
  (:flag "--regs" *opt-regs* "print R0..R15, CCS and PC at exit"))

(define-state :packages (:sys.axisb))

(defconstant +ax-slice+ 100000)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index axisb (wrap 8 *opt-model*))
  nil)

(defun ax-clock-usec ()
  (let ((hz (with-machine-model (axisb) (model-value :clock-hz))))
    (declare (type u32 hz))
    (floor (* *ax-cycles* 1000000) hz)))

(define-machine-counters :frames *ax-frames* :insns *ax-insns* :clock (ax-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (ax-peek32 address))

(defun ax-reset ()
  (ax-dev-reset)
  (let ((ram-sz (with-machine-model (axisb) (model-value :ram-size))))
    (declare (type u32 ram-sz))
    (dotimes (i (ash ram-sz -3))
      (mem-write 64 (+ +ram-backing+ (* i 8)) 0 :le)))
  (dotimes (i (ash #x20000 -3))
    (mem-write 64 (+ +sram-backing+ (* i 8)) 0 :le))
  (cris-reset *cpu*)
  (setq *ax-cycles* 0 *ax-insns* 0 *ax-frames* 0 *ax-stop* 0 *ax-status* 0
        *ax-entry* (with-machine-model (axisb) (model-value :default-entry)))
  nil)

(defun machine-boot ()
  (apply-options)
  (ax-reset)
  (let ((r (if (= *opt-image* arg-none) fmt-ok (ax-load-image *opt-image*))))
    (declare (type s32 r))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *ax-entry* (wrap 32 *opt-entry*)))
      (setf (cris-pc *cpu*) *ax-entry*
            (cris-npc *cpu*) (wrap 32 (+ *ax-entry* 2))
            (aref (cris-r *cpu*) 14)
            (wrap 32 (+ (with-machine-model (axisb) (model-value :ram-addr))
                        (- (with-machine-model (axisb) (model-value :ram-size)) #x1000))))
      (say 1 "axisb: start PC=" (hex (cris-pc *cpu*) 8)
           " SP=" (hex (aref (cris-r *cpu*) 14) 8)))
    r))

(defun ax-step ()
  (let ((cpu *cpu*))
    (declare (type cris cpu))
    (cris-step-sys cpu)
    (setq *ax-insns* (wrap 64 (+ *ax-insns* 1))
          *ax-cycles* (wrap 64 (+ *ax-cycles* 1)))
    (etmr-tick 1))
  nil)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *ax-frames* (wrap 64 (+ *ax-frames* 1)))
  (let ((k 0))
    (declare (type u32 k))
    (loop while (and (< k +ax-slice+) (= *ax-stop* 0)) do
      (ax-step)
      (setq k (+ k 1))))
  (cond
    ((= *ax-stop* 0) +run-go+)
    ((= *ax-stop* 1) +run-exit+)
    (t +run-fault+)))

(defun machine-exit-status () *ax-status*)

(defun machine-status ()
  (say 0 "ok frame " (udec *ax-frames*) " insns " (udec *ax-insns*)
       " pc " (hex (cris-pc *cpu*) 8) " ccs " (hex (cris-ccs *cpu*) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: insns " (udec *ax-insns*) " cycles " (udec *ax-cycles*)
       " tx " (udec *ax-tx-chars*) " pc " (hex (cris-pc *cpu*) 8))
  (when (= *opt-regs* 1)
    (dotimes (i 16)
      (host-write-string "r") (host-write-udec i) (host-write-string " ")
      (host-write-udec (aref (cris-r *cpu*) i)) (host-newline))
    (host-write-string "ccs ") (host-write-udec (cris-ccs *cpu*)) (host-newline)
    (host-write-string "pc ") (host-write-udec (cris-pc *cpu*)) (host-newline))
  nil)

(define-machine-entry)
