;;;; main.lisp - LatticeMico32 board family executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.lm32b)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :run))

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-regs*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-regs* 0)

(define-machine-options "IMAGE: big-endian ELF32 (EM_LATTICEMICO32) or raw binary"
  (:number "--model" *opt-model* "N" "select subscribed board revision index (default 0)")
  (:number "--entry" *opt-entry* "ADDR" "override start address (decimal or #x hex)")
  (:flag "--regs" *opt-regs* "print R0..R31, IE, EBA and PC at exit"))

(define-state :packages (:sys.lm32b))

(defconstant +lm-slice+ 100000)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index lm32b (wrap 8 *opt-model*))
  nil)

(defun lm-clock-usec ()
  (let ((hz (with-machine-model (lm32b) (model-value :clock-hz))))
    (declare (type u32 hz))
    (floor (* *lm-cycles* 1000000) hz)))

(define-machine-counters :frames *lm-frames* :insns *lm-insns* :clock (lm-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (lmb-peek32 address))

(defun lmb-reset ()
  (lmb-dev-reset)
  (let ((ram-sz (with-machine-model (lm32b) (model-value :ram-size))))
    (declare (type u32 ram-sz))
    (dotimes (i (ash ram-sz -3))
      (mem-write 64 (+ +ram-backing+ (* i 8)) 0 :be)))
  (lm32-reset *cpu*)
  (let ((ram-addr (with-machine-model (lm32b) (model-value :ram-addr))))
    (declare (type u32 ram-addr))
    (setf (aref (lm32-csr *cpu*) +csr-eba+) ram-addr
          (aref (lm32-csr *cpu*) +csr-deba+) ram-addr))
  (setq *lm-cycles* 0 *lm-insns* 0 *lm-frames* 0 *lm-stop* 0 *lm-status* 0
        *lm-entry* (with-machine-model (lm32b) (model-value :default-entry)))
  nil)

(defun machine-boot ()
  (apply-options)
  (lmb-reset)
  (let ((r (if (= *opt-image* arg-none) fmt-ok (lmb-load-image *opt-image*))))
    (declare (type s32 r))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *lm-entry* (wrap 32 *opt-entry*)))
      (lm32-reset-pc *cpu* *lm-entry*)
      (setf (aref (lm32-r *cpu*) 28)
            (wrap 32 (+ (with-machine-model (lm32b) (model-value :ram-addr))
                        (- (with-machine-model (lm32b) (model-value :ram-size)) #x1000))))
      (say 1 "lm32b: start PC=" (hex (lm32-pc *cpu*) 8)
           " SP=" (hex (aref (lm32-r *cpu*) 28) 8)))
    r))

(defun lmb-step ()
  (let ((cpu *cpu*))
    (declare (type lm32 cpu))
    (lm32-step-sys cpu)
    (setq *lm-insns* (wrap 64 (+ *lm-insns* 1))
          *lm-cycles* (wrap 64 (+ *lm-cycles* 1)))
    (with-machine-model (lm32b)
      (feature-case
        (:mm-sysctl (mmsys-tick 1))
        (t (lmtmr-tick 1)))))
  nil)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *lm-frames* (wrap 64 (+ *lm-frames* 1)))
  (let ((k 0))
    (declare (type u32 k))
    (loop while (and (< k +lm-slice+) (= *lm-stop* 0)) do
      (lmb-step)
      (setq k (+ k 1))))
  (cond
    ((= *lm-stop* 0) +run-go+)
    ((= *lm-stop* 1) +run-exit+)
    (t +run-fault+)))

(defun machine-exit-status () *lm-status*)

(defun machine-status ()
  (say 0 "ok frame " (udec *lm-frames*) " insns " (udec *lm-insns*)
       " pc " (hex (lm32-pc *cpu*) 8) " ie " (hex (aref (lm32-csr *cpu*) +csr-ie+) 2))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: insns " (udec *lm-insns*) " cycles " (udec *lm-cycles*)
       " tx " (udec *lm-tx-chars*) " pc " (hex (lm32-pc *cpu*) 8))
  (when (= *opt-regs* 1)
    (dotimes (i 32)
      (host-write-string "r") (host-write-udec i) (host-write-string " ")
      (host-write-udec (aref (lm32-r *cpu*) i)) (host-newline))
    (host-write-string "ie ") (host-write-udec (aref (lm32-csr *cpu*) +csr-ie+)) (host-newline)
    (host-write-string "eba ") (host-write-udec (aref (lm32-csr *cpu*) +csr-eba+)) (host-newline)
    (host-write-string "pc ") (host-write-udec (lm32-pc *cpu*)) (host-newline))
  nil)

(define-machine-entry)
