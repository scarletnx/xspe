;;;; main.lisp - Arduino (AVR) board family executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.avr.arduino)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :run))

(declaim (type u64 *opt-model*) (type u32 *opt-regs*))
(defparameter *opt-model* 0)
(defparameter *opt-regs* 0)

(define-machine-options "IMAGE: AVR ELF32, Intel HEX (.hex) or raw flash binary"
  (:number "--model" *opt-model* "N" "select subscribed board revision index (default 0)")
  (:flag "--regs" *opt-regs* "print R0..R31, SREG, SP and PC at exit"))

(define-state :packages (:sys.avr.arduino))

(defconstant +ard-slice+ 100000)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index arduino (wrap 8 *opt-model*))
  nil)

(defun ard-clock-usec ()
  (let ((hz (with-machine-model (arduino) (model-value :clock-hz))))
    (declare (type u32 hz))
    (floor (* *ard-cycles* 1000000) hz)))

(define-machine-counters :frames *ard-frames* :insns *ard-insns* :clock (ard-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (if (< address +avr-data-base+)
      (mem-read 32 (logand address #x7FFFFF) :le)
      (isa.avr:avr-sram-read-hook *cpu* (- address +avr-data-base+))))

(defun ard-reset ()
  (ard-dev-reset)
  (let* ((sram-base (with-machine-model (arduino) (model-value :sram-base)))
         (sram-bytes (with-machine-model (arduino) (model-value :sram-bytes)))
         (sp (wrap 16 (- (+ sram-base sram-bytes) 1)))
         (boot (with-machine-model (arduino) (model-value :boot-base)))
         (stride (with-machine-model (arduino) (model-value :vec-stride))))
    (declare (type u32 sram-base sram-bytes boot) (type u16 sp) (type u8 stride))
    (dotimes (i sram-bytes)
      (mem-write 8 (+ +avr-data-base+ sram-base i) 0))
    (avr-sys-start *cpu* 0 sp boot stride))
  (setq *ard-cycles* 0 *ard-insns* 0 *ard-frames* 0 *ard-stop* 0 *ard-status* 0)
  nil)

(defun machine-boot ()
  (apply-options)
  (ard-reset)
  (let ((r (if (= *opt-image* arg-none) fmt-ok (ard-load-image *opt-image*))))
    (declare (type s32 r))
    (when (= r fmt-ok)
      (say 1 "arduino: reset PC=000000 SP=" (hex (avr-sp *cpu*) 4)
           " flash=" (udec (with-machine-model (arduino) (model-value :flash-bytes))) " B"))
    r))

(defun ard-step ()
  (let ((cpu *cpu*))
    (declare (type avr cpu))
    (avr-step cpu)
    (setq *ard-insns* (wrap 64 (+ *ard-insns* 1))
          *ard-cycles* (wrap 64 (+ *ard-cycles* 1)))
    (ard-tick-timers 1)
    (let ((exc (avr-exc cpu)))
      (declare (type u8 exc))
      (cond
        ((= exc +exc-break+)
         (setq *ard-stop* 1 *ard-status* (aref (avr-r cpu) 24)))
        ((/= exc 0)
         (say 0 "arduino: fault exc=" (udec exc) " at pc=" (hex (avr-pc cpu) 6))
         (setq *ard-stop* 2 *ard-status* 1))
        (t nil))))
  nil)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *ard-frames* (wrap 64 (+ *ard-frames* 1)))
  (let ((k 0))
    (declare (type u32 k))
    (loop while (and (< k +ard-slice+) (= *ard-stop* 0)) do
      (ard-step)
      (setq k (+ k 1))))
  (cond
    ((= *ard-stop* 0) +run-go+)
    ((= *ard-stop* 1) +run-exit+)
    (t +run-fault+)))

(defun machine-exit-status () *ard-status*)

(defun machine-status ()
  (say 0 "ok frame " (udec *ard-frames*) " insns " (udec *ard-insns*)
       " pc " (hex (avr-pc *cpu*) 6) " sp " (hex (avr-sp *cpu*) 4))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: insns " (udec *ard-insns*) " cycles " (udec *ard-cycles*)
       " tx " (udec *us-tx-chars*) " pc " (hex (avr-pc *cpu*) 6))
  (when (= *opt-regs* 1)
    (dotimes (i 32)
      (host-write-string "r") (host-write-udec i) (host-write-string " ")
      (host-write-udec (aref (avr-r *cpu*) i)) (host-newline))
    (host-write-string "sreg ") (host-write-udec (avr-sreg *cpu*)) (host-newline)
    (host-write-string "sp ") (host-write-udec (avr-sp *cpu*)) (host-newline)
    (host-write-string "pc ") (host-write-udec (avr-pc *cpu*)) (host-newline))
  nil)

(define-machine-entry)
