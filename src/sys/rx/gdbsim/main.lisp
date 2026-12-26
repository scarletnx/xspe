;;;; main.lisp - Renesas RX GDBSim board family executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.rxgdb)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :run))

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-regs*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-regs* 0)

(define-machine-options "IMAGE: little-endian ELF32 (EM_RX) or raw ROM binary"
  (:number "--model" *opt-model* "N" "select subscribed board revision index (default 0)")
  (:number "--entry" *opt-entry* "ADDR" "override start address (decimal or #x hex)")
  (:flag "--regs" *opt-regs* "print R0..R15, PSW and PC at exit"))

(define-state :packages (:sys.rxgdb))

(defconstant +rx-slice+ 100000)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index rxgdb (wrap 8 *opt-model*))
  nil)

(defun rx-clock-usec ()
  (let ((hz (with-machine-model (rxgdb) (model-value :clock-hz))))
    (declare (type u32 hz))
    (floor (* *rx-cycles* 1000000) hz)))

(define-machine-counters :frames *rx-frames* :insns *rx-insns* :clock (rx-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (rxg-peek32 address))

(defun rxg-reset ()
  (rxg-dev-reset)
  (let ((sram-sz (with-machine-model (rxgdb) (model-value :sram-size)))
        (rom-sz (with-machine-model (rxgdb) (model-value :rom-size))))
    (declare (type u32 sram-sz rom-sz))
    (dotimes (i (ash sram-sz -3)) (mem-write 64 (+ +sram-backing+ (* i 8)) 0 :le))
    (dotimes (i (ash rom-sz -3)) (mem-write 64 (+ +rom-backing+ (* i 8)) #xFFFFFFFFFFFFFFFF :le)))
  (setq *rx-cycles* 0 *rx-insns* 0 *rx-frames* 0 *rx-stop* 0 *rx-status* 0
        *rx-entry* (with-machine-model (rxgdb) (model-value :rom-base)))
  nil)

(defun machine-boot ()
  (apply-options)
  (rxg-reset)
  (let ((r (if (= *opt-image* arg-none) fmt-ok (rxg-load-image *opt-image*))))
    (declare (type s32 r))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *rx-entry* (wrap 32 *opt-entry*)))
      (let ((sp (wrap 32 (- (with-machine-model (rxgdb) (model-value :sram-size)) #x100))))
        (declare (type u32 sp))
        (isa.rx::rxv1-start *cpu* *rx-entry* sp))
      (say 1 "rxgdb: start PC=" (hex (rx-pc *cpu*) 8) " SP=" (hex (aref (rx-r *cpu*) 0) 8)))
    r))

(defun rxg-step ()
  (let ((cpu *cpu*))
    (declare (type rx cpu))
    (icu-poll-deliver)
    (when (= (rx-stop cpu) 0)
      (isa.rx::rxv1-step cpu)
      (setq *rx-insns* (wrap 64 (+ *rx-insns* 1))))
    (setq *rx-cycles* (wrap 64 (+ *rx-cycles* 1)))
    (cmt-tick 1)
    (let ((exc (rx-exc cpu)))
      (declare (type u16 exc))
      (cond
        ((= exc +exc-brk+)
         (setq *rx-stop* 1 *rx-status* (aref (rx-r cpu) 1)))
        ((/= exc 0)
         (say 0 "rxgdb: fault exc=" (udec exc) " at pc=" (hex (rx-pc cpu) 8))
         (setq *rx-stop* 2 *rx-status* 1))
        ((= (rx-stop cpu) 3)
         (say 0 "rxgdb: refused insn at pc=" (hex (rx-pc cpu) 8))
         (setq *rx-stop* 2 *rx-status* 1))
        (t nil))))
  nil)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *rx-frames* (wrap 64 (+ *rx-frames* 1)))
  (let ((k 0))
    (declare (type u32 k))
    (loop while (and (< k +rx-slice+) (= *rx-stop* 0)) do
      (rxg-step)
      (setq k (+ k 1))))
  (cond
    ((= *rx-stop* 0) +run-go+)
    ((= *rx-stop* 1) +run-exit+)
    (t +run-fault+)))

(defun machine-exit-status () *rx-status*)

(defun machine-status ()
  (say 0 "ok frame " (udec *rx-frames*) " insns " (udec *rx-insns*)
       " pc " (hex (rx-pc *cpu*) 8) " psw " (hex (rx-psw *cpu*) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: insns " (udec *rx-insns*) " cycles " (udec *rx-cycles*)
       " tx " (udec *rx-tx-chars*) " pc " (hex (rx-pc *cpu*) 8))
  (when (= *opt-regs* 1)
    (dotimes (i 16)
      (host-write-string "r") (host-write-udec i) (host-write-string " ")
      (host-write-udec (aref (rx-r *cpu*) i)) (host-newline))
    (host-write-string "psw ") (host-write-udec (rx-psw *cpu*)) (host-newline)
    (host-write-string "pc ") (host-write-udec (rx-pc *cpu*)) (host-newline))
  nil)

(define-machine-entry)
