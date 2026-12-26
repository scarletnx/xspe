;;;; main.lisp - Infineon TriCore TriBoard executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.tribrd)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :run))

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-regs*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-regs* 0)

(define-machine-options "IMAGE: little-endian ELF32 (EM_TRICORE) or raw PFLASH binary"
  (:number "--model" *opt-model* "N" "select subscribed board revision index (default 0)")
  (:number "--entry" *opt-entry* "ADDR" "override start address (decimal or #x hex)")
  (:flag "--regs" *opt-regs* "print D0..D15, A0..A15, PSW and PC at exit"))

(define-state :packages (:sys.tribrd))

(defconstant +tc-slice+ 100000)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index tribrd (wrap 8 *opt-model*))
  nil)

(defun tc-clock-usec ()
  (let ((hz (with-machine-model (tribrd) (model-value :clock-hz))))
    (declare (type u32 hz))
    (floor (* *tc-cycles* 1000000) hz)))

(define-machine-counters :frames *tc-frames* :insns *tc-insns* :clock (tc-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (tri-peek32 address))

(defun tri-init-csa-pool ()
  "Initialise a 64-entry linked CSA pool in CPU0 DSPR (#xD0001000..#xD0001FFF)."
  (dotimes (i 64)
    (let* ((ea (wrap 32 (+ #xD0001000 (ash i 6))))
           (next-idx (+ #x40 i 1))
           (link (if (< i 63) (logior #x000D0000 next-idx) 0)))
      (declare (type u32 ea next-idx link))
      (tribrd-map-write32 ea link)))
  nil)

(defun tri-reset ()
  (tri-dev-reset)
  (dotimes (i (ash #x1C000 -3)) (mem-write 64 (+ +dspr0-backing+ (* i 8)) 0 :le))
  (dotimes (i (ash #x6000 -3))  (mem-write 64 (+ +pspr0-backing+ (* i 8)) 0 :le))
  (tri-init-csa-pool)
  (setq *tc-cycles* 0 *tc-insns* 0 *tc-frames* 0 *tc-stop* 0 *tc-status* 0
        *tc-entry* (with-machine-model (tribrd) (model-value :default-entry)))
  nil)

(defun machine-boot ()
  (apply-options)
  (tri-reset)
  (let ((r (if (= *opt-image* arg-none) fmt-ok (tri-load-image *opt-image*))))
    (declare (type s32 r))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *tc-entry* (wrap 32 *opt-entry*)))
      (tc161-sys-start *cpu* *tc-entry* #x80000100 #x80000200 #xD0018000 #x000D0040 #x000D007E)
      (setf (aref (tricore-a *cpu*) 10) #xD0016000) ; user/initial SP in DSPR
      (say 1 "tribrd: start PC=" (hex (tricore-pc *cpu*) 8)
           " SP=" (hex (aref (tricore-a *cpu*) 10) 8)))
    r))

(defun tri-step ()
  (let ((cpu *cpu*))
    (declare (type tricore cpu))
    (tc161-step cpu)
    (setq *tc-insns* (wrap 64 (+ *tc-insns* 1))
          *tc-cycles* (wrap 64 (+ *tc-cycles* 1)))
    (stm-tick 1)
    (let ((exc (tricore-exc cpu)))
      (declare (type u8 exc))
      (cond
        ((= exc +exc-debug+)
         (setq *tc-stop* 1 *tc-status* (aref (tricore-d cpu) 2)))
        ((/= (tricore-stop cpu) 0)
         (setq *tc-stop* (tricore-stop cpu) *tc-status* 1))
        (t nil))))
  nil)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *tc-frames* (wrap 64 (+ *tc-frames* 1)))
  (let ((k 0))
    (declare (type u32 k))
    (loop while (and (< k +tc-slice+) (= *tc-stop* 0)) do
      (tri-step)
      (setq k (+ k 1))))
  (cond
    ((= *tc-stop* 0) +run-go+)
    ((= *tc-stop* 1) +run-exit+)
    (t +run-fault+)))

(defun machine-exit-status () *tc-status*)

(defun machine-status ()
  (say 0 "ok frame " (udec *tc-frames*) " insns " (udec *tc-insns*)
       " pc " (hex (tricore-pc *cpu*) 8) " psw " (hex (tricore-psw *cpu*) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: insns " (udec *tc-insns*) " cycles " (udec *tc-cycles*)
       " tx " (udec *tc-tx-chars*) " pc " (hex (tricore-pc *cpu*) 8))
  (when (= *opt-regs* 1)
    (dotimes (i 16)
      (host-write-string "d") (host-write-udec i) (host-write-string " ")
      (host-write-udec (aref (tricore-d *cpu*) i)) (host-newline))
    (dotimes (i 16)
      (host-write-string "a") (host-write-udec i) (host-write-string " ")
      (host-write-udec (aref (tricore-a *cpu*) i)) (host-newline))
    (host-write-string "psw ") (host-write-udec (tricore-psw *cpu*)) (host-newline)
    (host-write-string "pc ") (host-write-udec (tricore-pc *cpu*)) (host-newline))
  nil)

(define-machine-entry)
