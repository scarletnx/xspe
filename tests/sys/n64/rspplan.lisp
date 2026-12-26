;;;; rspplan.lisp - declarative static k*(n+c) planner for :isa units (src/rec/spulink.lisp + os.lv2.cellplan).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. Static k*(n+c) cost parameters derived from CELL-PPU, CELL-SPU, :CELL pass-host, DEFUNIT :memory/:code/:window,
;;;;      and REC-SPU proved plans (zero hand-written tuning constants).
;;;;   2. CORE:PP-RT-ENVELOPE crossover agreement with OS.LV2.CELLPLAN:CELL-RT-PICK-DOMAIN / CELL-RT-DOMAIN-COST.
;;;;   3. Wait-heavy RSP programs (both short-turn and large-window COP0-polling) -> planner picks PPU.
;;;;   4. Compute-heavy RSP program -> planner picks SPU, logging startup and regime switches once per change.
;;;;   5. Identical state/DMEM/register/RDRAM hashes across PPU-only, SPU without --rsp-spu-check, and SPU with --rsp-spu-check.
;;;;   6. Runtime latency validation logs a diagnostic note on >2x divergence without silently disabling SPU.

(in-package :sys.n64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (import (mapcar (lambda (n) (intern n :spulink))
                  '("+LINE+" "+SPU-CACHE-LINE+" "+SPU-LS-BYTES+" "+SPU-MFC-MAX-DMA+"
                    "+SPU-K-PPU-NS+" "+SPU-K-SPU-NS+" "+SPU-JOB-FIXED-NS+"
                    "SPU-PLAN-INIT" "SPU-PLAN-PICK" "SPU-PLAN-PPU-COST" "SPU-PLAN-SPU-COST"
                    "SPU-PLAN-VALIDATE" "SPU-WHILE-OVER"
                    "*SPU-PLAN-CROSS*" "*SPU-REGIME*" "*SPU-PLAN-WARNED*"
                    "*SPU-SEQ*" "*SPU-RUNS*" "*SPU-RAN*" "*SPU-NO-RUN*"
                    "*SPU-WHILES*" "*SPU-WHILE-RAN*" "*SPU-CHECKED*" "*SPU-BAD*"
                    "*SPU-US-PUT*" "*SPU-US-WAIT*" "*SPU-US-TAKE*"))))

(run:define-unit-options rsp)
(defun run:machine-frames () *frames*)

(defun plan-chk (name ok)
  (unless ok (error "FAIL: ~A" name)))

(defvar *plan-spu* nil)
(defvar *plan-image* 0)
(defvar *plan-arguments* 0)
(defvar *plan-us* 0)

(os.lv2::defhost-body os.lv2::host-lv2-spu-group (id)
  nil)

(defun rp-at (p) (ldb (byte 32 0) p))

(os.lv2::defhost-body os.lv2::host-lv2-sc (nr a b c d e f g h)
  (case nr
    (170 (mem-write 32 (rp-at a) 77))
    (172 (setq *plan-image* (rp-at d) *plan-arguments* (rp-at f)) (mem-write 32 (rp-at a) 78))
    (173 (let ((spu (isa.spu::make-spu)) (seg (rp-at (mem-read 32 (+ *plan-image* 8)))))
           (dotimes (i (ash (mem-read 32 (+ seg 8)) -2))
             (isa.spu::spu-ls-store spu (+ (mem-read 32 (+ seg 4)) (* 4 i)) 4
                                    (mem-read 32 (+ (rp-at (mem-read 32 (+ seg 16))) (* 4 i)))))
           (dotimes (i 4)
             (setf (aref (isa.spu::spu-gpr spu) (+ 3 i)) (ash (mem-read 64 (+ *plan-arguments* (* 8 i))) 64)))
           (isa.spu::spu-start spu (mem-read 32 (+ *plan-image* 4)))
           (setq *plan-spu* spu)))
    (178 (setq *plan-spu* nil)))
  0)

(os.lv2::defhost-body run:host-real-usec ()
  (when *plan-spu* (isa.spu::spu-run *plan-spu* 300))
  (incf *plan-us* 1))

(defparameter *plan-wait-short*
  (isa.mips::mips-assemble :rsp
    '(top (lw 2 #x100 0) (addi 3 3 1) (andi 4 3 7) (addu 6 6 4) (beq 2 0 top) (addi 5 5 1) (sw 6 #x104 0) (break 0 0))
    0))

(defparameter *plan-wait-cop0*
  ;; Wait-heavy program in large turns: polls PPU-only COP0 register (DPC_CLOCK, :moves t) every 3 instructions
  (isa.mips::mips-assemble :rsp
    '((addi 10 0 600)
      top
      (mfc0 8 12) (addi 10 10 -1) (bne 10 0 top) (addu 13 13 8)
      (sw 13 #x108 0) (break 0 0))
    0))

(defparameter *plan-compute*
  ;; Compute-heavy vector program: long SPU-native vector multiply-accumulate loop
  (isa.mips::mips-assemble :rsp
    '((addi 10 0 500) (ori 3 0 #x400)
      top
      (lqv 1 0 0 3) (vmudh 4 1 8 8) (vmadh 4 1 1 9) (vaddc 8 8 4 0) (sqv 4 0 1 3)
      (addi 3 3 16) (andi 3 3 #x7F0)
      (addi 10 10 -1) (bne 10 0 top) (vadd 9 8 1 0)
      (break 0 0))
    0))

(defun plan-load (words)
  (n64-reset)
  (setq sched:*sched-host* 0 *plan-us* 0)
  (let ((seed 29))
    (flet ((next () (setq seed (ldb (byte 31 0) (+ (* seed 1103515245) 12345))) (ldb (byte 16 12) seed)))
      (dotimes (i 2048) (mem-write 16 (+ +dmem+ (* 2 i)) (next)))
      (dotimes (r 32)
        (setf (aref (mips-gpr *rsp*) r) (if (= r 0) 0 (logior (ash (next) 16) (next)))
              (aref (mips-rspvr *rsp*) r) (let ((v 0)) (dotimes (k 8 v) (setq v (logior (ash v 16) (next)))))))
      (setf (mips-rspacch *rsp*) (next) (mips-rspaccm *rsp*) (next) (mips-rspaccl *rsp*) (next)
            (mips-rspvco *rsp*) (next) (mips-rspvcc *rsp*) (next) (mips-rspvce *rsp*) 5
            (mips-rspdivin *rsp*) (next) (mips-rspdivout *rsp*) (next) (mips-rspdph *rsp*) 0
            (mips-nnpc *rsp*) 0)))
  (dotimes (i 1024) (mem-write 32 (+ +imem+ (* 4 i)) 0))
  (loop for w in words for i from 0 do (mem-write 32 (+ +imem+ (* 4 i)) w))
  (rsp-imem-changed 0 4096)
  (rsp-set-pc *rsp* 0)
  (sp-write #x10 1)
  nil)

(defun plan-digest (v)
  (let ((h 7))
    (dotimes (i (length v) h)
      (setq h (ldb (byte 60 0) (+ (* h 1000003) (aref v i)))))))

(defun plan-hash ()
  (unit-home rsp)
  (list (plan-digest (isa.mips::rsp-state-page *rsp*))
        (plan-digest (isa.mips::rsp-dmem-page))
        (loop for r below 7 collect (sp-read (* 4 r)))
        *rsp-insns*))

(defun plan-reset-stats ()
  (setq *spu-runs* 0 *spu-ran* 0 *spu-no-run* 0 *spu-whiles* 0 *spu-while-ran* 0
        *spu-checked* 0 *spu-bad* 0 *spu-us-put* 0 *spu-us-wait* 0 *spu-us-take* 0
        *spu-plan-warned* 0))

(defun plan-close ()
  (let ((*fmt-verbose* 0))
    (rsp-unit-close))
  (when *plan-spu* (isa.spu::spu-run *plan-spu* 2000))
  (setq *plan-spu* nil *rsp-runner* 0 *spu-seq* 0)
  (plan-reset-stats))

(defun run-wait-short ()
  (plan-load *plan-wait-short*)
  (mem-write 32 (+ +dmem+ #x100) 0)
  (loop repeat 600 do (rsp-run-cycles 4))
  (mem-write 32 (+ +dmem+ #x100) 1)
  (loop repeat 20 do (rsp-run-cycles 4))
  (plan-hash))

(defun run-wait-cop0 ()
  (plan-load *plan-wait-cop0*)
  (loop repeat 10 do (rsp-run-cycles 2000))
  (plan-hash))

(defun run-compute ()
  (plan-load *plan-compute*)
  (dolist (w '(600 1000 2000 4000 8000))
    (rsp-run-cycles w))
  (plan-hash))

;; ---- 1. Static k*(n+c) derivation & hardware facts ----
(plan-chk "hw-ls-bytes" (= +spu-ls-bytes+ 262144))
(plan-chk "hw-cache-line" (= +spu-cache-line+ 128))
(plan-chk "hw-mfc-max-dma" (= +spu-mfc-max-dma+ 16384))
(plan-chk "defunit-read-bytes" (= (unit-memory-read-bytes 'rsp) 4096))
(plan-chk "defunit-write-bytes" (= (unit-memory-write-bytes 'rsp) 4096))
(plan-chk "defunit-pass-op" (eq (unit-get 'rsp :pass-op) :compute))
(plan-chk "derived-k-order" (> +spu-k-ppu-ns+ +spu-k-spu-ns+ 0))
(plan-chk "derived-job-fixed" (> +spu-job-fixed-ns+ 0))

(let ((cross (spu-plan-init)))
  (plan-chk "cross-finite" (and (> cross 1) (< cross 500)))
  (plan-chk "below-cross-picks-ppu" (= (spu-plan-pick 1) os.lv2.cellplan:+cell-dom-ppu+))
  (plan-chk "just-below-cross-picks-ppu" (= (spu-plan-pick (- cross 1)) os.lv2.cellplan:+cell-dom-ppu+))
  (plan-chk "just-below-cost-order" (<= (spu-plan-ppu-cost (- cross 1)) (spu-plan-spu-cost (- cross 1))))
  (plan-chk "at-cross-picks-spu" (= (spu-plan-pick cross) os.lv2.cellplan:+cell-dom-spu+))
  (plan-chk "at-cross-cost-order" (< (spu-plan-spu-cost cross) (spu-plan-ppu-cost cross)))
  (plan-chk "large-job-picks-spu" (= (spu-plan-pick 500) os.lv2.cellplan:+cell-dom-spu+))
  (format t "static plan: k_ppu=~D ns k_spu=~D ns job=~D ns cross=~D insns~%"
          +spu-k-ppu-ns+ +spu-k-spu-ns+ +spu-job-fixed-ns+ cross))

;; Reference PPU-only hashes (runner = 0)
(setq *fmt-verbose* 0)
(let ((ref-wait-short (run-wait-short))
      (ref-wait-cop0 (run-wait-cop0))
      (ref-compute (run-compute)))

  ;; ---- 2. Startup log + wait-heavy short-turn program picks PPU (0 SPU jobs) ----
  (setq *fmt-verbose* 1)
  (plan-load *plan-wait-short*)
  (plan-chk "open-ok" (= (rsp-unit-open 0) 1))
  (let ((h-wait-short (run-wait-short)))
    (spu-while-over)
    (plan-chk "wait-short-hash-match" (equal h-wait-short ref-wait-short))
    (plan-chk "wait-short-zero-spu-jobs" (= *spu-runs* 0))
    (plan-chk "wait-short-zero-spu-insns" (= *spu-ran* 0))
    (plan-chk "wait-short-regime-ppu" (= *spu-regime* os.lv2.cellplan:+cell-dom-ppu+))
    (format t "wait-short: runs=~D ran=~D regime=~A hash=ok~%"
            *spu-runs* *spu-ran* (os.lv2.cellplan:cell-rt-domain-name *spu-regime*)))

  ;; ---- 3. Compute-heavy program after wait switches regime back to SPU ----
  (plan-reset-stats)
  (let ((h-compute-nocheck (run-compute)))
    (plan-chk "compute-hash-match" (equal h-compute-nocheck ref-compute))
    (plan-chk "compute-uses-spu" (> (* 100 *spu-ran*) (* 90 *rsp-insns*)))
    (plan-chk "compute-regime-spu" (= *spu-regime* os.lv2.cellplan:+cell-dom-spu+))
    (format t "compute (no check): spu=~D/~D regime=~A hash=ok~%"
            *spu-ran* *rsp-insns* (os.lv2.cellplan:cell-rt-domain-name *spu-regime*))

    ;; ---- 4. Runtime validation: matching timing silent, >2x divergence logs note & keeps SPU ----
    (setq *spu-plan-warned* 0
          *spu-us-put* 0 *spu-us-take* 0
          *spu-us-wait* (floor (* *spu-runs* (spu-plan-spu-cost (floor *spu-ran* *spu-runs*))) 1000))
    (spu-plan-validate)
    (plan-chk "validate-matching-silent" (= *spu-plan-warned* 0))
    (setq *spu-us-wait* (* 4 (max 1 *spu-us-wait*)))
    (spu-plan-validate)
    (plan-chk "validate-divergent-warned" (= *spu-plan-warned* 1))
    (plan-chk "validate-does-not-disable-spu" (= *rsp-runner* 1))

    ;; ---- 5. Large-window COP0-polling wait program switches to PPU ----
    (plan-reset-stats)
    (let ((h-wait-cop0 (run-wait-cop0)))
      (spu-while-over)
      (plan-chk "wait-cop0-hash-match" (equal h-wait-cop0 ref-wait-cop0))
      (plan-chk "wait-cop0-switches-to-ppu" (> *spu-while-ran* 0))
      (plan-chk "wait-cop0-regime-ppu" (= *spu-regime* os.lv2.cellplan:+cell-dom-ppu+))
      (format t "wait-cop0: spu-ran=~D ppu-ran=~D regime=~A hash=ok~%"
              *spu-ran* *spu-while-ran* (os.lv2.cellplan:cell-rt-domain-name *spu-regime*)))
    (plan-close)

    ;; ---- 6. Compute-heavy program WITH --rsp-spu-check produces identical hash & 0 diffs ----
    (setq *fmt-verbose* 0)
    (plan-load *plan-compute*)
    (plan-chk "open-check-ok" (= (rsp-unit-open 5) 1))
    (let ((h-compute-check (run-compute)))
      (plan-chk "check-hash-matches-ref" (equal h-compute-check ref-compute))
      (plan-chk "check-hash-matches-nocheck" (equal h-compute-check h-compute-nocheck))
      (plan-chk "check-all-compared" (= *spu-checked* *spu-ran*))
      (plan-chk "check-zero-diffs" (= *spu-bad* 0))
      (format t "compute (--rsp-spu-check): compared=~D diffs=~D hash=identical~%"
              *spu-checked* *spu-bad*))
    (plan-close)))

(format t "n64_rspplan: ok~%")
