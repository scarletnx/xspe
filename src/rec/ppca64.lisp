;;;; ppca64.lisp - PowerPC on A64: the emitters, state, step entry and run loops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The glue of the PowerPC guest (src/isa/ppc) on the A64 host (the PS3 on Android), with its register map
;;;; (ppca64m.lisp): ppcx86.lisp's, but the plans (src/isel/ppca64.lisp, PPU-A64-TILINGS) and the blocks, which do
;;;; not link yet: each returns to the run loop (rec-run-one runs one block with host-code-run), so no chain
;;;; record and no cells. An instruction with no plan (the FPU, VMX, the carries, the record forms for now) runs
;;;; in the interpreter, called from the block (emita64.lisp, rec-emit-fallback).
;;;;
;;;; (rec-run cpu stop max) is a drop-in for (ppu-run cpu stop max) (src/isa/ppc/exec.lisp), with the same
;;;; contract: run until pc = STOP, an exception is pending, or MAX instructions ran; -> the number run.

(in-package :rec)

;; the guest's names (its state, decoder and interpreter) in REC
(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :isa.ppc :rec))

;;; ---- the emitters, from (ppu-a64-tilings) ------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ppu-hook-p (insn)
    "does INSN call the HLE's hooks (sc, an HLE thunk)? Those come only first
     in a block: a run loop that dispatches them itself (the loader's) then
     sees each one before it runs a block"
    (let ((hooks (list (find-symbol "LV2-SYSCALL" :isa.ppc) (find-symbol "HLE-TRAP" :isa.ppc))))
      (some (lambda (w)
              (let ((k (car w)))
                (and (consp k) (eq (car k) :effect) (member (second k) hooks))))
            (ppu-writes insn))))

  (defun ppu-ends-block-p (insn)
    "does INSN (may) change the flow of control: write npc, or call the HLE?
     Ending blocks there only avoids translating dead code: any instruction
     that branches leaves the block at run time"
    (or (ppu-hook-p insn)
        (some (lambda (w)
                (let ((k (car w)))
                  (and (consp k) (eq (car k) :place) (consp (second k)) (eq (car (second k)) 'ppu-npc))))
              (ppu-writes insn)))))

(defmacro ppu-step-body (fn)
  "one PPU instruction (its function FN) as ppu-step runs it, the decoding
   done: true when the block must be left (an exception, or the instruction
   went elsewhere than the next one; on the GameCube, an instruction that
   does more than load, or one after which the loop would act)"
  `(with-isa (ppu)
     (let ((pc (ppu-pc cpu)))
       (gc-step-before cpu)
       (step-begin)
       (,fn cpu insn)
       (when (= (ppu-exc cpu) 0)
         (step-end))
       (or (/= (ppu-exc cpu) 0) (/= (ppu-pc cpu) (wrap 64 (+ pc 4))) (gc-step-leave-p cpu ,fn)))))

;;; ---- the state and the step entry ----------------------------------------------------

(defun rec-fetch (addr)
  "the instruction word at ADDR: guest memory's, or on the GameCube its bus's (CODE-READ)"
  (declare (type u64 addr))
  (rec-code-read addr))

;; the interpreter for one instruction, called from recompiled code: one
;; step at (ppu-pc cpu); true when the block must be left (an exception,
;; or the instruction went elsewhere than the next one). INSN is the word
;; at pc, decoded already.
(define-entry rec-step "rec_step" (cpu insn)
  (declare (type ppu cpu) (type u32 insn) (ignore insn))
  (let ((pc (ppu-pc cpu)))
    (ppu-step cpu)
    (or (/= (ppu-exc cpu) 0) (/= (ppu-pc cpu) (wrap 64 (+ pc 4))))))

;; The PPU as a guest of the recompiler (guest.lisp): its emitters from
;; (ppu-a64-tilings), its block ends and hooks, an interpreter entry per
;; instruction (ppu-step with the decoding done at translation time: a
;; block's call to one is a direct call that the host predicts, where
;; rec-step's decoding switch was an indirect jump it mostly did not), its
;; translator and lookup. The prefix rec keeps the names the tests and the
;; machine use (rec-native, rec-translate, rec_step_<index>); on the GameCube
;; unlinked, ending before code no block may hold (ppc.lisp, REC-PPU-GUEST).
(rec-ppu-guest (ppu-a64-tilings) :chain nil)


;; a block of PPU code: uint32_t (*)(ppu *cpu, uint8_t *mem) -> the
;; instructions run. A Lisp runs no machine code: the reference interprets
;; the guest instructions the block was made from, with the block's exit
;; rules (rec-reference-run), which is what the code must do; so ECL and
;; ctil --eval agree with the compiled program, whose blocks are real A64.
(defhost host-code-run ((entry u32) (cpu ppu)) u32
  (rec-reference-run entry cpu))

;;; ---- run loops ------------------------------------------------------------------------

(defun rec-run-one (cpu stop max)
  "run the block at pc when it fits in MAX and STOP is not within it; else interpret its instructions up to
   them instead -> the instructions run. Native ones are counted from the block's mask (an instruction the
   block runs natively has its bit), as the links' chain record counts them on x86-64"
  (declare (type ppu cpu) (type u64 stop) (type u32 max))
  (let* ((pc (ppu-pc cpu)) (slot (rec-lookup pc)) (len (aref *rec-len* slot)))
    (if (and (<= len max) (not (and (> stop pc) (< stop (+ pc (* 4 len))))))
        (let* ((n (host-code-run (aref *rec-entry* slot) cpu))
               (mask (aref *rec-mask* slot)))
          (host-rec-count-add +rec-count-entered+ 1)
          (host-rec-count-add +rec-count-ran+ n)
          (host-rec-count-add +rec-count-ran-native+ (logcount (if (>= n 64) mask (logand mask (- (ash 1 n) 1)))))
          n)
        ;; the block at each next address reaches at least as far as this
        ;; one, so it would not fit either: stepping here rather than through
        ;; the run loop translates none of them
        (let ((n 0))
          (declare (type u32 n))
          (loop
            (ppu-step cpu)
            (setq n (+ n 1))
            (when (or (>= n max) (>= n len) (= (ppu-pc cpu) stop) (/= (ppu-exc cpu) 0)
                      (/= (ppu-pc cpu) (wrap 64 (+ pc (* 4 n)))))
              (return n)))))))

(defun rec-run (cpu stop max)
  "ppu-run's contract, with recompiled blocks"
  (declare (type ppu cpu) (type u64 stop) (type u32 max))
  (let ((n 0))
    (declare (type u32 n))
    (loop
      (when (or (= (ppu-pc cpu) stop) (/= (ppu-exc cpu) 0) (>= n max)) (return n))
      (setq n (+ n (rec-run-one cpu stop (- max n)))))))

;; the reference of host-code-run (hosts.lisp): what the block's code does,
;; by the interpreter, for a Lisp that cannot run machine code
(defun rec-reference-run (entry cpu)
  (let* ((slot (rec-slot (ppu-pc cpu))) (len (aref *rec-len* slot)) (n 0))
    (unless (= (aref *rec-entry* slot) entry)
      (error "no block at ~X has entry ~D" (ppu-pc cpu) entry))
    (loop
      (when (>= n len) (return n))
      (setq n (+ n 1))
      (when (rec-step cpu 0) (return n)))))

;;; ---- the HLE scheduler's step ---------------------------------------------------------

(declaim (type u8 *rec-enabled*))
(defparameter *rec-enabled* 1 "0: the scheduler interprets, as without src/rec")

;; when the HLE is part of the build, its scheduler's step (sched-step, in
;; src/sys/ps3/lv2/sched.lisp: the ordinary instructions at pc) runs a block
(defmacro define-sched-step ()
  (let ((name (and (find-package :sys.ps3.lv2) (find-symbol "SCHED-STEP" :sys.ps3.lv2)))
        (insn (and (find-package :sys.ps3.lv2) (find-symbol "*SCHED-INSN*" :sys.ps3.lv2))))
    (when name
      `(defun ,name (cpu max)
         (declare (type ppu cpu) (type u64 max))
         (if (= *rec-enabled* 0)
             (progn (ppu-step cpu) 1)
             (let ((n (rec-run-one cpu #xFFFFFFFFFFFFFFFF (min max #xFFFFFFFF))))
               ;; a fault's report names the instruction that faulted (pc stays on it), not the
               ;; first of the block or chain the slice took the word of
               ,@(when insn `((unless (= (ppu-exc cpu) 0) (setq ,insn (rec-fetch (ppu-pc cpu))))))
               n))))))

(define-sched-step)

;;; ---- the GameCube ---------------------------------------------------------------------------
;;; Its runner, CPU-BLOCK, is ppc.lisp's, as on IA-32.

(define-gc-block)
