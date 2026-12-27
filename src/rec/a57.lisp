;;;; a57.lisp - the a57 model (EL0 to EL3, the MMU, interrupts) recompiled: blocks that a machine runs between two steps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The A64 guest of a machine with its bus and devices (the Switch's lle), in place of a64.lisp, whose blocks are EL0
;;;; code in the wide space. The interpreter, A64-STEP, stays the machine's step. The machine calls
;;;;
;;;;   (a64-block cpu budget) -> the instructions run, at most BUDGET
;;;;
;;;; before a step, and steps when that is 0. A block is only run where a step would go straight to its instruction and
;;;; what follows cannot be interrupted:
;;;;
;;;;   - A64-PLAIN-P: the core does not wait, has no interrupt pending, PSTATE.IL is clear, and the pc is in the page
;;;;     that the core's L0 fetch cache holds, in RAM. So a block never translates an address, and never fetches where a
;;;;     step would fault: the first instruction of a page is always a step's. The writes that empty that cache (a TLBI,
;;;;     a translation register, a change of the memory map) end the use of its blocks too
;;;;   - every instruction of it is one of A64's data processing on general registers, or, last, a branch (B, BL,
;;;;     B.cond, CBZ, TBZ, BR, BLR, RET): REC-A57-KIND, by the encoding's top level. They touch X0-X30, SP, NZCV and the pc, so nothing
;;;;     that the machine looks at between two steps (its bus, timers, interrupts, waits) changes during a block
;;;;   - it ends in its page.
;;;;
;;;; An instruction with no plan, or that is undefined, runs in its interpreter entry; an exception it raises is taken
;;;; there as A64-STEP takes it, and the block is left.
;;;;
;;;; A block is found by its virtual pc and its physical page, and made again when that page's generation changed:
;;;; A64-CODE-CHANGED, which IC IVAU and IC IALLU(IS) call, and the machine when its memory was replaced. As on the
;;;; hardware, a program that writes code and does not invalidate the instruction cache may run the old code. Two
;;;; processes with their code at the same address have a block each. Blocks do not link: each is entered from the
;;;; machine's loop, by A64-BLOCK.
;;;; A load or a store runs in its interpreter entry, on RAM that the core's L0 pages have (src/isa/arm/a64/mmu.lisp).
;;;; Before any other access, and where SIMD and floating point trap, the block is left and a step runs the instruction:
;;;; so nothing outside the core sees when, within a block, an instruction ran. Exclusive and ordered accesses and system
;;;; instructions are always a step's. Native accesses, and the links, are not here yet.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :isa.a64 :rec)
  (unless (isa.a64::a64-has :el3)
    (error "src/rec/a57.lisp is for an A64 model with exception levels; ~(~A~) is src/rec/a64.lisp's"
           (isa-model 'isa.a64::a64)))

  ;; the encoding's top level ([SAILARM]'s decode tree, op0 = bits 28-25)
  (defun a57-kind-form (insn)
    "a form of INSN, an A64 word: 1 for data processing on general registers, 2 for a branch that stays at its
     exception level, 3 for a load, a store or a prefetch that is not exclusive or ordered, 4 for data processing of SIMD
     and floating point, 0 for any other"
    `(cond ((case (ldb (byte 4 25) ,insn) ((8 9 5 13) t) (t nil)) 1) ; 100x immediate, x101 register
           ((= (logand ,insn #x7C000000) #x14000000) 2)          ; B, BL
           ((= (logand ,insn #x7C000000) #x34000000) 2)          ; CBZ, CBNZ, TBZ, TBNZ
           ((= (logand ,insn #xFF000010) #x54000000) 2)          ; B.cond
           ((and (= (logand ,insn #xFF9FFC1F) #xD61F0000) (/= (ldb (byte 2 21) ,insn) 3)) 2) ; BR, BLR, RET
           ((case (ldb (byte 4 25) ,insn) ((4 6 12 14) t) (t nil)) (if (= (logand ,insn #x3F000000) #x08000000) 0 3))
           ((= (ldb (byte 3 25) ,insn) 7) 4)
           (t 0))))

(defmacro a57-kind (insn) (a57-kind-form insn))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *a57-insns* (remove-if-not (lambda (i) (member (a57-kind (insn-match i)) '(1 2))) (isa-insn-list 'a64))
    "the instructions of the model that a block has with a plan")

  (defun rec-a57-plans ()
    "their plans on this host, each searched, sampled and proved (from the search cache when it has them)"
    (car (isel::auto-pair-plans "a64 (a57) -> host, data processing and branches" 'a64
                                (isel::isel-host (host-layer (rec-host-key) :isel-host))
                                :names (mapcar #'insn-name *a57-insns*))))

  (defun a57-hook-p (insn) (declare (ignore insn)) nil)
  (defun a57-ends-block-p (insn) (or (rec-names-npc-p insn 'a64) (rec-always-raises-p insn))))

(declaim (type u32 *rec-a57-undone*))
(defparameter *rec-a57-undone* 0 "1: the last instruction that the block counts was not run, and a step is to run it")
(defmacro rec-a57-undo (npc pc) `(progn (setf ,npc ,pc) (setq *rec-a57-undone* 1) t))

(defmacro a57-step-body (fn)
  "Run one decoded instruction as A64-STEP does after its fetch -> true to leave the block: after an exception, which is
   taken here, after a branch that is taken, and where a step is to run this instruction (REC-A57-UNDO)"
  (multiple-value-bind (pc exc bytes) (rec-step-facts 'a64)
    (let* ((insn (find fn (isa-insn-list 'a64) :key #'insn-fn))
           (npc (rec-guest-place (getf (find-control 'a64) :npc) "npc (DEFCONTROL :npc)" 'a64))
           (kind (if insn (a57-kind (insn-match insn)) 1))
           (fp (when insn (= 1 (eval `(let ((w ,(insn-match insn))) (isa.a64::a64-fp-insn w))))))
           (body `(let ((fallthrough (wrap 64 (+ ,pc ,bytes))))
                    (setf ,npc fallthrough)
                    ,(if (= kind 3)
                         `(progn (setf (isa.a64::a64-unpriv cpu) 0)
                                 (setq isa.a64::*a64-in-block* 1) (,fn cpu insn) (setq isa.a64::*a64-in-block* 0))
                         `(,fn cpu insn))
                    (cond ,@(when (= kind 3)
                              `(((= ,exc isa.a64::+exc-step+) (setf ,exc 0 (isa.a64::a64-unpriv cpu) 0) (rec-a57-undo ,npc ,pc))))
                          ((/= ,exc 0) (isa.a64::a64-take-raised cpu insn) t)
                          ,@(when (or (null insn) (rec-names-npc-p insn 'a64))
                              `(((/= ,npc fallthrough) (setf ,pc ,npc) t)))
                          (t (setf ,pc fallthrough)
                             ;; an unprivileged one says so in the state until the next: a step takes that back
                             ,(if (= kind 3) `(/= (isa.a64::a64-unpriv cpu) 0) nil))))))
      ;; SIMD and floating point may be off: the step takes the trap
      (if fp `(if (/= (isa.a64::a64-fp-trap cpu) 0) (rec-a57-undo ,npc ,pc) ,body) body))))

;;; ---- the code a block is made of -----------------------------------------------------

(declaim (type u64 *rec-a57-page*))
(defparameter *rec-a57-page* 0 "the physical page of the block that is made")

(defun rec-fetch (addr)
  "the instruction at ADDR of the page *REC-A57-PAGE*"
  (declare (type u64 addr))
  (wmem-read 32 (logior *rec-a57-page* (logand addr #xFFC)) :le))

(defun rec-stop-p (addr)
  "does a block end before ADDR: at its page's end, or an instruction it may not have?"
  (declare (type u64 addr))
  (or (= (logand addr #xFFF) 0) (= (a57-kind (rec-fetch addr)) 0)))

(define-rec-step-entry a64 a64-step)

(define-rec-guest :a64 :isa a64 :prefix rec :decode a64-decode :fetch rec-fetch
  :plans (rec-a57-plans) :ends-block-p a57-ends-block-p :hook-p a57-hook-p :stop-p rec-stop-p
  :step a57-step-body :step-default rec-step :keyed t)

;;; ---- finding one ---------------------------------------------------------------------

(defconstant +a57-page-gens+ 65536)
(defconstant +a57-words+ 4194304)
(defmacro define-a57-tables ()
  (let ((n (ash 1 (rec-slot-bits))))
    `(progn
       (declaim (type (simple-array u64 (,n)) *rec-a57-pc* *rec-a57-pa* *rec-a57-words-at*)
                (type (simple-array u32 (,+a57-words+)) *rec-a57-words*)
                (type (simple-array u32 (,n)) *rec-a57-gen*)
                (type (simple-array u32 (,+a57-page-gens+)) *rec-a57-page-gen*)
                (type u8 *rec-enabled*))
       ;; by a block's slot: its pc, its physical page and that page's generation when it was made
       (defparameter *rec-a57-pc* (make-array ,n :element-type 'u64 :initial-element 0))
       (defparameter *rec-a57-pa* (make-array ,n :element-type 'u64 :initial-element 0))
       (defparameter *rec-a57-gen* (make-array ,n :element-type 'u32 :initial-element 0))
       (defparameter *rec-a57-page-gen* (make-array ,+a57-page-gens+ :element-type 'u32 :initial-element 0)
         "by the page's number, its low 16 bits: pages that share one are made again together")
       (defparameter *rec-a57-words-at* (make-array ,n :element-type 'u64 :initial-element 0)
         "where in *REC-A57-WORDS* the block's instructions are, counted on without wrapping")
       (defparameter *rec-a57-words* (make-array ,+a57-words+ :element-type 'u32 :initial-element 0)
         "the instructions the blocks were made of, the newest +A57-WORDS+")
       (defparameter *rec-enabled* 1 "0: the machine interprets, as without src/rec"))))
(define-a57-tables)

(declaim (type u32 *rec-a57-all-gen*))
(defparameter *rec-a57-all-gen* 0 "added to every page's: raised when all code may have changed")

(defmacro a57-page-index (pa) `(logand (ash ,pa -12) ,(- +a57-page-gens+ 1)))

(defun rec-a57-page-gone (pa)
  "the code in the 4 KiB page of physical address PA may have changed: its blocks are not used again"
  (declare (type u64 pa))
  (let ((i (a57-page-index pa)))
    (setf (aref *rec-a57-page-gen* i) (wrap 32 (+ (aref *rec-a57-page-gen* i) 1))))
  nil)

(declaim (type u64 *rec-a57-words-n* *rec-a57-kept*))
(defparameter *rec-a57-words-n* 0 "instructions put in *REC-A57-WORDS* so far")
(defparameter *rec-a57-kept* 0 "blocks whose page may have changed and whose instructions had not")

(defun rec-a57-keep-words (slot pc page)
  "note the instructions of the block in SLOT, just made"
  (declare (type u32 slot) (type u64 pc page))
  (let ((n (aref *rec-len* slot)) (from (logior (logand page #xFFFFFFFFF000) (logand pc #xFFC))))
    (declare (type u32 n) (type u64 from))
    (setf (aref *rec-a57-words-at* slot) *rec-a57-words-n*)
    (dotimes (i n)
      (setf (aref *rec-a57-words* (logand (+ *rec-a57-words-n* i) (- +a57-words+ 1)))
            (wmem-read 32 (+ from (* 4 i)) :le)))
    (setq *rec-a57-words-n* (+ *rec-a57-words-n* n)))
  nil)

(defun rec-a57-same-words-p (slot pc page)
  "1 when memory still has the instructions that the block in SLOT was made of. What follows them does not matter: a
   block goes on to it by its pc"
  (declare (type u32 slot) (type u64 pc page))
  (let ((n (aref *rec-len* slot)) (at (aref *rec-a57-words-at* slot))
        (from (logior (logand page #xFFFFFFFFF000) (logand pc #xFFC))))
    (declare (type u32 n) (type u64 at from))
    (when (or (= n 0) (> (- *rec-a57-words-n* at) +a57-words+)) (return-from rec-a57-same-words-p 0))
    (dotimes (i n)
      (when (/= (aref *rec-a57-words* (logand (+ at i) (- +a57-words+ 1))) (wmem-read 32 (+ from (* 4 i)) :le))
        (return-from rec-a57-same-words-p 0)))
    1))

(declaim (inline rec-a57-key))
(defun rec-a57-key (pc page)
  "the block table's key for virtual PC in physical PAGE: never 0 nor all ones, the table's own marks. Another pc and
   page may have the same: *REC-A57-PC* and *REC-A57-PA* tell"
  (declare (type u64 pc page))
  (let ((h (logxor pc (wrap 64 (ash (* (ash page -12) #x2127599BF4325C37) 2)))))
    (declare (type u64 h))
    (if (or (= h 0) (= h #xFFFFFFFFFFFFFFFF)) 4 h)))

(defun rec-a57-find (pc page)
  "the slot of the block at PC in PAGE, made when there is none or its page's code changed"
  (declare (type u64 pc page))
  (let* ((key (rec-a57-key pc page)) (gen (wrap 32 (+ (aref *rec-a57-page-gen* (a57-page-index page)) *rec-a57-all-gen*))) (slot (rec-slot key)))
    (declare (type u64 key) (type u32 gen slot))
    (if (and (= (host-rec-tag *rec-tag* slot) (wrap 64 (+ key 1)))
             (= (aref *rec-a57-pc* slot) pc) (= (aref *rec-a57-pa* slot) page)
             (or (= (aref *rec-a57-gen* slot) gen)
                 (when (= (rec-a57-same-words-p slot pc page) 1)
                   (setf (aref *rec-a57-gen* slot) gen)
                   (setq *rec-a57-kept* (+ *rec-a57-kept* 1))
                   t)))
        slot
        (progn
          (rec-drop key)
          (setq *rec-a57-page* (logand page #xFFFFFFFFF000))
          (let ((s (rec-lookup-as pc key)))
            (declare (type u32 s))
            (setf (aref *rec-a57-pc* s) pc (aref *rec-a57-pa* s) page (aref *rec-a57-gen* s) gen)
            (rec-a57-keep-words s pc page)
            s)))))

;;; ---- running one ---------------------------------------------------------------------

;; a block's code: uint32_t (*)(a64 *cpu, uint8_t *wmem) -> the instructions run. In a Lisp the interpreter runs them
(defhost host-code-run-wide ((entry u32) (cpu a64)) u32
  (rec-reference-run entry cpu))
(define-rec-reference-run a64 (a64-pc cpu) (rec-a57-key (a64-pc cpu) (isa.a64::a64-fetch-page cpu)) (rec-step cpu 0))

(defun rec-a57-block (cpu budget)
  "run the block at CPU's pc when a step would go straight to its first instruction and it is no longer than BUDGET
   -> the instructions run; 0: none, the machine steps"
  (declare (type a64 cpu) (type u32 budget))
  (if (or (= *rec-enabled* 0) (= (isa.a64::a64-plain-p cpu) 0))
      0
      (let ((pc (a64-pc cpu)) (page (isa.a64::a64-fetch-page cpu)))
        (declare (type u64 pc page))
        (if (= (a57-kind (wmem-read 32 (logior (logand page #xFFFFFFFFF000) (logand pc #xFFC)) :le)) 0)
            0
            (let* ((slot (rec-a57-find pc page)) (n (aref *rec-len* slot)))
              (declare (type u32 slot n))
              (if (or (= n 0) (> n budget))
                  0
                  (let ((unpriv (isa.a64::a64-unpriv cpu)))
                    (declare (type u8 unpriv))
                    (setf (isa.a64::a64-unpriv cpu) 0)
                    (let ((ran (host-code-run-wide (aref *rec-entry* slot) cpu)))
                      (declare (type u32 ran))
                      (setq ran (- ran *rec-a57-undone*) *rec-a57-undone* 0)
                      (when (= ran 0) (setf (isa.a64::a64-unpriv cpu) unpriv))
                      (rec-count-run slot ran)))))))))

;;; ---- what the model calls (src/isa/arm/a64/exec.lisp, sys.lisp) ----------------------

(defun isa.a64::a64-block (cpu budget)
  (declare (type a64 cpu) (type u32 budget))
  (rec-a57-block cpu budget))

(defun isa.a64::a64-code-changed (pa)
  (declare (type u64 pa))
  (if (= pa #xFFFFFFFFFFFFFFFF)
      (setq *rec-a57-all-gen* (wrap 32 (+ *rec-a57-all-gen* 1)))
      (rec-a57-page-gone pa))
  nil)
