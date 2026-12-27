;;;; a57.lisp - the a57 model (EL0 to EL3, the MMU, interrupts) recompiled: blocks that a machine runs between two steps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The A64 guest of a machine with its bus and devices (the Switch's lle), in place of a64.lisp, whose blocks are EL0
;;;; code in the wide space. The interpreter, A64-STEP, stays the machine's step. The machine calls
;;;;
;;;;   (rec-a57-block cpu budget) -> the instructions run, at most BUDGET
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
;;;; REC-A57-PAGE-GONE, which the machine calls when code may have been written over. Two processes with their code at
;;;; the same address have a block each. Blocks do not link: each is entered from the machine's loop.
;;;; Loads and stores, and the links, are not here yet.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :isa.a64 :rec)
  (unless (isa.a64::a64-has :el3)
    (error "src/rec/a57.lisp is for an A64 model with exception levels; ~(~A~) is src/rec/a64.lisp's"
           (isa-model 'isa.a64::a64)))

  ;; the encoding's top level ([SAILARM]'s decode tree, op0 = bits 28-25)
  (defun a57-kind-form (insn)
    "a form of INSN, an A64 word: 1 for data processing on general registers, 2 for a branch that stays at its
     exception level, 0 for any other"
    `(cond ((case (ldb (byte 4 25) ,insn) ((8 9 5 13) t) (t nil)) 1) ; 100x immediate, x101 register
           ((= (logand ,insn #x7C000000) #x14000000) 2)          ; B, BL
           ((= (logand ,insn #x7C000000) #x34000000) 2)          ; CBZ, CBNZ, TBZ, TBNZ
           ((= (logand ,insn #xFF000010) #x54000000) 2)          ; B.cond
           ((and (= (logand ,insn #xFF9FFC1F) #xD61F0000) (/= (ldb (byte 2 21) ,insn) 3)) 2) ; BR, BLR, RET
           (t 0))))

(defmacro a57-kind (insn) (a57-kind-form insn))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *a57-insns* (remove-if (lambda (i) (= (a57-kind (insn-match i)) 0)) (isa-insn-list 'a64))
    "the instructions of the model that a block may have")

  (defun rec-a57-plans ()
    "their plans on this host, each searched, sampled and proved (from the search cache when it has them)"
    (car (isel::auto-pair-plans "a64 (a57) -> host, data processing and branches" 'a64
                                (isel::isel-host (host-layer (rec-host-key) :isel-host))
                                :names (mapcar #'insn-name *a57-insns*))))

  (defun a57-hook-p (insn) (declare (ignore insn)) nil)
  (defun a57-ends-block-p (insn) (or (rec-names-npc-p insn 'a64) (rec-always-raises-p insn))))

(defmacro a57-step-body (fn)
  "Run one decoded instruction as A64-STEP does after its fetch -> true to leave the block: after an exception, which is
   taken here, and after a branch that is taken"
  (multiple-value-bind (pc exc bytes) (rec-step-facts 'a64)
    (let* ((insn (find fn (isa-insn-list 'a64) :key #'insn-fn))
           (npc (rec-guest-place (getf (find-control 'a64) :npc) "npc (DEFCONTROL :npc)" 'a64)))
      `(let ((fallthrough (wrap 64 (+ ,pc ,bytes))))
         (setf ,npc fallthrough)
         (,fn cpu insn)
         (cond ((/= ,exc 0) (isa.a64::a64-take-raised cpu insn) t)
               ,@(when (or (null insn) (rec-names-npc-p insn 'a64))
                   `(((/= ,npc fallthrough) (setf ,pc ,npc) t)))
               (t (setf ,pc fallthrough) nil))))))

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
(defmacro define-a57-tables ()
  (let ((n (ash 1 (rec-slot-bits))))
    `(progn
       (declaim (type (simple-array u64 (,n)) *rec-a57-pc* *rec-a57-pa*)
                (type (simple-array u32 (,n)) *rec-a57-gen*)
                (type (simple-array u32 (,+a57-page-gens+)) *rec-a57-page-gen*)
                (type u8 *rec-enabled*))
       ;; by a block's slot: its pc, its physical page and that page's generation when it was made
       (defparameter *rec-a57-pc* (make-array ,n :element-type 'u64 :initial-element 0))
       (defparameter *rec-a57-pa* (make-array ,n :element-type 'u64 :initial-element 0))
       (defparameter *rec-a57-gen* (make-array ,n :element-type 'u32 :initial-element 0))
       (defparameter *rec-a57-page-gen* (make-array ,+a57-page-gens+ :element-type 'u32 :initial-element 0)
         "by the page's number, its low 16 bits: pages that share one are made again together")
       (defparameter *rec-enabled* 1 "0: the machine interprets, as without src/rec"))))
(define-a57-tables)

(defmacro a57-page-index (pa) `(logand (ash ,pa -12) ,(- +a57-page-gens+ 1)))

(defun rec-a57-page-gone (pa)
  "the code in the 4 KiB page of physical address PA may have changed: its blocks are not used again"
  (declare (type u64 pa))
  (let ((i (a57-page-index pa)))
    (setf (aref *rec-a57-page-gen* i) (wrap 32 (+ (aref *rec-a57-page-gen* i) 1))))
  nil)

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
  (let* ((key (rec-a57-key pc page)) (gen (aref *rec-a57-page-gen* (a57-page-index page))) (slot (rec-slot key)))
    (declare (type u64 key) (type u32 gen slot))
    (if (and (= (host-rec-tag *rec-tag* slot) (wrap 64 (+ key 1)))
             (= (aref *rec-a57-pc* slot) pc) (= (aref *rec-a57-pa* slot) page) (= (aref *rec-a57-gen* slot) gen))
        slot
        (progn
          (rec-drop key)
          (setq *rec-a57-page* (logand page #xFFFFFFFFF000))
          (let ((s (rec-lookup-as pc key)))
            (declare (type u32 s))
            (setf (aref *rec-a57-pc* s) pc (aref *rec-a57-pa* s) page (aref *rec-a57-gen* s) gen)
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
                  (progn
                    (setf (isa.a64::a64-unpriv cpu) 0)
                    (rec-count-run slot (host-code-run-wide (aref *rec-entry* slot) cpu)))))))))
