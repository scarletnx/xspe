;;;; a57.lisp - the a57 model (EL0 to EL3, the MMU, interrupts) recompiled on top of src/rec/sys.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The A64 guest of a system-level (LLE) machine with its bus and devices (Switch, Android arm64),
;;;; in place of a64.lisp (EL0 code in the wide space). Built on the shared page-keyed block table,
;;;; context-tag allocator, word-verification ring, and undo-to-step protocol in src/rec/sys.lisp.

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
     and floating point, 5 for plain MRS reads (TPIDR_EL0/RO/EL1, MPIDR_EL1, CURRENTEL, NZCV), 0 for any other"
    `(cond ((case (ldb (byte 4 25) ,insn) ((8 9 5 13) t) (t nil)) 1) ; 100x immediate, x101 register
           ((= (logand ,insn #x7C000000) #x14000000) 2)              ; B, BL
           ((= (logand ,insn #x7C000000) #x34000000) 2)              ; CBZ, CBNZ, TBZ, TBNZ
           ((= (logand ,insn #xFF000010) #x54000000) 2)              ; B.cond
           ((and (= (logand ,insn #xFF9FFC1F) #xD61F0000) (/= (ldb (byte 2 21) ,insn) 3)) 2) ; BR, BLR, RET
           ((case (ldb (byte 4 25) ,insn) ((4 6 12 14) t) (t nil)) (if (= (logand ,insn #x3F000000) #x08000000) 0 3))
           ((= (ldb (byte 3 25) ,insn) 7) 4)
           ((case (logand ,insn #xFFFFFFE0)
              ((#xD53BD040 #xD53BD060 #xD538D080 #xD53800A0 #xD5384240 #xD53B4200) t)
              (t nil)) 5)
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

  (defun a57-ends-block-p (insn) (rec-names-npc-p insn 'a64))
  (defun a57-hook-p (insn) (declare (ignore insn)) nil))

;;; ---- one instruction through its interpreter entry -----------------------------------

(defmacro a57-step-body (fn)
  "Run one decoded instruction as A64-STEP does after its fetch -> true to leave the block: after an exception, which is
   taken here, after a branch that is taken, and where a step is to run this instruction (REC-SYS-UNDO)"
  (multiple-value-bind (pc exc bytes) (rec-step-facts 'a64)
    (let* ((insn (find fn (isa-insn-list 'a64) :key #'insn-fn))
           (npc (rec-guest-place (getf (find-control 'a64) :npc) "npc (DEFCONTROL :npc)" 'a64))
           (kind (if insn (a57-kind (insn-match insn)) 1))
           (fp (when insn (= 1 (eval `(let ((w ,(insn-match insn))) (isa.a64::a64-fp-insn w))))))
           (body `(let ((fallthrough (wrap 64 (+ ,pc ,bytes))))
                    (setf ,npc fallthrough)
                    ,(if (= kind 3)
                         `(progn (setf (isa.a64::a64-unpriv cpu) 0)
                                 (setq isa.a64::*a64-plain* 2) (,fn cpu insn) (setq isa.a64::*a64-plain* 0))
                         `(,fn cpu insn))
                    (cond ,@(when (= kind 3)
                              `(((= ,exc isa.a64::+exc-step+)
                                 (setf ,exc 0 (isa.a64::a64-refused cpu) 0 (isa.a64::a64-unpriv cpu) 0)
                                 (rec-sys-undo ,npc ,pc))))
                          ((/= ,exc 0) (isa.a64::a64-take-raised cpu insn) t)
                          ,@(when (or (null insn) (rec-names-npc-p insn 'a64))
                              `(((/= ,npc fallthrough) (setf ,pc ,npc) t)))
                          (t (setf ,pc fallthrough)
                             ;; an unprivileged one says so in the state until the next: a step takes that back
                             ,(if (= kind 3) `(/= (isa.a64::a64-unpriv cpu) 0) nil))))))
      ;; SIMD and floating point may be off: the step takes the trap
      (if fp `(if (/= (isa.a64::a64-fp-trap cpu) 0) (rec-sys-undo ,npc ,pc) ,body) body))))

;;; ---- the code a block is made of -----------------------------------------------------

(declaim (type u64 *rec-a57-page*))
(defparameter *rec-a57-page* 0 "the physical page of the block that is made")

(defun rec-a57-word-read (base off)
  "read one 32-bit LE instruction word from physical page BASE (masking NS bit 48) at byte offset OFF"
  (declare (type u64 base off))
  (wmem-read 32 (logior (logand base #xFFFFFFFFF000) off) :le))

(defun rec-fetch (addr)
  "the instruction at ADDR of the page *REC-A57-PAGE*"
  (declare (type u64 addr))
  (wmem-read 32 (logior *rec-a57-page* (logand addr #xFFC)) :le))

(defun rec-stop-p (addr)
  "does a block end before ADDR: at its page's end, or an instruction it may not have?"
  (declare (type u64 addr))
  (or (= (logand addr #xFFF) 0) (= (a57-kind (rec-fetch addr)) 0)))

(define-rec-step-entry a64 a64-step)

;; a load or store of one general register written into the block: an unsigned offset, an unscaled one,
;; or a register as it is or shifted by the size. Other accesses run in their interpreter entry.
(defhost host-rec-a57-at ((table (simple-array u64 (1024)))) u64
  (declare (ignore table))
  0)
(defhost host-rec-a57-guard-at ((guard (simple-array u64 (4)))) u64
  (declare (ignore guard))
  0)

(defun rec-a57-mem (at i insn step-addr emit)
  "the load, store, or 64-bit LDP/STP INSN as native code, or with EMIT nil the registers it takes; nil: not one of these"
  (declare (type u64 at step-addr) (type u32 i insn))
  ;; 64-bit LDP/STP: signed-offset (#xA90/#xA94), pre-index (#xA98/#xA9C), post-index (#xA88/#xA8C)
  (let ((pop (logand insn #xFFC00000)))
    (declare (type u32 pop))
    (when (or (= pop #xA9000000) (= pop #xA9400000) (= pop #xA9800000)
              (= pop #xA9C00000) (= pop #xA8800000) (= pop #xA8C00000))
      (let* ((store (if (logbitp 22 insn) 0 1))
             (wb (cond ((or (= pop #xA9800000) (= pop #xA9C00000)) 1)
                       ((or (= pop #xA8800000) (= pop #xA8C00000)) 2)
                       (t 0)))
             (disp (wrap 32 (ash (sext 7 (ldb (byte 7 15) insn)) 3)))
             (rt2 (ldb (byte 5 10) insn)) (rn (ldb (byte 5 5) insn)) (rt1 (ldb (byte 5 0) insn)))
        (declare (type u8 store wb rt2 rn rt1) (type u32 disp))
        (when (and (rec-emit-a57-pair-p)
                   (or (= store 1) (and (/= rt1 31) (/= rt2 31) (/= rt1 rt2)))
                   (or (= wb 0) (and (/= rt1 rn) (/= rt2 rn))))
          (return-from rec-a57-mem
            (if emit
                (progn
                  (rec-emit-a57-pair at i insn step-addr store wb rn disp rt1 rt2
                                     (host-rec-a57-at (if (= store 1) isa.a64::*a64-dw-tag* isa.a64::*a64-dr-tag*))
                                     (host-rec-a57-at (if (= store 1) isa.a64::*a64-dw-pa* isa.a64::*a64-dr-pa*))
                                     (host-rec-a57-guard-at isa.a64::*a64-store-guard*))
                  t)
                (progn
                  (rec-count rn)
                  (unless (= rt1 31) (rec-count rt1))
                  (unless (= rt2 31) (rec-count rt2))
                  (rec-note-feat (if (= store 1) +rec-feat-store+ +rec-feat-load+))
                  (rec-need-temps 4)
                  t)))))))
  (let* ((size (ldb (byte 2 30) insn)) (opc (ldb (byte 2 22) insn)) (rn (ldb (byte 5 5) insn)) (rt (ldb (byte 5 0) insn))
         (store (if (= opc 0) 1 0))
         (sign (case opc (1 0) (2 (if (< size 3) 1 9)) (3 (if (< size 2) 2 9)) (t 9)))
         (disp 0) (rm 255) (shift 0) (mine 0))
    (declare (type u8 size opc rn rt store sign rm shift mine) (type u32 disp))
    (cond ((= (logand insn #x3F000000) #x39000000)
           (setq disp (ash (ldb (byte 12 10) insn) size) mine 1))
          ((= (logand insn #x3F200C00) #x38000000)
           (setq disp (wrap 32 (sext 9 (ldb (byte 9 12) insn))) mine 1))
          ((and (= (logand insn #x3F20EC00) #x38206800) (/= (ldb (byte 5 16) insn) 31))
           (setq rm (ldb (byte 5 16) insn) shift (if (logbitp 12 insn) size 0) mine 1)))
    (cond ((= mine 0) nil)
          ((= store 1)
           (cond ((not (rec-emit-a57-store-p)) nil)
                 (emit (rec-emit-a57-store at i insn step-addr (ash 8 size) rn disp rm shift rt
                                           (host-rec-a57-at isa.a64::*a64-dw-tag*) (host-rec-a57-at isa.a64::*a64-dw-pa*)
                                           (host-rec-a57-guard-at isa.a64::*a64-store-guard*))
                       t)
                 (t (rec-count rn)
                    (unless (= rm 255) (rec-count rm))
                    (unless (= rt 31) (rec-count rt))
                    (rec-note-feat +rec-feat-store+)
                    (rec-need-temps 4)
                    t)))
          ((or (= sign 9) (= rt 31) (not (rec-emit-a57-load-p))) nil)
          (emit (rec-emit-a57-load at i insn step-addr (ash 8 size) sign rn disp rm shift rt
                                   (host-rec-a57-at isa.a64::*a64-dr-tag*) (host-rec-a57-at isa.a64::*a64-dr-pa*)
                                   (host-rec-a57-guard-at isa.a64::*a64-store-guard*)
                                   isa.a64::*a57-fastmem-mid*)
                t)
          (t (rec-count rn)
             (unless (= rm 255) (rec-count rm))
             (rec-count rt)
             (rec-note-feat +rec-feat-load+)
             (rec-need-temps 4)
             t))))

(define-rec-sys-guest :a64 :isa a64 :prefix rec :decode a64-decode :fetch rec-fetch
  :plans (rec-a57-plans) :ends-block-p a57-ends-block-p :hook-p a57-hook-p :stop-p rec-stop-p
  :step a57-step-body :step-default rec-step :emit-mem rec-a57-mem
  :chain t :link-ctx isa.a64::link-ctx
  :va-bits 39 :ctx-cache 4096 :pages 65536
  :verify-words t :words-cap 4194304 :word-read rec-a57-word-read
  :before-compile (setq *rec-a57-page* (logand pa #xFFFFFFFFF000) *rec-a57-fm-pend-n* 0))

;; A57 LLE mmap fastmem window (off by default, --a57-fastmem): per-block pending (fault-off, slow-off) recovery
;; pairs committed at host-code-put offset, plus active translation-regime context tracking for the 1 TiB arena.
(declaim (type (simple-array u32 (128)) *rec-a57-fm-pf* *rec-a57-fm-ps*)
         (type u32 *rec-a57-fm-pend-n* *rec-a57-fm-rgen*)
         (type u64 *rec-a57-fm-ctx*))
(defparameter *rec-a57-fm-pf* (make-array 128 :element-type 'u32 :initial-element 0))
(defparameter *rec-a57-fm-ps* (make-array 128 :element-type 'u32 :initial-element 0))
(defparameter *rec-a57-fm-pend-n* 0)
(defparameter *rec-a57-fm-rgen* #xFFFFFFFF)
(defparameter *rec-a57-fm-ctx* 0)
(define-run-variables *rec-a57-fm-pf* *rec-a57-fm-ps* *rec-a57-fm-pend-n* *rec-a57-fm-rgen* *rec-a57-fm-ctx*)

(defun rec-a57-fm-note (fault-off slow-off)
  (declare (type u32 fault-off slow-off))
  (let ((n *rec-a57-fm-pend-n*))
    (declare (type u32 n))
    (when (< n 128)
      (setf (aref *rec-a57-fm-pf* n) fault-off
            (aref *rec-a57-fm-ps* n) slow-off
            *rec-a57-fm-pend-n* (+ n 1))))
  nil)

(defun rec-fm-reset ()
  (setq *rec-a57-fm-pend-n* 0)
  (when (/= isa.a64::*a57-fastmem-mid* 0) (host-a57-fm-rec-clear))
  nil)

(defun rec-fm-commit (at entry end-pos n)
  (declare (type u32 at entry end-pos n) (ignore entry end-pos n))
  (let ((cnt *rec-a57-fm-pend-n*))
    (declare (type u32 cnt))
    (setq *rec-a57-fm-pend-n* 0)
    (when (and (/= isa.a64::*a57-fastmem-mid* 0) (> cnt 0))
      (unless (= *rec-a57-fm-rgen* *rec-gen*)
        (host-a57-fm-rec-clear)
        (setq *rec-a57-fm-rgen* *rec-gen*))
      (dotimes (k cnt)
        (host-a57-fm-rec-add (wrap 32 (+ at (aref *rec-a57-fm-pf* k)))
                             (wrap 32 (+ at (aref *rec-a57-fm-ps* k)))))))
  nil)

(defun rec-a57-enable-fastmem ()
  "enable the read-only mmap fastmem window for A57 LLE loads (Linux x86-64; 0 if unavailable)"
  (let ((mid (host-a57-fm-init)))
    (declare (type u64 mid))
    (when (/= mid 0)
      (setq isa.a64::*a57-fastmem-mid* mid
            *rec-a57-fm-ctx* 0)
      (rec-sys-all-gone)
      (host-a57-fm-rec-clear))
    mid))

;;; ---- running one ---------------------------------------------------------------------

;; a block's code: uint32_t (*)(a64 *cpu, uint8_t *wmem) -> the instructions run, with those of the blocks it goes on into
;; within LEFT. In a Lisp the interpreter runs the first
(defhost host-code-run-chain-wide ((entry u32) (cpu a64) (left u32)) u32
  (declare (ignore left))
  (rec-reference-run entry cpu))
(define-rec-reference-run a64 (a64-pc cpu) (rec-sys-key (a64-pc cpu) (isa.a64::a64-fetch-page cpu)) (rec-step cpu 0))

;; Cross-page link-context cache: 256-entry direct-mapped cache keyed on (el, ttbr0, ttbr1, mmu-gen, link-gen, rec-gen)
;; so blocks in different 4 KiB pages of the same translation regime share one link-ctx and chain natively across
;; calls/returns/branches, surviving TTBR0_EL1 context switches while invalidating in O(1) on TLBI/control/code writes.
(declaim (type (simple-array u64 (256)) *rec-a57-rc-t0* *rec-a57-rc-t1* *rec-a57-rc-ctx*)
         (type (simple-array u64 (256)) *rec-a57-rc-meta*)
         (type (simple-array u32 (256)) *rec-a57-rc-rgen*))
(defparameter *rec-a57-rc-t0* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *rec-a57-rc-t1* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *rec-a57-rc-meta* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *rec-a57-rc-ctx* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *rec-a57-rc-rgen* (make-array 256 :element-type 'u32 :initial-element #xFFFFFFFF))
(define-run-variables *rec-a57-rc-t0* *rec-a57-rc-t1* *rec-a57-rc-meta* *rec-a57-rc-ctx* *rec-a57-rc-rgen*)

(defun rec-a57-regime-ctx (cpu pc)
  "cross-page link-ctx for CPU's current translation regime; 0 if PC is outside the 39-bit canonical VA halves"
  (declare (type a64 cpu) (type u64 pc))
  (let ((top (ash pc -39)))
    (declare (type u64 top))
    (if (and (/= top 0) (/= top #x1FFFFFF))
        0
        (let* ((slot (isa.a64::a64-core-slot cpu))
               (el (isa.a64::a64-el cpu))
               (sr (isa.a64::a64-sr cpu))
               (t0 (case el
                     (2 (aref sr isa.a64::+sr-ttbr0-el2+))
                     (3 (aref sr isa.a64::+sr-ttbr0-el3+))
                     (t (aref sr isa.a64::+sr-ttbr0-el1+))))
               (t1 (if (< el 2) (aref sr isa.a64::+sr-ttbr1-el1+) 0))
               (meta (logior (ash (wrap 64 (aref isa.a64::*a64-mmu-gen* slot)) 34)
                             (ash (wrap 64 (logand *rec-sys-link-gen* #x3FFFFFFF)) 4)
                             (ash (wrap 64 slot) 2)
                             el))
               (h (logand (ash (wrap 64 (* (logxor t0 (wrap 64 (ash t1 1)) meta) #x9E3779B97F4A7C15)) -56) 255)))
          (declare (type u32 slot el h) (type u64 t0 t1 meta))
          (if (and (= (aref *rec-a57-rc-rgen* h) *rec-gen*)
                   (= (aref *rec-a57-rc-meta* h) meta)
                   (= (aref *rec-a57-rc-t0* h) t0)
                   (= (aref *rec-a57-rc-t1* h) t1))
              (aref *rec-a57-rc-ctx* h)
              (let ((tag (rec-sys-alloc-ctx)))
                (declare (type u64 tag))
                (setf (aref *rec-a57-rc-rgen* h) *rec-gen*
                      (aref *rec-a57-rc-meta* h) meta
                      (aref *rec-a57-rc-t0* h) t0
                      (aref *rec-a57-rc-t1* h) t1
                      (aref *rec-a57-rc-ctx* h) tag)
                tag))))))

;; L1-resident 256-entry direct-mapped block cache (~7 KiB total): avoids the 36 MiB 6-array rec-sys-lookup
;; and guest instruction re-read (a57-kind) on hot block entries.
(declaim (type (simple-array u64 (256)) *rec-a57-l1-pc* *rec-a57-l1-pa*)
         (type (simple-array u32 (256)) *rec-a57-l1-slot* *rec-a57-l1-len* *rec-a57-l1-entry* *rec-a57-l1-gen*)
         (type u32 *rec-a57-l1-rgen*)
         (type u64 *rec-a57-l1-miss*))
(defparameter *rec-a57-l1-pc* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *rec-a57-l1-pa* (make-array 256 :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
(defparameter *rec-a57-l1-slot* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *rec-a57-l1-len* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *rec-a57-l1-entry* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *rec-a57-l1-gen* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *rec-a57-l1-rgen* #xFFFFFFFF)
(defparameter *rec-a57-l1-miss* #xFFFFFFFFFFFFFFFF)
(define-run-variables *rec-a57-l1-pc* *rec-a57-l1-pa* *rec-a57-l1-slot*
                      *rec-a57-l1-len* *rec-a57-l1-entry* *rec-a57-l1-gen* *rec-a57-l1-rgen* *rec-a57-l1-miss*)

(defun rec-a57-l1-clear ()
  (dotimes (k 256) (setf (aref *rec-a57-l1-pa* k) #xFFFFFFFFFFFFFFFF))
  (setq *rec-a57-l1-rgen* *rec-gen* *rec-a57-l1-miss* *rec-sys-pa-miss*)
  nil)

(defun rec-a57-block (cpu budget)
  "run the block at CPU's pc, when a step would go straight to its first instruction and it is no longer than BUDGET, and
   those that its exit is linked to -> the instructions run; 0: none, the machine steps"
  (declare (type a64 cpu) (type u32 budget))
  (setq isa.a64::*a64-block-undone* 0)
  (if (or (= *rec-enabled* 0)
          (and (= (isa.a64::a64-plain-p cpu) 0) (= (isa.a64::a64-fetch-ready cpu) 0)))
      0
      (let* ((pc (a64-pc cpu))
             (page (isa.a64::a64-fetch-page cpu))
             (pgen (rec-sys-page-gen page))
             (idx (logand (logxor (ash pc -2) (ash pc -10)) 255))
             (ctx (rec-a57-regime-ctx cpu pc))
             (slot 0) (n 0) (entry 0))
        (declare (type u64 pc page ctx) (type u32 pgen idx slot n entry))
        (if (and (= *rec-a57-l1-rgen* *rec-gen*)
                 (= *rec-a57-l1-miss* *rec-sys-pa-miss*)
                 (= (aref *rec-a57-l1-pc* idx) pc)
                 (= (aref *rec-a57-l1-pa* idx) page)
                 (= (aref *rec-a57-l1-gen* idx) pgen))
            (setq slot (aref *rec-a57-l1-slot* idx)
                  n (aref *rec-a57-l1-len* idx)
                  entry (aref *rec-a57-l1-entry* idx))
            (progn
              (when (= (a57-kind (rec-a57-word-read page (logand pc #xFFC))) 0)
                (return-from rec-a57-block 0))
              (setq slot (rec-sys-lookup pc page)
                    n (aref *rec-len* slot)
                    entry (aref *rec-entry* slot))
              (when (> n 0)
                (unless (and (= *rec-a57-l1-rgen* *rec-gen*)
                             (= *rec-a57-l1-miss* *rec-sys-pa-miss*))
                  (rec-a57-l1-clear))
                (setf (aref *rec-a57-l1-pc* idx) pc
                      (aref *rec-a57-l1-pa* idx) page
                      (aref *rec-a57-l1-gen* idx) pgen
                      (aref *rec-a57-l1-slot* idx) slot
                      (aref *rec-a57-l1-len* idx) n
                      (aref *rec-a57-l1-entry* idx) entry))))
        (if (or (= n 0) (> n budget))
            (progn (rec-link-forget) 0)
            (let ((unpriv (isa.a64::a64-unpriv cpu)))
              (declare (type u8 unpriv))
              (if (= ctx 0) (rec-link-forget) (rec-link-after (logxor pc ctx) slot n))
              (when (and (/= isa.a64::*a57-fastmem-mid* 0) (or (= ctx 0) (/= ctx *rec-a57-fm-ctx*)))
                (host-a57-fm-flush)
                (setq *rec-a57-fm-ctx* ctx))
              (setf (isa.a64::a64-unpriv cpu) 0 (isa.a64::a64-link-ctx cpu) ctx
                    (aref isa.a64::*a64-store-guard* 0)
                    (logior isa.a64::*a64-excl-mask* isa.a64::*a64-watch-va* isa.a64::*a64-watch-pa*)
                    (aref isa.a64::*a64-store-guard* 1) (ash (isa.a64::a64-core-slot cpu) 6)
                    (aref isa.a64::*a64-store-guard* 2) (logior (ash (isa.a64::a64-el cpu) 2) 1))
              ;; with no tag nothing links: the block alone
              (let* ((ran (host-code-run-chain-wide entry cpu (if (= ctx 0) n budget)))
                     (u (rec-sys-take-undone)))
                (declare (type u32 ran) (type u8 u))
                (rec-count-chain n ran (logxor (a64-pc cpu) ctx))
                (when (= ctx 0) (rec-link-forget))
                (setq isa.a64::*a64-block-undone* u
                      ran (- ran u))
                (when (= ran 0) (setf (isa.a64::a64-unpriv cpu) unpriv))
                ran))))))

;;; ---- what the model calls (src/isa/arm/a64/exec.lisp, sys.lisp) ----------------------

(defun isa.a64::a64-block (cpu budget)
  (declare (type a64 cpu) (type u32 budget))
  (rec-a57-block cpu budget))

(defun isa.a64::a57-fm-map-hook (cpu va-page pa-page)
  (declare (type a64 cpu) (type u64 va-page pa-page))
  (let ((ctx (rec-a57-regime-ctx cpu va-page)))
    (declare (type u64 ctx))
    (when (/= ctx 0)
      (unless (= ctx *rec-a57-fm-ctx*)
        (host-a57-fm-flush)
        (setq *rec-a57-fm-ctx* ctx))
      (host-a57-fm-map va-page pa-page)))
  nil)

(defun isa.a64::a57-fm-flush-hook ()
  (host-a57-fm-flush)
  (setq *rec-a57-fm-ctx* 0)
  nil)

(defun isa.a64::a64-code-changed (pa)
  (declare (type u64 pa))
  (if (= pa #xFFFFFFFFFFFFFFFF)
      (rec-sys-all-gone)
      (rec-sys-page-gone pa))
  nil)
