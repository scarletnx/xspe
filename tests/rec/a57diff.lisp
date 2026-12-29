;;;; a57diff.lisp - the a57 model's blocks (src/rec/a57.lisp) against its interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Random programs of what a block may have (data processing on general registers, whole random fields, the undefined ones
;;;; too, short branches, loads, stores, SIMD and floating point), with instructions between them that only a step runs.
;;;; The accesses go to a page of RAM, to one that is a device's for a block, and elsewhere, where they fault. Two cores start alike. One is
;;;; stepped; the other runs REC-A57-BLOCK, and a step where that is 0. After each block the first is stepped as often
;;;; as the block says, and all of both states must be the same. At EL3, EL1 and EL0, with several budgets. Then: one
;;;; virtual address in two physical pages, code that is written over, a pending interrupt, and no block with
;;;; *REC-ENABLED* 0. Lowered to C (tests/rec/tests.cmake) the blocks are the host's code.
(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +rlen+ 60)
  (defconstant +nprogs+ 24)
  (defvar *seed* 20261228)
  (defun lcg (n)
    "a deterministic pseudo-random integer below N"
    (setq *seed* (ldb (byte 64 0) (+ (* *seed* 6364136223846793005) 1442695040888963407)))
    (mod (ash *seed* -24) n))
  (defun lcg64 () (logior (ash (lcg (ash 1 32)) 32) (lcg (ash 1 32))))

  (defun random-word (insn)
    "INSN with random fields; a branch by its offset goes 1 to 4 words on"
    (apply #'isa-encode 'a64 (insn-name insn)
           (loop for (f nil w) in (insn-fields insn)
                 for n = (symbol-name f)
                 append (list (intern n :keyword)
                              (cond ((and (rec-names-npc-p insn 'a64) (member n '("IMM26" "IMM19" "IMM14") :test #'string=))
                                     (1+ (lcg 4)))
                                    (t (lcg (ash 1 w))))))))

  (defparameter *a57-entries*
    (remove-if-not (lambda (i) (member (a57-kind (insn-match i)) '(3 4))) (isa-insn-list 'a64))
    "the instructions that a block has with no plan")
  (defun branch-word-p (insn)
    "does INSN branch by an offset? One to a register's value would leave the program"
    (and (rec-names-npc-p insn 'a64)
         (some (lambda (f) (member (symbol-name (first f)) '("IMM26" "IMM19" "IMM14") :test #'string=)) (insn-fields insn))))
  (defparameter *straight* (remove-if #'a57-ends-block-p *a57-insns*))
  (defparameter *branches* (remove-if-not #'branch-word-p *a57-insns*))
  (defun one-of (list) (nth (lcg (length list)) list))
  (defun random-plain ()
    (case (lcg 7)
      (0 (random-word (one-of *branches*)))
      ;; MRS X9, NZCV; MSR NZCV, X9; NOP: a step's
      (1 (one-of '(#xD53B4209 #xD51B4209 #xD503201F)))
      (t (random-word (one-of *straight*)))))
  (defun random-access (at)
    "two words, the first the program's AT-th: ADR to the data pages, then a load or a store through that register, most
     often a short way from it; or an instruction of SIMD and floating point and any other"
    (let* ((w (random-word (one-of *a57-entries*))) (n (lcg 31))
           (off (- (+ #x3000 (* 16 (lcg 512)) (if (= (lcg 6) 0) (lcg 16) 0)) (* 4 at))))
      (if (/= (a57-kind w) 3)
          (list w (random-plain))
          (list (logior #x10000000 (ash (ldb (byte 2 0) off) 29) (ash (ldb (byte 19 2) off) 5) n)
                (dpb n (byte 5 5) (if (= (lcg 3) 0) w (logand w (lognot #x3F0000))))))))

  (defun random-program ()
    (append (loop for at below +rlen+ by 2
                  append (if (< (lcg 10) 4) (random-access at) (list (random-plain) (random-plain))))
            ;; and from the start again: B back over the +RLEN+ + 3 words before it
            `(#xD503201F #xD503201F #xD503201F ,(logior #x14000000 (ldb (byte 26 0) (- (+ +rlen+ 3))))))))

(defmacro define-programs ()
  `(progn
     (declaim (type (simple-array u32 (,(* +nprogs+ (+ +rlen+ 4)))) *words*)
              (type (simple-array u64 (,(* 33 +nprogs+))) *init*))
     (defparameter *words* (make-array ,(* +nprogs+ (+ +rlen+ 4)) :element-type 'u32
                                       :initial-contents ',(loop repeat +nprogs+ append (random-program))))
     (defparameter *init* (make-array ,(* 33 +nprogs+) :element-type 'u64
                                      :initial-contents ',(loop repeat (* 33 +nprogs+)
                                                                collect (case (lcg 4) (0 (lcg 256)) (1 (lcg (ash 1 32))) (t (lcg64))))))))
(define-programs)
(defconstant +plen+ (+ +rlen+ 4))

(declaim (type a64 *a* *b*))
(defvar *a* (isa.a64::make-a64))
(defvar *b* (isa.a64::make-a64))

;; RAM is the wide space, all of it
(defun isa.a64::a64-bus-read32 (pa ns) (declare (type u64 pa) (type (unsigned-byte 1) ns) (ignore ns)) (wmem-read 32 (logand pa #x7FFFFFFFFF) :le))
(defun isa.a64::a64-bus-fetch-direct-p (pa-page ns) (declare (type u64 pa-page) (type (unsigned-byte 1) ns) (ignore pa-page ns)) 1)
(defun isa.a64::a64-bus-data-direct-p (pa-page ns write-p)
  (declare (type u64 pa-page) (type (unsigned-byte 1) ns write-p) (ignore ns write-p))
  (if (= pa-page #x20000) 1 0))

;; the tables, a level each: virtual pages 10h (code, privileged), 12h (code, for EL0 too), 11h and 18h (the vectors of EL1
;; and of EL3), each its own physical page
(defconstant +l3+ #x82000)
(defconstant +priv+ #x707)
(defconstant +user+ #x7C7)
(defconstant +data+ #x60000000000747)
(defun w64 (pa v) (declare (type u64 pa v)) (host-wmem-write32 pa (wrap 32 v)) (host-wmem-write32 (+ pa 4) (ash v -32)) nil)
(defun map-page (page pa attr) (declare (type u64 page pa attr)) (w64 (+ +l3+ (* 8 page)) (logior pa attr)))
(defun vector-entry (pa mrs msr)
  (declare (type u64 pa) (type u32 mrs msr))
  (host-wmem-write32 pa mrs) (host-wmem-write32 (+ pa 4) #x91001129)
  (host-wmem-write32 (+ pa 8) msr) (host-wmem-write32 (+ pa 12) #xD69F03E0) nil)
(defun tables ()
  (w64 #x80000 #x81003) (w64 #x81000 #x82003)
  (map-page #x10 #x10000 +priv+) (map-page #x11 #x11000 +priv+) (map-page #x12 #x12000 +user+)
  (map-page #x18 #x18000 +priv+)
  ;; the data, 3000h behind each code page: 13h and 15h RAM, 14h and 16h a page that a block may not access
  (map-page #x13 #x20000 +data+) (map-page #x14 #x21000 +data+) (map-page #x15 #x20000 +data+) (map-page #x16 #x21000 +data+)
  ;; an exception goes on behind the instruction that raised it: MRS X9, ELR; ADD X9, X9, #4; MSR ELR, X9; ERET
  (dotimes (i 16)
    (vector-entry (+ #x11000 (* #x80 i)) #xD5384029 #xD5184029)
    (vector-entry (+ #x18000 (* #x80 i)) #xD53E4029 #xD51E4029)))

(defmacro sr (cpu name) `(aref (isa.a64::a64-sr ,cpu) ,(find-symbol (format nil "+SR-~A+" name) :isa.a64)))

(defun setup (cpu core el pc k)
  "CPU as core CORE, at reset, then at EL with the MMU on there, its pc PC and its registers program K's"
  (declare (type a64 cpu) (type u32 core el k) (type u64 pc))
  (setf (isa.a64::a64-mpidr cpu) (logior #x80000000 core) (isa.a64::a64-rvbar cpu) #x10000)
  (isa.a64::a64-reset cpu)
  (setf (sr cpu scr-el3) #x401 (sr cpu hcr-el2) (ash 1 31)
        (sr cpu vbar-el1) #x11000 (sr cpu vbar-el3) #x18000
        (sr cpu mair-el1) #xFF04 (sr cpu mair-el3) #xFF04
        (sr cpu tcr-el1) (logior 25 (ash 1 23)) (sr cpu tcr-el3) 25
        (sr cpu ttbr0-el1) #x80000 (sr cpu ttbr0-el3) #x80000
        (sr cpu sctlr-el1) #x00C50839 (sr cpu sctlr-el3) #x00C50839)
  (isa.a64::a64-tlb-flush cpu)
  (isa.a64::a64-set-pstate cpu (case el (3 #x3CD) (1 #x3C5) (t #x3C0)))
  (dotimes (i 32) (setf (aref (a64-x cpu) i) (aref *init* (+ (* 33 k) i))))
  (dotimes (i 32) (setf (aref (a64-v cpu) i) 0)) ; a reset leaves them: one difference would stay for every program after
  (dotimes (i 4) (setf (aref (isa.a64::a64-sp cpu) i) 0))
  (setf (a64-nzcv cpu) (logand (aref *init* (+ (* 33 k) 32)) 15) (a64-pc cpu) pc (a64-npc cpu) pc)
  nil)

(defun place-program (k pa)
  (declare (type u32 k) (type u64 pa))
  (dotimes (i +plen+) (host-wmem-write32 (+ pa (* 4 i)) (aref *words* (+ (* k +plen+) i))))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; the state but the machine's own numbers of the core (MPIDR, RVBAR) and the recompiler's scratch; (NAME COUNT) an array
  (defparameter *state* `((x 32) (v 32) nzcv pc npc exc excl-on excl-addr excl-size excl-lo excl-hi tpidr tpidrro fpcr fpsr
                          code-gone pstate (sp 4) (sr ,isa.a64::+a57-nsr+) irq fiq serror virq vfiq wait event warm-req
                          xec xiss xfar xfarv xel xnext refused unpriv (tlb-va 64) (tlb-pa 64) (tlb-ctx 64) claim pmcnten pmovs pmint)))

(defmacro define-state-difference ()
  `(progn
     (defun state-difference ()
       "the first part of the state that *A* and *B* do not have alike, by its place in *STATE* from 1; 0: all is"
       ,@(loop for s in *state* for at from 1
               for f = (find-symbol (format nil "A64-~A" (if (consp s) (first s) s)) :isa.a64)
               collect (if (consp s)
                           ;; a TLB entry that a flush emptied keeps its last page and context, which nothing reads
                           `(dotimes (i ,(second s))
                              (when (and (/= (aref (,f *a*) i) (aref (,f *b*) i))
                                         ,@(when (member (first s) '(tlb-pa tlb-ctx)) '((/= (aref (isa.a64::a64-tlb-va *a*) i) 0))))
                                (return-from state-difference ,at)))
                           `(when (/= (,f *a*) (,f *b*)) (return-from state-difference ,at))))
       0)
     (defmacro tlb-part-p (d)
       `(case ,d (,',(loop for s in *state* for at from 1
                           when (and (consp s) (member (first s) '(tlb-va tlb-pa tlb-ctx))) collect at) t) (t nil)))
     (defun write-part (at)
       (declare (type u32 at))
       (case at
         ,@(loop for s in *state* for at from 1
                 collect `(,at (host-write-string ,(string-downcase (symbol-name (if (consp s) (first s) s))))))
         (t (host-write-string "nothing")))
       nil)))
(define-state-difference)

(declaim (type u32 *blocks* *in-blocks* *steps* *bad*))
(defparameter *blocks* 0)
(defparameter *in-blocks* 0)
(defparameter *steps* 0)
(defparameter *bad* 0)

;; both cores have the same RAM: before *A* steps, it gets back what it was before *B* ran, and then has to be as *B* left it
(declaim (type (simple-array u64 (1024)) *data-was* *data-b*))
(defparameter *data-was* (make-array 1024 :element-type 'u64 :initial-element 0))
(defparameter *data-b* (make-array 1024 :element-type 'u64 :initial-element 0))
(defun data-word (i) (declare (type u32 i)) (wmem-read 64 (+ #x20000 (* 8 i)) :le))
(defun data-before () (dotimes (i 1024) (setf (aref *data-was* i) (data-word i))) nil)
(defun data-back ()
  (dotimes (i 1024)
    (setf (aref *data-b* i) (data-word i))
    (wmem-write 64 (+ #x20000 (* 8 i)) (aref *data-was* i) :le))
  nil)
(defun data-same-p () (dotimes (i 1024 1) (when (/= (aref *data-b* i) (data-word i)) (return 0))))

(defun lockstep (budget most)
  "both cores from the same state for MOST instructions, compared after each block and each step -> 1 when always alike"
  (declare (type u32 budget most))
  (let ((n 0))
    (declare (type u32 n))
    (loop
      (when (>= n most) (return 1))
      (let* ((pc (progn (data-before) (a64-pc *b*))) (k (rec-a57-block *b* budget)))
        (declare (type u32 k) (type u64 pc))
        (if (= k 0)
            (progn (a64-step *b*) (when (= budget 1000) (setq *steps* (+ *steps* 1))))
            (when (= budget 1000) (setq *blocks* (+ *blocks* 1) *in-blocks* (+ *in-blocks* k))))
        (data-back)
        (dotimes (i (max k 1)) (a64-step *a*))
        (when (= (data-same-p) 0)
          (setq *bad* (+ *bad* 1))
          (host-write-string "MEMORY differs after ") (host-write-dec k)
          (host-write-string " instructions from ") (host-write-hex pc 16) (host-newline)
          (return 0))
        (setq n (+ n (max k 1)))
        (let ((d (state-difference)))
          (declare (type u32 d))
          ;; LD1 to LD4 write their registers lane by lane: one that a block left to a step may have written some, and the
          ;; step writes them all again. So with V alone different, both step once and are compared then
          ;; A block that ends before an access to no plain memory has looked its page up, so the TLB has the entry before
          ;; the step that makes the access
          (when (and (or (= d 2) (tlb-part-p d)) (> k 0))
            (data-before)
            (a64-step *b*)
            (data-back)
            (a64-step *a*)
            (setq n (+ n 1) d (if (= (data-same-p) 0) 1 (state-difference))))
          (when (or (> k budget) (/= d 0))
            (setq *bad* (+ *bad* 1))
            (host-write-string "DIFFER in ") (write-part d) (host-write-string " after ") (host-write-dec k)
            (host-write-string " (first word ") (host-write-hex (wmem-read 32 pc :le) 8) (host-write-string ")")
            (host-write-string " instructions from ") (host-write-hex pc 16) (host-newline)
            (dotimes (i isa.a64::+a57-nsr+)
              (when (/= (aref (isa.a64::a64-sr *a*) i) (aref (isa.a64::a64-sr *b*) i))
                (host-write-string "  sr ") (host-write-dec i) (host-write-string ": ") (host-write-hex (aref (isa.a64::a64-sr *a*) i) 16)
                (host-write-string " ") (host-write-hex (aref (isa.a64::a64-sr *b*) i) 16) (host-newline)))
            (return 0)))))))

(defun say (what ok)
  (declare (type u32 ok))
  (host-write-string what) (host-write-string (if (= ok 1) " same" " WRONG")) (host-newline)
  (when (= ok 0) (setq *bad* (+ *bad* 1))))

(defun both (el pc k)
  "*A* and *B* alike but for the core's number, which picks its fetch cache"
  (declare (type u32 el k) (type u64 pc))
  (setup *a* 0 el pc k) (setup *b* 1 el pc k)
  (setf (sr *b* vmpidr-el2) (sr *a* vmpidr-el2))  ; at reset, MPIDR's
  nil)

(defun one-program (k)
  (declare (type u32 k))
  (dotimes (e 3)
    (let ((el (case e (0 3) (1 1) (t 0))) (same 1) (page (if (= e 2) #x12000 #x10000)))
      (declare (type u32 el same) (type u64 page))
      (rec-sys-page-gone page)
      (place-program k page)
      (dotimes (i 1024) (wmem-write 64 (+ #x20000 (* 8 i)) (aref *init* (logand i 511)) :le))
      (dotimes (r 5)
        (both el page k)
        (setq same (min same (lockstep (case r (0 1000) (1 1000) (2 1) (3 2) (t 3)) (if (< r 2) 1500 200)))))
      (host-write-string "program ") (host-write-dec k) (host-write-string " EL") (host-write-dec el)
      (say "" same))))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (tables)
  (rec-reset)
  (dotimes (k +nprogs+) (one-program k))
  ;; the programs are fixed, so these are too, on every host
  (host-write-string "with budget for all: ") (host-write-dec *in-blocks*) (host-write-string " instructions in ") (host-write-dec *blocks*)
  (host-write-string " blocks, ") (host-write-dec *steps*) (host-write-string " by steps") (host-newline)

  ;; the same virtual page, other physical pages: ADD X0, X0, #1 in one, #25 in the other
  (rec-reset)
  (dotimes (j 2)
    (dotimes (i 4) (host-wmem-write32 (+ #x13000 (* j #x1000) (* 4 i)) (if (= j 0) #x91000400 #x91006400)))
    (host-wmem-write32 (+ #x13010 (* j #x1000)) #xD503201F))
  (let ((made *rec-blocks*) (sum 0) (ran 0))
    (declare (type u32 sum ran))
    (dotimes (j 4)
      (map-page #x10 (+ #x13000 (* (logand j 1) #x1000)) +priv+)
      (setup *b* 1 1 #x10000 0)
      (setf (aref (a64-x *b*) 0) 0)
      (a64-step *b*)
      (setq ran (+ ran (rec-a57-block *b* 100)))
      (setq sum (+ sum (wrap 32 (aref (a64-x *b*) 0)))))
    (say "one address in two pages: each its own block," (if (and (= sum 208) (= ran 12) (= (- *rec-blocks* made) 2)) 1 0)))

  ;; code written over: the old block goes on until the page is told gone
  (host-wmem-write32 #x13004 #x91000800)
  (rec-sys-page-gone #x13000)
  (map-page #x10 #x13000 +priv+)
  (setup *b* 1 1 #x10000 0)
  (setf (aref (a64-x *b*) 0) 0)
  (a64-step *b*)
  (rec-a57-block *b* 100)
  (say "code written over:" (if (= (aref (a64-x *b*) 0) 5) 1 0))

  ;; links: a block goes on into the next of its page, and into none of another page at the same address, nor into old
  ;; code. B to a second block, there ADD X0, X0, #1 in one page, #25 in the other, then a NOP, which is a step's
  (dotimes (j 2)
    (let ((at (+ #x13000 (* j #x1000))))
      (host-wmem-write32 at #x91000400)
      (host-wmem-write32 (+ at 4) #x14000002)
      (host-wmem-write32 (+ at 8) #xD503201F)
      (host-wmem-write32 (+ at 12) (if (= j 0) #x91000400 #x91006400))
      (host-wmem-write32 (+ at 16) #xD503201F)
      (rec-sys-page-gone at)))
  (let ((right 1) (linked (rec-linked)))
    (declare (type u32 right) (type u64 linked))
    (dotimes (j 12)
      ;; from the ninth on the first page's second block adds 2
      (when (= j 8) (host-wmem-write32 #x1300C #x91000800) (rec-sys-page-gone #x13000))
      (map-page #x10 (+ #x13000 (* (logand j 1) #x1000)) +priv+)
      (setup *b* 1 1 #x10000 0)
      (setf (aref (a64-x *b*) 0) 0)
      (a64-step *b*)
      (dotimes (i 4) (rec-a57-block *b* 100))
      (when (or (/= (a64-pc *b*) #x10010)
                (/= (aref (a64-x *b*) 0) (cond ((= (logand j 1) 1) 26) ((< j 8) 2) (t 3))))
        (setq right 0))
      ;; second pass inside the same regime exercises the same-page link
      (setf (a64-pc *b*) #x10004 (a64-npc *b*) #x10004 (aref (a64-x *b*) 0) 0)
      (dotimes (i 4) (rec-a57-block *b* 100))
      (when (or (/= (a64-pc *b*) #x10010)
                (/= (aref (a64-x *b*) 0) (cond ((= (logand j 1) 1) 25) ((< j 8) 1) (t 2))))
        (setq right 0)))
    (say "linked blocks at one address in two pages, one written over: each its own next," right)
    (say "and links were gone on through:" (if (> (rec-linked) linked) 1 0)))

  ;; cross-page links: block at #x10004 (page #x13000) branches to #x11000 (page #x14000); chains across the 4 KiB
  ;; boundary, invalidates on rec-sys-page-gone and TLB flush/remap, and survives a TTBR0_EL1 context switch
  (host-wmem-write32 #x13000 #x91000400) ; ADD X0, X0, #1
  (host-wmem-write32 #x13004 #x91000400) ; ADD X0, X0, #1
  (host-wmem-write32 #x13008 #x140003FE) ; B #x11000 (+0xFF8)
  (host-wmem-write32 #x14000 #x91002800) ; ADD X0, X0, #10
  (host-wmem-write32 #x14004 #xD503201F) ; NOP
  (host-wmem-write32 #x15000 #x91007800) ; ADD X0, X0, #30
  (host-wmem-write32 #x15004 #xD503201F) ; NOP
  (rec-sys-page-gone #x13000) (rec-sys-page-gone #x14000) (rec-sys-page-gone #x15000)
  (map-page #x10 #x13000 +priv+)
  (map-page #x11 #x14000 +priv+)
  (setup *b* 1 1 #x10000 0)
  (setf (aref (a64-x *b*) 0) 0)
  (a64-step *b*)
  (let ((xright 1) (xlinked 0))
    (declare (type u32 xright) (type u64 xlinked))
    ;; pass 1 links #x10004 -> #x11000
    (dotimes (i 4) (rec-a57-block *b* 100))
    (when (or (/= (a64-pc *b*) #x11004) (/= (aref (a64-x *b*) 0) 12)) (setq xright 0))
    ;; pass 2 chains directly across the 4 KiB page boundary
    (setq xlinked (rec-linked))
    (setf (a64-pc *b*) #x10004 (a64-npc *b*) #x10004 (aref (a64-x *b*) 0) 0)
    (dotimes (i 4) (rec-a57-block *b* 100))
    (when (or (/= (a64-pc *b*) #x11004) (/= (aref (a64-x *b*) 0) 11) (<= (rec-linked) xlinked)) (setq xright 0))
    ;; TTBR0_EL1 switch away and back keeps the cross-page link alive
    (let ((saved-t0 (aref (a64-sr *b*) isa.a64::+sr-ttbr0-el1+)))
      (setf (aref (a64-sr *b*) isa.a64::+sr-ttbr0-el1+) (+ saved-t0 #x1000000000000))
      (a64-tlb-flush-asid *b*)
      (setf (aref (a64-sr *b*) isa.a64::+sr-ttbr0-el1+) saved-t0)
      (a64-tlb-flush-asid *b*))
    (setq xlinked (rec-linked))
    ;; DMA/data write to an uncompiled page must NOT bump *rec-sys-link-gen* or break cross-page links
    (let ((lgen0 *rec-sys-link-gen*))
      (declare (type u32 lgen0))
      (rec-sys-page-gone #x30000)
      (when (/= *rec-sys-link-gen* lgen0) (setq xright 0)))
    (setf (a64-pc *b*) #x10004 (a64-npc *b*) #x10004 (aref (a64-x *b*) 0) 0)
    (dotimes (i 4) (rec-a57-block *b* 100))
    (when (or (/= (a64-pc *b*) #x11004) (/= (aref (a64-x *b*) 0) 11) (<= (rec-linked) xlinked)) (setq xright 0))
    ;; overwriting the target page + rec-sys-page-gone invalidates the cross-page link
    (host-wmem-write32 #x14000 #x91005000) ; ADD X0, X0, #20
    (rec-sys-page-gone #x14000)
    (setf (a64-pc *b*) #x10004 (a64-npc *b*) #x10004 (aref (a64-x *b*) 0) 0)
    (dotimes (i 4) (rec-a57-block *b* 100))
    (when (or (/= (a64-pc *b*) #x11004) (/= (aref (a64-x *b*) 0) 21)) (setq xright 0))
    ;; remapping page #x11 to #x15000 + a64-tlb-flush invalidates the cross-page link
    (map-page #x11 #x15000 +priv+)
    (a64-tlb-flush *b*)
    (setf (a64-pc *b*) #x10004 (a64-npc *b*) #x10004 (aref (a64-x *b*) 0) 0)
    (dotimes (i 4) (rec-a57-block *b* 100))
    (when (or (/= (a64-pc *b*) #x11004) (/= (aref (a64-x *b*) 0) 31)) (setq xright 0))
    (say "cross-page links chain, survive TTBR0 switch, and invalidate on code/TLB change:" xright))

  ;; data abort and SP-align exception on the LAST instruction of a block (k = len):
  ;; - data abort on unmapped #x17000 goes through a64-unless-plain -> rec-sys-undo (early exit, r = 1,
  ;;   *a64-block-undone* = 1, *rec-pend-cell* = +code-full+, never chains); a64-step then takes the abort.
  ;; - SP-alignment fault on LDR X2, [SP] takes the exception directly inside a57-step-body -> rec-emit-fallback
  ;;   exits early via *rec-exit* (r = 2, PC = vector, *rec-pend-cell* = +code-full+, never chains).
  ;; Tested for both EL0->EL1 and EL1t->EL1h (same EL=1, same regime ctx).
  (map-page #x11 #x11000 +priv+)
  (map-page #x12 #x12000 +user+)
  (host-wmem-write32 #x11000 #x91019000) ; EL1t sync vector: ADD X0, X0, #100
  (host-wmem-write32 #x11004 #xD503201F) ; NOP
  (host-wmem-write32 #x11400 #x91064000) ; EL0->EL1 sync vector: ADD X0, X0, #400
  (host-wmem-write32 #x11404 #xD503201F) ; NOP
  (host-wmem-write32 #x12000 #x91000400) ; ADD X0, X0, #1
  (host-wmem-write32 #x12004 #xF9400022) ; LDR X2, [X1] (last insn before NOP: data abort)
  (host-wmem-write32 #x12008 #xD503201F) ; NOP
  (host-wmem-write32 #x12010 #x91000400) ; ADD X0, X0, #1
  (host-wmem-write32 #x12014 #xF94003E2) ; LDR X2, [SP] (last insn before NOP: SP-align fault in a57-step-body)
  (host-wmem-write32 #x12018 #xD503201F) ; NOP
  (rec-sys-page-gone #x11000) (rec-sys-page-gone #x12000)
  (let ((ok-el0 1) (ok-el1t 1) (lnk 0))
    (declare (type u32 ok-el0 ok-el1t) (type u64 lnk))
    ;; pre-compile both vector blocks at EL1
    (setup *b* 1 1 #x11400 0)
    (setf (aref (a64-x *b*) 0) 0)
    (rec-a57-block *b* 100)
    (setf (a64-pc *b*) #x11000 (a64-npc *b*) #x11000 (aref (a64-x *b*) 0) 0)
    (rec-a57-block *b* 100)
    ;; Case A1: EL0 -> EL1 data abort on last instruction (#x12004) -> undo + a64-step takes abort
    (setup *b* 1 0 #x12000 0)
    (setf (aref (a64-x *b*) 0) 0 (aref (a64-x *b*) 1) #x17000)
    (setq lnk (rec-linked))
    (let ((r (rec-a57-block *b* 100)))
      (declare (type u32 r))
      (when (or (/= r 1) (/= isa.a64::*a64-block-undone* 1) (/= (a64-pc *b*) #x12004)
                (/= (isa.a64::a64-el *b*) 0) (/= (aref (a64-x *b*) 0) 1)
                (/= (rec-linked) lnk) (/= *rec-pend-cell* +code-full+))
        (setq ok-el0 0)))
    (a64-step *b*)
    (when (or (/= (a64-pc *b*) #x11400) (/= (isa.a64::a64-el *b*) 1))
      (setq ok-el0 0))
    ;; Case A2: EL0 -> EL1 direct exception (SP-align fault) inside a57-step-body on last insn (#x12014)
    (setup *b* 1 0 #x12010 0)
    (setf (aref (a64-x *b*) 0) 0 (aref (a64-x *b*) 31) #x13004)
    (setq lnk (rec-linked))
    (let ((r (rec-a57-block *b* 100)))
      (declare (type u32 r))
      (when (or (/= r 2) (/= (a64-pc *b*) #x11400) (/= (isa.a64::a64-el *b*) 1)
                (/= (aref (a64-x *b*) 0) 1) (/= (rec-linked) lnk)
                (/= *rec-pend-cell* +code-full+))
        (setq ok-el0 0)))
    ;; next entry at the EL1 vector runs with fresh EL1 context
    (when (or (/= (rec-a57-block *b* 100) 1) (/= (aref (a64-x *b*) 0) 401))
      (setq ok-el0 0))
    ;; Case B1: EL1t -> EL1h data abort on last instruction (#x12004) -> undo + a64-step takes abort
    (setup *b* 1 1 #x12000 0)
    (isa.a64::a64-set-pstate *b* #x3C4) ; EL1t (EL=1, SP=0)
    (setf (aref (isa.a64::a64-sp *b*) 1) #x20100 (aref (a64-x *b*) 31) #x20200
          (aref (a64-x *b*) 0) 0 (aref (a64-x *b*) 1) #x17000)
    (setq lnk (rec-linked))
    (let ((r (rec-a57-block *b* 100)))
      (declare (type u32 r))
      (when (or (/= r 1) (/= isa.a64::*a64-block-undone* 1) (/= (a64-pc *b*) #x12004)
                (/= (aref (a64-x *b*) 0) 1) (/= (rec-linked) lnk)
                (/= *rec-pend-cell* +code-full+))
        (setq ok-el1t 0)))
    (a64-step *b*)
    (when (or (/= (a64-pc *b*) #x11000) (/= (isa.a64::a64-el *b*) 1)
              (/= (logand (isa.a64::a64-pstate *b*) 1) 1) (/= (aref (a64-x *b*) 31) #x20100))
      (setq ok-el1t 0))
    ;; Case B2: EL1t -> EL1h direct exception (SP-align fault) inside a57-step-body on last insn (#x12014)
    (setup *b* 1 1 #x12010 0)
    (isa.a64::a64-set-pstate *b* #x3C4) ; EL1t (EL=1, SP=0)
    (setf (aref (isa.a64::a64-sp *b*) 1) #x20100 (aref (a64-x *b*) 31) #x20204
          (aref (a64-x *b*) 0) 0)
    (setq lnk (rec-linked))
    (let ((r (rec-a57-block *b* 100)))
      (declare (type u32 r))
      (when (or (/= r 2) (/= (a64-pc *b*) #x11000) (/= (isa.a64::a64-el *b*) 1)
                (/= (logand (isa.a64::a64-pstate *b*) 1) 1)
                (/= (aref (a64-x *b*) 31) #x20100)
                (/= (aref (a64-x *b*) 0) 1) (/= (rec-linked) lnk)
                (/= *rec-pend-cell* +code-full+))
        (setq ok-el1t 0)))
    (say "last-insn data abort exits early without chaining (EL0->EL1):" ok-el0)
    (say "last-insn data abort exits early without chaining (EL1t->EL1h):" ok-el1t))
  ;; restore vector table and scratch exception fields modified on *b* alone above
  (tables)
  (rec-sys-page-gone #x11000)
  (setf (isa.a64::a64-xec *b*) (isa.a64::a64-xec *a*)
        (isa.a64::a64-xiss *b*) (isa.a64::a64-xiss *a*)
        (isa.a64::a64-xfar *b*) (isa.a64::a64-xfar *a*)
        (isa.a64::a64-xfarv *b*) (isa.a64::a64-xfarv *a*)
        (isa.a64::a64-xel *b*) (isa.a64::a64-xel *a*)
        (isa.a64::a64-xnext *b*) (isa.a64::a64-xnext *a*))

  ;; every address that a translation table of 39 bits has gets a tag, each page its own, and none beyond
  (say "tags at both ends of both halves of 39 bits, none beyond:"
       (if (and (/= (rec-sys-ctx #x1000 #x13000 0) 0) (/= (rec-sys-ctx #x7FFFFFF000 #x13000 0) 0)
                (/= (rec-sys-ctx #xFFFFFF8000000000 #x13000 0) 0) (/= (rec-sys-ctx #xFFFFFFFFFFFFF000 #x13000 0) 0)
                (= (rec-sys-ctx #x8000000000 #x13000 0) 0) (= (rec-sys-ctx #xFFFFFF7FFFFFF000 #x13000 0) 0)
                (/= (logxor #x7FFFFFF000 (rec-sys-ctx #x7FFFFFF000 #x13000 0))
                    (logxor #x7FFFFFF000 (rec-sys-ctx #x7FFFFFF000 #x14000 0))))
           1 0))
  ;; memory mapped in one piece: its pages keep their tags, but for the few that share a place in the table
  (let ((next 0))
    (declare (type u32 next))
    (dotimes (k 2)
      (setq next *rec-sys-ctx-next*)
      (dotimes (i 256) (rec-sys-ctx (+ #x7100000000 (* i #x1000)) (+ #x80000000 (* i #x1000)) 0)))
    (say "256 pages in one piece keep their tags:" (if (< (- *rec-sys-ctx-next* next) 64) 1 0)))
  ;; the block of four again, for what follows
  (dotimes (i 4) (host-wmem-write32 (+ #x13000 (* 4 i)) #x91000400))
  (host-wmem-write32 #x13010 #xD503201F)
  (rec-sys-page-gone #x13000)
  (map-page #x10 #x13000 +priv+)
  (setup *b* 1 1 #x10000 0)
  (a64-step *b*)

  ;; no block where a step takes something else
  (setf (a64-pc *b*) #x10000 (a64-npc *b*) #x10000)
  (setf (isa.a64::a64-irq *b*) 1)
  (say "an interrupt pending: no block," (if (= (rec-a57-block *b* 100) 0) 1 0))
  (setf (isa.a64::a64-irq *b*) 0 (isa.a64::a64-wait *b*) 1)
  (say "the core waits: no block," (if (= (rec-a57-block *b* 100) 0) 1 0))
  (setf (isa.a64::a64-wait *b*) 0 (a64-pc *b*) #x10002)
  (say "a pc that is not aligned: no block," (if (= (rec-a57-block *b* 100) 0) 1 0))
  (setf (a64-pc *b*) #x17000)
  (say "a page that is not mapped: no block, and no exception yet,"
       (if (and (= (rec-a57-block *b* 100) 0) (= (a64-exc *b*) 0) (= (a64-pc *b*) #x17000)) 1 0))
  (dotimes (i 4) (host-wmem-write32 (+ #x12000 (* 4 i)) #x91000400))
  (host-wmem-write32 #x12010 #xD503201F)
  (rec-sys-page-gone #x12000)
  (setf (a64-pc *b*) #x12000)
  (say "another page than the fetch cache's: looked up, its own block," (if (= (rec-a57-block *b* 100) 4) 1 0))
  (setf (a64-pc *b*) #x10000)
  (say "a block longer than the budget: no block," (if (= (rec-a57-block *b* 3) 0) 1 0))
  (setq *rec-enabled* 0)
  (say "the recompiler off: no block," (if (= (rec-a57-block *b* 100) 0) 1 0))
  (setq *rec-enabled* 1)
  (say "and on again: the block," (if (= (rec-a57-block *b* 100) 4) 1 0))
  ;; PSTATE.IL=1: illegal execution state must not enter a block
  (setf (isa.a64::a64-pstate *b*) (logior (isa.a64::a64-pstate *b*) (ash 1 20)))
  (say "PSTATE.IL set: no block," (if (= (rec-a57-block *b* 100) 0) 1 0))
  (setf (isa.a64::a64-pstate *b*) (logand (isa.a64::a64-pstate *b*) (lognot (ash 1 20))))

  ;; SIMD/FP trap under CPACR_EL1.FPEN=0 inside a block: must match a64-step exact ELR/ESR/PSTATE
  (host-wmem-write32 #x13000 #x91000400) ; ADD X0, X0, #1
  (host-wmem-write32 #x13004 #x1E604000) ; FMOV D0, D0
  (host-wmem-write32 #x13008 #xD503201F) ; NOP
  (rec-sys-page-gone #x13000)
  (map-page #x10 #x13000 +priv+)
  (both 1 #x10000 0)
  (setf (aref (isa.a64::a64-sr *a*) isa.a64::+sr-cpacr-el1+) 0
        (aref (isa.a64::a64-sr *b*) isa.a64::+sr-cpacr-el1+) 0)
  (say "SIMD/FP trap with CPACR_EL1.FPEN=0:" (lockstep 100 10))

  ;; Native 64-bit STP/LDP (pre-index, signed-offset, post-index) + plain MRS inside one block
  (host-wmem-write32 #x13000 #xA9BF7BFD) ; STP X29, X30, [SP, #-16]!
  (host-wmem-write32 #x13004 #xD53BD040) ; MRS X0, TPIDR_EL0
  (host-wmem-write32 #x13008 #xA9010BE2) ; STP X2, X2, [SP, #16]
  (host-wmem-write32 #x1300C #xA9411BE4) ; LDP X4, X6, [SP, #16]
  (host-wmem-write32 #x13010 #xA8C17BFD) ; LDP X29, X30, [SP], #16
  (host-wmem-write32 #x13014 #xD503201F) ; NOP
  (rec-sys-page-gone #x13000)
  (both 1 #x10000 0)
  (setf (aref (a64-x *a*) 31) #x13800 (aref (a64-x *b*) 31) #x13800
        (aref (a64-x *a*) 29) #x1122334455667788 (aref (a64-x *b*) 29) #x1122334455667788
        (aref (a64-x *a*) 30) #xAABBCCDDEEFF0011 (aref (a64-x *b*) 30) #xAABBCCDDEEFF0011
        (aref (a64-x *a*) 2)  #xCAFEBABE12345678 (aref (a64-x *b*) 2)  #xCAFEBABE12345678
        (isa.a64::a64-tpidr *a*) #xDEADBEEF00001234
        (isa.a64::a64-tpidr *b*) #xDEADBEEF00001234)
  (say "native 64-bit STP/LDP and MRS TPIDR_EL0:" (lockstep 100 10))

  ;; Unaligned page-crossing 0xFFC load + faulting pre-index writeback: FAR_EL1/ELR_EL1/Xn exact
  (host-wmem-write32 #x13000 #x91000400) ; ADD X0, X0, #1
  (host-wmem-write32 #x13004 #xF8404C22) ; LDR X2, [X1, #4]! (pre-index crossing 0x13FFC -> unmapped 0x14000)
  (host-wmem-write32 #x13008 #xD503201F) ; NOP
  (rec-sys-page-gone #x13000)
  (both 1 #x10000 0)
  (setf (aref (a64-x *a*) 1) #x13FF8 (aref (a64-x *b*) 1) #x13FF8)
  (say "page-crossing 0xFFC faulting pre-index load:" (lockstep 100 10))

  ;; Tight spin loop (B .) under budget and IRQ: no chaining starvation
  (host-wmem-write32 #x13000 #x14000000) ; B .
  (rec-sys-page-gone #x13000)
  (setup *b* 1 1 #x10000 0)
  (a64-step *b*)
  (let* ((r0 (rec-a57-block *b* 7))      ; first run compiles + records exit cell
         (r1 (rec-a57-block *b* 7))      ; second run fills self-link and chains to budget 7
         (r2 (progn (setf (isa.a64::a64-irq *b*) 1) (rec-a57-block *b* 7))))
    (declare (type u32 r0 r1 r2))
    (setf (isa.a64::a64-irq *b*) 0)
    (say "tight spin loop respects budget and IRQ:" (if (and (= r0 1) (= r1 7) (= r2 0)) 1 0)))

  ;; (how many is the CPU's and the search's: not in the golden. The instruction that a linked run leaves at counts as a
  ;; step's, and these programs leave after two)
  (say "most of what the blocks ran was the host's own code:" (if (> (rec-ran-native) (floor (* 3 (rec-ran)) 5)) 1 0))

  ;; Optional mmap fastmem window for A57 LLE loads (read-only plain RAM, SIGSEGV -> slow path on MMIO/unmapped,
  ;; and TLB flush invalidation). Falls back cleanly to L0 cache on hosts where host-a57-fm-init returns 0.
  (rec-a57-enable-fastmem)
  (tables)
  (host-wmem-write32 #x20000 #x11223344)
  (host-wmem-write32 #x20004 #x55667788)
  (host-wmem-write32 #x21000 #xAABBCCDD)
  (host-wmem-write32 #x21004 #xEEFF0011)
  (host-wmem-write32 #x10000 #xF9400020) ; LDR X0, [X1] (direct RAM #x13000 -> PA #x20000)
  (host-wmem-write32 #x10004 #xB9400022) ; LDR W2, [X1]
  (host-wmem-write32 #x10008 #xF9400063) ; LDR X3, [X3] (MMIO #x14000 -> PA #x21000, or unmapped #x17000)
  (host-wmem-write32 #x1000C #xD503201F) ; NOP
  (rec-sys-page-gone #x10000)
  (both 1 #x10000 0)
  (setf (aref (a64-x *a*) 1) #x13000 (aref (a64-x *b*) 1) #x13000
        (aref (a64-x *a*) 3) #x14000 (aref (a64-x *b*) 3) #x14000)
  ;; First run faults on cold RAM (#x13000 -> maps it) and MMIO (#x14000 -> slow path); second hits warm RAM
  (let ((ok1 (lockstep 100 10))
        (ok2 0) (ok3 0) (ok4 0))
    (declare (type u32 ok1 ok2 ok3 ok4))
    (setf (a64-pc *a*) #x10000 (a64-npc *a*) #x10000
          (a64-pc *b*) #x10000 (a64-npc *b*) #x10000
          (aref (a64-x *a*) 1) #x13000 (aref (a64-x *b*) 1) #x13000
          (aref (a64-x *a*) 3) #x14000 (aref (a64-x *b*) 3) #x14000)
    (setq ok2 (lockstep 100 10))
    ;; Remap VA #x13000 -> PA #x21000 and flush TLB: fastmem must unmap old PA #x20000 and read PA #x21000
    (map-page #x13 #x21000 +data+)
    (a64-tlb-flush *a*)
    (a64-tlb-flush *b*)
    (setf (a64-pc *a*) #x10000 (a64-npc *a*) #x10000
          (a64-pc *b*) #x10000 (a64-npc *b*) #x10000
          (aref (a64-x *a*) 1) #x13000 (aref (a64-x *b*) 1) #x13000
          (aref (a64-x *a*) 3) #x14000 (aref (a64-x *b*) 3) #x14000)
    (setq ok3 (lockstep 100 10))
    ;; Unmapped page fault (#x17000) through fastmem SIGSEGV -> slow path raises exact data abort
    (setf (a64-pc *a*) #x10000 (a64-npc *a*) #x10000
          (a64-pc *b*) #x10000 (a64-npc *b*) #x10000
          (aref (a64-x *a*) 1) #x13000 (aref (a64-x *b*) 1) #x13000
          (aref (a64-x *a*) 3) #x17000 (aref (a64-x *b*) 3) #x17000)
    (setq ok4 (lockstep 100 10))
    (say "mmap fastmem loads (cold, warm, remap+tlbi, unmapped fault):"
         (if (and (= ok1 1) (= ok2 1) (= ok3 1) (= ok4 1)) 1 0)))
  (if (= *bad* 0) 0 1))

#-ctil (main)
