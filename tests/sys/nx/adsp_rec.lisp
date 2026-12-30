;;;; adsp_rec.lisp - the Switch's audio DSP: its blocks as machine code against the interpreter, to the instruction.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ADSP's recompiler is a kit's second one (src/rec/nxadsp.lisp), beside the main cores', and both are here. Each
;;;; program is random A32 and Thumb-2 in three virtual pages that are not contiguous in memory, in a loop. Its
;;;; instructions are of a pool: random words of every instruction with a plan and of the loads and stores, those that
;;;; the interpreter itself runs with no exception and that leave the pc and the registers the loop needs alone. Between
;;;; them is what a system does besides: SVC, CPS and MSR of the interrupt mask, WFI, accesses of the timers, a store
;;;; over an instruction, a page moved by its table's entry, a function in it; now and then the SMMU has all of the ADSP's
;;;; memory elsewhere. The timers interrupt it. A program runs in turns of random length (ADSP-RUN), once with the
;;;; recompiler off and once on: after each turn the two must have the same registers, banks, CP15, timers, count of
;;;; instructions and memory. The instructions that the interpreter ran for the recompiler are counted: most must be
;;;; native.

(in-package :sys.nx.adsp)

(defconstant +f+ #x80100000 "the DRAM the test has, its first page a table")
(defconstant +programs+ 24)
(defconstant +turns+ 80)
(defconstant +values+ 24)
(defconstant +hashed+ #x40000 "the bytes from +F+ that a turn's memory is compared by")
(defconstant +irqs+ #x2AEAC "the handler's count of the interrupts, in the page of its stack")
(defconstant +each+ 6 "the words of one instruction in a pool")

(declaim (type u64 *seed*) (type u32 *at* *slot-a* *rec-steps* *interrupts* *ram*)
         (type (simple-array u64 (1920)) *left*))
(defparameter *seed* 1)
(defparameter *at* 0 "the virtual address the next instruction goes to")
(defparameter *slot-a* 0)
(defparameter *ram* +f+ "where the SMMU has what the ADSP finds at +F+: there, or 4 MiB above")
(defparameter *rec-steps* 0 "the instructions of the runs with blocks that ADSP-RUN stepped")
(defparameter *interrupts* 0)
(defparameter *left* (make-array 1920 :element-type 'u64 :initial-element 0)
  "what the interpreter left after each turn")

;; the machine's bus is the BPMP's file's (sys/nx/bpmp), which asks who the master is
(defun arm-bus-read8 (a) (declare (type u32 a)) (adsp-read-any a 1))
(defun arm-bus-read16 (a) (declare (type u32 a)) (adsp-read-any a 2))
(defun arm-bus-read32 (a) (declare (type u32 a)) (adsp-read-any a 4))
(defun arm-bus-read64 (a)
  (declare (type u32 a))
  (logior (adsp-read-any a 4) (ash (adsp-read-any (wrap 32 (+ a 4)) 4) 32)))
(defun arm-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (adsp-write-any a 1 v) nil)
(defun arm-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (adsp-write-any a 2 v) nil)
(defun arm-bus-write32 (a v) (declare (type u32 a v)) (adsp-write-any a 4 v) nil)
(defun arm-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (adsp-write-any a 4 (ldb (byte 32 0) v))
  (adsp-write-any (wrap 32 (+ a 4)) 4 (ldb (byte 32 32) v))
  nil)

(defun rnd (n)
  (declare (type u32 n))
  (let ((s *seed*))
    (declare (type u64 s))
    (setq s (logxor s (wrap 64 (ash s 13))))
    (setq s (logxor s (ash s -7)))
    (setq s (logxor s (wrap 64 (ash s 17))))
    (setq *seed* s)
    (wrap 32 (mod (ash s -11) n))))

;;; ---- the pools ----------------------------------------------------------------------------------------------------
;;; r0 to r7 are the programs', r8 the data, r9 the private region, r10 where slot A is seen as data, r11 the loop's
;;; count, r12 the word for the slot

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *pool-seed* 12345)
  (defun pool-random (n)
    (setq *pool-seed* (mod (+ (* *pool-seed* 1103515245) 12345) 4294967296))
    (mod (ash *pool-seed* -12) n))
  (defun access-insns (isa)
    (loop for i in (isa-insn-list isa)
          for n = (symbol-name (insn-name i))
          when (member (subseq n 0 (position #\- n))
                       '("LDR" "LDRB" "LDRH" "LDRD" "LDRSB" "LDRSH" "LDM" "STR" "STRB" "STRH" "STRD" "STM")
                       :test #'string=)
            collect (insn-name i)))
  (defun pool-word (insn access)
    "a word of INSN: registers of r0 to r7, an access's base r8 with an index or an offset that is small"
    (apply #'isa-encode (insn-isa insn) (insn-name insn)
           (loop for f in (insn-fields insn)
                 for k = (intern (symbol-name (first f)) :keyword)
                 append (list k (case k
                                  (:cond (if (= (pool-random 3) 0) (pool-random 14) 14))
                                  (:rn (if access 8 (pool-random 8)))
                                  ((:rd :rm :rs :ra :rt :rt2 :rdlo :rdhi) (pool-random 8))
                                  ((:regs :list :reglist) (+ 1 (pool-random 255)))
                                  (t (pool-random (ash 1 (min 24 (third f)))))))))))

(defmacro define-pool (name isa)
  (let ((words (append (loop for n in (isel::adsp-insns isa)
                             append (loop repeat +each+ collect (pool-word (find-insn isa n) nil)))
                       (loop for n in (access-insns isa)
                             append (loop repeat +each+ collect (pool-word (find-insn isa n) t))))))
    `(progn
       (declaim (type (simple-array u32 (,(length words))) ,name))
       (defparameter ,name (make-array ,(length words) :element-type 'u32 :initial-contents ',words)))))
(define-pool *pool-a32* isa.a32::a32)
(define-pool *pool-t32* isa.a32::t32)
(define-pool *pool-t16* isa.a32::t16)

;;; ---- the program --------------------------------------------------------------------------------------------------

(defun put (offset w)
  (declare (type u32 offset w))
  (soc-write32 (+ +f+ offset) w #xFFFFFFFF)
  nil)

(defun code-pa (va)
  "the code's three pages, 8000h to AFFFh"
  (declare (type u32 va))
  (+ *ram* (case (ash va -12) (8 #x13000) (9 #x11000) (t #x17000)) (logand va #xFFF)))

(defun a32 (w)
  (declare (type u32 w))
  (soc-write32 (code-pa *at*) w #xFFFFFFFF)
  (setq *at* (+ *at* 4))
  nil)
(defun t16 (h)
  (declare (type u32 h))
  (soc-write (code-pa *at*) 2 (logand h #xFFFF))
  (setq *at* (+ *at* 2))
  nil)
(defun t32 (w) (declare (type u32 w)) (t16 (ash w -16)) (t16 w))

(defun t16-access (h)
  "what of the T16 word H are an access's registers: 0 none, 1 a base in bits 3 to 5, 2 an index in bits 6 to 8 too"
  (declare (type u32 h))
  (case (ash h -12) (5 2) ((6 7 8) 1) (t 0)))
(defun t16-pool (h)
  "a word of the pool: an access of T16, whose registers are r0 to r7, first has its base from r8 and a small index"
  (declare (type u32 h))
  (let ((access (t16-access h)))
    (declare (type u32 access))
    (when (= access 2) (t16 (logior #x2000 (ash (ldb (byte 3 6) h) 8) (rnd 256)))) ; movs rm,#n
    (when (> access 0) (t16 (logior #x4640 (ldb (byte 3 3) h))))                   ; mov rn,r8
    (t16 h)))

(defun word-runs-p (w bytes thumb flags)
  "does the interpreter run W with no exception, going on to the next instruction, and leave r8 to r14 alone?"
  (declare (type u32 w bytes thumb flags))
  (let* ((c *adsp*) (r (arm-r c)) (good t))
    (dotimes (i 8) (setf (aref r i) (rnd #xFFFFFFFF)))
    (when (= bytes 2)
      (when (= (t16-access w) 2) (setf (aref r (ldb (byte 3 6) w)) (rnd 256)))
      (when (> (t16-access w) 0) (setf (aref r (ldb (byte 3 3) w)) #x20700)))
    (setf (aref r 8) #x20700 (arm-pc c) #x8000 (arm-npc c) #x8000 (arm-exc c) 0
          (arm-cpsr c) (logior #xD3 (ash thumb 5) (ash flags 28)))
    (setq *at* #x8000)
    (cond ((= thumb 0) (a32 w)) ((= bytes 4) (t32 w)) (t (t16 w)))
    (dotimes (i 7) (unless (= i 0) (setf (aref r (+ i 8)) (* i #x100))))
    (arm-step c)
    (unless (and (= (arm-exc c) 0) (= (arm-pc c) (+ #x8000 bytes)) (= (aref r 8) #x20700)
                 (= (logand (arm-cpsr c) #x0600FC3F) (logior #x13 (ash thumb 5))))
      (setq good nil))
    (dotimes (i 6) (unless (= (aref r (+ i 9)) (* (+ i 1) #x100)) (setq good nil)))
    (setf (arm-exc c) 0)
    good))

(defun word-good-p (w bytes thumb)
  "WORD-RUNS-P whatever the flags and with other registers each time: an alignment or a condition may hide it"
  (declare (type u32 w bytes thumb))
  (dotimes (flags 16 t)
    (unless (word-runs-p w bytes thumb flags) (return nil))))

(defmacro sift (pool bytes thumb)
  "the words of POOL that will do, first in it -> how many"
  `(let ((n 0))
     (declare (type u32 n))
     (dotimes (i (length ,pool))
       (when (word-good-p (aref ,pool i) ,bytes ,thumb) (setf (aref ,pool n) (aref ,pool i)) (setq n (+ n 1))))
     n))
(declaim (type u32 *n-a32* *n-t32* *n-t16*))
(defparameter *n-a32* 0) (defparameter *n-t32* 0) (defparameter *n-t16* 0)

(defun call-function ()
  (a32 (logior #xEB000000 (logand (ash (- #xB000 (+ *at* 8)) -2) #xFFFFFF)))) ; bl

(defun rare-a32 ()
  "what only a system does"
  (case (rnd 13)
    (0 (a32 (logior #xEF000000 (rnd 256))))                          ; svc
    (1 (a32 #xE7F000F0))                                             ; udf
    (2 (a32 #xF1080080))                                             ; cpsie i
    (3 (a32 #xF10C0080))                                             ; cpsid i
    (4 (a32 (logior #xE321F000 (if (= (rnd 2) 0) #x13 #x93))))       ; msr cpsr_c
    (5 (a32 #xE320F003))                                             ; wfi
    (6 (a32 (logior #xE5990604 (ash (rnd 8) 12))))                   ; ldr rd,[the private timer's counter]
    (7 (a32 (logior #xE5990200 (ash (rnd 8) 12))))                   ; ldr rd,[the global timer's]
    (8 (a32 #xE3A00FFA) (a32 #xE5890600))                            ; mov r0,#1000; str r0,[the private timer's load]
    (9 (a32 #xE22CC002) (a32 #xE58AC000))                            ; eor r12,r12,#2; str r12,[slot A]
    ;; the function's entry in the table toggled between two pages, and the TLB flushed
    ;; a word of the page read before and after it
    (10 (a32 #xE3A06A0B) (a32 #xE5967004)                            ; mov r6,#B000h; ldr r7,[r6,#4]
     (a32 #xE3A00C0F) (a32 #xE890000E) (a32 #xE5914000) (a32 #xE0244002) (a32 #xE5814000) (a32 #xEE084F17)
     (a32 #xE5965004) (call-function))                               ; ldr r5,[r6,#4]
    (11 (a32 (logior #xE10F0000 (ash (rnd 8) 12))))                  ; mrs
    (t (call-function)))
  nil)

(defun put-program ()
  (let ((start (+ #x8E00 (* 4 (rnd 64)))))
    (declare (type u32 start))
    (setq *at* start)
    (dotimes (i (+ 100 (rnd 60)))
      (if (= (rnd 12) 0) (rare-a32) (a32 (aref *pool-a32* (rnd *n-a32*)))))
    (setq *slot-a* *at*)
    (a32 #xE2800001)
    (dotimes (i (+ 1 (rnd 40))) (a32 (aref *pool-a32* (rnd *n-a32*))))
    (a32 #xE28FE001)                                                 ; add lr,pc,#1; bx lr: Thumb from here
    (a32 #xE12FFF1E)
    ;; over the end of a page, a 32-bit instruction in both now and then
    (loop while (< *at* #xA100) do
      (case (rnd 12)
        ((0 1 2 3 4) (t16-pool (aref *pool-t16* (rnd *n-t16*))))
        (5 (t16 (logior #xD000 (ash (rnd 14) 8) (rnd 2)))            ; b<cond> over the next one or two
         (dotimes (i 2) (t16 (logior #x3000 (ash (rnd 8) 8) (rnd 256)))))
        (6 (t16 (logior #xBF08 (ash (rnd 14) 4)))                    ; it, and one under it
         (t16 (logior #x3000 (ash (rnd 8) 8) (rnd 256))))
        (t (t32 (aref *pool-t32* (rnd *n-t32*))))))
    (when (/= (logand *at* 2) 0) (t16 #x46C0))
    (t16 #x4778)                                                     ; bx pc
    (t16 #x46C0)
    (a32 #xE25BB001)                                                 ; subs r11,r11,#1
    (a32 (logior #x1A000000 (logand (ash (- start (+ *at* 8)) -2) #xFFFFFF))) ; bne
    (a32 #xE3A0B014)                                                 ; mov r11,#20
    (a32 (logior #xEA000000 (logand (ash (- start (+ *at* 8)) -2) #xFFFFFF)))
    (setf (arm-pc *adsp*) start (arm-npc *adsp*) start))
  nil)

;;; ---- the machine --------------------------------------------------------------------------------------------------

(defun put-tables ()
  "the first level at +F+: the first MiB by the second level at 4000h, the private region's a section"
  (dotimes (i 4096) (put (* 4 i) 0))
  (dotimes (i 256) (put (+ #x4000 (* 4 i)) 0))
  (put 0 (logior +f+ #x4000 1))
  (put (* 4 #xC) #x00C00C02)
  (put (* 4 #x801) #x80100C02)
  ;; what a store by a random address must not change is read-only: the code is stored to by its other address
  (flet ((page (va pa rights) (declare (type u32 va pa rights)) (put (+ #x4000 (* 4 va)) (logior +f+ pa rights)) nil))
    (page 0 #x10000 #x232)
    (loop for p of-type u32 from 8 to 10
          do (page p (- (code-pa (ash p 12)) +f+) #x232)
             (page (+ p #x30) (- (code-pa (ash p 12)) +f+) #x32))
    (page 11 #x30000 #x232)
    (page #x20 #x20000 #x32)
    (page #x21 #x2A000 #x32))
  nil)

(defun put-handlers ()
  (put #x10004 #xE1B0F00E)                      ; undefined: movs pc,lr
  (put #x10008 #xEA00003C)                      ; svc: b 100h
  (put #x1000C #xE1B0F00E)
  (put #x10010 #xE25EF004)                      ; data abort: subs pc,lr,#4
  (put #x10018 #xEA000048)                      ; irq: b 140h
  (put #x10100 #xE2855001)                      ; add r5,r5,#1; movs pc,lr
  (put #x10104 #xE1B0F00E)
  (let ((at #x10140))
    (declare (type u32 at))
    (macrolet ((words (&rest l) `(progn ,@(loop for w in l collect `(progn (put at ,w) (setq at (+ at 4)))))))
      (words #xE24EE004 #xE92D400F              ; sub lr,lr,#4; push {r0-r3,lr}
             #xE3A01503                         ; r1 := C00000h, the private region
             #xE591010C #xE3A03001 #xE581360C   ; the interrupt acknowledged, the timers' status cleared
             #xE581320C
             #xE5912604 #xE50D2044              ; the timer's counter kept in the stack's page
             #xE51D2040 #xE2822001 #xE50D2040   ; and the interrupts counted
             #xE5810110 #xE8FD800F)))           ; ended; pop {r0-r3,pc}^
  ;; RARE-A32's constants: the function's entry, what its two pages differ in
  (put #x10F00 (+ +f+ #x402C)) (put #x10F04 #x2000)
  (dotimes (k 3)
    (dotimes (i 8) (put (+ #x30000 (* k #x1000) (* 4 i)) (+ #xE2811001 (* 16 k) i)))
    (put (+ #x30020 (* k #x1000)) #xE12FFF1E))
  nil)

(defun put-smmu ()
  "the 4 MiB that the ADSP finds +F+ in are those of *RAM*, by the SMMU, whose old translation is dropped"
  (soc-write32 (+ +f+ #x80800) (logior #xE0000000 (ash (- *ram* #x100000) -12)) #xFFFFFFFF)
  (soc-write32 #x70019030 0 #xFFFFFFFF)
  nil)

(defun move-ram ()
  "the main cores move the ADSP's memory to the SMMU's other place, and use what was its data's page"
  (let ((from *ram*))
    (declare (type u32 from))
    (setq *ram* (if (= from +f+) (+ +f+ #x400000) +f+))
    (loop for i of-type u32 from 0 below +hashed+ by 4
          do (soc-write32 (+ *ram* i) (soc-read32 (+ from i)) #xFFFFFFFF))
    (loop for i of-type u32 from #x20000 below #x21000 by 4
          do (soc-write32 (+ from i) (wrap 32 (* i #x01010101)) #xFFFFFFFF))
    (put-smmu))
  nil)

(defun start-adsp ()
  "the ADSP out of its reset, at nothing"
  (soc-reset)
  (setq *ram* +f+)
  (soc-write32 #x7001901C 5 #xFFFFFFFF)         ; ASID 5: its directory, the ADSP is of it, the SMMU on
  (soc-write32 #x70019020 (logior #xE0000000 (ash (+ +f+ #x80000) -12)) #xFFFFFFFF)
  (put-smmu)
  (soc-write32 #x70019AB8 #x80000005 #xFFFFFFFF)
  (soc-write32 #x70019010 1 #xFFFFFFFF)
  (adsp-power-reset)
  (soc-write32 #x600062A8 #x80 #xFFFFFFFF) (adsp-step)
  (soc-write32 #x6000629C #x80 #xFFFFFFFF) (soc-write32 #x600062AC #x80 #xFFFFFFFF)
  (adsp-step)
  (let ((c *adsp*))
    (dotimes (i 16) (setf (aref (arm-r c) i) 0))
    (dotimes (i 22) (setf (aref (arm-bank c) i) 0))
    (dotimes (i 6) (setf (aref (arm-spsr c) i) 0))
    (setf (arm-exc c) 0 (arm-halted c) 0 (arm-cpsr c) #xD3
          (aref (arm-cp15 c) +cp15-ttbr0+) +f+ (aref (arm-cp15 c) +cp15-dacr+) 1
          (aref (arm-cp15 c) +cp15-control+) 1 (arm-vbase c) 0))
  (setq *adsp-insns* 0 *adsp-said* 64)         ; the exceptions, which are many, are not said
  nil)

(defun put-machine (seed)
  (declare (type u64 seed))
  (setq *seed* seed)
  (start-adsp)
  (loop for a of-type u32 from #x10000 below +hashed+ by 4 do (put a (rnd #xFFFFFFFF)))
  (put-program)
  (put-tables)
  (put-handlers)
  (put +irqs+ 0)
  (let* ((c *adsp*) (r (arm-r c)))
    (dotimes (i 8) (setf (aref r i) (rnd #xFFFFFFFF)))
    (setf (aref r 8) #x20700 (aref r 9) #x00C00000 (aref r 10) (+ *slot-a* #x30000) (aref r 11) 20
          (aref r 12) #xE2800001 (aref r 13) #x21E00 (arm-cpsr c) #x13)
    (arm-set-mode-r13 c +mode-irq+ #x21F00))
  ;; the A9's interrupt controller, the private timer and the global one with its comparator
  (adsp-periph-write #x1000 1 #xFFFFFFFF)
  (adsp-periph-write #x1100 #x28000000 #xFFFFFFFF)
  (adsp-periph-write #x104 #xF0 #xFFFFFFFF)
  (adsp-periph-write #x100 1 #xFFFFFFFF)
  (adsp-periph-write #x600 (+ 300 (rnd 3000)) #xFFFFFFFF)
  (adsp-periph-write #x608 (logior 7 (ash (rnd 4) 8)) #xFFFFFFFF)
  (adsp-periph-write #x210 (+ 300 (rnd 3000)) #xFFFFFFFF)
  (adsp-periph-write #x218 (+ 300 (rnd 3000)) #xFFFFFFFF)
  (adsp-periph-write #x208 #xF #xFFFFFFFF)
  nil)

(defun value (j)
  "one of what a turn leaves"
  (declare (type u32 j))
  (flet ((mix (h v) (declare (type u64 h v)) (wrap 64 (* (logxor h v) #x100000001B3))))
    (let ((c *adsp*) (h 0))
      (declare (type u64 h))
      (case j
        (15 (arm-pc c))
        (16 (arm-cpsr c))
        (17 (dotimes (i 6) (setq h (mix h (aref (arm-spsr c) i)))) h)
        (18 (dotimes (i 22) (setq h (mix h (aref (arm-bank c) i)))) h)
        (19 (logior (arm-exc c) (ash (arm-halted c) 8) (ash *adsp-stop* 9) (ash *adsp-run* 10)))
        (20 (dotimes (i 32) (setq h (mix h (aref (arm-cp15 c) i)))) h)
        (21 *adsp-insns*)
        (22 (dotimes (i 8)
              (setq h (mix (mix h (dev-reg *adsp-scu* (+ #x200 (* 4 i)))) (dev-reg *adsp-scu* (+ #x600 (* 4 i))))))
         (mix (mix h *adsp-ptmr-div*) *adsp-gtmr-div*))
        (23 (loop for a of-type u32 from *ram* below (+ *ram* +hashed+) by 8
                  do (setq h (mix h (wmem-read 64 a :le))))
         h)
        (t (aref (arm-r c) j))))))

(defun run-way (way seed)
  "WAY 0: interpreted, what each turn leaves kept; 1: with blocks, compared -> the turns that ran alike"
  (declare (type u32 way) (type u64 seed))
  (put-machine seed)
  (setq rec::*rec-enabled* way)
  (dotimes (s +turns+ +turns+)
    (let ((n (adsp-run (+ 1 (rnd 1200)))))
      (declare (type u32 n))
      (when (= *adsp-stop* 0) (setq *rec-steps* (+ *rec-steps* (* way n)))))
    ;; another CPU writes over the instruction that the program writes too
    (when (= (rnd 4) 0) (soc-write32 (code-pa *slot-a*) (logior #xE2800000 (rnd 256)) #xFFFFFFFF))
    (when (= (rnd 8) 0) (move-ram))
    (let ((bad 0))
      (declare (type u32 bad))
      (dotimes (j +values+)
        (let ((v (value j)) (at (+ (* s +values+) j)))
          (declare (type u64 v) (type u32 at))
          (if (= way 0)
              (setf (aref *left* at) v)
              (unless (= v (aref *left* at))
                (when (< bad 6)
                  (say 0 "  turn " (udec s) ", value " (udec j) ": interpreted " (hex (aref *left* at) 16) ", blocks "
                       (hex v 16)))
                (setq bad (+ bad 1))))))
      (when (> bad 0) (return s)))))

(defun stepped ()
  "the instructions the interpreter ran for the recompiler: those of its blocks and those no block had"
  (let ((n *rec-steps*))
    (declare (type u32 n))
    (dotimes (i (length rec::*rec-interp-counts*) n)
      (setq n (wrap 32 (+ n (aref rec::*rec-interp-counts* i)))))))

(define-entry adsp-rec-test "adsp_rec_test" ()
  (setq *fmt-verbose* 0)
  (start-adsp)
  (put-tables)
  (setq *n-a32* (sift *pool-a32* 4 0) *n-t32* (sift *pool-t32* 4 1) *n-t16* (sift *pool-t16* 2 1))
  (say 0 "words of the pools the interpreter runs, more than 200 of each: "
       (udec (if (and (> *n-a32* 200) (> *n-t32* 200) (> *n-t16* 100)) 1 0)))
  (let ((good 0) (insns 0))
    (declare (type u32 good) (type u64 insns))
    (dotimes (p +programs+)
      (let ((seed (+ #x9E3779B97F4A7C15 (* p 977))) (same 0))
        (declare (type u64 seed) (type u32 same))
        ;; the last ones with a region that is full again and again: its owner is the other recompiler
        (when (= p (- +programs+ 4)) (setq rec::*rec-region-limit* #x28000))
        (run-way 0 seed)
        (when (or (/= *adsp-stop* 0) (> *at* #xB000)) (say 0 "program " (udec p) " is not one"))
        (setq *interrupts* (+ *interrupts* (soc-read32 (+ *ram* +irqs+)))
              insns (+ insns *adsp-insns*)
              same (run-way 1 seed))
        (if (= same +turns+)
            (setq good (+ good 1))
            (say 0 "program " (udec p) ": the same up to turn " (udec same)))))
    (setq rec::*rec-region-limit* rec::+code-size+)
    (say 0 "random programs as the interpreter, to the instruction: " (udec good) " of " (udec +programs+))
    (say 0 "interrupts taken: " (udec *interrupts*) ", instructions: " (udec insns))
    ;; the numbers are the build's: which instructions have a plan is by the host's processor
    (say 0 "of these, stepped: " (udec *rec-steps*) " by the loop, " (udec (stepped)) " in all")
    (rec::rec-say-interp-top10)
    (say 0 "of ten instructions more than five native: " (udec (if (< (* 10 (stepped)) (* 5 insns)) 1 0))))
  nil)
