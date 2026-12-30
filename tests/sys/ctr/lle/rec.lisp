;;;; rec.lisp - the 3DS's ARM11 in lle: its blocks as machine code against the interpreter, to the instruction.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lowered to C, the blocks are the host's own code. Each program is random A32 and Thumb in three virtual pages
;;;; that are not contiguous in memory, in a loop: data processing, loads and stores through the tables, skipped
;;;; instructions, and what a system does besides: SVC, undefined instructions, unaligned doublewords (data aborts),
;;;; CPS and MSR of the interrupt mask and of the mode, WFI, accesses of the private timer, a store that wakes the ARM9
;;;; or the second core, code written over, a function mapped to another page by its table's entry and by TTBR0, and
;;;; one that the GPU fills. Meanwhile the timers of both cores interrupt them, a DMA channel of the ARM9 writes over
;;;; an instruction at each overflow of a timer, and the ARM9, woken by another, over a second one. A program runs in
;;;; random slices of time, once with the recompiler off and once on: after each slice the two must have the same
;;;; registers of all three CPUs, banks, CP15, timers, clocks and memory.

(in-package :sys.ctr.lle)

(defconstant +f+ #x20000000)            ; the FCRAM
(defconstant +programs+ 24)
(defconstant +slices+ 120)
(defconstant +values+ 72)
(defconstant +hashed+ #x34000)          ; the bytes from +F+ that a slice's memory is compared by

(declaim (type u64 *seed*) (type u32 *at* *slot-a* *slot-b* *differ* *slot-word*)
         (type (simple-array u64 (8640)) *left*) (type (simple-array u32 (8)) *seen*))
(defparameter *seed* 1)
(defparameter *at* 0 "the virtual address the next instruction goes to")
(defparameter *slot-a* 0) (defparameter *slot-b* 0)
(defparameter *slot-word* #xE2800001 "add r0,r0,#1; the ARM11 and the ARM9 make it #3 and back")
(defparameter *differ* 0)
(defparameter *left* (make-array 8640 :element-type 'u64 :initial-element 0)
  "what the interpreter left after each slice")
(defparameter *seen* (make-array 8 :element-type 'u32 :initial-element 0))

(defun rnd (n)
  (declare (type u32 n))
  (let ((s *seed*))
    (declare (type u64 s))
    (setq s (logxor s (wrap 64 (ash s 13))))
    (setq s (logxor s (ash s -7)))
    (setq s (logxor s (wrap 64 (ash s 17))))
    (setq *seed* s)
    (wrap 32 (mod (ash s -11) n))))

(defun code-pa (va)
  "the code's three pages, 8000h to AFFFh"
  (declare (type u32 va))
  (+ +f+ (case (ash va -12) (8 #x13000) (9 #x11000) (t #x17000)) (logand va #xFFF)))

(defun put (offset w)
  (declare (type u32 offset w))
  (mem-write 32 (+ +f+ offset) w :le)
  nil)

(defun a32 (w)
  (declare (type u32 w))
  (mem-write 32 (code-pa *at*) w :le)
  (setq *at* (+ *at* 4))
  nil)

(defun t16 (h)
  (declare (type u32 h))
  (mem-write 16 (code-pa *at*) (logand h #xFFFF) :le)
  (setq *at* (+ *at* 2))
  nil)

;;; ---- a random instruction or a few: r0 to r7 are theirs, r8 the data, r9 the MPCore's registers, r10 where slot A is
;;; seen as data, r11 the loop's count, r12 the word for the slots

(defun branch-to-function ()
  (a32 (logior #xEB000000 (logand (ash (- #xB000 (+ *at* 8)) -2) #xFFFFFF)))) ; bl

(defun rare-a32 ()
  "what only a system does"
  (case (rnd 21)
    (0 (a32 (logior #xEF000000 (rnd 256))))                          ; svc
    (1 (a32 #xE7F000F0))                                             ; udf
    (2 (a32 (logior #x01C800D0 (ash 14 28) (ash (* 2 (rnd 4)) 12) (+ 1 (rnd 3))))) ; ldrd rd,[r8,#1..3]
    (3 (a32 #xF1080080))                                             ; cpsie i
    (4 (a32 #xF10C0080))                                             ; cpsid i
    (5 (a32 (logior #xF1020000 (if (= (rnd 2) 0) #x1F #x13))))       ; cps #mode
    (6 (a32 (logior #xE321F000 (case (rnd 4) (0 #x13) (1 #x93) (2 #x1F) (t #x9F))))) ; msr cpsr_c
    (7 (a32 #xE320F003))                                             ; wfi
    (8 (a32 (logior #xE5990604 (ash (rnd 8) 12))))                   ; ldr rd,[timer's counter]
    (9 (a32 #xE589B600))                                             ; str r11,[timer's load]
    (10 (a32 #xE22CC002) (a32 #xE58AC000))                           ; eor r12,r12,#2; str r12,[slot A]
    ;; the function's entry in the table toggled between two pages, and the TLB flushed
    (11 (a32 #xE3A00C0F) (a32 #xE890000E) (a32 #xE5914000) (a32 #xE0244002) (a32 #xE5814000) (a32 #xEE084F17)
     (branch-to-function))
    ;; TTBR0 toggled between two tables
    (12 (a32 #xE3A00C0F) (a32 #xE890000E) (a32 #xEE124F10) (a32 #xE0244003) (a32 #xEE024F10) (branch-to-function))
    ;; the GPU fills four instructions of the function with r12, toggled
    (13 (a32 #xE22CC002) (a32 #xE3A00EF1) (a32 #xE890000E) (a32 #xE5812000) (a32 #xE5813004) (a32 #xE581C008)
     (a32 #xE3A03C02) (a32 #xE3833001) (a32 #xE581300C) (branch-to-function))
    (14 (a32 (logior #xEE0D0F90 (ash (rnd 8) 12))))                  ; mcr c13, the thread's word
    (15 (a32 (logior #xEE1D0F90 (ash (rnd 8) 12))))
    (16 (a32 (logior #xE10F0000 (ash (rnd 8) 12))))                  ; mrs
    (17 (a32 #xE5990008))                                            ; ldr r0,[the SCU's power status]
    ;; the ARM9 woken through the PXI, and the second core by an SGI: both run at once
    (18 (a32 #xE3A00EF3) (a32 #xE890000E) (a32 #xE5812000))          ; mov r0,#F30h; ldm r0,{r1-r3}; str r2,[r1]
    (19 (a32 #xE3A00EF4) (a32 #xE890000E) (a32 #xE5812000))
    (t (branch-to-function)))
  nil)

(defun some-a32 ()
  (let* ((cond (if (= (rnd 4) 0) (rnd 15) 14)) (c (wrap 32 (ash (the u32 cond) 28)))
         (rd (rnd 8)) (rn (rnd 8)) (rm (rnd 8)) (rs (rnd 8)) (op (rnd 16)) (s (rnd 2)))
    (declare (type u32 cond c rd rn rm rs op s))
    (when (= (logand op 12) 8) (setq s 1 rd 0))                      ; the compares
    (case (rnd 16)
      ((0 1 2) (a32 (logior c #x02000000 (ash op 21) (ash s 20) (ash rn 16) (ash rd 12) (rnd 4096))))
      ((3 4 5) (a32 (logior c (ash op 21) (ash s 20) (ash rn 16) (ash rd 12) (ash (rnd 128) 5) rm)))
      (6 (a32 (logior c #x10 (ash op 21) (ash s 20) (ash rn 16) (ash rd 12) (ash rs 8) (ash (rnd 4) 5) rm)))
      (7 (a32 (logior c (case (rnd 3)
                          (0 (logior #x90 (ash rd 16)))
                          (1 (logior #x00200090 (ash rd 16) (ash rn 12)))
                          (t (logior #x00800090 (ash (logand (+ rd 1) 7) 16) (ash rd 12))))
                      (ash rs 8) rm)))
      (8 (a32 (logior c (ash rd 12) rm (case (rnd 6)
                                         (0 #x016F0F10) (1 #x06BF0F30) (2 #x06EF0070) (3 #x06BF0070)
                                         (4 (logior #x06500F90 (ash rn 16))) (t (logior #x06800FB0 (ash rn 16)))))))
      ((9 10) (a32 (logior c (case (rnd 4) (0 #x05900000) (1 #x05800000) (2 #x05D00000) (t #x05C00000))
                           (ash 8 16) (ash rd 12) (rnd 4096))))
      (11 (let ((o (rnd 256)))
            (a32 (logior c (case (rnd 4) (0 #x01D000B0) (1 #x01C000B0) (2 #x01D000D0) (t #x01D000F0))
                         (ash 8 16) (ash rd 12) (ash (ash o -4) 8) (logand o 15)))))
      (12 (a32 (logior c (if (= (rnd 2) 0) #x08980000 #x08880000) (+ 1 (rnd 255)))))
      (13 (a32 (logior c #x0128F000 rm)))                            ; msr cpsr_f
      (14 (a32 (logior (wrap 32 (ash (rnd 14) 28)) #x0A000000 (rnd 3)))        ; b over the next one to three
          (dotimes (i 3) (a32 (logior #xE2800000 (ash (rnd 8) 16) (ash (rnd 8) 12) (rnd 256)))))
      (t (rare-a32))))
  nil)

(defun some-t16 ()
  (let ((rd (rnd 8)) (rn (rnd 8)) (rm (rnd 8)) (o (rnd 32)))
    (declare (type u32 rd rn rm o))
    (case (rnd 12)
      ((0 1) (t16 (logior #x2000 (ash (rnd 4) 11) (ash rd 8) (rnd 256))))
      (2 (t16 (logior (ash (rnd 3) 11) (ash o 6) (ash rm 3) rd)))
      (3 (t16 (logior #x1800 (ash (rnd 4) 9) (ash rm 6) (ash rn 3) rd)))
      ((4 5 6) (t16 (logior #x4000 (ash (rnd 16) 6) (ash rm 3) rd)))
      (7 (t16 (logior (if (= (rnd 2) 0) #xB200 #xBA00) (ash (case (rnd 3) (0 0) (1 1) (t 3)) 6) (ash rm 3) rd)))
      ((8 9) (t16 #x4646)                                            ; mov r6,r8
       (t16 (logior (case (rnd 6) (0 #x6800) (1 #x6000) (2 #x7800) (3 #x7000) (4 #x8800) (t #x8000))
                     (ash o 6) (ash 6 3) rd)))
      (10 (t16 (logior #xD000 (ash (rnd 14) 8) (rnd 2)))
          (dotimes (i 2) (t16 (logior #x3000 (ash (rnd 8) 8) (rnd 256)))))
      (t (case (rnd 6)
           (0 (t16 (logior #xDF00 (rnd 256))))                       ; svc
           (1 (t16 #xDE00))                                          ; udf
           (2 (t16 #xB662))                                          ; cpsie i
           (3 (t16 #xB672))                                          ; cpsid i
           (4 (t16 #x4656) (t16 #x4667) (t16 #x6037))                ; mov r6,r10; mov r7,r12; str r7,[r6]
           (t (t16 #x464E) (t16 (logior #x68B0 rd)))))))             ; mov r6,r9; ldr rd,[r6,#8]
  nil)

(defun put-program ()
  (let ((start (+ #x8E00 (* 4 (rnd 64)))) (n 0))
    (declare (type u32 start n))
    (setq *at* start)
    (dotimes (i (+ 60 (rnd 60))) (some-a32))
    (setq *slot-a* *at*)
    (a32 *slot-word*)
    (dotimes (i (+ 1 (rnd 40))) (some-a32))
    (setq *slot-b* *at*)
    (a32 *slot-word*)
    (a32 #xE28FE001)                                                 ; add lr,pc,#1; bx lr: Thumb from here
    (a32 #xE12FFF1E)
    (dotimes (i (+ 100 (rnd 1200))) (some-t16))
    (when (/= (logand *at* 2) 0) (t16 #x46C0))
    (t16 #x4778)                                                     ; bx pc
    (t16 #x46C0)
    (dotimes (i (rnd 40)) (some-a32))
    (a32 #xE25BB001)                                                 ; subs r11,r11,#1
    (setq n (logand (ash (- start (+ *at* 8)) -2) #xFFFFFF))
    (a32 (logior #x1A000000 n))                                      ; bne
    (a32 #xE3A0B014)                                                 ; mov r11,#20
    (setq n (logand (ash (- start (+ *at* 8)) -2) #xFFFFFF))
    (a32 (logior #xEA000000 n))
    (setf (arm-pc *arm11-0*) start))
  nil)

;;; ---- the machine ------------------------------------------------------------------------------------------------

(defun put-tables ()
  "two first-level tables at +F+ and 4000h, that differ in the function's page: 0 and up the small pages of their second
   levels, the devices and the FCRAM where they are"
  (dotimes (k 2)
    (let ((l1 (* k #x4000)) (l2 (+ #x8000 (* k #x400))))
      (declare (type u32 l1 l2))
      (put l1 (logior +f+ l2 1))
      (loop for i of-type u32 from #x100 to #x17F do (put (+ l1 (* 4 i)) (logior (ash i 20) 2)))
      (put (+ l1 (* 4 #x200)) (logior +f+ 2))
      (flet ((page (va pa) (declare (type u32 va pa)) (put (+ l2 (* 4 va)) (logior +f+ pa 2)) nil))
        (page 0 #x10000)
        (loop for p of-type u32 from 8 to 10
              do (page p (- (code-pa (ash p 12)) +f+))
                 (page (+ p #x30) (- (code-pa (ash p 12)) +f+)))
        (page 11 (if (= k 0) #x30000 #x32000))
        (page #x20 #x20000)
        (page #x21 #x2A000))))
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
             #xE3A01417 #xE38118E0              ; r1 := 17E00000h
             #xE591010C #xE3A03001 #xE581360C   ; the interrupt acknowledged, the timer's status cleared
             #xE5912604 #xE50D2044              ; the timer's counter kept in the stack's page
             #xE51D2040 #xE2822001 #xE50D2040   ; and the interrupts counted
             #xE5810110 #xE8FD800F)))           ; ended; pop {r0-r3,pc}^
  ;; the constants of RARE-A32: the function's entry, what its two pages differ in, what the two tables do
  (put #x10F00 (+ +f+ #x802C)) (put #x10F04 #x1000) (put #x10F08 #x4000)
  ;; the fill's registers, and four words of the function's first page
  (put #x10F10 #x10400010) (put #x10F14 (ash (+ +f+ #x30010) -3)) (put #x10F18 (ash (+ +f+ #x30020) -3))
  (put #x10F30 #x10163000) (put #x10F34 #x40000000)
  (put #x10F40 #x17E01F00) (put #x10F44 #x00020001)
  ;; the function's three pages
  (dotimes (k 3)
    (dotimes (i 8) (put (+ #x30000 (* k #x1000) (* 4 i)) (+ #xE2811001 (* 16 k) i)))
    (put (+ #x30020 (* k #x1000)) #xE12FFF1E))
  nil)

(defun put-others ()
  "the second core sleeps between its timer's interrupts and counts them; the ARM9 between its timer 1's, and writes
   slot B; the overflows of its timer 0 have a DMA channel write slot A"
  (macrolet ((words (at &rest l) `(progn ,@(loop for w in l for i from 0
                                                 collect `(mem-write 32 (+ ,at ,(* 4 i)) ,w :le)))))
    (words (+ +f+ #x2C000) #xEE070F90 #xE591010C #xE581260C #xE2833001 #xE5843000 #xE5810110 #xEAFFFFF8)
    (words +arm9-wram+ #xEE070F90 #xE5821000 #xE2233002 #xE5843000 #xEAFFFFFA))
  (put #x10F20 #xE2800007)
  (let ((r (arm-r *arm11-1*)))
    (setf (aref r 1) #x17E00000 (aref r 2) 1 (aref r 3) 0 (aref r 4) (+ +f+ #x2D000)))
  (let ((r (arm-r *arm9*)))
    (setf (aref r 1) #x1200 (aref r 2) #x10001004 (aref r 3) *slot-word* (aref r 4) (code-pa *slot-b*)))
  (setf (arm-pc *arm11-1*) (+ +f+ #x2C000) (arm-cpsr *arm11-1*) #xD3
        (arm-pc *arm9*) +arm9-wram+ (arm-cpsr *arm9*) #xD3)
  (setq *arm11-1-awake* 1)
  (lle-write32 1 #x10001000 #x1200)            ; the PXI's interrupt, and timer 1's
  (lle-write32 1 #x10008000 #x80000000)
  (lle-write32 1 #x10003000 (logior (- #x10000 (+ 150 (rnd 2000))) #x810000)) ; timer 0, a count each 64 cycles
  (lle-write32 1 #x10003004 (logior (- #x10000 (+ 150 (rnd 2000))) #xC10000)) ; timer 1, with its interrupt
  (lle-write32 1 #x10002000 1)
  (lle-write32 1 #x10002004 (+ +f+ #x10F20))
  (lle-write32 1 #x10002008 (code-pa *slot-a*))
  (lle-write32 1 #x10002010 1)
  (lle-write32 1 #x1000201C #xA0009000)
  nil)

(defun put-timer (core period)
  "CORE's private timer, its interrupt and its interface of the GIC on; and its watchdog as a second timer"
  (declare (type u32 core period))
  (setq *bus-master* (wrap 8 core))
  (lle-write32 0 #x17E01000 1)
  (lle-write32 0 #x17E01100 #x20000002)
  (lle-write32 0 #x17E00104 #xF0)
  (lle-write32 0 #x17E00100 1)
  (lle-write32 0 #x17E00600 period)
  (lle-write32 0 #x17E00608 #x707)
  (lle-write32 0 #x17E00620 (* 3 period))
  (lle-write32 0 #x17E00628 #x301)
  (setq *bus-master* 0)
  nil)

(defun forget (c)
  "the registers of C that a reset leaves"
  (declare (type arm c))
  (dotimes (i 16) (setf (aref (arm-r c) i) 0))
  (dotimes (i 22) (setf (aref (arm-bank c) i) 0))
  (dotimes (i 6) (setf (aref (arm-spsr c) i) 0))
  nil)

(defun put-machine (seed)
  (declare (type u64 seed))
  (setq *seed* seed)
  (lle-reset)
  (forget *arm11-0*) (forget *arm11-1*) (forget *arm9*)
  (loop for a of-type u32 from #x10000 below +hashed+ by 4 do (put a (rnd #xFFFFFFFF)))
  (put-program)
  (put-tables)
  (put-handlers)
  (put #x2AEAC 0)                               ; the interrupts counted
  (let* ((c *arm11-0*) (r (arm-r c)))
    (dotimes (i 8) (setf (aref r i) (rnd #xFFFFFFFF)))
    (setf (aref r 8) #x20700 (aref r 9) #x17E00000 (aref r 10) (+ *slot-a* #x30000) (aref r 11) 20
          (aref r 12) *slot-word* (aref r 13) #x21E00 (arm-cpsr c) #x13)
    (arm-set-mode-r13 c +mode-irq+ #x21F00)
    (put-others)
    (put-timer 0 (+ 40 (rnd 9000)))
    (put-timer 1 (+ 40 (rnd 9000)))
    (setf (aref (arm-cp15 c) +cp15-ttbr0+) +f+ (aref (arm-cp15 c) +cp15-control+) 1))
  nil)

(defun value (j)
  "one of what a slice leaves"
  (declare (type u32 j))
  (flet ((mix (h v) (declare (type u64 h v)) (wrap 64 (* (logxor h v) #x100000001B3))))
    (let ((c (cond ((< j 24) *arm11-0*) ((< j 48) *arm11-1*) (t *arm9*))) (k (mod j 24)) (h 0))
      (declare (type arm c) (type u32 k) (type u64 h))
      (case k
        (15 (arm-pc c))
        (16 (arm-cpsr c))
        (17 (dotimes (i 6) (setq h (mix h (aref (arm-spsr c) i)))) h)
        (18 (dotimes (i 22) (setq h (mix h (aref (arm-bank c) i)))) h)
        (19 (logior (arm-exc c) (ash (arm-halted c) 8) (ash (arm-irq-line c) 9) (ash (arm-fiq-line c) 10)))
        (20 (dotimes (i 32) (setq h (mix h (aref (arm-cp15 c) i)))) h)
        (21 (cond ((< j 24) *lle-insns*) ((< j 48) *lle-arm9-insns*) (t *lle-ticks*)))
        (22 (cond ((< j 24)
                   (dotimes (i 2)
                     (setq h (mix (mix h (aref *priv-cnt* i)) (aref *priv-sub* i))
                           h (mix (mix h (aref *wdt-cnt* i)) (aref *wdt-sub* i))
                           h (mix (mix h (aref *priv-isr* i)) (aref *wdt-isr* i))))
                   h)
                  ((< j 48) (dotimes (i 4) (setq h (mix (mix h (aref *tm9-val* i)) (aref *tm9-sub* i)))) h)
                  (t (logior (ash (wrap 64 *irq9-if*) 32) *gpu-irq-latch*))))
        (23 (cond ((< j 24)
                   (loop for a of-type u32 from +f+ below (+ +f+ +hashed+) by 8 do (setq h (mix h (mem-read 64 a :le))))
                   h)
                  (t (logior *lle-stop* (ash *lle-fault* 1)))))
        (t (aref (arm-r c) k))))))

(defun run-way (way seed)
  "WAY 0: interpreted, what each slice leaves kept; 1: with blocks, compared -> the slices that ran alike"
  (declare (type u32 way) (type u64 seed))
  (put-machine seed)
  (rec::rec-reset)
  (setq rec::*rec-enabled* (if (= way 0) 0 1))
  (dotimes (s +slices+ +slices+)
    (lle-run (+ *lle-ticks* (* +lle-cpi+ (+ 1 (rnd 400)))))
    (let ((bad 0))
      (declare (type u32 bad))
      (dotimes (j +values+)
        (let ((v (value j)) (at (+ (* s +values+) j)))
          (declare (type u64 v) (type u32 at))
          (if (= way 0)
              (setf (aref *left* at) v)
              (unless (= v (aref *left* at))
                (when (< bad 6)
                  (say 0 "  slice " (udec s) ", value " (udec j) ": interpreted " (hex (aref *left* at) 16) ", blocks "
                       (hex v 16)))
                (setq bad (+ bad 1))))))
      (when (> bad 0) (return s)))))

(defun run-page-0 (way)
  "a loop at address 0, which the tables map to the first page a block may be of, the AXI WRAM's: 100 instructions, then
   the ARM9 writes its addition over (#1, then #3) and 100 more -> the sum. WAY as RUN-WAY's"
  (declare (type u32 way))
  (lle-reset)
  (forget *arm11-0*) (forget *arm9*)
  (put-tables)
  (put #x8000 #x1FF80002)
  (lle-write32 1 #x1FF80000 #xE2800001)         ; add r0,r0,#1
  (lle-write32 1 #x1FF80004 #xEAFFFFFD)         ; b 0
  (let ((c *arm11-0*))
    (setf (aref (arm-cp15 c) +cp15-ttbr0+) +f+ (aref (arm-cp15 c) +cp15-control+) 1
          (arm-pc c) 0 (arm-cpsr c) #xD3 (arm-halted *arm9*) 1)
    (rec::rec-reset)
    (setq rec::*rec-enabled* way *arm11-1-awake* 0)
    (lle-run (+ *lle-ticks* (* 100 +lle-cpi+)))
    (lle-write32 1 #x1FF80000 #xE2800003)       ; add r0,r0,#3
    (lle-run (+ *lle-ticks* (* 100 +lle-cpi+)))
    (aref (arm-r c) 0)))

(defun run-case (way k)
  "one thing that the random programs hardly meet, WAY as RUN-WAY's -> the additions until it came (0 to 3) or in
   all (4). At 40h of the AXI WRAM's first page, mapped at 0, ADD r0,r0,#1 thirty times in one block and a branch back;
   an interrupt ends in a branch to itself at 18h; the ARM9 waits for one and then counts in r3
     0  the private timer: a prescaler of 256 becomes 1 while it runs, with more cycles in it than are left to count
     1  the watchdog as a timer, the same
     2  the private timer has run out without its interrupt, which is then let through
     3  the ARM9's timer 1: 1024 becomes 1, its interrupt wakes the ARM9 -> what it counted
     4  the loop is in the last pixels of a tiled picture of 16 by 2, which the GPU writes with an ADD of 3"
  (declare (type u32 way k))
  (lle-reset)
  (forget *arm11-0*) (forget *arm9*)
  (put-tables)
  (put #x8000 #x1FF80002)
  (macrolet ((words (at &rest l) `(progn ,@(loop for w in l for i from 0
                                                 collect `(lle-write32 1 (+ ,at ,(* 4 i)) ,w)))))
    (words #x1FF80018 #xEAFFFFFE)
    (dotimes (i 30) (words (+ #x1FF80040 (* 4 i)) #xE2800001))
    (words #x1FF800B8 #xEAFFFFE0)
    (words +arm9-wram+ #xEE070F90 #xE2833001 #xEAFFFFFD)
    (words (+ +f+ #x40158) #xE2800001 #xEAFFFFFD)
    (words (+ +f+ #x50078) #xE2800003 #xEAFFFFFD))
  (let ((c *arm11-0*) (wdt (if (= k 1) #x20 0)))
    (declare (type u32 wdt))
    (setf (aref (arm-cp15 c) +cp15-ttbr0+) +f+ (aref (arm-cp15 c) +cp15-control+) 1
          (arm-pc c) (if (= k 4) (+ +f+ #x40158) #x40) (arm-cpsr c) #x53
          (arm-pc *arm9*) +arm9-wram+ (arm-cpsr *arm9*) #xD3)
    (rec::rec-reset)
    (setq rec::*rec-enabled* way *arm11-1-awake* 0)
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 #x17E01100 #x60000000)
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1)
    (lle-write32 1 #x10001000 #x200)
    (cond ((< k 2) (lle-write32 0 (+ #x17E00608 wdt) #xFF05))
          ((= k 2) (lle-write32 0 #x17E00608 #x0001))
          ((= k 3) (lle-write32 1 #x10003004 #xC3FFFF)))
    ;; half of the first count of 256, the ARM11's 4 instructions, and of 1024, its 16
    (lle-run (+ *lle-ticks* (* (if (< k 2) 2 10) +lle-cpi+)))
    (cond ((< k 2) (lle-write32 0 (+ #x17E00608 wdt) #x0005))
          ((= k 2) (lle-write32 0 #x17E00608 #x0005))
          ((= k 3) (lle-write32 1 #x10003004 #xC0FFFF))
          (t (sys.ctr::gpu-display-transfer (+ +f+ #x50000) (+ +f+ #x40000) #x20010 #x20010 2)))
    (lle-run (+ *lle-ticks* (* 1000 +lle-cpi+)))
    (if (= k 3) (aref (arm-r *arm9*) 3) (aref (arm-r c) 0))))

(define-entry main "main" ()
  (mem-reset)
  (let ((good 0) (insns 0) (ran (rec::rec-ran)) (native (rec::rec-ran-native)))
    (declare (type u32 good) (type u64 insns ran native))
    (dotimes (p +programs+)
      (let ((seed (+ #x9E3779B97F4A7C15 (* p 977))) (same 0))
        (declare (type u64 seed) (type u32 same))
        (run-way 0 seed)
        (when (or (= *lle-stop* 1) (> *at* #xB000))
          (say 0 "program " (udec p) " is not one: pc " (hex (arm-pc *arm11-0*) 8)))
        (setf (aref *seen* 0) (+ (aref *seen* 0) (mem-read 32 (+ +f+ #x2AEAC) :le))
              (aref *seen* 1) (+ (aref *seen* 1) (aref (arm-r *arm11-1*) 3))
              (aref *seen* 2) (+ (aref *seen* 2) sys.ctr::*gx-fills*))
        (setq sys.ctr::*gx-fills* 0 insns (+ insns *lle-insns*) same (run-way 1 seed) sys.ctr::*gx-fills* 0)
        (if (= same +slices+)
            (setq good (+ good 1))
            (say 0 "program " (udec p) ": the same up to slice " (udec same)))))
    (say 0 "random programs as the interpreter, to the instruction: " (udec good) " of " (udec +programs+) ", "
         (udec insns) " instructions")
    (say 0 "interrupts taken by the cores: " (udec (aref *seen* 0)) " and " (udec (aref *seen* 1))
         ", fills of the GPU: " (udec (aref *seen* 2)))
    ;; natively and in blocks, in tenths of all: how many is the host's plans' to say, that there are enough the test's
    (say 0 "of ten instructions blocks ran more than four: "
         (udec (if (> (* 10 (- (rec::rec-ran) ran)) (* 4 insns)) 1 0))
         ", natively more than two: " (udec (if (> (* 10 (- (rec::rec-ran-native) native)) (* 2 insns)) 1 0)))
    (let* ((sum (run-page-0 0)) (before (rec::rec-ran)) (blocks (run-page-0 1)))
      (declare (type u32 sum blocks) (type u64 before))
      (say 0 "a loop at address 0 in the first page, written over by the ARM9: interpreted " (udec sum) ", blocks "
           (udec blocks) ", which ran " (udec (- (rec::rec-ran) before))))
    (dotimes (k 5)
      (let* ((a (run-case 0 k)) (before (rec::rec-ran)) (b (run-case 1 k)))
        (declare (type u32 a b) (type u64 before))
        (case k
          (0 (say 0 "a private timer made faster: interpreted " (udec a) ", blocks " (udec b)))
          (1 (say 0 "a watchdog made faster: interpreted " (udec a) ", blocks " (udec b)))
          (2 (say 0 "a timer's interrupt let through late: interpreted " (udec a) ", blocks " (udec b)))
          (3 (say 0 "a timer of the ARM9's made faster: interpreted " (udec a) ", blocks " (udec b)))
          (t (say 0 "the end of a tiled picture: interpreted " (udec a) ", blocks " (udec b))))
        (when (= (- (rec::rec-ran) before) 0) (say 0 "  and no block ran")))))
  nil)
