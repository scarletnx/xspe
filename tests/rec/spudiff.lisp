;; The SPU recompiled against interpreted (src/rec/spux86.lisp): programs
;; run by isa.spu:spu-run and by spu-rec-run from the same state must end
;; in the same state, every slot compared (define-state-mirror), the local
;; store included. Lowered to C the blocks are real x86-64 (each SPU
;; instruction a direct call of its interpreter entry); the run is also
;; checked block by block (lockstep). The programs: a loop, a call through
;; brsl and bi, stores and loads, a branch on a halfword, halts and an
;; invalid word, halts whose test fails then one that holds, a stop with
;; dependencies, DMA with a channel stall and its resume, a store into the
;; program's own next block, a cached block rewritten with the check off by a
;; store and by a DMA get, a block rewritten under it (the block that
;; stores leaves), a compare whose result its block reads again (on a host
;; with AVX-512VL in a register only EVEX names, which the compare's form
;; has no encoding of), an atomic update (its putllc's call run once, the block
;; checked up to it), native instructions then a stop (its resume address),
;; a block across the local store's end, two jobs loaded in
;; turn at one address in two SPUs, and budgets that end inside a block;
;; interrupts, taken between two blocks as the interpreter takes them
;; between two instructions (on the inbound mailbox while the program
;; spins, on a list's stall-and-notify, on the decrementer); bisled with no
;; event pending, with its link register its own target, on a mailbox word
;; and on the decrementer's underflow; the single-precision operations on edge operands with the FPSCR's flags read;
;; random programs of floats among integers, long blocks with many registers;
;; then the emitter's guest context, the SPU's and again the PPU's.
(in-package :rec)

;; the HLE hooks of the PPU's instructions, stubbed (src/sys/ps3/lv2 defines them)
(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sublis-spu (x)
    "X with its symbols the SPU's: the assembler's mnemonics and labels"
    (cond ((and x (symbolp x) (not (keywordp x))) (intern (symbol-name x) :isa.spu))
          ((consp x) (cons (sublis-spu (car x)) (sublis-spu (cdr x))))
          (t x))))

(defmacro defprogram (name origin &rest program)
  "NAME: the words of the SPU PROGRAM assembled at ORIGIN"
  (let ((w (isa.spu:spu-assemble (sublis-spu program) :origin origin)))
    `(progn (eval-when (:compile-toplevel :load-toplevel :execute) (setf (get ',name 'words) ,(length w)))
            (declaim (type (simple-array u32 (,(length w))) ,name))
            (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

(defprogram *loop* 0
  (il 3 10) (il 4 0)
  top (a 4 4 3) (ai 3 3 -1) (brnz 3 top)
  (brsl 0 double)
  (ila 5 table) (stqd 4 16 5) (lqa 6 table) (lqd 7 16 5)
  (il 8 0) (brz 8 skip) (il 9 99)
  skip (ilh 10 #x0100) (brhz 10 bad) (brhnz 10 good)
  bad (stop 1)
  good (ila 11 tail) (bi 11)
  double (a 4 4 4) (bi 0)
  tail (stop #x3FF)
  (:align 16)
  table (:quad #x0123456789ABCDEFFEDCBA9876543210))

(defprogram *halt* 0 (il 1 5) (heqi 1 5) (stop 1))
;; halts whose test fails, then one that holds; a stop with dependencies, its code 3FFFh: each the status (and the
;; code) the interpreter leaves, the block that has it ending there
(defprogram *halts* 0 (il 1 5) (il 2 3) (hgt 2 1) (hlgt 2 1) (heq 1 2) (hgti 2 3) (hlgti 1 4) (stop 2))
(defprogram *stopd* 0 (il 1 1) (stopd 0 0 0) (stop 5))
(defprogram *invalid* 0 (il 1 7) (:word #x00800000) (stop 4))

;; a get of 32 bytes, then a read of the inbound mailbox, which stalls
(defprogram *dma* 0
  (ila 1 #x1000) (wrch 16 1) (il 2 0) (wrch 17 2) (ilhu 3 1) (wrch 18 3)
  (il 4 32) (wrch 19 4) (il 5 3) (wrch 20 5) (il 6 #x40) (wrch 21 6)
  (il 7 8) (wrch 22 7) (il 8 2) (wrch 23 8) (rdch 9 24)
  (lqa 10 #x1000) (lqa 11 #x1010) (a 12 10 11)
  (rdch 13 29) (a 14 13 12) (stop #x10))

;; the program stores a new word over its own next instruction (stop 2
;; becomes stop 3): the interpreter runs the new one, so must the blocks
(defprogram *smc* 0
  (ila 1 patch) (lqa 2 new) (stqd 2 0 1) (nop) (nop)
  (:align 16)
  patch (stop 2) (nop) (nop) (nop)
  new (stop 3) (nop) (nop) (nop))

;; a cached block rewritten by a store: the block at patch (stop 2) runs
;; first and is kept; then a stqd puts stop 3 there and branches to it.
;; With the check off only the write hook can tell the table. Which path
;; the store takes, the interpreter's or a plan's, is said (stqd-path)
(defprogram *recache* 0
  (ila 1 patch) (lqa 2 new) (stqd 2 0 1) (br patch)
  (:align 16)
  patch (stop 2) (nop) (nop) (nop)
  new (stop 3) (nop) (nop) (nop))

;; a hundred stores into the data at 0x1000 (page 1), the code in page 0: the write filter
;; (defmem spu) tells the table of none of them, then stop 6
(defprogram *datastores* 0
  (il 3 100) (ila 1 #x1000) (il 2 7)
  dloop (stqd 2 0 1) (ai 1 1 16) (ai 3 3 -1) (brnz 3 dloop) (stop 6))

;; a loop whose block rewrites itself on its first lap (its first word
;; becomes ai 4 4 16): r4 ends at 1 + 16 + 16 = 33, then stop 5
(defprogram *self* 0
  (il 3 3) (ila 1 body) (lqa 2 newbody)
  (:align 16)
  body (ai 4 4 1) (stqd 2 0 1) (ai 3 3 -1) (binz 3 1) (stop 5)
  (:align 16)
  newbody (ai 4 4 16) (stqd 2 0 1) (ai 3 3 -1) (binz 3 1))

;; an atomic update of main memory's line at 0x10000: getllar, its first
;; words + 1, putllc (r7 its status: 0, stored). The putllc's block runs its
;; call once: run again, the line the first run wrote fails the reservation
(defprogram *atomic* 0
  (ila 1 #x1000) (il 2 0) (ilhu 3 1)
  (wrch 16 1) (wrch 17 2) (wrch 18 3) (il 4 #xD0) (wrch 21 4)
  (rdch 5 27)
  (lqa 6 #x1000) (ai 6 6 1) (ila 8 #x1000) (stqd 6 0 8)
  (wrch 16 1) (wrch 17 2) (wrch 18 3) (il 4 #xB4) (wrch 21 4)
  (rdch 7 27)
  (stop #x30))

;; a block across the local store's end: two words at 0x3FFF8, the rest at 0
(defprogram *wrap-end* #x3FFF8 (il 3 1) (ai 3 3 2))
(defprogram *wrap-start* 0 (a 4 3 3) (stop #x22))

;; native instructions, then a stop: the resume address the stop leaves
;; (pc, npc) must be the interpreter's
(defprogram *native-stop* #x6000 (il 3 5) (ai 3 3 1) (a 4 3 3) (stop #x31) (il 5 9) (stop #x32))

;; the same through the MFC: a DMA get of 16 bytes (stop 3) from main memory
;; at 0x30000 over the cached block, its tag waited for, then a branch to it.
;; A channel is always a call into the machine: the interpreter's path
(defprogram *dmacache* 0
  (ila 1 patch) (wrch 16 1) (il 2 0) (wrch 17 2) (ilhu 3 3) (wrch 18 3)
  (il 4 16) (wrch 19 4) (il 5 0) (wrch 20 5) (il 6 #x40) (wrch 21 6)
  (il 7 1) (wrch 22 7) (il 8 2) (wrch 23 8) (rdch 9 24)
  (br patch)
  (:align 16)
  patch (stop 2) (nop) (nop) (nop))
(defprogram *newcode* 0 (stop 3) (nop) (nop) (nop))

;; a link made, then the code it leads to rewritten under it by DMA: the loop's block (ai, br) links
;; to body's block and body's back to it, so two laps run chained; then a DMA get puts ai 4 4 100
;; over body's first word and two more laps run. The loop's exit still names the old body, filled in
;; the epoch before the get: it must not be followed (r4 ends at 1 + 1 + 100 + 100 = 202, stop 0x33)
(defprogram *stalelink* 0
  (il 3 0) (il 4 0) (il 10 2)
  loop (ai 3 3 1) (br body)
  (:align 16)
  body (ai 4 4 1) (nop) (nop) (nop) (ceq 5 3 10) (brz 5 loop)
  (ila 1 body) (wrch 16 1) (il 2 0) (wrch 17 2) (ilhu 6 3) (wrch 18 6)
  (il 7 16) (wrch 19 7) (il 8 0) (wrch 20 8) (il 9 #x40) (wrch 21 9)
  (il 11 1) (wrch 22 11) (il 12 2) (wrch 23 12) (rdch 13 24)
  (ai 10 10 2) (ceqi 14 10 4) (brnz 14 loop)
  (stop #x33))
(defprogram *newbody* 0 (ai 4 4 100) (nop) (nop) (nop))

;; a compare whose result the block reads again: r3, r10 and r5 are each named twice in the first block, so each
;; gets a vector alias (vec.lisp), from xmm16 up on a host with AVX-512VL. ceq's plan is VPCMPEQD, whose xmm
;; result has a VEX form alone: it is made below xmm16 and moved into r5's alias (gen.lisp). The words are
;; equal: no branch, stop 34h
(defprogram *cmpreuse* 0
  (il 3 2) (il 10 2) (ceq 5 3 10) (brz 5 bad) (stop #x34)
  bad (stop #x35))

(defmacro stqd-path ()
  "the path a stqd takes in this build: its plan's, or the interpreter's"
  (if (member "STQD" (mapcar #'symbol-name (spu-rec-covered-names)) :test #'string=)
      "a native store"
      "an interpreted store"))

(defprogram *job-a* #x4C00 (il 3 1) (ai 3 3 2) (a 4 3 3) (stop #x20))
(defprogram *job-b* #x4C00 (il 3 7) (sf 4 3 3) (ceqi 5 4 0) (stop #x21))

;; doubles in each of the four roundings that the FPSCR has for them (its RN0 and RN1): a plan holds for the nearest
;; alone and tests the FPSCR before it (a seed), so in the other three the interpreter runs each of these, from the
;; block's cold end or in line. The step it calls is the SPU's own, on a machine whose first CPU is another
(defmacro defdoubles (name origin)
  `(defprogram ,name ,origin
     (ilhu 1 #x3FF1) (iohl 1 #x2345) (ilhu 2 #x3C9A) (iohl 2 #x5678) (ilhu 3 #xBFE7) (iohl 3 #x1357)
     ,@(loop for rn in '(0 #x500 #xA00 #xF00) for r from 10 by 10
             append `((il 5 ,rn) (fscrwr 5) (dfa ,r 1 2) (dfs ,(+ r 1) 1 2) (dfm ,(+ r 2) 1 3) (ori ,(+ r 3) 2 0)
                      (dfma ,(+ r 3) 1 3) (ori ,(+ r 4) 2 0) (dfnms ,(+ r 4) 3 1) (dfa ,(+ r 5) ,r ,(+ r 4))))
     (stop #x58)))
(defdoubles *doubles* 0)
(defdoubles *doubles-in-line* #x1000)

;; interrupts: the vector at 0, the program from 4. The mailbox's event
;; enabled, then the interrupts (bi with its E bit); the handler reads the
;; word, acknowledges and returns with the interrupts enabled
(defprogram *intr* 0
  (br handler)
  (il 1 #x10) (wrch 1 1) (ila 2 spin) (bi 2 :rb 16)
  spin (brz 3 spin)
  (rdch 20 13) (stop #x41)
  handler (rdch 11 0) (rdch 12 29) (wrch 2 11) (rdch 14 15) (ai 3 3 1) (iret :rb 16))

;; a getl of three elements, the first two with the stall-and-notify flag:
;; the handler acknowledges each stall, the program waits for the tag group
(defprogram *stall* 0
  (br handler)
  (il 1 2) (wrch 1 1) (ila 2 on) (bi 2 :rb 16)
  on (ila 1 #x3000) (wrch 16 1) (ila 3 #x2000) (wrch 18 3) (il 4 24) (wrch 19 4)
  (il 5 5) (wrch 20 5) (il 6 #x44) (wrch 21 6)
  (il 7 #x20) (wrch 22 7) (il 8 2) (wrch 23 8) (rdch 24 24)
  (lqa 40 #x3000) (lqa 41 #x3010) (lqa 42 #x3020)
  (stop #x42)
  handler (rdch 11 0) (rdch 12 25) (wrch 2 11) (ai 10 10 1)
  (rdch 14 15) (il 15 5) (wrch 26 15) (iret :rb 16))
(defprogram *stall-list* #x2000 (:word #x80000010 #x50000 #x80000010 #x50010 #x00000010 #x50020))

;; the decrementer's interrupt out of a loop of one instruction; the
;; handler sends the program on through SRR0. An SPU alone counts its time
;; by the instructions it ran, and a block's are counted at its end: the
;; write and the read of the decrementer are each the first instruction of
;; a block, and the loop a block of one, so that both runs read one time
(defprogram *dec* 0
  (br handler)
  (il 2 #x20) (il 1 20) (wrch 1 2) (wrch 7 1) (wrch 2 2) (ila 2 spin) (bi 2 :rb 16)
  spin (br spin)
  out (rdch 21 8) (stop #x43)
  handler (rdch 11 0) (wrch 2 11) (rdch 14 15) (ila 15 out) (wrch 14 15) (ai 3 3 1) (iret))

;; bisled with the mailbox's event let through and none pending: the next instruction, its link written; the
;; same with the link register its own target (the old target is the one read); run again from the first bisled
;; with a word in the mailbox, it branches
(defprogram *bisled* 0
  (il 1 #x10) (wrch 1 1)
  (ila 2 seen) (bisled 5 2) (il 20 1)
  (ila 6 seen) (bisled 6 6) (il 21 1)
  (stop #x51)
  seen (rdch 12 29) (stop #x52))

;; bisled on the decrementer's event: its read of the pending events looks for the underflow. The write of the
;; decrementer and each bisled are the first instruction of a block (the write of the mask ends the block before
;; the one, the write of the decrementer and the branch back the block before the other), as *dec*'s, so that both
;; runs read one time
(defprogram *bisled-dec* 0
  (il 1 #x20) (il 3 20) (ila 2 seen) (wrch 1 1) (wrch 7 3)
  top (bisled 5 2) (br top)
  seen (rdch 11 0) (stop #x53))

;; decrementer polling with interrupts off (spu-ie = 0): first waits on
;; SPU_EVENT_TM via rchcnt/rdch SPU_RdEventStat, then polls SPU_RdDec until
;; it reaches or passes 0
(defprogram *dec-poll* 0
  (il 1 #x20) (il 2 20) (wrch 1 1) (wrch 7 2) (wrch 2 1)
  poll (rchcnt 4 0) (brz 4 poll)
  (rdch 11 0) (il 2 12) (wrch 2 11) (wrch 7 2)
  dloop (rdch 5 8) (cgti 6 5 0) (brnz 6 dloop)
  (stop #x54))

;; chaining with spu-ie = 0 while an unmasked mailbox event is already pending:
;; the 10-lap loop chains (linked > 0) and matches the interpreter, then bie
;; (E=1, D=0) exits to take the pending interrupt immediately at SRR0 = target
(defprogram *chain-ie0* 0
  (br handler)
  (il 1 #x10) (wrch 1 1) (il 3 0)
  loop (ai 3 3 1) (ceqi 5 3 10) (brz 5 loop)
  (ila 2 target) (bi 2 :rb 16)
  target (il 9 #x99) (stop #x55)
  handler (rdch 11 0) (rdch 12 29) (wrch 2 11) (rdch 14 15) (ai 4 4 1) (iret))

;; the single-precision operations on every pair of six edge quadwords, the second turned by a word each lap: a lane that
;; the host's own operation cannot give (a denormal, an overflow, exponent 255, an exact zero) sends the instruction to
;; its plan of every case in the block's cold end, which keeps the FPSCR's flags. fscrrd reads them behind the six, and
;; again behind a write of the FPSCR between two operations; the last quadword's lanes with themselves are all ordinary
(defprogram *floats* 0
  (ila 10 edges) (il 11 0) (il 14 0)
  first (il 12 0) (lqx 1 10 11) (rotqbyi 3 1 8)
  second (il 13 0) (lqx 2 10 12)
  turn (fa 20 1 2) (fs 21 1 2) (fm 22 1 2) (fma 23 1 2 3) (fms 24 1 2 3) (fnms 25 1 2 3)
  (fscrrd 26) (fa 27 22 20) (fscrwr 14) (fm 28 23 2) (fscrrd 29)
  (xor 30 30 20) (xor 31 31 21) (xor 32 32 22) (xor 33 33 23) (xor 34 34 24) (xor 35 35 25) (xor 36 36 27) (xor 37 37 28)
  (or 38 38 26) (or 39 39 29)
  (rotqbyi 2 2 4) (ai 13 13 1) (ceqi 15 13 4) (brz 15 turn)
  (ai 12 12 16) (ceqi 15 12 96) (brz 15 second)
  (ai 11 11 16) (ceqi 15 11 96) (brz 15 first)
  (stop #x56)
  (:align 16)
  edges (:quad #x000000008000000000000001807FFFFF) (:quad #x00800000808000000080000133800001)
  (:quad #x3F800000BF800000BF8000013FFFFFFF) (:quad #x7F0000007F7FFFFFFF7FFFFF7F800000)
  (:quad #xFF8000007FFFFFFFFFC0000040490FDB) (:quad #x3F8CCCCD40A00000C12000003E99999A))

;; random programs of floats among integers: long straight pieces, so that a block holds many checks and more registers
;; than the host has; sources and target may be one register; loads, stores, the FPSCR read and written in between; a
;; branch to the next instruction now and then ends a block without changing the way. Each goes round three times. In the
;; programs from +NMIXED+ on every single's result is too large for the host's own operation, by its operands (r81 to r84
;; huge, r85 to r88 huge and negative): each check fails, among as many live registers
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +nmixed+ 24)
  (defconstant +nmissed+ 12)
  (defconstant +mixed-words+ 512)
  (defvar *mixed-seed* 20261229)
  (defun mixed-draw (n)
    "a deterministic pseudo-random integer below N (the same in every Lisp)"
    (setq *mixed-seed* (ldb (byte 64 0) (+ (* *mixed-seed* 6364136223846793005) 1442695040888963407)))
    (mod (ash *mixed-seed* -24) n))
  (defun mixed-pick (l) (nth (mixed-draw (length l)) l))
  (defun missed-insn (rt)
    "a single whose result is at least 2^127 in magnitude in every lane, into RT"
    (flet ((p () (+ 81 (mixed-draw 4))) (n () (+ 85 (mixed-draw 4))))
      (ecase (mixed-draw 6)
        (0 `(fa ,rt ,(p) ,(p))) (1 `(fs ,rt ,(p) ,(n))) (2 `(fm ,rt ,(p) ,(n)))
        (3 `(fma ,rt ,(p) ,(p) ,(p))) (4 `(fms ,rt ,(p) ,(p) ,(n))) (5 `(fnms ,rt ,(p) ,(p) ,(n))))))
  (defun mixed-insn (regs k miss)
    "one instruction on the first REGS registers from r1, a single one that fails its check with MISS; K numbers a label it
     may need"
    (flet ((r () (1+ (mixed-draw regs))))
      (let ((d (mixed-draw 100)))
        (cond ((and miss (< d 52)) (list (missed-insn (r))))
              ((< d 34) (list (list (mixed-pick '(fa fs fm)) (r) (r) (r))))
              ((< d 52) (list (list (mixed-pick '(fma fms fnms)) (r) (r) (r) (r))))
              ((< d 57) (list (list (mixed-pick '(dfa dfs dfm dfma dfms dfnms dfnma)) (r) (r) (r))))
              ((< d 60) (list (list (mixed-pick '(frest frsqest fesd frds)) (r) (r))))
              ((< d 64) (list (list (mixed-pick '(cflts cfltu csflt cuflt)) (r) (r) (mixed-draw 33))))
              ((< d 68) (list (list (mixed-pick '(fcgt fceq fcmgt fcmeq fi)) (r) (r) (r))))
              ((< d 78) (list (list (mixed-pick '(a sf and or xor cgt clgt ceq mpy shl)) (r) (r) (r))))
              ((< d 81) (list (list (mixed-pick '(selb shufb mpya)) (r) (r) (r) (r))))
              ((< d 91) (list (list 'lqd (r) (* 16 (mixed-draw 48)) 90)))
              ((< d 95) (list (list 'stqd (r) (* 16 (+ 48 (mixed-draw 16))) 90)))
              ((< d 97) (list (list 'fscrrd (r))))
              ((< d 98) (list (list 'fscrwr (r))))
              (t (let ((l (intern (format nil "NEXT~D" k)))) (list (list 'brz (r) l) l)))))))
  (defun mixed-program (n)
    (let ((regs (nth (mod n 4) '(5 11 24 60))))
      `((ila 90 #x10000) (il 91 3)
        (ilhu 81 #x7F80) (ilhu 82 #x7F90) (ilhu 83 #x7FC0) (ilhu 84 #x7FFF)
        (ilhu 85 #xFF80) (ilhu 86 #xFF90) (ilhu 87 #xFFC0) (ilhu 88 #xFFFF)
        ,@(loop for r from 1 to regs collect `(lqd ,r ,(* 16 (mixed-draw 48)) 90))
        again
        ,@(loop for k below 420 append (mixed-insn regs k (>= n +nmixed+)))
        (ai 91 91 -1) (brnz 91 again) (stop #x57))))
  (defun mixed-word (i)
    "a word of the data: three of four an ordinary single, the others an edge or any bits"
    (declare (ignorable i))
    (case (mixed-draw 8)
      (0 (mixed-pick '(0 #x80000000 1 #x807FFFFF #x00800000 #x7F7FFFFF #x7F800000 #xFF800000 #x7FFFFFFF #xFFC00000 #x7F000000)))
      (1 (mixed-draw #x100000000))
      (t (logior (ash (mixed-draw 2) 31) (ash (+ 117 (mixed-draw 21)) 23) (mixed-draw #x800000))))))

(defmacro define-mixed ()
  (let ((words (loop for n below (+ +nmixed+ +nmissed+)
                     for w = (isa.spu:spu-assemble (sublis-spu (mixed-program n)) :origin 0)
                     do (unless (<= (length w) +mixed-words+) (error "a random program of ~D words, over ~D" (length w) +mixed-words+))
                     append (append w (loop repeat (- +mixed-words+ (length w)) collect 0))))
        (data (loop for i below 256 collect (mixed-word i))))
    `(progn
       (declaim (type (simple-array u32 (,(* (+ +nmixed+ +nmissed+) +mixed-words+))) *mixed*) (type (simple-array u32 (256)) *mixed-data*))
       (defparameter *mixed* (make-array ,(* (+ +nmixed+ +nmissed+) +mixed-words+) :element-type '(unsigned-byte 32) :initial-contents ',words))
       (defparameter *mixed-data* (make-array 256 :element-type '(unsigned-byte 32) :initial-contents ',data)))))
(define-mixed)

(declaim (type (simple-array isa.spu:spu (2)) *ref* *rec*))
(defparameter *ref* (let ((v (make-array 2))) (dotimes (i 2 v) (setf (aref v i) (isa.spu:make-spu)))))
(defparameter *rec* (let ((v (make-array 2))) (dotimes (i 2 v) (setf (aref v i) (isa.spu:make-spu)))))

(declaim (type isa.spu:spu *zero*))
(defparameter *zero* (isa.spu:make-spu) "a cleared SPU")

(defun mem-setup ()
  (dotimes (i 8) (mem-write 32 (+ #x10000 (* 4 i)) (* #x01010101 (+ i 1))))
  (dotimes (i 12) (mem-write 32 (+ #x50000 (* 4 i)) (+ #x11110000 i))))

(defun say-some (what bytes)
  (declare (type string what) (type u32 bytes))
  (host-write-string what)
  (host-write-string (if (= bytes 0) "none" "some")))

(defun say-code (at)
  "which blocks' code the region holds and the run made, by how they are found. Not how much of it: that is the
   host's selection, which another x86-64 processor makes otherwise"
  (declare (type string at))
  (host-write-string "code ") (host-write-string at)
  (say-some ": held, by address " (aref *rec-used-by* +rec-by-address+))
  (say-some ", by content " (aref *rec-used-by* +rec-by-content+))
  (host-write-string "; blocks in the table ") (host-write-udec *rec-held*)
  (say-some "; made, by address " (aref *rec-made-by* +rec-by-address+))
  (say-some ", by content " (aref *rec-made-by* +rec-by-content+))
  (host-newline))

(defun compare (inst ran-ref ran-rec)
  "the two SPUs of instance INST after their runs: said, and whether they agree"
  (declare (type u32 inst) (type u64 ran-ref ran-rec))
  (host-write-string " ran ") (host-write-udec ran-ref)
  (host-write-string " status ") (host-write-hex (isa.spu:spu-status (aref *ref* inst)) 2)
  (host-write-string " pc ") (host-write-hex (isa.spu:spu-pc (aref *ref* inst)) 5)
  (if (and (= ran-ref ran-rec) (spu-mirror-same (aref *rec* inst) (aref *ref* inst)))
      (host-write-string " same")
      (progn (host-write-string " DIFFER: rec ran ") (host-write-udec ran-rec)))
  (host-newline)
  nil)

(defun run-both (inst start limit)
  "both SPUs of INST from START for LIMIT, then compared"
  (declare (type u32 inst start) (type u64 limit))
  (isa.spu:spu-start (aref *ref* inst) start)
  (isa.spu:spu-start (aref *rec* inst) start)
  (compare inst (isa.spu:spu-run (aref *ref* inst) limit) (spu-rec-run (aref *rec* inst) inst limit)))

(defun fresh (inst)
  "both SPUs of INST cleared, the table told"
  (declare (type u32 inst))
  (spu-mirror-copy (aref *ref* inst) *zero*)
  (spu-mirror-copy (aref *rec* inst) *zero*)
  (lcode-wrote inst 0 #x40000))

(defmacro program (inst words &optional (at 0))
  "the words of WORDS (DEFPROGRAM) into both SPUs of INST at AT, the table told"
  (let ((n (get words 'words)))
    `(progn (dotimes (i ,n)
              (isa.spu:spu-ls-store (aref *ref* ,inst) (+ ,at (* 4 i)) 4 (aref ,words i))
              (isa.spu:spu-ls-store (aref *rec* ,inst) (+ ,at (* 4 i)) 4 (aref ,words i)))
            (lcode-wrote ,inst ,at ,(* 4 n)))))

(defun mixed (n)
  "random program N in both SPUs of instance 0 -> whether they end alike"
  (declare (type u32 n))
  (fresh 0)
  (dotimes (s 2)
    (let ((cpu (if (= s 0) (aref *ref* 0) (aref *rec* 0))))
      (dotimes (i +mixed-words+) (isa.spu:spu-ls-store cpu (* 4 i) 4 (aref *mixed* (+ (* n +mixed-words+) i))))
      (dotimes (i 256) (isa.spu:spu-ls-store cpu (+ #x10000 (* 4 i)) 4 (aref *mixed-data* i)))))
  (lcode-wrote 0 0 #x20000)
  (isa.spu:spu-start (aref *ref* 0) 0)
  (isa.spu:spu-start (aref *rec* 0) 0)
  (let ((a (isa.spu:spu-run (aref *ref* 0) 100000)) (b (spu-rec-run (aref *rec* 0) 0 100000)))
    (declare (type u64 a b))
    (if (and (= a b) (= (isa.spu:spu-stop-code (aref *ref* 0)) #x57) (spu-mirror-same (aref *rec* 0) (aref *ref* 0)))
        t
        (progn (host-write-string "  random program ") (host-write-udec n) (host-write-string ":") (compare 0 a b) nil))))

(defmacro single-interp-runs ()
  "how often the interpreter ran one of the six singles for a block"
  `(+ ,@(loop for n in '("FA" "FS" "FM" "FMA" "FMS" "FNMS")
              collect `(aref *spu-rec-interp-counts* ,(insn-index (find n (isa-insn-list 'isa.spu::spu) :key (lambda (i) (symbol-name (insn-name i)))
                                                                              :test #'string=))))))

;; the singles on many operands, four a round, every result mixed into a sum of its own. A fraction rounded by a large
;; constant, whose low bits a program then takes as an integer (a table's index): i / 8 and i / 10 for the i of a range
;; around 0, with 2^23, 1.5 * 2^23 and - 1.5 * 2^23. And operands of any bits, as they come and with exponents near 127
(defprogram *sweep-round* 0
  (ilhu 20 #x4B00) (ilhu 21 #x4B40) (ilhu 22 #xCB40)
  (ilhu 24 #x3DCC) (iohl 24 #xCCCD)
  (ila 1 index) (lqd 1 0 1) (ilhu 2 #xFFFE) (a 1 1 2) (il 2 4) (ilhu 91 1)
  again
  (csflt 3 1 0) (csflt 4 1 3) (fm 5 3 24)
  (fa 6 4 20) (fa 7 4 21) (fa 8 4 22) (fs 9 4 21) (fs 10 21 4)
  (fa 11 5 20) (fa 12 5 21) (fs 13 5 22) (fs 14 22 5)
  (fma 15 3 24 21) (fms 16 3 24 21) (fnms 17 3 24 21) (fma 18 3 24 22) (fs 19 7 21)
  (roti 30 30 1) (a 30 30 6) (roti 31 31 1) (a 31 31 7) (roti 32 32 1) (a 32 32 8) (roti 33 33 1) (a 33 33 9)
  (roti 34 34 1) (a 34 34 10) (roti 35 35 1) (a 35 35 11) (roti 36 36 1) (a 36 36 12) (roti 37 37 1) (a 37 37 13)
  (roti 38 38 1) (a 38 38 14) (roti 39 39 1) (a 39 39 15) (roti 40 40 1) (a 40 40 16) (roti 41 41 1) (a 41 41 17)
  (roti 42 42 1) (a 42 42 18) (roti 43 43 1) (a 43 43 19)
  (a 1 1 2) (ai 91 91 -1) (brnz 91 again) (stop #x58)
  (:align 16)
  index (:quad #x00000000000000010000000200000003))
(defprogram *sweep-bits* 0
  (ila 1 seed) (lqd 3 0 1) (lqd 4 16 1) (lqd 5 32 1) (ilhu 20 #x83FF) (iohl 20 #xFFFF) (ilhu 21 #x3C00) (ilhu 91 1)
  again
  (shli 6 3 13) (xor 3 3 6) (rotmi 6 3 -17) (xor 3 3 6) (shli 6 3 5) (xor 3 3 6)
  (shli 6 4 13) (xor 4 4 6) (rotmi 6 4 -17) (xor 4 4 6) (shli 6 4 5) (xor 4 4 6)
  (shli 6 5 13) (xor 5 5 6) (rotmi 6 5 -17) (xor 5 5 6) (shli 6 5 5) (xor 5 5 6)
  (and 7 3 20) (or 7 7 21) (and 8 4 20) (or 8 8 21) (and 9 5 20) (or 9 9 21)
  (fa 10 7 8) (fs 11 7 8) (fm 12 7 8) (fma 13 7 8 9) (fms 14 7 8 9) (fnms 15 7 8 9)
  (roti 30 30 1) (a 30 30 10) (roti 31 31 1) (a 31 31 11) (roti 32 32 1) (a 32 32 12)
  (roti 33 33 1) (a 33 33 13) (roti 34 34 1) (a 34 34 14) (roti 35 35 1) (a 35 35 15)
  (br other)
  other
  (fa 10 3 4) (fs 11 4 5) (fm 12 3 5) (fma 13 3 4 5) (fms 14 4 5 3) (fnms 15 5 3 4)
  (roti 36 36 1) (a 36 36 10) (roti 37 37 1) (a 37 37 11) (roti 38 38 1) (a 38 38 12)
  (roti 39 39 1) (a 39 39 13) (roti 40 40 1) (a 40 40 14) (roti 41 41 1) (a 41 41 15)
  (ai 91 91 -1) (brnz 91 again) (stop #x59)
  (:align 16)
  seed (:quad #x9E3779B97F4A7C15F39CC0605CEDC834) (:quad #x1082276BF3A27251F86C6A11D0C18E95)
       (:quad #x2767F0B153D27B7F0347045B5BF1827F))

;; for each of the six singles an operand of the exponent 255, a result past the greatest single, a denormal operand and a
;; result flushed, which leave the host's operation (one step of the interpreter each, where the cold end emits no plan);
;; then an exact zero, which does not
(defprogram *leaves* 0
  (ilhu 2 #x3F80) (ilhu 3 #x7F80) (ilhu 4 #x7F00) (ilhu 5 #x0040) (ilhu 6 #x0080) (ilhu 7 #x00C0) (ilhu 8 #x2000)
  (ilhu 9 #x1F80) (ilhu 10 #x8080) (ilhu 11 #xFF00) (il 12 0)
  (fa 30 2 3) (fa 31 4 4) (fa 32 2 5) (fa 33 7 10) (fa 34 4 11)
  (fs 35 2 3) (fs 36 4 11) (fs 37 2 5) (fs 38 7 6) (fs 39 4 4)
  (fm 40 2 3) (fm 41 4 4) (fm 42 2 5) (fm 43 9 8) (fm 44 2 12)
  (fma 45 2 2 3) (fma 46 4 4 2) (fma 47 2 2 5) (fma 48 2 7 10) (fma 49 4 2 11)
  (fms 50 2 2 3) (fms 51 4 4 2) (fms 52 2 2 5) (fms 53 2 7 6) (fms 54 4 2 4)
  (fnms 55 2 2 3) (fnms 56 4 4 2) (fnms 57 2 2 5) (fnms 58 2 7 6) (fnms 59 4 2 4)
  (stop #x5A))

;; a denormal operand raises its flag once and no more: in an operation behind the first that reads the register; behind a
;; write of the flags, though the register is as it was; behind a write of the register, by a load and by an operation of the
;; six too; and in the lane that has it alone
(defprogram *known* 0
  (ilhu 2 #x3F80) (ilhu 5 #x0040) (il 12 0) (ila 7 one) (lqd 8 0 7) (ori 9 2 0)
  (fscrwr 12) (fa 30 2 2) (fa 31 5 2) (fscrrd 40) (fa 32 5 2) (fscrrd 41)
  (fscrwr 12) (fa 33 5 2) (fscrrd 42) (nop) (lnop) (fm 34 5 5) (fscrrd 43)
  (fscrwr 12) (fm 35 9 2) (lqd 9 0 7) (fm 36 9 2) (fscrrd 44) (fms 37 2 9 8) (fscrrd 45)
  (fscrwr 12) (fnms 38 2 2 9) (fa 38 38 38) (fs 9 2 2) (fma 39 9 2 2) (fscrrd 46)
  (fscrwr 12) (fma 5 5 2 2) (fa 5 5 5) (fscrrd 47) (fs 5 5 5) (fa 5 5 2) (fscrrd 48)
  (stop #x5B)
  (:align 16)
  one (:quad #x3F8000003F800000000000013F800000))

;; five that read the same register, with another written between them, and with that one: only then is it tested again
(defprogram *fa-again* 0 (fa 10 2 3) (a 4 4 5) (fa 11 2 3) (a 4 4 5) (fa 12 2 3) (a 4 4 5) (fa 13 2 3)
  (a 4 4 5) (fa 14 2 3) (stop #x5C))
(defprogram *fa-anew* 0 (fa 10 2 3) (a 2 4 5) (fa 11 2 3) (a 2 4 5) (fa 12 2 3) (a 2 4 5) (fa 13 2 3)
  (a 2 4 5) (fa 14 2 3) (stop #x5C))
(defprogram *fm-again* 0 (fm 10 2 3) (a 4 4 5) (fa 11 10 2) (a 4 4 5) (fa 12 10 2) (a 4 4 5) (fa 13 10 2)
  (a 4 4 5) (fa 14 10 2) (stop #x5C))
(defprogram *fm-anew* 0 (fm 10 2 3) (a 2 4 5) (fa 11 10 2) (a 2 4 5) (fa 12 10 2) (a 2 4 5) (fa 13 10 2)
  (a 2 4 5) (fa 14 10 2) (stop #x5C))
(defmacro code-made (words)
  "the bytes of code that the blocks of WORDS (DEFPROGRAM) take"
  `(let ((made (aref *rec-made-by* +rec-by-content+)))
     (declare (type u64 made))
     (fresh 0) (program 0 ,words)
     (isa.spu:spu-start (aref *rec* 0) 0)
     (spu-rec-run (aref *rec* 0) 0 1000)
     (wrap 32 (- (aref *rec-made-by* +rec-by-content+) made))))
(defun tested-once ()
  "is a register tested for denormals once, where this build keeps their flag, until it is written, a product's too?"
  (rec-reset)
  (let ((fa0 (code-made *fa-again*)) (fa1 (code-made *fa-anew*)) (fm0 (code-made *fm-again*)) (fm1 (code-made *fm-anew*)))
    (declare (type u32 fa0 fa1 fm0 fm1))
    ;; four tests are twelve instructions and more; the registers' numbers and the blocks' alignment alone move the length
    ;; by one line of 32 bytes
    (let ((fa (if (>= fa1 (+ fa0 64)) 1 0)) (fm (if (>= fm1 (+ fm0 64)) 1 0)) (want (if (build-has :hle) 0 1)))
      (declare (type u8 fa fm want))
      (host-write-string "  a register that was read is tested again only once it was written: ")
      (if (and (= fa want) (= fm want))
          (host-write-string "as this build keeps the flag")
          (progn (host-write-string "NO:") (host-write-char 32) (host-write-udec fa0) (host-write-char 32) (host-write-udec fa1)
                 (host-write-char 32) (host-write-udec fm0) (host-write-char 32) (host-write-udec fm1)))
      (host-newline)))
  nil)

(defun leaves-counted ()
  "*LEAVES* run with the interpreter in the exact plan's place: is each reason counted as often as this build has it?"
  (rec-reset)
  (setq *rec-cold-exact* 0)
  (dotimes (k (length *spu-rec-leaves*)) (setf (aref *spu-rec-leaves* k) 0))
  (host-write-string "the singles that leave the host's operation:") (fresh 0) (program 0 *leaves*) (run-both 0 0 1000)
  (setq *rec-cold-exact* 1)
  (rec-reset)
  (let ((ok 1) (flags (if (build-has :hle) 0 1)))
    (declare (type u8 ok) (type u64 flags))
    ;; for each: another reason, large, denormal, small. The denormal operand is one register: it leaves in the first that
    ;; reads it, FA, and then only in FM, whose result with it is small
    (dotimes (k 6)
      (unless (and (= (aref *spu-rec-leaves* (* 4 k)) 0) (= (aref *spu-rec-leaves* (+ (* 4 k) 1)) 2)
                   (= (aref *spu-rec-leaves* (+ (* 4 k) 2)) (if (or (= k 0) (= k 2)) flags 0))
                   (= (aref *spu-rec-leaves* (+ (* 4 k) 3)) flags))
        (setq ok 0)))
    (host-write-string "  counted by reason: ")
    (if (= ok 1) (progn (host-write-string "as this build has them") (host-newline)) (spu-rec-say-leaves)))
  nil)

(defun mixed-all (check first n)
  "the N random programs from FIRST on, each block checked (CHECK 1) or not: how many end alike"
  (declare (type u8 check) (type u32 first n))
  (let ((same 0))
    (declare (type u32 same))
    (spu-rec-set-lockstep check)
    (dotimes (i n) (when (mixed (+ first i)) (setq same (+ same 1))))
    (when (/= first 0) (host-write-string "every single's check fails, "))
    (host-write-string (if (= check 1) "random programs of floats and integers, each block checked: "
                           "the same with no check: "))
    (host-write-udec same) (host-write-string " of ") (host-write-udec n) (host-write-string " end alike") (host-newline))
  nil)

(define-entry main "main" ()
  (mem-setup)
  (spu-rec-set-lockstep 1)
  (host-write-string "loop:") (fresh 0) (program 0 *loop*) (run-both 0 0 10000)
  (host-write-string "loop, budget 7:") (fresh 0) (program 0 *loop*) (run-both 0 0 7)
  (host-write-string "  then on:") (compare 0 (isa.spu:spu-run (aref *ref* 0) 10000)
                                           (spu-rec-run (aref *rec* 0) 0 10000))
  (host-write-string "halt:") (fresh 0) (program 0 *halt*) (run-both 0 0 100)
  (host-write-string "halts not taken, then one:") (fresh 0) (program 0 *halts*) (run-both 0 0 100)
  (host-write-string "stopd:") (fresh 0) (program 0 *stopd*) (run-both 0 0 100)
  (host-write-string "  its code ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "invalid word:") (fresh 0) (program 0 *invalid*) (run-both 0 0 100)
  (host-write-string "dma, stalls:") (fresh 0) (program 0 *dma*) (run-both 0 0 1000)
  (isa.spu::spu-write-in-mbox (aref *ref* 0) #xCAFE)
  (isa.spu::spu-write-in-mbox (aref *rec* 0) #xCAFE)
  (host-write-string "  resumed:") (compare 0 (isa.spu:spu-run (aref *ref* 0) 1000)
                                           (spu-rec-run (aref *rec* 0) 0 1000))
  (let ((told (lcode-told)) (epochs (lcode-bumps)))
    (host-write-string "data stores:") (fresh 0) (program 0 *datastores*) (run-both 0 0 2000)
    (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
    (host-write-string ", writes told ") (host-write-udec (- (lcode-told) told))
    (host-write-string ", new epochs ") (host-write-udec (- (lcode-bumps) epochs)) (host-newline))
  (host-write-string "store into the next block:") (fresh 0) (program 0 *smc*) (run-both 0 0 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  ;; no check: the table hears of the store through the hook alone
  (spu-rec-set-lockstep 0)
  (host-write-string "a cached block, then ") (host-write-string (stqd-path))
  (host-write-string " over it, no check:") (fresh 0) (program 0 *recache*)
  (run-both 0 #x10 100)
  (host-write-string "  first stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "  store, then the block:") (run-both 0 0 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "a cached block, then a DMA get over it, no check:") (fresh 0) (program 0 *dmacache*)
  (dotimes (i 4) (mem-write 32 (+ #x30000 (* 4 i)) (aref *newcode* i)))
  (run-both 0 #x50 100)
  (host-write-string "  first stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "  the get, then the block:") (run-both 0 0 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (spu-rec-set-lockstep 1)
  (host-write-string "a block rewriting itself:") (fresh 0) (program 0 *self*) (run-both 0 0 1000)
  (host-write-string "  r4 ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 4)))
  (host-write-string ", stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "a compare's result read again in its block:") (fresh 0) (program 0 *cmpreuse*)
  (run-both 0 0 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "a link, then DMA over the block it leads to:") (fresh 0) (program 0 *stalelink*)
  (dotimes (i 4) (mem-write 32 (+ #x30000 (* 4 i)) (aref *newbody* i)))
  (let ((linked (lcode-linked))) (run-both 0 0 1000)
    (host-write-string "  r4 ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 4)))
    (host-write-string ", stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
    (host-write-string ", runs that went on through a link ") (host-write-udec (- (lcode-linked) linked))
    (host-newline))
  ;; the atomic update in each SPU from the same main memory
  (host-write-string "an atomic update:") (fresh 0) (program 0 *atomic*)
  (isa.spu:spu-start (aref *ref* 0) 0) (isa.spu:spu-start (aref *rec* 0) 0)
  (let ((ran (isa.spu:spu-run (aref *ref* 0) 1000)))
    (mem-setup)
    (compare 0 ran (spu-rec-run (aref *rec* 0) 0 1000)))
  (host-write-string "  r7 ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 7)))
  (host-write-string ", memory ") (host-write-hex (mem-read 32 #x10000) 8) (host-newline)
  (mem-setup)
  (host-write-string "native, then a stop:") (fresh 0) (program 0 *native-stop* #x6000)
  (run-both 0 #x6000 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", resumes at ") (host-write-hex (isa.spu:spu-pc (aref *rec* 0)) 5)
  (host-write-string ", npc ") (host-write-hex (isa.spu:spu-npc (aref *rec* 0)) 5) (host-newline)
  (host-write-string "  restarted there:") (run-both 0 (isa.spu:spu-pc (aref *rec* 0)) 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "a block across the end:") (fresh 0) (program 0 *wrap-start* 0)
  (program 0 *wrap-end* #x3FFF8) (run-both 0 #x3FFF8 100)
  ;; two jobs at one address, in turn, in two SPUs
  (host-write-string "job A, SPU 0:") (fresh 0) (program 0 *job-a* #x4C00) (run-both 0 #x4C00 100)
  (host-write-string "job A, SPU 1:") (fresh 1) (program 1 *job-a* #x4C00) (run-both 1 #x4C00 100)
  (host-write-string "job B over A, SPU 0:") (program 0 *job-b* #x4C00) (run-both 0 #x4C00 100)
  (host-write-string "job A again, SPU 0:") (program 0 *job-a* #x4C00) (run-both 0 #x4C00 100)
  (host-write-string "interrupts, the program spins:") (fresh 0) (program 0 *intr*) (run-both 0 4 50)
  (isa.spu::spu-write-in-mbox (aref *ref* 0) #xF00D)
  (isa.spu::spu-write-in-mbox (aref *rec* 0) #xF00D)
  (host-write-string "  a mailbox word:") (compare 0 (isa.spu:spu-run (aref *ref* 0) 1000)
                                                   (spu-rec-run (aref *rec* 0) 0 1000))
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", handler runs ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 3)))
  (host-write-string ", word ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 12)) 8)
  (host-write-string ", SRR0 ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 14)) 5)
  (host-write-string ", enabled ") (host-write-udec (isa.spu:spu-ie (aref *rec* 0))) (host-newline)
  (host-write-string "a list's stalls by interrupt:") (fresh 0) (program 0 *stall*) (program 0 *stall-list* #x2000)
  (run-both 0 4 1000)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", handler runs ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 10)))
  (host-write-string ", third element ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 42)) 8)
  (host-write-string ", queue ") (host-write-udec (isa.spu:spu-mfc-qcount (aref *rec* 0))) (host-newline)
  (host-write-string "the decrementer's interrupt:") (fresh 0) (program 0 *dec*) (run-both 0 4 1000)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", handler runs ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 3)))
  (host-write-string ", SRR0 ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 14)) 5)
  (host-newline)
  (host-write-string "bisled, no event:") (fresh 0) (program 0 *bisled*) (run-both 0 0 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", links ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 5)) 5)
  (host-write-string " ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 6)) 5)
  (host-write-string ", went on ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 20)))
  (host-write-string " ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 21))) (host-newline)
  (isa.spu::spu-write-in-mbox (aref *ref* 0) #xBEEF)
  (isa.spu::spu-write-in-mbox (aref *rec* 0) #xBEEF)
  (host-write-string "  a mailbox word, from the first bisled:") (run-both 0 8 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", word ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 12)) 8)
  (host-write-string ", link ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 5)) 5) (host-newline)
  (host-write-string "bisled on the decrementer:") (fresh 0) (program 0 *bisled-dec*) (run-both 0 0 1000)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", events ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 11)) 2)
  (host-write-string ", link ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 5)) 5) (host-newline)
  (host-write-string "decrementer poll with interrupts off:") (fresh 0) (program 0 *dec-poll*) (run-both 0 0 1000)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", events ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 11)) 2) (host-newline)
  (host-write-string "chaining with spu-ie 0 and pending event:") (fresh 0) (program 0 *chain-ie0*)
  (isa.spu::spu-write-in-mbox (aref *ref* 0) #xCAFE)
  (isa.spu::spu-write-in-mbox (aref *rec* 0) #xCAFE)
  (let ((linked (lcode-linked)))
    (run-both 0 4 1000)
    (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
    (host-write-string ", r3 ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 3)))
    (host-write-string ", handler runs ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 4)))
    (host-write-string ", SRR0 ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 14)) 5)
    (host-write-string ", runs that went on through a link ") (host-write-udec (- (lcode-linked) linked))
    (host-newline))
  (host-write-string "lockstep: blocks ") (host-write-udec *spu-rec-checked*)
  (host-write-string ", of them up to a call into the machine ") (host-write-udec *spu-rec-calls*)
  (host-write-string ", mismatches ") (host-write-udec *spu-rec-mismatches*)
  (host-write-string ", stale ") (host-write-udec (lcode-stale-count))
  (host-newline)
  ;; the emitter's guest context follows the guest translated: the SPU's
  ;; after its blocks, the PPU's after one of its own
  (host-write-string "context after the SPU's blocks: gprs ") (host-write-udec *rec-gprs*)
  (host-write-string ", aliases ") (host-write-udec *rec-nalias*)
  (host-write-string ", pc bytes ") (host-write-udec *rec-pc-bytes*) (host-newline)
  (mem-write 32 #x20000 #x7C642A14)          ; add r3, r4, r5
  (mem-write 32 #x20004 #x7C642A14)
  (mem-write 32 #x20008 #x4E800020)          ; blr
  (rec-translate #x20000)
  (host-write-string "after a PPU block: gprs ") (host-write-udec *rec-gprs*)
  (host-write-string ", aliases ") (host-write-udec *rec-nalias*)
  (host-write-string ", pc bytes ") (host-write-udec *rec-pc-bytes*) (host-newline)
  (host-write-string "table: translated ") (host-write-udec *lcode-blocks*)
  (host-write-string ", found by content ") (host-write-udec (lcode-found))
  (host-write-string ", new epochs ") (host-write-udec (lcode-bumps))
  (host-write-string ", blocks run ") (host-write-udec (lcode-entered))
  (host-write-string ", instructions in them ") (host-write-udec (lcode-ran))
  (host-write-string ", natively ") (host-write-udec (lcode-ran-native))
  (host-newline)
  ;; the region holds the SPUs' blocks, found by content, and the PPU's one, by address; none after a reset, the
  ;; made counts kept
  (say-code "at the end")
  (rec-reset)
  (say-code "after a reset")
  ;; after the counted lines: how many of these have code in the other roundings, and how many checks a block holds, and so
  ;; the blocks, is the host's
  (let ((bad *spu-rec-mismatches*))
    (host-write-string "doubles in each rounding, a failed check's fallback in the cold end:") (fresh 0)
    (program 0 *doubles*) (run-both 0 0 1000)
    (host-write-string "  in line:") (program 0 *doubles-in-line* #x1000)
    (setq *rec-tcold-on* 0)
    (run-both 0 #x1000 1000)
    (setq *rec-tcold-on* 1)
    (host-write-string "the singles on edge operands, the FPSCR read:") (fresh 0) (program 0 *floats*) (run-both 0 0 20000)
    (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
    (host-write-string ", the sums' exclusive or ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 30)) 8)
    ;; an hle build leaves the singles' flags out (src/isa/spu/float.lisp); in the others every lane has had all three
    (let ((want (if (build-has :hle) 0 #x0000000700000007)))
      (declare (type u64 want))
      (host-write-string ", flags as this build keeps them: ")
      (host-write-string (if (and (= (ldb (byte 64 64) (aref (isa.spu:spu-gpr (aref *rec* 0)) 38)) want)
                                  (= (ldb (byte 64 0) (aref (isa.spu:spu-gpr (aref *rec* 0)) 38)) want)
                                  (= (ldb (byte 64 64) (aref (isa.spu:spu-gpr (aref *rec* 0)) 39)) want)
                                  (= (ldb (byte 64 0) (aref (isa.spu:spu-gpr (aref *rec* 0)) 39)) want))
                             "yes" "NO")))
    (host-newline)
    (mixed-all 0 0 +nmixed+)
    (mixed-all 0 +nmixed+ +nmissed+)
    ;; a build that keeps the flags has some: a block with every vector register in use writes a single's second plan with the
    ;; whole file to itself, and what that one leaves goes to the interpreter, for no plan behind it finds the registers in place
    (host-write-string "the singles that left both plans of the cold end for the interpreter: ")
    (host-write-string (if (or (= 0 (single-interp-runs)) (not (build-has :hle))) "none where the flags are left out" "some"))
    (host-newline)
    (leaves-counted)
    (host-write-string "a denormal operand's flag:") (fresh 0) (program 0 *known*) (run-both 0 0 1000)
    (tested-once)
    ;; the same programs translated with the cold end off, as where it has no room: each fallback in line
    (rec-reset)
    (setq *rec-tcold-on* 0)
    (host-write-string "each fallback in line, ") (mixed-all 0 0 +nmixed+)
    (host-write-string "each fallback in line, ") (mixed-all 0 +nmixed+ +nmissed+)
    (setq *rec-tcold-on* 1)
    (rec-reset)
    (host-write-string "fractions rounded by a large constant, no check:") (fresh 0) (program 0 *sweep-round*) (run-both 0 0 #x1000000)
    (host-write-string "operands of any bits, no check:") (fresh 0) (program 0 *sweep-bits*) (run-both 0 0 #x1000000)
    (mixed-all 1 0 +nmixed+)
    (mixed-all 1 +nmixed+ +nmissed+)
    (host-write-string "  mismatches ") (host-write-udec (- *spu-rec-mismatches* bad)) (host-newline)))

#-ctil (main)
