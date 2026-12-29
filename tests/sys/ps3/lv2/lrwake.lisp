;; an SPU that sleeps until its reservation is lost, after spucas.lisp, on
;; host threads: the SPU reserves a line (getllar), asks for the
;; lost-reservation event alone (SPU_WrEventMask 0x400) and reads
;; SPU_RdEventStat, which sleeps until another processor stores into the
;; line; it acknowledges the event and does it again, M times, then puts its
;; mark by DMA and stops. One PPU thread adds 1 to a word of the line with
;; lwarx and stwcx. until it sees the mark. Every sleep must end: at the
;; store that changed the line (spu.lisp, line-stored), not at a later look.
(in-package :sys.ps3.lv2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; r3 the LS buffer (0x1000), r4 the line's EA, r5 M, r20 the mark, r21 its EA
  (defparameter *spulr-asm*
    '(r-loop
      (wrch 16 3) (il 10 0) (wrch 17 10) (wrch 18 4) (il 11 #xD0) (wrch 21 11) (rdch 12 27)   ; getllar
      (il 13 #x400) (wrch 1 13)                                                            ; the LR event alone
      (rdch 14 0)                                                                          ; sleep until it comes
      (wrch 2 14)                                                                          ; acknowledged
      (ai 5 5 -1) (brnz 5 r-loop)
      ;; the mark: 16 bytes from LS 0x2000 to r21, tag 0, waited for
      (ila 22 #x2000) (stqd 20 0 22) (wrch 16 22) (il 23 0) (wrch 17 23) (wrch 18 21)
      (il 23 16) (wrch 19 23) (il 23 0) (wrch 20 23) (il 23 #x20) (wrch 21 23)
      (il 23 1) (wrch 22 23) (il 23 2) (wrch 23 23) (rdch 24 24)
      (stop #x2003)))

  ;; r30 the data, r29 the word of the line; the mark's first word at 0x200
  (defparameter *ppulr-asm*
    `(main-r
      (lis 30 4) (addi 29 30 #x100)
      r-add
      (lwarx 5 0 29) (addi 5 5 1) (stwcx. 5 0 29) (bne r-add)
      (lwz 6 #x200 30) (cmpwi 6 0) (beq r-add)
      (li 3 0) ,@(syscall 41))))

(defconstant lr-org #x28000)

(defmacro define-lr-programs (spu ppu)
  `(progn
     (define-words ,spu ,(isa.spu:spu-assemble
                          (mapcar (lambda (x) (if (consp x) (mapcar #'spucas-sym x) (spucas-sym x))) *spulr-asm*)))
     (define-words ,ppu ,(ppu-assemble *ppulr-asm* lr-org))))

(define-lr-programs *spulr-prog* *ppulr-prog*)

(defmacro lr-label (label) (asm-label *ppulr-asm* label lr-org))

(defun run-program-r (cpu m max)
  "boot program R as the process and an SPU that sleeps M times for its lost
   reservation, run for at most MAX instructions -> the SPU's mark"
  (declare (type ppu cpu) (type (unsigned-byte 32) m) (type (unsigned-byte 64) max))
  (sched-program cpu (lr-label main-r))
  (dotimes (i (length *ppulr-prog*))
    (mem-write 32 (+ lr-org (* 4 i)) (aref *ppulr-prog* i)))
  (mem-write 32 (+ prog-data #x100) 0)
  (let ((slot (spu-alloc spu-owner-none 0)))
    (dotimes (i (length *spulr-prog*))
      (spu-ls-put32 slot (* 4 i) (aref *spulr-prog* i)))
    (spu-set-reg-word slot 3 #x1000)
    (spu-set-reg-word slot 4 (+ prog-data #x100))
    (spu-set-reg-word slot 5 m)
    (spu-set-reg-word slot 20 #x5C000000)
    (spu-set-reg-word slot 21 (+ prog-data #x200))
    (spu-go slot 0))
  (sched-run cpu max)
  (mem-read 32 (+ prog-data #x200)))
;;; ---- program P: the store is another SPU's put, with no reservation ---------------------------------
;;; SPU A does what R's SPU does, and says before each sleep how many are left (a put to the word at 0x300). SPU B
;;; waits for that word to change (a get, again and again) and then writes it into A's line once, by a put or by a list
;;; of one put. One store a sleep, so one wake that is lost leaves both waiting for each other: the test's scheduler
;;; has no clock that looks again (OS-UNIT-RECHECK, tests/lower/putwake.lisp). A PPU thread sleeps until A's mark, and
;;; gives up after 65536 looks, a quarter of a minute.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spu-dma-asm (lsa ea size cmd)
    "16 bytes and more by one MFC command, tag 0, waited for: registers of the LS address, the EA, the size and the command"
    `((wrch 16 ,lsa) (il 23 0) (wrch 17 23) (wrch 18 ,ea) (wrch 19 ,size) (wrch 20 23) (wrch 21 ,cmd)
      (il 23 1) (wrch 22 23) (il 23 2) (wrch 23 23) (rdch 24 24)))

  ;; r3 the LS buffer (0x1000), r4 the line's EA, r5 M, r6 the word's EA, r20 the mark, r21 its EA
  (defparameter *spupa-asm*
    `((ila 22 #x2000) (stqd 20 0 22) (ila 25 #x2100) (il 26 16) (il 27 #x20)
      p-loop
      (il 10 0) (wrch 17 10) (wrch 16 3) (wrch 18 4) (il 11 #xD0) (wrch 21 11) (rdch 12 27)   ; getllar
      (il 13 #x400) (wrch 1 13)
      (stqd 5 0 25) ,@(spu-dma-asm 25 6 26 27)                                              ; "M left"
      (rdch 14 0) (wrch 2 14)
      (ai 5 5 -1) (brnz 5 p-loop)
      ,@(spu-dma-asm 22 21 26 27)
      (stop #x2003)))

  ;; r4 A's line, r6 the word's EA, r11 the command that stores into the line, r12 its EA and r13 its size (a list's: the
  ;; list's address in the LS and 8), r9 the last word seen
  (defparameter *spupb-asm*
    `((ila 25 #x2100) (il 26 16) (il 27 #x40) (il 9 0)
      p-look
      ,@(spu-dma-asm 25 6 26 27)
      (lqd 7 0 25) (ceq 8 7 9) (brnz 8 p-look)
      (or 9 7 7)
      ,@(spu-dma-asm 25 12 13 11)
      (ai 10 7 -1) (brnz 10 p-look)
      (stop #x2003)))

  (defparameter *ppup-asm*
    `(main-p
      (lis 30 4) (lis 31 1)
      p-wait
      (li 3 200) ,@(syscall 141)
      (addi 31 31 -1) (cmpwi 31 0) (beq p-out)
      (lwz 6 #x200 30) (cmpwi 6 0) (beq p-wait)
      p-out
      (li 3 0) ,@(syscall 41))))

(defmacro define-putwake-programs (a b ppu)
  (flet ((words (asm) (isa.spu:spu-assemble (mapcar (lambda (x) (if (consp x) (mapcar #'spucas-sym x) (spucas-sym x))) asm))))
    `(progn
       (define-words ,a ,(words *spupa-asm*))
       (define-words ,b ,(words *spupb-asm*))
       (define-words ,ppu ,(ppu-assemble *ppup-asm* lr-org)))))

(define-putwake-programs *spupa-prog* *spupb-prog* *ppup-prog*)

(defmacro putwake-label (label) (asm-label *ppup-asm* label lr-org))

(defun run-program-p (cpu m list max)
  "boot program P as the process and its two SPUs, B storing by a list when LIST is 1, run for at most MAX instructions ->
   A's mark"
  (declare (type ppu cpu) (type (unsigned-byte 32) m list) (type (unsigned-byte 64) max))
  (sched-program cpu (putwake-label main-p))
  (dotimes (i (length *ppup-prog*))
    (mem-write 32 (+ lr-org (* 4 i)) (aref *ppup-prog* i)))
  (dotimes (i 192) (mem-write 32 (+ prog-data #x100 (* 4 i)) 0))
  (let ((a (spu-alloc spu-owner-none 0)) (b (spu-alloc spu-owner-none 0)))
    (dotimes (i (length *spupa-prog*)) (spu-ls-put32 a (* 4 i) (aref *spupa-prog* i)))
    (dotimes (i (length *spupb-prog*)) (spu-ls-put32 b (* 4 i) (aref *spupb-prog* i)))
    (spu-set-reg-word a 3 #x1000)
    (spu-set-reg-word a 4 (+ prog-data #x100))
    (spu-set-reg-word a 5 m)
    (spu-set-reg-word a 6 (+ prog-data #x300))
    (spu-set-reg-word a 20 #x5C000000)
    (spu-set-reg-word a 21 (+ prog-data #x200))
    (spu-set-reg-word b 6 (+ prog-data #x300))
    ;; 16 bytes in the middle of the line, not at its start
    (spu-ls-put32 b #x2200 16)
    (spu-ls-put32 b #x2204 (+ prog-data #x110))
    (spu-set-reg-word b 11 (if (= list 1) #x24 #x20))
    (spu-set-reg-word b 12 (if (= list 1) #x2200 (+ prog-data #x110)))
    (spu-set-reg-word b 13 (if (= list 1) 8 16))
    (spu-go a 0)
    (spu-go b 0))
  (sched-run cpu max)
  (mem-read 32 (+ prog-data #x200)))
