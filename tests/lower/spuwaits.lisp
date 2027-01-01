;; SPU wait-turn host-thread wake & latency test (lowered to C on real host threads):
;; A synthetic SPU program polls two 128-byte main-memory lines via a called GET helper
;; into the same 128-byte LS buffer, checks an LS flag, and reads SPU_RdDec with wrap check.
;; Verifies waking on host threads by every event source:
;;   1. PPU reservation store (stwcx. -> line-stored)
;;   2. Another SPU's DMA PUT (bytes-stored)
;;   3. HLE spu-shared-line / cellSyncMutexLock (line-stored)
;;   4. Plain PPU store (stw -> spin / spu-recheck-usec)
;;   5. PPU external LS write (sys_spu_thread_write_ls -> spu-ls-external-wrote)
;;   6. Another SPU's LS write (mfc-put to +mfc-spu-space+ -> spu-far-wrote)
;;   7. Inbound mailbox / signal (sys_spu_thread_write_spu_mb -> spu-wake + interrupt)
;;   8. Decrementer passing 0 (bounded sleep deadline wakes before 0)
;;   9. Kernel stop/terminate (sys_spu_thread_group_terminate while sleeping)
;;  10. Untimed sys_spu_thread_group_join while SPU sleeps on decrementer wrap (no false deadlock)
;;  11. The same while the SPU waits for the decrementer's event (SPU_RdEventStat, SPU_EVENT_TM), with no proved turn
;;  12. Latency comparison (*spu-idle-skip* = 1 vs 0)

(in-package :sys.ps3.lv2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun swl-sym (x)
    (if (and (symbolp x) x (not (keywordp x))) (intern (symbol-name x) :isa.spu) x))

  (defun swl-spu-asm (forms &key (origin 0))
    (isa.spu:spu-assemble
      (mapcar (lambda (x) (if (consp x) (mapcar #'swl-sym x) (swl-sym x))) forms)
      :origin origin))

  (defun swl-hcall (module name)
    (let ((a (hle-thunk-address (hfn-index (find-hle-fn module name)))))
      `((lis 0 ,(ash a -16)) (ori 0 0 ,(logand a #xFFFF)) (mtctr 0) (bctrl))))

  ;; Interrupt handler at LS 0: write ack 5 to EA r7 (#x40200), then stop #x102 (thread exit)
  (defparameter *swl-irq-asm*
    '((il 25 5)
      (ila 22 #x2100) (stqd 25 0 22)
      (wrch 16 22) (il 23 0) (wrch 17 23) (wrch 18 7)
      (il 23 16) (wrch 19 23) (il 23 0) (wrch 20 23)
      (il 23 #x20) (wrch 21 23)
      (il 23 1) (wrch 22 23) (il 23 2) (wrch 23 23) (rdch 24 24)
      (stop #x102)))

  ;; Main SPU A polling loop at LS #x100:
  ;; r3 = LS buf (#x1000), r4 = Line A (#x40100), r5 = Line B (#x40180),
  ;; r6 = LS flag (#x2000), r7 = ack EA (#x40200)
  (defparameter *swl-spua-asm*
    '((rdch 80 8)
      poll
      (ori 10 4 0)
      (brsl 0 get-line)
      (lqd 11 0 3)
      (brnz 11 woke-a)
      (ori 10 5 0)
      (brsl 0 get-line)
      (lqd 12 0 3)
      (brnz 12 woke-b)
      (lqd 13 0 6)
      (brnz 13 woke-ls)
      (rdch 14 8)
      (clgt 15 14 80)
      (ori 80 14 0)
      (brnz 15 woke-dec)
      (br poll)
      woke-a   (il 25 1) (br done)
      woke-b   (il 25 2) (br done)
      woke-ls  (il 25 3) (br done)
      woke-dec (il 25 4)
      done
      (ila 22 #x2100) (stqd 25 0 22)
      (wrch 16 22) (il 23 0) (wrch 17 23) (wrch 18 7)
      (il 23 16) (wrch 19 23) (il 23 0) (wrch 20 23)
      (il 23 #x20) (wrch 21 23)
      (il 23 1) (wrch 22 23) (il 23 2) (wrch 23 23) (rdch 24 24)
      (stop #x102)
      get-line
      (wrch 16 3)
      (il 20 0) (wrch 17 20)
      (wrch 18 10)
      (il 20 128) (wrch 19 20)
      (il 20 0) (wrch 20 20)
      (il 20 #x40) (wrch 21 20)
      (il 20 1) (wrch 22 20)
      (il 20 2) (wrch 23 20)
      (rdch 21 24)
      (bi 0)))

  ;; Helper SPU B at LS #x100: waits for trigger word at r4 (#x40280) != 0,
  ;; then puts 16 bytes (value 1) to EA in r5 (either Line B #x40180 or peer LS #xF0002000).
  (defparameter *swl-spub-asm*
    '((ila 22 #x1000)
      b-wait
      (wrch 16 22) (il 23 0) (wrch 17 23) (wrch 18 4)
      (il 23 16) (wrch 19 23) (il 23 0) (wrch 20 23)
      (il 23 #x40) (wrch 21 23)
      (il 23 1) (wrch 22 23) (il 23 2) (wrch 23 23) (rdch 24 24)
      (lqd 11 0 22) (brz 11 b-wait)
      (il 25 1) (ila 22 #x1100) (stqd 25 0 22)
      (wrch 16 22) (il 23 0) (wrch 17 23) (wrch 18 5)
      (il 23 16) (wrch 19 23) (il 23 0) (wrch 20 23)
      (il 23 #x20) (wrch 21 23)
      (il 23 1) (wrch 22 23) (il 23 2) (wrch 23 23) (rdch 24 24)
      (stop #x102)))

  ;; SPU E at LS #x100: waits for the decrementer's event alone, then writes ack 6 to EA r7
  (defparameter *swl-spue-asm*
    '((il 13 #x20) (wrch 1 13)
      (rdch 14 0)
      (wrch 2 14)
      (il 25 6)
      (ila 22 #x2100) (stqd 25 0 22)
      (wrch 16 22) (il 23 0) (wrch 17 23) (wrch 18 7)
      (il 23 16) (wrch 19 23) (il 23 0) (wrch 20 23)
      (il 23 #x20) (wrch 21 23)
      (il 23 1) (wrch 22 23) (il 23 2) (wrch 23 23) (rdch 24 24)
      (stop #x102)))

  ;; PPU driver at #x2A000:
  ;; Control block at prog-data (#x40000):
  ;;   +0x00: mode (1=stwcx, 2=spu-put, 3=csync, 4=plain-stw, 5=write-ls, 6=far-wrote, 7=mbox, 8=dec, 9=terminate)
  ;;   +0x04: spt0 id
  ;;   +0x08: spug0 id
  ;;   +0x100: Line A
  ;;   +0x180: Line B
  ;;   +0x200: ack written by SPU A
  ;;   +0x280: trigger for SPU B
  (defparameter *swl-ppu-asm*
    `(swl-main
      (lis 30 4)
      (lwz 28 0 30)
      ;; Wait 30 ms so SPU A proves its wait-turn and enters sleep (except mode 8 dec and modes 10, 11 untimed join)
      (cmpwi 28 8) (beq do-wait)
      (cmpwi 28 10) (bge do-join)
      (li 3 30000) ,@(syscall 141)
      (cmpwi 28 1) (beq do-stwcx)
      (cmpwi 28 2) (beq do-spub)
      (cmpwi 28 3) (beq do-csync)
      (cmpwi 28 4) (beq do-stw)
      (cmpwi 28 5) (beq do-wls)
      (cmpwi 28 6) (beq do-spub)
      (cmpwi 28 7) (beq do-mbox)
      (cmpwi 28 9) (beq do-term)
      (b do-exit)

      do-stwcx
      (addi 29 30 #x100)
      (li 5 1)
      stwcx-retry
      (lwarx 6 0 29)
      (stwcx. 5 0 29)
      (bne stwcx-retry)
      (b do-wait)

      do-spub
      (li 5 1)
      (stw 5 #x280 30)
      (b do-wait)

      do-csync
      (addi 3 30 #x100)
      ,@(swl-hcall "cellSync" "cellSyncMutexLock")
      (b do-wait)

      do-stw
      (li 5 1)
      (stw 5 #x180 30)
      (b do-wait)

      do-wls
      (lwz 3 4 30) (li 4 #x2000) (li 5 1) (li 6 4)
      ,@(syscall 181)
      (b do-wait)

      do-mbox
      (lwz 3 4 30) (li 4 #x1234)
      ,@(syscall 190)
      (b do-wait)

      do-term
      (lwz 3 8 30) (li 4 0)
      ,@(syscall 177)
      (b do-exit)

      do-join
      (lwz 3 8 30) (addi 4 30 #x220) (addi 5 30 #x224)
      ,@(syscall 178)
      (b do-exit)

      do-wait
      (li 27 2000)
      wait-loop
      (lwz 6 #x200 30)
      (cmpwi 6 0) (bne do-exit)
      (li 3 200) ,@(syscall 141)
      (addi 27 27 -1)
      (cmpwi 27 0) (bne wait-loop)

      do-exit
      (li 3 0) ,@(syscall 41))))

(defconstant swl-org #x2A000)
(defmacro define-swl-progs ()
  `(progn
     (define-words *swl-irq* ,(swl-spu-asm *swl-irq-asm* :origin 0))
     (define-words *swl-spua* ,(swl-spu-asm *swl-spua-asm* :origin #x100))
     (define-words *swl-spub* ,(swl-spu-asm *swl-spub-asm* :origin #x100))
     (define-words *swl-spue* ,(swl-spu-asm *swl-spue-asm* :origin #x100))
     (define-words *swl-ppu* ,(ppu-assemble *swl-ppu-asm* swl-org))))
(define-swl-progs)
(defmacro swl-label (label) (asm-label *swl-ppu-asm* label swl-org))

(defvar *cpu* (make-ppu))
(declaim (type ppu *cpu*))

(defun swl-run-case (mode skip)
  "Run host-thread wake case MODE (1..9) with *spu-idle-skip* = SKIP -> ack word at #x40200."
  (declare (type (unsigned-byte 32) mode) (type (unsigned-byte 8) skip))
  (sched-program *cpu* (swl-label swl-main))
  (setq *spu-idle-skip* skip)
  (dotimes (i (length *swl-ppu*))
    (mem-write 32 (+ swl-org (* 4 i)) (aref *swl-ppu* i)))
  (dotimes (i 256) (mem-write 32 (+ prog-data (* 4 i)) 0))
  (let* ((need-b (or (= mode 2) (= mode 6)))
         (a (spu-alloc spu-owner-thread 0))
         (b (if need-b (spu-alloc spu-owner-thread 1) spu-max)))
    (declare (type (unsigned-byte 32) a b))
    ;; Wire group 0 so sys_spu_thread_write_ls / write_spu_mb / terminate and peer mfc-spu-space work
    (setf (aref *spug-state* 0) spug-running
          (aref *spug-num* 0) (if need-b 2 1)
          (aref *spug-init* 0) (if need-b 2 1)
          (aref *spug-running* 0) (if need-b 2 1)
          (aref *spt-state* 0) spt-running
          (aref *spt-slot* 0) a
          (aref *spt-spunum* 0) 0
          (aref *spt-begun* 0) 1)
    (when need-b
      (setf (aref *spt-state* 1) spt-running
            (aref *spt-slot* 1) b
            (aref *spt-spunum* 1) 1
            (aref *spt-begun* 1) 1))
    (mem-write 32 (+ prog-data 0) mode)
    (mem-write 32 (+ prog-data 4) (spt-id 0))
    (mem-write 32 (+ prog-data 8) (spug-id 0))
    (dotimes (i (length *swl-irq*)) (spu-ls-put32 a (* 4 i) (aref *swl-irq* i)))
    (if (= mode 11)
        (dotimes (i (length *swl-spue*)) (spu-ls-put32 a (+ #x100 (* 4 i)) (aref *swl-spue* i)))
        (dotimes (i (length *swl-spua*)) (spu-ls-put32 a (+ #x100 (* 4 i)) (aref *swl-spua* i))))
    (spu-set-reg-word a 3 #x1000)
    (spu-set-reg-word a 4 (+ prog-data #x100))
    (spu-set-reg-word a 5 (+ prog-data #x180))
    (spu-set-reg-word a 6 #x2000)
    (spu-set-reg-word a 7 (+ prog-data #x200))
    (let ((ca (spu-cpu a)))
      (setf (isa.spu:spu-dec ca) (if (or (= mode 8) (>= mode 10)) 2500000 #x40000000)
            (isa.spu:spu-dec-tb ca) (ppu-timebase)
            (isa.spu:spu-dec-frozen ca) 0)
      (when (= mode 7)
        (setf (isa.spu:spu-event-mask ca) isa.spu::+spu-event-mb+
              (isa.spu:spu-ie ca) 1)))
    (spu-go a #x100)
    (when need-b
      (dotimes (i (length *swl-spub*)) (spu-ls-put32 b (+ #x100 (* 4 i)) (aref *swl-spub* i)))
      (spu-set-reg-word b 4 (+ prog-data #x280))
      (spu-set-reg-word b 5 (if (= mode 6) (+ isa.spu::+mfc-spu-space+ #x2000) (+ prog-data #x180)))
      (spu-go b #x100)))
  (sched-run *cpu* 40000000000)
  (mem-read 32 (+ prog-data #x200)))

(defun swl-report (name ack want-ack need-sleep need-wake)
  (declare (type string name) (type (unsigned-byte 32) ack want-ack)
           (type (unsigned-byte 8) need-sleep need-wake))
  (let ((ok (and (= ack want-ack)
                 (or (= need-sleep 0) (> *spu-wait-sleeps* 0))
                 (or (= need-wake 0) (> *spu-wait-wakes* 0)))))
    (host-write-string (if ok "ok " "FAIL "))
    (host-write-string name)
    (unless ok
      (host-write-string " ack=") (host-write-udec ack)
      (host-write-string " want=") (host-write-udec want-ack)
      (host-write-string " skips=") (host-write-udec *spu-wait-skips*)
      (host-write-string " sleeps=") (host-write-udec *spu-wait-sleeps*)
      (host-write-string " wakes=") (host-write-udec *spu-wait-wakes*))
    (host-newline))
  nil)

(defun swl-report-joined (name ack want-ack need-sleep)
  "a case whose PPU thread waits for the group alone: it must end by the process's exit, the join done"
  (declare (type string name) (type (unsigned-byte 32) ack want-ack) (type (unsigned-byte 8) need-sleep))
  (let* ((cause (mem-read 32 (+ prog-data #x220)))
         (ok (and (= ack want-ack)
                  (= *sched-stop* sched-stop-exit)
                  (= cause sys_spu_thread_group_join_all_threads_exit)
                  (or (= need-sleep 0) (> *spu-wait-sleeps* 0)))))
    (host-write-string (if ok "ok " "FAIL "))
    (host-write-string name)
    (unless ok
      (host-write-string " ack=") (host-write-udec ack)
      (host-write-string " stop=") (host-write-udec *sched-stop*)
      (host-write-string " cause=") (host-write-udec cause)
      (host-write-string " sleeps=") (host-write-udec *spu-wait-sleeps*))
    (host-newline))
  nil)

(define-entry main "main" ()
  (swl-report "wake-stwcx"      (swl-run-case 1 1) 1 1 1)
  (swl-report "wake-spu-put"    (swl-run-case 2 1) 2 1 1)
  (swl-report "wake-hle-csync"  (swl-run-case 3 1) 1 1 1)
  (swl-report "wake-plain-stw"  (swl-run-case 4 1) 2 1 0)
  (swl-report "wake-ppu-ls"     (swl-run-case 5 1) 3 1 1)
  (swl-report "wake-far-ls"     (swl-run-case 6 1) 3 1 1)
  (swl-report "wake-mbox-irq"   (swl-run-case 7 1) 5 1 1)
  (swl-report "wake-dec-wrap"   (swl-run-case 8 1) 4 1 0)
  (swl-report "wake-terminate"  (swl-run-case 9 1) 0 1 0)
  ;; Untimed sys_spu_thread_group_join while a decrementer alone ends the SPU's wait must not false-deadlock
  (swl-report-joined "wake-dec-join"       (swl-run-case 10 1) 4 1)
  (swl-report-joined "wake-dec-event-join" (swl-run-case 11 1) 6 0)
  ;; Baseline comparison without wait-turn skip (*spu-idle-skip* = 0)
  (let ((t0 (host-sched-usec))
        (a0 (swl-run-case 1 0))
        (t1 (host-sched-usec))
        (a1 (swl-run-case 1 1))
        (t2 (host-sched-usec)))
    (declare (type (unsigned-byte 64) t0 t1 t2) (type (unsigned-byte 32) a0 a1))
    (let ((ok (and (= a0 1) (= a1 1) (> *spu-wait-sleeps* 0)
                   (< (- t1 t0) 2000000) (< (- t2 t1) 2000000))))
      (host-write-string (if ok "ok baseline-vs-skip" "FAIL baseline-vs-skip"))
      (host-newline)))
  0)
