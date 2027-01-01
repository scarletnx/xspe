;; SPU wait-turn proof tests (src/sys/ps3/lv2/spuwaits.lisp):
;; 1. Deterministic differential parity (*spu-idle-skip* = 1 vs 0) on a multi-block,
;;    multi-call loop reading two 128-byte lines into the same LS buffer + decrementer,
;;    woken by Line A, Line B, external LS write, decrementer wrap, and mailbox/signal interrupt.
;; 2. Refusal tests verifying exact refusal reasons (+spu-wait-why-*+) for:
;;    LS store, DMA PUT, DMA list, mailbox/event/wrdec channels, and non-trivial decrementer uses.

(in-package :sys.ps3.lv2)

(defmacro define-words (name words)
  `(progn
     (declaim (type (simple-array (unsigned-byte 32) (,(length words))) ,name))
     (defparameter ,name (make-array ,(length words) :element-type '(unsigned-byte 32)
                                                     :initial-contents ',words))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun swt-sym (x)
    (if (and (symbolp x) x (not (keywordp x))) (intern (symbol-name x) :isa.spu) x))

  (defun swt-asm (forms &key (origin 0))
    (isa.spu:spu-assemble
      (mapcar (lambda (x) (if (consp x) (mapcar #'swt-sym x) (swt-sym x))) forms)
      :origin origin))

  ;; Interrupt handler at LS 0: stop #x105 (used for mailbox/signal wake test)
  (defparameter *swt-handler-asm*
    '((stop #x105)))

  ;; Main polling loop at LS #x100:
  ;; r3 = LS buffer (#x1000), r4 = Line A EA, r5 = Line B EA, r6 = LS flag (#x2000)
  (defparameter *swt-poll-asm*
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
      woke-a (stop #x101)
      woke-b (stop #x102)
      woke-ls (stop #x103)
      woke-dec (stop #x104)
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

  ;; Refusal 1: LS store (stqd)
  (defparameter *swt-refuse-ls-store*
    '(r-ls
      (stqd 7 0 3)
      (br r-ls)))

  ;; Refusal 2: DMA PUT (mfc-put #x20)
  (defparameter *swt-refuse-put*
    '(r-put
      (wrch 16 3) (il 20 0) (wrch 17 20) (wrch 18 4)
      (il 20 16) (wrch 19 20) (il 20 0) (wrch 20 20)
      (il 20 #x20) (wrch 21 20)
      (il 20 1) (wrch 22 20) (il 20 2) (wrch 23 20) (rdch 21 24)
      (br r-put)))

  ;; Refusal 3: DMA list command (mfc-getl #x44)
  (defparameter *swt-refuse-list*
    '(r-list
      (wrch 16 3) (il 20 0) (wrch 17 20) (ila 20 #x1800) (wrch 18 20)
      (il 20 8) (wrch 19 20) (il 20 0) (wrch 20 20)
      (il 20 #x44) (wrch 21 20)
      (il 20 1) (wrch 22 20) (il 20 2) (wrch 23 20) (rdch 21 24)
      (br r-list)))

  ;; Refusal 4a: mailbox channel write (SPU_WrOutMbox = 28)
  (defparameter *swt-refuse-mbox*
    '(r-mb
      (il 20 1) (wrch 28 20)
      (br r-mb)))

  ;; Refusal 4b: event mask channel write (SPU_WrEventMask = 1)
  (defparameter *swt-refuse-evmask*
    '(r-ev
      (il 20 0) (wrch 1 20)
      (br r-ev)))

  ;; Refusal 4c: decrementer write (SPU_WrDec = 7)
  (defparameter *swt-refuse-wrdec*
    '(r-wd
      (il 20 1000) (wrch 7 20)
      (br r-wd)))

  ;; Refusal 5a: arithmetic on decrementer (ai)
  (defparameter *swt-refuse-dec-arith*
    '(r-da
      (rdch 14 8)
      (ai 15 14 1)
      (br r-da)))

  ;; Refusal 5b: clgt against constant register not updated from dec
  (defparameter *swt-refuse-dec-const*
    '(r-dc
      (rdch 14 8)
      (clgt 15 14 80)
      (brnz 15 r-dc-end)
      (br r-dc)
      r-dc-end (stop #x110)))

  ;; Refusal 5c: wrong operand order clgt prev > cur
  (defparameter *swt-refuse-dec-order*
    '((il 80 0)
      r-do
      (rdch 14 8)
      (clgt 15 80 14)
      (ori 80 14 0)
      (brnz 15 r-do-end)
      (br r-do)
      r-do-end (stop #x111)))

  ;; Refusal 5d: branch directly on decrementer
  (defparameter *swt-refuse-dec-br*
    '(r-db
      (rdch 14 8)
      (brnz 14 r-db)
      (stop #x112)))

  ;; Refusal 5e: two decrementer reads in one turn
  (defparameter *swt-refuse-dec-two*
    '(r-d2
      (rdch 14 8)
      (rdch 15 8)
      (br r-d2)))

  ;; Refusal 5f: live-in arithmetic use of dec register from previous turn
  (defparameter *swt-refuse-dec-livein*
    '(r-dl
      (ai 15 14 0)
      (a 16 15 14)
      (rdch 14 8)
      (br r-dl))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; waits for an event of the mask in r13
  (defparameter *swt-event-asm*
    '((wrch 1 13) (rdch 14 0) (stop #x106))))

(defconstant +swt-ea-a+ #x40100)
(defconstant +swt-ea-b+ #x40180)

(defmacro define-swt-prog (name asm &key (origin 0))
  `(define-words ,name ,(swt-asm (symbol-value asm) :origin origin)))

(define-swt-prog *swt-handler* *swt-handler-asm* :origin 0)
(define-swt-prog *swt-poll* *swt-poll-asm* :origin #x100)
(define-swt-prog *swt-event* *swt-event-asm* :origin #x100)
(define-swt-prog *swt-r-ls* *swt-refuse-ls-store* :origin #x100)
(define-swt-prog *swt-r-put* *swt-refuse-put* :origin #x100)
(define-swt-prog *swt-r-list* *swt-refuse-list* :origin #x100)
(define-swt-prog *swt-r-mbox* *swt-refuse-mbox* :origin #x100)
(define-swt-prog *swt-r-evmask* *swt-refuse-evmask* :origin #x100)
(define-swt-prog *swt-r-wrdec* *swt-refuse-wrdec* :origin #x100)
(define-swt-prog *swt-r-da* *swt-refuse-dec-arith* :origin #x100)
(define-swt-prog *swt-r-dc* *swt-refuse-dec-const* :origin #x100)
(define-swt-prog *swt-r-do* *swt-refuse-dec-order* :origin #x100)
(define-swt-prog *swt-r-db* *swt-refuse-dec-br* :origin #x100)
(define-swt-prog *swt-r-d2* *swt-refuse-dec-two* :origin #x100)
(define-swt-prog *swt-r-dl* *swt-refuse-dec-livein* :origin #x100)

(defun swt-load-poll (slot dec-init)
  (dotimes (i 256) (mem-write 8 (+ +swt-ea-a+ i) 0))
  (dotimes (i (length *swt-handler*)) (spu-ls-put32 slot (* 4 i) (aref *swt-handler* i)))
  (dotimes (i (length *swt-poll*)) (spu-ls-put32 slot (+ #x100 (* 4 i)) (aref *swt-poll* i)))
  (spu-set-reg-word slot 3 #x1000)
  (spu-set-reg-word slot 4 +swt-ea-a+)
  (spu-set-reg-word slot 5 +swt-ea-b+)
  (spu-set-reg-word slot 6 #x2000)
  (let ((cpu (spu-cpu slot)))
    (setf (isa.spu:spu-insn-count cpu) 0
          (isa.spu:spu-dec cpu) dec-init
          (isa.spu:spu-dec-tb cpu) (ppu-timebase)
          (isa.spu:spu-dec-frozen cpu) 0))
  (spu-go slot #x100)
  slot)

(defun swt-state-snapshot (slot)
  (let* ((cpu (spu-cpu slot))
         (gprs (loop for i below 128 collect (aref (isa.spu:spu-gpr cpu) i)))
         (lsbuf (loop for i below 128 collect (aref (isa.spu:spu-ls cpu) (+ #x1000 i)))))
    (list (isa.spu:spu-pc cpu)
          (isa.spu:spu-status cpu)
          (isa.spu:spu-stop-code cpu)
          (isa.spu:spu-insn-count cpu)
          gprs
          lsbuf)))

(defun swt-run-scenario (mode skip)
  "Run scenario MODE (:line-a :line-b :ls :dec :mbox) with *spu-idle-skip* = SKIP -> (snapshot skips turns insns)."
  (hle-reset)
  (setq *spu-idle-skip* skip)
  (let ((slot (spu-alloc spu-owner-none 0)))
    (swt-load-poll slot (if (eq mode :dec) 5000 100000000))
    (when (eq mode :mbox)
      (setf (isa.spu:spu-event-mask (spu-cpu slot)) isa.spu::+spu-event-mb+
            (isa.spu:spu-ie (spu-cpu slot)) 1))
    ;; Run 5 idle slices (each 4000 instructions) so wait-place triggers and skips turns
    (dotimes (s 5)
      (spu-run-slot slot 4000))
    ;; Trigger the event for this scenario
    (ecase mode
      (:line-a (mem-write 32 +swt-ea-a+ #xCAFEBABE))
      (:line-b (mem-write 32 +swt-ea-b+ #xDEADBEEF))
      (:ls (spu-ls-put32 slot #x2000 1))
      (:dec (clock-advance-to (+ (clock-now) 100))) ; 100 us * 79.8 ticks/us = 7980 ticks > 5000 -> dec wraps past 0!
      (:mbox (isa.spu:spu-write-in-mbox (spu-cpu slot) #x1234)))
    ;; Run slices until stopped
    (dotimes (s 4)
      (when (= (aref *spu-state* slot) spu-running)
        (spu-run-slot slot 4000)))
    (list (swt-state-snapshot slot) *spu-wait-skips* *spu-wait-turns-skipped* *spu-wait-insns*)))

;; 1. Differential parity tests: every wake source matches *spu-idle-skip* = 0 bit-for-bit!
(dolist (case '((:line-a #x101 "det-line-a")
                (:line-b #x102 "det-line-b")
                (:ls     #x103 "det-ls-write")
                (:dec    #x104 "det-dec-wrap")
                (:mbox   #x105 "det-mbox-irq")))
  (destructuring-bind (mode want-stop label) case
    (let* ((ref (swt-run-scenario mode 0))
           (opt (swt-run-scenario mode 1)))
      (check (format nil "~A stop-code" label) (third (first opt)) want-stop)
      (check (format nil "~A bit-exact" label) (first opt) (first ref))
      (check (format nil "~A proved-skips" label) (> (second opt) 0) t)
      (check (format nil "~A turns-skipped" label) (> (third opt) 0) t)
      (check (format nil "~A insns-counted" label) (> (fourth opt) 0) t))))

;; 2. Refusal tests: verify 0 turns skipped and exact refusal reason
(defun swt-check-refusal (label prog want-why)
  (hle-reset)
  (setq *spu-idle-skip* 1)
  (let ((slot (spu-alloc spu-owner-none 0)))
    (dotimes (i 256) (mem-write 8 (+ +swt-ea-a+ i) 0))
    (dotimes (i (length prog)) (spu-ls-put32 slot (+ #x100 (* 4 i)) (aref prog i)))
    ;; List element at LS #x1800 for mfc-getl test
    (spu-ls-put32 slot #x1800 16)
    (spu-ls-put32 slot #x1804 +swt-ea-a+)
    (spu-set-reg-word slot 3 #x1000)
    (spu-set-reg-word slot 4 +swt-ea-a+)
    (spu-set-reg-word slot 80 #xFFFFFFFF)
    (setf (isa.spu:spu-dec (spu-cpu slot)) 100000
          (isa.spu:spu-dec-tb (spu-cpu slot)) (ppu-timebase)
          (isa.spu:spu-dec-frozen (spu-cpu slot)) 0)
    (spu-go slot #x100)
    ;; Run enough slices so spu-wait-place-worth-p triggers proof attempt at the loop PC
    (dotimes (s 8)
      (when (> (isa.spu:spu-out-mbox-count (spu-cpu slot)) 0)
        (isa.spu::spu-read-out-mbox (spu-cpu slot)))
      (when (= (aref *spu-state* slot) spu-running)
        (spu-run-slot slot 200)))
    (check (format nil "refuse-~A zero-skips" label) *spu-wait-turns-skipped* 0)
    (check (format nil "refuse-~A why" label) (> (aref *spu-wait-refused* want-why) 0) t)
    (check (format nil "refuse-~A last-why" label) (spu-wait-last-why slot) want-why)))

(swt-check-refusal "ls-store"   *swt-r-ls*     +spu-wait-why-ls-store+)
(swt-check-refusal "dma-put"    *swt-r-put*    +spu-wait-why-put+)
(swt-check-refusal "dma-list"   *swt-r-list*   +spu-wait-why-dma-list+)
(swt-check-refusal "out-mbox"   *swt-r-mbox*   +spu-wait-why-channel+)
(swt-check-refusal "ev-mask"    *swt-r-evmask* +spu-wait-why-channel+)
(swt-check-refusal "wr-dec"     *swt-r-wrdec*  +spu-wait-why-channel+)
(swt-check-refusal "dec-arith"  *swt-r-da*     +spu-wait-why-dec-use+)
(swt-check-refusal "dec-const"  *swt-r-dc*     +spu-wait-why-dec-use+)
(swt-check-refusal "dec-order"  *swt-r-do*     +spu-wait-why-dec-use+)
(swt-check-refusal "dec-branch" *swt-r-db*     +spu-wait-why-dec-use+)
(swt-check-refusal "dec-two"    *swt-r-d2*     +spu-wait-why-dec-use+)
(swt-check-refusal "dec-livein" *swt-r-dl*     +spu-wait-why-dec-use+)

;; 3. Regression tests for pure spu-runnable-p, save-state load reset, and cur_dec refresh on wake
(progn
  (hle-reset)
  (setq *spu-idle-skip* 1)
  (let ((slot (spu-alloc spu-owner-none 0)))
    (swt-load-poll slot 5000)
    ;; Run 2 slices so the loop is proved and watched lines (A and B) are populated
    (spu-run-slot slot 4000)
    (spu-run-slot slot 4000)
    (check "reg-pure-proved" (> *spu-wait-skips* 0) t)
    ;; Enter simulated wait-sleep + register watches
    (setf (aref *spu-wait-sleeping* slot) 1)
    (check "reg-watch-no-wake-yet" (spu-line-watch slot) nil)
    (check "reg-watch-nlines" (aref *spu-line-watch-n* slot) 2)
    (check "reg-runnable-still-asleep" (spu-runnable-p slot) nil)
    ;; Mutate Line A: spu-runnable-p must return T purely WITHOUT clearing *spu-wait-sleeping* or watch
    (mem-write 32 +swt-ea-a+ #x11223344)
    (check "reg-runnable-pure-true" (spu-runnable-p slot) t)
    (check "reg-runnable-pure-sleep-kept" (aref *spu-wait-sleeping* slot) 1)
    (check "reg-runnable-pure-watch-kept" (aref *spu-line-watch-n* slot) 2)
    ;; spu-line-begin clears *spu-wait-sleeping* and unwatches
    (spu-line-begin slot)
    (check "reg-begin-clears-sleep" (aref *spu-wait-sleeping* slot) 0)
    (check "reg-begin-clears-watch" (aref *spu-line-watch-n* slot) 0)
    (check "reg-begin-clears-watching" *spu-line-watching* 0)))

(progn
  ;; Save-state load reset: hle-state-after-load must clear pre-load watches and wait-turn state
  (hle-reset)
  (setq *spu-idle-skip* 1)
  (let* ((slot (spu-alloc spu-owner-none 0))
         (wbase (* slot +spu-line-watch-max+))
         (pbase (* slot +spu-wait-places+)))
    (swt-load-poll slot 5000)
    (spu-run-slot slot 4000)
    (spu-run-slot slot 4000)
    (setf (aref *spu-wait-sleeping* slot) 1
          (aref *spu-wait-want-sleep* slot) 1
          (aref *spu-wait-active* slot) 1)
    (spu-line-watch slot)
    ;; Populate valid HLE table hashes as a saved state does, then run hle-state-after-load
    (setf (aref *hle-table* 0) hle-function-count
          (aref *hle-table* 1) hle-table-hash
          (aref *hle-match-table* 0) hle-match-pattern-count
          (aref *hle-match-table* 1) hle-match-table-hash)
    (check "reg-save-load-ok" (hle-state-after-load 0) 0)
    (check "reg-save-clears-sleeping" (aref *spu-wait-sleeping* slot) 0)
    (check "reg-save-clears-want-sleep" (aref *spu-wait-want-sleep* slot) 0)
    (check "reg-save-clears-active" (aref *spu-wait-active* slot) 0)
    (check "reg-save-clears-watching" *spu-line-watching* 0)
    (check "reg-save-clears-watch-n" (aref *spu-line-watch-n* slot) 0)
    (check "reg-save-clears-watch-kind" (aref *spu-line-watch-kind* slot) 0)
    (check "reg-save-clears-watch-line" (aref *spu-line-watch* wbase) spu-no-line)
    (check "reg-save-clears-nlines" (aref *spu-wait-nlines* slot) 0)
    (check "reg-save-clears-place" (aref *spu-wait-place-pc* pbase) #xFFFFFFFF)))

(progn
  ;; Host-mode cur_dec refresh: fresh dec value before wrap, and prev_dec=0 after wrap so clgt catches it
  (hle-reset)
  (setq *spu-idle-skip* 1)
  (let* ((slot (spu-alloc spu-owner-none 0))
         (cpu (spu-cpu slot)))
    (swt-load-poll slot 5000)
    (spu-run-slot slot 4000)
    (spu-run-slot slot 4000)
    ;; Advance 20 us (~1596 ticks < 5000): no wrap yet -> both r14 and r80 refresh to live spu-dec-value
    (clock-advance-to (+ (clock-now) 20))
    (setf (aref *spu-wait-dec-pending* slot) 1)
    (spu-wait-refresh-dec slot cpu)
    (let ((live (isa.spu::spu-dec-value cpu)))
      (check "reg-dec-refresh-r14" (spu-reg-word slot 14) live)
      (check "reg-dec-refresh-r80" (spu-reg-word slot 80) live)
      (check "reg-dec-refresh-cleared" (aref *spu-wait-dec-pending* slot) 0))
    ;; Advance 100 us (past 0 wrap): wrap-check register r80 becomes 0 so clgt r14 > r80 still triggers
    (clock-advance-to (+ (clock-now) 100))
    (setf (aref *spu-wait-dec-pending* slot) 1)
    (spu-wait-refresh-dec slot cpu)
    (check "reg-dec-wrap-r80-zero" (spu-reg-word slot 80) 0)
    (check "reg-dec-wrap-r14-wrapped" (> (spu-reg-word slot 14) #x80000000) t)))

(progn
  ;; Park / restart / non-running stop clear stale *spu-wait-dec-pending* and *spu-wait-active*
  (hle-reset)
  (setq *spu-idle-skip* 1)
  (let* ((slot (spu-alloc spu-owner-none 0))
         (cpu (spu-cpu slot)))
    (swt-load-poll slot 5000)
    (spu-run-slot slot 4000)
    (spu-run-slot slot 4000)
    (setf (aref *spu-wait-dec-pending* slot) 1
          (aref *spu-wait-active* slot) 1)
    (spu-park slot)
    (check "reg-park-clears-dec-pending" (aref *spu-wait-dec-pending* slot) 0)
    (check "reg-park-clears-active" (aref *spu-wait-active* slot) 0)
    ;; Restart via spu-go with stale flags set must clear them so spu-line-begin does not overwrite GPRs
    (setf (aref *spu-wait-dec-pending* slot) 1
          (aref *spu-wait-active* slot) 1)
    (spu-set-reg-word slot 14 #xDEADBEEF)
    (spu-go slot #x100)
    (check "reg-go-clears-dec-pending" (aref *spu-wait-dec-pending* slot) 0)
    (check "reg-go-clears-active" (aref *spu-wait-active* slot) 0)
    (spu-line-begin slot)
    (check "reg-go-preserves-r14" (spu-reg-word slot 14) #xDEADBEEF)
    ;; Non-running path of spu-slot-after also clears both flags
    (setf (aref *spu-wait-dec-pending* slot) 1
          (aref *spu-wait-active* slot) 1
          (isa.spu:spu-status cpu) isa.spu:+spu-stopped+)
    (spu-slot-after slot 1)
    (check "reg-stop-clears-dec-pending" (aref *spu-wait-dec-pending* slot) 0)
    (check "reg-stop-clears-active" (aref *spu-wait-active* slot) 0)))

(progn
  ;; A word that is no SPU instruction (opcode 004, spu-decode gives -1): refused cleanly without OOB crash
  (hle-reset)
  (setq *spu-idle-skip* 1)
  (check "refuse-illegal decode" (isa.spu:spu-decode #x00800000) -1)
  (let* ((slot (spu-alloc spu-owner-none 0))
         (cpu (spu-cpu slot)))
    (spu-ls-put32 slot #x100 #x00800000)
    (spu-go slot #x100)
    (spu-wait-prove slot cpu 200)
    (check "refuse-illegal zero-turn" (aref *spu-wait-prove-turn* slot) 0)
    (check "refuse-illegal last-why" (spu-wait-last-why slot) +spu-wait-why-stop+)))

;; 4. Defects found by reading #6682

(defun swt-proved-slot (dec-init)
  "a slot whose poll loop is proved, its decrementer at DEC-INIT when it began"
  (hle-reset)
  (setq *spu-idle-skip* 1)
  (let ((slot (spu-alloc spu-owner-none 0)))
    (swt-load-poll slot dec-init)
    (spu-run-slot slot 4000)
    (spu-run-slot slot 4000)
    slot))

(progn
  ;; A decrementer that ends an SPU's sleep is a deadline of the machine; a sleep that none ends has no deadline
  (let ((slot (swt-proved-slot 79800)))
    (check "dl-none-awake" (os-next-deadline) no-deadline)
    (setf (aref *spu-wait-sleeping* slot) 1)
    (let ((dt (- (os-next-deadline) (clock-now))))
      (check "dl-proved-sleep" (and (> dt 0) (<= dt 1000)) t))
    (clock-advance-to (+ (clock-now) 1100))
    (check "dl-proved-passed-busy" (spu-busy-p) t))
  (dolist (case '((#x20 "tm") (#x400 "lr")))
    (destructuring-bind (mask label) case
      (hle-reset)
      (let* ((slot (spu-alloc spu-owner-none 0)) (cpu (spu-cpu slot)))
        (dotimes (i (length *swt-event*)) (spu-ls-put32 slot (+ #x100 (* 4 i)) (aref *swt-event* i)))
        (spu-set-reg-word slot 13 mask)
        (setf (isa.spu:spu-dec cpu) 79800 (isa.spu:spu-dec-tb cpu) (ppu-timebase) (isa.spu:spu-dec-frozen cpu) 0)
        (spu-go slot #x100)
        (spu-run-slot slot 100)
        (check (format nil "dl-event-~A-asleep" label) (spu-busy-p) nil)
        (let ((dt (- (os-next-deadline) (clock-now))))
          (check (format nil "dl-event-~A" label) (and (> dt 0) (<= dt 1001)) (= mask #x20)))
        (clock-advance-to (+ (clock-now) 1100))
        (check (format nil "dl-event-~A-passed-busy" label) (spu-busy-p) (= mask #x20))))))

(progn
  ;; Parked while its host thread was in the turn, which then asked for the sleep: nothing of the proof stays
  (let ((slot (swt-proved-slot 100000)))
    (spu-park slot)
    (setf (aref *spu-wait-want-sleep* slot) 1 (aref *spu-wait-dec-pending* slot) 1 (aref *spu-wait-active* slot) 1)
    (spu-slot-after slot 0)
    (check "stale-after-park" (aref *spu-wait-dec-pending* slot) 0)
    (check "stale-after-park-asleep" (aref *spu-wait-sleeping* slot) 0)))

(progn
  ;; A store that ends a proved sleep is no lost reservation's
  (let ((slot (swt-proved-slot 100000000)))
    (setf (aref *spu-wait-sleeping* slot) 1)
    (spu-line-watch slot)
    (mem-write 32 +swt-ea-a+ 1)
    (line-stored +swt-ea-a+)
    (check "count-wait-wakes" *spu-wait-wakes* 1)
    (check "count-line-wakes" *spu-line-wakes* 0))
  ;; Another SPU's write into the local store ends it, and leaves the count that only the machine lock guards
  (let* ((slot (swt-proved-slot 100000000)) (gen (aref *spu-ls-gen* slot)))
    (spu-far-wrote slot #x2000 16)
    (check "far-gen" (aref *spu-ls-gen* slot) gen)
    (check "far-wakes" (spu-wait-wake-needed-p slot (spu-cpu slot)) t)))

(defvar *swt-clock* nil "the time base's next values, the last one again and again, or nil for the machine's own")
(let ((own #'ppu-timebase))
  (defun ppu-timebase ()
    (cond ((null *swt-clock*) (funcall own))
          ((cdr *swt-clock*) (pop *swt-clock*))
          (t (car *swt-clock*)))))

(progn
  ;; The decrementer passes 0 while the refresh runs: wherever that falls between its looks at the clock, the program's
  ;; next read still is above the value it kept
  (dotimes (before 4)
    (let* ((slot (swt-proved-slot 100000)) (cpu (spu-cpu slot))
           (zero (+ (aref *spu-wait-dec-tb* slot) (aref *spu-wait-dec-val* slot))))
      ;; BEFORE looks find it at 0 or above, the next ones below
      (setf (aref *spu-wait-dec-pending* slot) 1
            *swt-clock* (append (loop for i below before collect (- zero 10)) (list (+ zero 10))))
      (spu-wait-refresh-dec slot cpu)
      (setq *swt-clock* (list (+ zero 20)))
      (check (format nil "dec-wrap-between-~D" before) (> (isa.spu::spu-dec-value cpu) (spu-reg-word slot 80)) t)
      (setq *swt-clock* nil)))
  ;; and no wrap is seen that did not happen: the proof looks at the clock (*spu-wait-dec-tb*) before the program's
  ;; read does, 50 ticks here, and the value kept is the decrementer's, not one below it
  (let* ((slot (swt-proved-slot 100000)) (cpu (spu-cpu slot)))
    (decf (aref *spu-wait-dec-val* slot) 50)
    (clock-advance-to (+ (clock-now) 10))
    (setf (aref *spu-wait-dec-pending* slot) 1)
    (spu-wait-refresh-dec slot cpu)
    (check "dec-no-false-wrap" (> (isa.spu::spu-dec-value cpu) (spu-reg-word slot 80)) nil)))

(format t "ok spu-wait-summary~%")
