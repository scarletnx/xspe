;; The SPU pool's writes into a slot's local store (spu.lisp): each says its
;; slot and range once through spu-ls-changed, as a recompiler that keeps
;; blocks of LS code needs; a slice runs through spu-exec-slice with its slot.

(in-package :sys.ps3.lv2)

(hle-reset)
(defvar *changed* nil)
(defun spu-ls-changed (slot addr nbytes)
  (push (list slot addr nbytes) *changed*)
  nil)
(defun show-changed (what)
  (format t "~A:~{ ~{slot ~D ~5,'0X+~X~}~}~%" what (reverse *changed*))
  (setq *changed* nil))

(spu-reset)
(let ((a (spu-alloc spu-owner-none 0)) (b (spu-alloc spu-owner-none 0)))
  (show-changed "alloc two")
  (spu-ls-put16 b #x1E8 #x544B)
  (spu-ls-put32 b #x1C8 7)
  (spu-ls-put64 a #x1C0 #x0123456789ABCDEF)
  (show-changed "puts")
  (let ((w (isa.spu:spu-assemble '((isa.spu::il 3 1) (isa.spu::stop 0)))))
    (mem-write 32 #x00300000 (first w))
    (mem-write 32 #x00300004 (second w)))
  (spu-ls-from-mem a #x4C00 #x00300000 8)
  (show-changed "a job's code")
  (format t "words ~8,'0X ~8,'0X ~8,'0X~%" (spu-ls-u32 a #x4C00) (spu-ls-u32 b #x1C8) (spu-ls-u32 b #x1E8))
  (spu-go a #x4C00)
  (format t "slice ran ~D, r3 ~D, status ~X~%" (spu-exec-slice a (spu-cpu a) 100) (spu-reg-word a 3)
          (isa.spu:spu-status (spu-cpu a)))
  (show-changed "the slice"))

;; A reservation store is observable even when it writes back the
;; value already there. Only the line containing the store loses its
;; reservation [CBEPH].
(spu-reset)
(let* ((slot (spu-alloc spu-owner-thread 0)) (cpu (spu-cpu slot)) (line #x400000))
  (setf (aref *spu-state* slot) spu-running
        (isa.spu:spu-status cpu) isa.spu:+spu-waiting+
        (isa.spu:spu-wait-ch cpu) 0
        (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-lr+)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (spu-line-watch slot)
  (line-stored (+ line 128))
  (when (spu-runnable-p slot) (error "store in a different line woke the SPU"))
  (line-stored line)
  (spu-line-woken slot (+ line 128))
  (unless (and (= *spu-line-watching* 1) (not (spu-runnable-p slot)))
    (error "an unchanged HLE read or a stale wake removed the watch"))
  (core::line-committed (+ line 124))
  (line-stored (+ line 124))
  (unless (and (spu-runnable-p slot) (= (isa.spu:spu-llr-valid cpu) 0)
               (logtest (isa.spu:spu-event-stat cpu) isa.spu:+spu-event-lr+)
               (= *spu-line-watching* 0))
    (error "same-value store did not raise SPU_EVENT_LR")))

;; A store between GETLLAR and the first wait must survive even if
;; the 128 bytes at the wait are identical to the snapshot [CBEPH].
(spu-reset)
(let* ((slot (spu-alloc spu-owner-thread 0)) (cpu (spu-cpu slot)) (line #x400000))
  (setf (aref *spu-state* slot) spu-running
        (isa.spu:spu-status cpu) isa.spu:+spu-waiting+
        (isa.spu:spu-wait-ch cpu) 0
        (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-lr+)
  (mem-write 32 line 7)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (when (csync-cas line 8 7) (error "a failed CAS succeeded"))
  (unless (csync-cas (+ line 128) 0 0) (error "neighbour CAS failed"))
  (when (spu-line-watch slot) (error "a failed or unrelated store ended the reservation"))
  (spu-line-unwatch slot)
  (unless (csync-cas line 7 7) (error "equal CAS failed"))
  (unless (and (spu-line-watch slot) (spu-runnable-p slot)
               (logtest (isa.spu:spu-event-stat cpu) isa.spu:+spu-event-lr+)
               (= *spu-line-watching* 0))
    (error "lost a store before sleep")))

;; A sleep that no store ended is counted as late, one that a store ended is not, nor one that ends with the
;; reservation still there.
(spu-reset)
(let* ((slot (spu-alloc spu-owner-thread 0)) (cpu (spu-cpu slot)) (line #x400000))
  (setf (aref *spu-state* slot) spu-running
        (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-lr+)
  (flet ((counts (store)
           (setf (isa.spu:spu-status cpu) isa.spu:+spu-waiting+
                 (isa.spu:spu-wait-ch cpu) 0
                 (isa.spu:spu-event-stat cpu) 0)
           (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
           (when (spu-line-watch slot) (error "the line changed before the sleep"))
           (funcall store)
           (spu-runnable-p slot)                      ; its thread's look after the sleep
           (spu-line-begin slot)
           (list *spu-line-wakes* *spu-line-late* *spu-line-watching*)))
    (let ((got (list (counts (lambda () nil))
                     (counts (lambda () (mem-write 32 line 1)))
                     (counts (lambda () (core::line-committed line) (line-stored line)))
                     (counts (lambda () (mem-write 32 line 2))))))
      (unless (equal got '((0 0 0) (0 1 0) (1 1 0) (1 2 0)))
        (error "late sleeps counted wrong: ~S" got)))))

;; A late wake for an old reservation cannot break a new GETLLAR
;; of the same line. A later PUTLLUC must break the other reservation.
(spu-reset)
(let* ((a (spu-alloc spu-owner-thread 0)) (b (spu-alloc spu-owner-thread 1))
       (cpu (spu-cpu a)) (other (spu-cpu b)) (line #x400000))
  (setf (aref *spu-state* a) spu-running
        (isa.spu:spu-status cpu) isa.spu:+spu-waiting+
        (isa.spu:spu-wait-ch cpu) 0
        (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-lr+)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (core::line-committed line)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (spu-line-watch a)
  (line-stored line)
  (when (spu-runnable-p a) (error "late wake broke a new reservation"))
  (spu-line-unwatch a)
  (isa.spu::mfc-execute other #xD0 0 128 #x1000 line 0)
  (isa.spu::mfc-execute other #xB0 0 128 #x1000 line 0)
  (isa.spu::mfc-execute cpu #xB4 0 128 #x1000 line 0)
  (unless (= (isa.spu::spu-mfc-atomic-stat cpu) isa.spu::+mfc-putllc-failure+)
    (error "PUTLLC succeeded after a conflicting PUTLLUC")))

;; A PPU lwarx/stwcx. reservation covers the full 128-byte granule: an SPU
;; PUTLLC writing a different word in the same cache line must cause stwcx.
;; to fail even when the reserved word itself is unchanged [PPCISA, CBEPH].
(spu-reset)
(let* ((slot (spu-alloc spu-owner-thread 0)) (scpu (spu-cpu slot))
       (pcpu (thr-cpu 0)) (line #x400000)
       (lwarx #x7C602028)               ; lwarx r3, 0, r4
       (stwcx #x7CA0212D))              ; stwcx. r5, 0, r4
  (mem-write 32 line #x11)
  (mem-write 32 (+ line 4) #x22)
  (setf (aref (isa.ppc:ppu-gpr pcpu) 4) line
        (aref (isa.ppc:ppu-gpr pcpu) 5) #x99
        (isa.ppc:ppu-cr pcpu) 0
        (isa.ppc:ppu-reserve-valid pcpu) 0
        (isa.ppc::ppu-reserve-monitor pcpu) 0)
  (isa.ppc:ppu-execute pcpu lwarx)
  (unless (and (= (aref (isa.ppc:ppu-gpr pcpu) 3) #x11) (isa.ppc::ppc-reserved-p pcpu))
    (error "lwarx did not acquire the PPU reservation monitor"))
  ;; A commit in a neighbouring 128-byte line must leave the reservation intact.
  (core::line-committed (+ line 128))
  (unless (isa.ppc::ppc-reserved-p pcpu)
    (error "commit in another cache line broke the PPU reservation"))
  ;; SPU modifies word 1 (+4) of the same 128-byte line while leaving word 0 untouched.
  (isa.spu::mfc-execute scpu #xD0 0 128 #x1000 line 0)
  (spu-ls-put32 slot #x1004 #x33)
  (isa.spu::mfc-execute scpu #xB4 0 128 #x1000 line 0)
  (unless (= (isa.spu::spu-mfc-atomic-stat scpu) isa.spu::+mfc-putllc-success+)
    (error "SPU PUTLLC failed unexpectedly"))
  (when (isa.ppc::ppc-reserved-p pcpu)
    (error "SPU PUTLLC in the same cache line did not clear the PPU monitor"))
  (isa.ppc:ppu-execute pcpu stwcx)
  (when (or (logbitp 29 (isa.ppc:ppu-cr pcpu)) (/= (mem-read 32 line) #x11) (/= (mem-read 32 (+ line 4)) #x33))
    (error "PPU stwcx. succeeded after an SPU PUTLLC modified another word in the same cache line"))
  ;; A fresh lwarx followed by stwcx. with no conflicting commit succeeds and invalidates an SPU GETLLAR.
  (isa.spu::mfc-execute scpu #xD0 0 128 #x1000 line 0)
  (isa.ppc:ppu-execute pcpu lwarx)
  (isa.ppc:ppu-execute pcpu stwcx)
  (unless (and (logbitp 29 (isa.ppc:ppu-cr pcpu)) (= (mem-read 32 line) #x99))
    (error "uncontested PPU lwarx/stwcx. failed"))
  (when (isa.spu::mfc-reserved-p scpu)
    (error "PPU stwcx. did not clear the SPU reservation monitor on the same line")))

;; os-unit-recheck must return UNIT-RECHECK-READY (not a 1 us sleep) when the
;; watched reservation line has already changed and SPU_EVENT_LR is unmasked,
;; and fall back to spu-recheck-usec when unchanged or when SPU_EVENT_LR is masked.
(spu-reset)
(let* ((slot (spu-alloc spu-owner-thread 0)) (cpu (spu-cpu slot)) (line #x400000))
  (setf (aref *spu-state* slot) spu-running
        (isa.spu:spu-status cpu) isa.spu:+spu-waiting+
        (isa.spu:spu-wait-ch cpu) 0
        (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-lr+
        (isa.spu:spu-event-stat cpu) 0)
  (mem-write 32 line #x1234)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (unless (= (os-unit-recheck slot) (spu-recheck-usec slot))
    (error "unchanged reservation did not return spu-recheck-usec"))
  (spu-line-unwatch slot)
  (mem-write 32 line #x5678)
  (unless (and (= (os-unit-recheck slot) unit-recheck-ready)
               (spu-runnable-p slot)
               (= *spu-line-watching* 0))
    (error "changed reservation did not return unit-recheck-ready"))
  ;; Masked SPU_EVENT_LR: losing the reservation does not make the SPU runnable.
  (setf (isa.spu:spu-status cpu) isa.spu:+spu-waiting+
        (isa.spu:spu-wait-ch cpu) 0
        (isa.spu:spu-event-mask cpu) 0
        (isa.spu:spu-event-stat cpu) 0)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (mem-write 32 line #x9ABC)
  (unless (and (= (os-unit-recheck slot) (spu-recheck-usec slot))
               (not (spu-runnable-p slot))
               (= *spu-line-watching* 0))
    (error "masked SPU_EVENT_LR unexpectedly returned unit-recheck-ready"))
  ;; stripe_gen fast-path + byte-127 change detection in spu-line-lost
  (setf (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-lr+
        (isa.spu:spu-event-stat cpu) 0)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (let ((g0 (host-line-gen line)) (gn0 (host-line-gen (+ line 128))))
    (core::line-committed (+ line 128))
    (unless (and (= (host-line-gen line) g0) (/= (host-line-gen (+ line 128)) gn0))
      (error "line-committed did not isolate 128B stripe generation"))
    (spu-line-lost cpu)
    (when (= (isa.spu:spu-llr-valid cpu) 0)
      (error "neighbour stripe bump wrongly lost SPU reservation"))
    ;; Plain byte write at offset 127 without bumping stripe_gen still loses reservation
    (mem-write 8 (+ line 127) (logxor (mem-read 8 (+ line 127)) #x55))
    (spu-line-lost cpu)
    (unless (and (= (isa.spu:spu-llr-valid cpu) 0)
                 (logtest (isa.spu:spu-event-stat cpu) isa.spu:+spu-event-lr+))
      (error "spu-line-lost missed plain write at byte 127")))
  ;; bytes-stored bumps stripe_gen for every touched 128B line (breaks reservations on equal-value puts)
  (setf (isa.spu:spu-event-stat cpu) 0)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (let ((g0 (host-line-gen line)) (g1 (host-line-gen (+ line 128))) (g2 (host-line-gen (+ line 256))))
    (bytes-stored line 256)
    (unless (and (/= (host-line-gen line) g0)
                 (/= (host-line-gen (+ line 128)) g1)
                 (= (host-line-gen (+ line 256)) g2))
      (error "bytes-stored did not bump each touched 128B stripe"))
    (when (isa.spu::mfc-reserved-p cpu)
      (error "equal-value bytes-stored did not break SPU reservation")))
  ;; Lock-free spu-lr-spin-wait resolves a bumped reservation without taking sched_lock
  (setf (isa.spu:spu-status cpu) isa.spu:+spu-waiting+
        (isa.spu:spu-wait-ch cpu) 0
        (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-lr+
        (isa.spu:spu-event-stat cpu) 0)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (setf (aref *spu-lr-spin-budget* slot) 1000
        (aref *spu-lr-spin-way* slot) wait-way-spin-pause
        (aref *spu-lr-spin-mhz* slot) 0
        (aref *spu-lr-spin-hit-ns* slot) 0)
  (core::line-committed line)
  (unless (and (spu-lr-spin-wait slot cpu)
               (logtest (isa.spu:spu-event-stat cpu) isa.spu:+spu-event-lr+)
               (> (aref *spu-lr-spin-hit-ns* slot) 0))
    (error "spu-lr-spin-wait did not resolve lost reservation lock-free")))

;; os-host-quantum must not cap quantum to +thr-woke-insns+ unless a vblank is actively deferred.
(let ((saved-wd (aref *thr-woke-deadline* 0))
      (saved-def *plat-vb-deferred-until*))
  (setf (aref *thr-woke-deadline* 0) (logior (ash +thr-woke-insns+ 56) 1000)
        *plat-vb-deferred-until* 0)
  (unless (= (os-host-quantum 0 100000) 100000)
    (error "os-host-quantum capped quantum when no vblank was deferred"))
  (setq *plat-vb-deferred-until* 3000)
  (unless (= (os-host-quantum 0 100000) +thr-woke-insns+)
    (error "os-host-quantum did not cap quantum while a vblank was deferred"))
  (setf (aref *thr-woke-deadline* 0) saved-wd
        *plat-vb-deferred-until* saved-def))

;; 16.4: line-stored and bytes-stored wake PPU threads waiting in WAIT-RETRY on the stored 128B line.
(ppu-thread-reset)
(let ((line #x400000) (pcpu (thr-cpu 0)))
  (setq *thr-current* 0)
  (setf (ppu-pc pcpu) #x20000)
  (hle-retry pcpu (+ line 16))
  (unless (and (= (aref *thr-state* 0) thread-waiting) (= *hle-retry-waiting* 1))
    (error "hle-retry did not enter wait-retry"))
  (line-stored (+ line 128))
  (unless (= (aref *thr-state* 0) thread-waiting)
    (error "line-stored on unrelated line woke wait-retry thread"))
  (line-stored line)
  (unless (and (= (aref *thr-state* 0) thread-ready) (= *hle-retry-waiting* 0))
    (error "line-stored on same 128B line did not wake wait-retry thread"))
  ;; bytes-stored wakes wait-retry across a multi-line DMA put range
  (hle-retry pcpu (+ line 160))
  (bytes-stored line 256)
  (unless (and (= (aref *thr-state* 0) thread-ready) (= *hle-retry-waiting* 0))
    (error "bytes-stored did not wake wait-retry thread in touched range")))

;; 16.2: weak-lock fast path for short sys_timer_usleep (sc 141) when RSX FIFO is idle.
(ppu-thread-reset)
(let ((pcpu (thr-cpu 0)) (pc #x20000))
  (mem-write 32 pc #x44000002) ; sc
  (mem-write 32 sched-rsx-control #x1000)
  (mem-write 32 (+ sched-rsx-control 4) #x1000)
  (setf (ppu-pc pcpu) pc
        (aref *thr-weak-sleep-us* 0) 0
        (aref *thr-weak-usleep-ok* 0) 1
        (aref (ppu-gpr pcpu) 11) 141
        (aref (ppu-gpr pcpu) 3) 30)
  (unless (and (= (os-call-weak 0) 0)
               (= (ppu-pc pcpu) (+ pc 4))
               (= (aref (ppu-gpr pcpu) 3) cell_ok)
               (= (aref *thr-weak-sleep-us* 0) 30))
    (error "short sys_timer_usleep did not take weak-lock fast path"))
  ;; Full 64-bit r11 check: non-zero upper 32 bits must NOT match syscall 141
  (setf (ppu-pc pcpu) pc (aref (ppu-gpr pcpu) 11) (logior (ash 1 32) 141) (aref (ppu-gpr pcpu) 3) 30)
  (unless (= (os-call-weak 0) os-call-not-weak)
    (error "64-bit r11 with upper bits set unexpectedly matched syscall 141"))
  (setf (aref (ppu-gpr pcpu) 11) 141)
  ;; Per-turn accumulated weak-sleep budget: exceeding sched-host-tick forces strong path until next turn
  (setf (ppu-pc pcpu) pc (aref (ppu-gpr pcpu) 3) sched-host-tick)
  (unless (= (os-call-weak 0) os-call-not-weak)
    (error "accumulated weak sleep exceeding sched-host-tick was not capped"))
  (os-weak-allow-p 0)
  (setf (ppu-pc pcpu) pc (aref (ppu-gpr pcpu) 3) 30)
  (unless (and (= (os-call-weak 0) 0) (= (aref *thr-weak-sleep-us* 0) 30))
    (error "os-weak-allow-p did not reset weak-sleep budget"))
  ;; Active vblank deferral suppresses weak usleep
  (let ((saved-def *plat-vb-deferred-until*))
    (setq *plat-vb-deferred-until* 5000)
    (os-weak-allow-p 0)
    (setf (ppu-pc pcpu) pc (aref (ppu-gpr pcpu) 3) 30)
    (unless (= (os-call-weak 0) os-call-not-weak)
      (error "weak usleep was not suppressed while vblank deferral was active"))
    (setq *plat-vb-deferred-until* saved-def)
    (os-weak-allow-p 0))
  ;; Yield (usec = 0) and long sleeps (> sched-host-tick) must fall back to strong path
  (setf (ppu-pc pcpu) pc (aref (ppu-gpr pcpu) 3) 0)
  (unless (= (os-call-weak 0) os-call-not-weak)
    (error "sys_timer_usleep(0) unexpectedly took weak path"))
  (setf (ppu-pc pcpu) pc (aref (ppu-gpr pcpu) 3) (+ sched-host-tick 1))
  (unless (= (os-call-weak 0) os-call-not-weak)
    (error "long sys_timer_usleep unexpectedly took weak path"))
  ;; Pending RSX FIFO (put /= get) must fall back to strong path so run loop is woken
  (mem-write 32 sched-rsx-control #x1020)
  (setf (ppu-pc pcpu) pc (aref (ppu-gpr pcpu) 3) 30)
  (unless (= (os-call-weak 0) os-call-not-weak)
    (error "sys_timer_usleep with pending RSX FIFO unexpectedly took weak path"))
  (mem-write 32 sched-rsx-control #x1000)
  ;; Non-weak HLE trap and active watch must return os-call-not-weak leaving pc and npc unchanged
  (mem-write 32 pc (hle-trap-word hle-function-count))
  (setf (ppu-pc pcpu) pc (ppu-npc pcpu) (+ pc #x77))
  (unless (and (= (os-call-weak 0) os-call-not-weak)
               (= (ppu-pc pcpu) pc)
               (= (ppu-npc pcpu) (+ pc #x77)))
    (error "os-call-weak modified pc or npc on non-weak HLE trap"))
  (let ((saved-watch *watch-len*))
    (setq *watch-len* 4)
    (setf (ppu-pc pcpu) pc (ppu-npc pcpu) (+ pc #x88))
    (unless (and (= (os-call-weak 0) os-call-not-weak)
                 (= (ppu-pc pcpu) pc)
                 (= (ppu-npc pcpu) (+ pc #x88)))
      (error "os-call-weak modified pc or npc while watch was active"))
    (setq *watch-len* saved-watch)))

;; 16.1: host-wait-word reference + os-wait-word-ea hook for wait-retry
(ppu-thread-reset)
(let ((ea #x400040) (pcpu (thr-cpu 0)))
  (mem-write 32 ea #x11223344)
  (unless (= (host-wait-word ea #x11223344 1000 wait-way-spin-pause 0) 0)
    (error "host-wait-word reported change when word matched expected"))
  (unless (= (host-wait-word ea #x00000000 1000 wait-way-spin-pause 0) 1)
    (error "host-wait-word missed word differing from expected"))
  (setq *thr-current* 0)
  (setf (ppu-pc pcpu) #x20000)
  (hle-retry pcpu ea)
  (unless (= (os-wait-word-ea 0) ea)
    (error "os-wait-word-ea did not return guest word address for wait-retry"))
  ;; Direct sched-block on uart-retry-key (vsh.lisp) must return 0 from os-wait-word-ea
  ;; and waking it via hle-retry-wake must NOT skew *hle-retry-waiting* for counted waiters.
  (sched-block 1 wait-retry uart-retry-key 0)
  (unless (and (= (os-wait-word-ea 1) 0) (= *hle-retry-waiting* 1))
    (error "uncounted uart-retry-key wait-retry returned nonzero ea or skewed count"))
  (hle-retry-wake uart-retry-key)
  (unless (and (= (aref *thr-state* 1) thread-ready) (= *hle-retry-waiting* 1))
    (error "waking uncounted uart-retry-key skewed *hle-retry-waiting*"))
  (hle-retry-wake ea)
  (unless (and (= (os-wait-word-ea 0) 0) (= *hle-retry-waiting* 0))
    (error "os-wait-word-ea returned nonzero or count remained nonzero after wake"))
  ;; Synthetic retry keys (net-retry-key, uart-retry-key, mempool handles) must return 0
  (hle-retry pcpu net-retry-key)
  (unless (= (os-wait-word-ea 0) 0)
    (error "os-wait-word-ea leaked synthetic net-retry-key"))
  (hle-retry-wake net-retry-key)
  (hle-retry pcpu uart-retry-key)
  (unless (= (os-wait-word-ea 0) 0)
    (error "os-wait-word-ea leaked synthetic uart-retry-key"))
  (hle-retry-wake uart-retry-key)
  (hle-retry pcpu #x58000001)
  (unless (= (os-wait-word-ea 0) 0)
    (error "os-wait-word-ea leaked mempool handle #x58000001"))
  (hle-retry-wake #x58000001)
  (hle-retry pcpu #x58000004)
  (unless (= (os-wait-word-ea 0) 0)
    (error "os-wait-word-ea leaked mempool handle #x58000004"))
  (hle-retry-wake #x58000004)
  ;; cellGcmSys waits on RSX get (+4), not put (+0), when wobj is sched-rsx-control
  (hle-retry pcpu sched-rsx-control)
  (unless (= (os-wait-word-ea 0) (+ sched-rsx-control 4))
    (error "os-wait-word-ea did not map sched-rsx-control to RSX get (+4)"))
  (hle-retry-wake sched-rsx-control)
  (unless (= *hle-retry-waiting* 0)
    (error "*hle-retry-waiting* nonzero after synthetic key wakes")))

;; Channel-0 / IE SPU waits ask for a deadline only when a decrementer runs or
;; a watched lock-line reservation is active (#6488).
(spu-reset)
(let* ((slot (spu-alloc spu-owner-thread 0)) (cpu (spu-cpu slot))
       (line #x400000) (now (isa.spu:spu-timebase cpu)))
  (setf (aref *spu-state* slot) spu-running
        (isa.spu:spu-status cpu) isa.spu:+spu-waiting+
        (isa.spu:spu-wait-ch cpu) 0
        (isa.spu:spu-ie cpu) 0
        (isa.spu:spu-event-stat cpu) 0
        (isa.spu:spu-llr-valid cpu) 0
        (isa.spu:spu-dec-frozen cpu) 1)
  ;; No active TM and no active LR: must return 0 (no 1 ms polling).
  (dolist (m (list 0
                   (logior isa.spu::+spu-event-tg+ isa.spu::+spu-event-sn+
                           isa.spu::+spu-event-mb+ isa.spu::+spu-event-le+
                           isa.spu::+spu-event-s1+ isa.spu::+spu-event-s2+)
                   isa.spu:+spu-event-lr+
                   isa.spu:+spu-event-tm+))
    (setf (isa.spu:spu-event-mask cpu) m)
    (unless (and (= (spu-recheck-usec slot) 0) (= (os-unit-recheck slot) 0) (= *spu-line-watching* 0))
      (error "channel-0 wait with mask ~X and no active deadline returned ~D" m (spu-recheck-usec slot))))
  ;; Active reservation with LR masked: still 0 and no line watch.
  (setf (isa.spu:spu-event-mask cpu) isa.spu::+spu-event-s1+)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (unless (and (= (spu-recheck-usec slot) 0) (= (os-unit-recheck slot) 0) (= *spu-line-watching* 0))
    (error "masked LR reservation unexpectedly requested a recheck or watch"))
  ;; Active decrementer alone: exact ceiling microseconds across boundaries.
  (setf (isa.spu:spu-llr-valid cpu) 0
        (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-tm+
        (isa.spu:spu-dec-frozen cpu) 0
        (isa.spu:spu-dec-tb cpu) now)
  (dolist (pair '((0 . 1) (78 . 1) (79 . 2) (79799 . 1000) (1595999 . 20000) (#xFFFFFFFF . 53821646)))
    (setf (isa.spu:spu-dec cpu) (car pair))
    (unless (= (spu-recheck-usec slot) (cdr pair))
      (error "dec=~D gave ~D us, expected ~D" (car pair) (spu-recheck-usec slot) (cdr pair))))
  ;; Already-underflowed decrementer returns UNIT-RECHECK-READY without mutating CPU state.
  (setf (isa.spu:spu-dec cpu) 10
        (isa.spu:spu-dec-tb cpu) (wrap 64 (- now 11)))
  (unless (and (= (spu-recheck-usec slot) unit-recheck-ready)
               (= (isa.spu:spu-event-stat cpu) 0)
               (= (isa.spu:spu-dec-tb cpu) (wrap 64 (- now 11))))
    (error "expired decrementer did not return pure unit-recheck-ready"))
  ;; Active LR combined with active TM: takes min(tm-us, spu-lr-recheck-usec), and expired TM wins & unwatches.
  (mem-write 32 line #x2468)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (setf (isa.spu:spu-event-mask cpu) (logior isa.spu:+spu-event-lr+ isa.spu:+spu-event-tm+)
        (isa.spu:spu-dec-tb cpu) now
        (isa.spu:spu-dec cpu) 15959)    ; 200 us < 1000 us
  (unless (= (spu-recheck-usec slot) 200)
    (error "LR + 200 us TM did not take shorter TM deadline"))
  (setf (isa.spu:spu-dec cpu) 1595999)  ; 20000 us > 1000 us
  (unless (= (spu-recheck-usec slot) spu-lr-recheck-usec)
    (error "LR + 20000 us TM did not cap at spu-lr-recheck-usec"))
  (setf (isa.spu:spu-dec cpu) 10
        (isa.spu:spu-dec-tb cpu) (wrap 64 (- now 11)))
  (unless (and (= (os-unit-recheck slot) unit-recheck-ready) (= *spu-line-watching* 0))
    (error "LR + expired TM did not return unit-recheck-ready and clear line watch"))
  ;; Non-ch0 wait: IE=0 always 0; IE=1 respects TM/LR and watches line when LR is active.
  (setf (isa.spu:spu-wait-ch cpu) isa.spu::+spu-rdinmbox+
        (isa.spu:spu-ie cpu) 0
        (isa.spu:spu-dec-tb cpu) now
        (isa.spu:spu-dec cpu) 15959)
  (unless (= (os-unit-recheck slot) 0)
    (error "non-ch0 wait with IE=0 unexpectedly requested recheck"))
  (setf (isa.spu:spu-ie cpu) 1
        (isa.spu:spu-event-mask cpu) isa.spu::+spu-event-mb+)
  (unless (= (os-unit-recheck slot) 0)
    (error "non-ch0 wait with IE=1 and only MB unmasked unexpectedly requested recheck"))
  (setf (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-tm+)
  (unless (= (os-unit-recheck slot) 200)
    (error "non-ch0 wait with IE=1 and active TM did not return TM deadline"))
  (setf (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-lr+
        (isa.spu:spu-event-stat cpu) 0)
  (isa.spu::mfc-execute cpu #xD0 0 128 #x1000 line 0)
  (unless (and (= (os-unit-recheck slot) spu-lr-recheck-usec) (= *spu-line-watching* 1))
    (error "non-ch0 wait with IE=1 and active LR did not watch line"))
  (mem-write 32 line #x1357)
  (unless (and (= (os-unit-recheck slot) unit-recheck-ready) (= *spu-line-watching* 0))
    (error "non-ch0 wait with IE=1 did not return unit-recheck-ready on changed line")))
