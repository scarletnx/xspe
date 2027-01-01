;;;; main.lisp - a Snapdragon DSP (aDSP or cDSP): Hexagon threads from reset, an ELF32 image, semihosting.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The machines XSPE_MACHINE=adsp and cdsp share this file; each one's
;;;; params.lisp (loaded before it, after pkg.lisp) gives its facts.
;;;; kit [options] IMAGE. The SoC is the
;;;; QCS6490 (README.md): Linux's device tree [DTS-QCS6490] places the aDSP's
;;;; firmware at 0x86100000 (40 MiB, qcs6490-rb3gen2.dts) and its control at
;;;; 0x03700000; QEMU [QEMUHEX] models the same SoC's cDSP (qcs6490-cdsp: a
;;;; V68, six threads, a JTLB of 128 entries, the DDR from 0x80000000), not
;;;; its aDSP. Here: the build's first Hexagon model (v68), thread 0 in
;;;; system mode from reset (Monitor, SSR.EX; sys.lisp reset-sys), pc the
;;;; image's entry, every address plain memory but the devices' (dev.lisp:
;;;; the L2VIC and the QTimer, on the memory map).
;;;;
;;;; IMAGE is an ELF32 file for EM_QDSP6 (164), little-endian: each PT_LOAD
;;;; segment at its physical address (QEMU's -kernel does the same). A
;;;; trap0(#0) is a semihosting call ([QEMUHEX] hexswi.c, the ARM-compatible
;;;; numbers of semihosting/arm-compat-semi.c): r0 the call, r1 its
;;;; argument; SYS_WRITEC (3), SYS_WRITE0 (4) and SYS_WRITE (5, to
;;;; descriptors 1 and 2) to the console, SYS_EXIT_EXTENDED (0x20) and
;;;; Hexagon's EXCEPTION (0x18, the status in r2) end the run. As in QEMU,
;;;; the trap is delivered after the call (pc EVB + 0x20, SSR.CAUSE 0).
;;;;
;;;;
;;;; Threads: +dsp-threads+ (params.lisp), each a state of its own; thread 0
;;;; runs from reset, the others from start() ([QEMUHEX] cpu_helper.c
;;;; hexagon_start_threads, cpu.c hexagon_cpu_soft_reset: SSR.EX with cause
;;;; 0, pc EVB, MODECTL.E set). They run in turn, +slice+ packets each, the
;;;; core's registers and TLB going with the turn (sys.lisp
;;;; hex-share-globals); a thread's load-locked reservation ends with its
;;;; turn (its store-conditional then fails, as one may). resume() takes
;;;; waiting threads out of wait; stop() clears MODECTL.E, and when no
;;;; thread is on the run ends with thread 0's R2 as its status (QEMU's
;;;; hexagon_stop_thread).
;;;;
;;;; A round of turns advances the clock (dev.lisp) by the most packets a
;;;; thread ran; a round ends at the QTimer's next deadline, where it fires.
;;;;
;;;; Refused, said and stopped as a fault: another semihosting call, nmi(),
;;;; an instruction the description refuses (hex-refused). The run ends
;;;; without a fault when every thread on is waiting or jumps to itself and
;;;; no timer is armed to wake one; with one armed, the clock goes to its
;;;; deadline.

(in-package :sys.qdsp.main)

(declaim (type u32 *opt-regs*))
(defparameter *opt-regs* 0)

(define-machine-options "IMAGE: an ELF32 program for Hexagon (EM_QDSP6)"
  (:flag "--regs" *opt-regs* "at the end: R0-R31, the pc, SSR and ELR"))

(defconstant +stage+ #x10000000)          ; the image's bytes, below the DDR
(defconstant +stage-room+ #x08000000)
(defconstant +path+ #x1000)
(defconstant +path-room+ #xF000)
(defconstant +slice+ 100000)              ; packets of a "frame"
(defconstant +em-qdsp6+ 164)

;; the build's model: the first of XSPE_HEXAGON_MODELS
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun model-fn (suffix) (isa.hexagon::hex-sym (first (hexagon-models)) suffix)))
(defmacro hx (name &rest args) `(,(model-fn name) ,@args))

(defvar *cpu* (make-hexagon))             ; thread 0
(defvar *t1* (make-hexagon))
(defvar *t2* (make-hexagon))
(defvar *t3* (make-hexagon))
(defvar *t4* (make-hexagon))
(defvar *t5* (make-hexagon))
(defconstant +max-threads+ 6)
(declaim (type u32 *dsp-owner*))
(defparameter *dsp-owner* 0)              ; the thread whose state holds the core's registers now

(defun dsp-thread (k)
  (declare (type u32 k))
  (case k (1 *t1*) (2 *t2*) (3 *t3*) (4 *t4*) (5 *t5*) (t *cpu*)))
(declaim (type hexagon *cpu*) (type u64 *dsp-packets* *dsp-slices*) (type u32 *dsp-status*))
(defparameter *dsp-packets* 0)
(defparameter *dsp-slices* 0)
(defparameter *dsp-status* 0)             ; the exit status a semihosting exit gives
(declaim (type u64 *dsp-time* *turn-p0*) (type u32 *turn-n*))
(defparameter *dsp-time* 0)               ; the clock in ns (packets) at the start of the round (dev.lisp)
(defparameter *turn-p0* 0)                ; the owner's hex-packets at the start of its turn
(defparameter *turn-n* 0)                 ; the packets of the last turn

(define-state :packages (:sys.qdsp.main))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3) *opt-no-gpu* 1))

;; the virtual clock: 1000 packets a microsecond (nominal)
(define-machine-counters :frames *dsp-slices* :insns *dsp-packets* :clock (floor *dsp-packets* 1000)
                         :loaded ((apply-options)))
(defun machine-peek (address) (declare (type u32 address)) (mem-read 32 address :le))

;; le16, le32: lib's little-endian reads (src/lib/util.lisp)

;;; ---- loading ---------------------------------------------------------------------------

(defun load-elf (size)
  "the ELF32 image of SIZE bytes at +stage+, its segments at their physical addresses -> a fmt- status"
  (declare (type u32 size))
  (cond
    ((or (< size 52) (/= (le32 +stage+) #x464C457F)) (say 0 "dsp: the image is no ELF") fmt-e-format)
    ((or (/= (mem-read 8 (+ +stage+ 4)) 1) (/= (mem-read 8 (+ +stage+ 5)) 1) (/= (le16 (+ +stage+ 18)) +em-qdsp6+))
     (say 0 "dsp: the image is not a little-endian ELF32 for Hexagon (EM_QDSP6)") fmt-e-unsupported)
    (t
     (let ((phoff (le32 (+ +stage+ 28))) (phent (le16 (+ +stage+ 42))) (phnum (le16 (+ +stage+ 44))) (r fmt-ok))
       (declare (type u32 phoff phent phnum) (type s32 r))
       (dotimes (i phnum)
         (let ((ph (+ +stage+ phoff (* i phent))))
           (when (and (= r fmt-ok) (= (le32 ph) 1) (/= (le32 (+ ph 20)) 0))
             (let ((off (le32 (+ ph 4))) (pa (le32 (+ ph 12))) (filesz (le32 (+ ph 16))) (memsz (le32 (+ ph 20))))
               (declare (type u32 off pa filesz memsz))
               (if (or (> (+ off filesz) size) (> filesz memsz) (> (+ pa memsz) #x100000000)
                       (and (< pa (+ +stage+ +stage-room+)) (> (+ pa memsz) +stage+)))
                   (progn (say 0 "dsp: segment " (udec i) " is outside the image or over its staging area")
                          (setq r fmt-e-format))
                   (progn
                     (guest-move pa (+ +stage+ off) filesz)
                     (guest-zero (+ pa filesz) (- memsz filesz))
                     (say 1 "dsp: segment at " (hex pa 8) " size " (hex memsz 8))))))))
       r))))

(defun machine-boot ()
  (apply-options)
  (let* ((n (host-arg *opt-image* +path+ +path-room+))
         (h (if (or (<= n 0) (>= n +path-room+)) -1 (host-file-open +path+ (wrap 32 n)))))
    (declare (type s32 h))
    (if (< h 0)
        (progn (say 0 "dsp: the image does not open") fmt-e-io)
        (let ((size (host-file-size h)))
          (if (or (< size 0) (> size +stage-room+) (/= (host-file-read h 0 +stage+ (wrap 32 size)) size))
              (progn (host-file-close h) (say 0 "dsp: the image does not read whole") fmt-e-io)
              (progn
                (host-file-close h)
                (let ((r (load-elf (wrap 32 size))))
                  (when (= r fmt-ok)
                    (let ((entry (le32 (+ +stage+ 24))))
                      ;; every thread from reset (HTID, EVB); thread 0 on, the others off until start()
                      (dotimes (k +dsp-threads+)
                        (let ((th (dsp-thread k)))
                          (hx reset-sys th k entry)
                          (setf (hex-semi th) 1)
                          (unless (= k 0) (setf (hex-stop th) 5))))
                      (setq *dsp-owner* 0)
                      (say 1 "dsp: thread 0 from " (hex entry 8) ", " (udec +dsp-threads+) " threads")))
                  r)))))))

;;; ---- semihosting -------------------------------------------------------------------------

(defun va-byte (cpu va)
  "the byte at VA through the TLB (sys.lisp xlate); a fault stops the run"
  (declare (type hexagon cpu) (type u32 va))
  (let ((pa (hx xlate cpu va 0)))
    (mem-read 8 pa)))

(defun va-word (cpu va)
  (declare (type hexagon cpu) (type u32 va))
  (logior (va-byte cpu va) (ash (va-byte cpu (1+ va)) 8) (ash (va-byte cpu (+ va 2)) 16) (ash (va-byte cpu (+ va 3)) 24)))

(defun semihost (cpu)
  "the semihosting call of trap0(#0) -> +run-go+, +run-exit+ or +run-fault+"
  (declare (type hexagon cpu))
  (let ((op (aref (hex-r cpu) 0)) (arg (aref (hex-r cpu) 1)))
    (setf (hex-exc cpu) 0)
    (cond
      ((= op 3) (host-write-char (va-byte cpu arg)) +run-go+)
      ((= op 4)
       (let ((a arg))
         (declare (type u32 a))
         (loop (let ((c (va-byte cpu a))) (when (= c 0) (return)) (host-write-char c)) (setq a (wrap 32 (1+ a)))))
       +run-go+)
      ((= op 5)
       (let ((fd (va-word cpu arg)) (buf (va-word cpu (+ arg 4))) (len (va-word cpu (+ arg 8))))
         (declare (type u32 fd buf len))
         (if (or (= fd 1) (= fd 2))
             (progn (dotimes (i len) (host-write-char (va-byte cpu (wrap 32 (+ buf i)))))
                    (setf (aref (hex-r cpu) 0) 0)
                    +run-go+)
             (progn (say 0 "dsp: SYS_WRITE to descriptor " (udec fd) ": only 1 and 2 are described") +run-fault+))))
      ((= op #x18) (setq *dsp-status* (aref (hex-r cpu) 2)) +run-exit+)
      ((= op #x20) (setq *dsp-status* (va-word cpu (+ arg 4))) +run-exit+)
      (t (say 0 "dsp: semihosting call " (hex op 8) " at pc " (hex (hex-pc cpu) 8) " is not described") +run-fault+))))

;;; ---- the run ------------------------------------------------------------------------------

(defconstant +modectl+ 17)
(declaim (type u32 *dsp-idle*))
(defparameter *dsp-idle* 0)               ; the threads of this turn that wait or jump to themselves

(defun switch-to (k)
  "thread K gets the core's registers and TLB"
  (declare (type u32 k))
  (unless (= k *dsp-owner*)
    (hex-share-globals (dsp-thread *dsp-owner*) (dsp-thread k))
    (setq *dsp-owner* k))
  0)

;; SCHEDCFG.EN: the running thread (the owner) may take interrupt N at priority PRIO when no other
;; thread that may take it has a larger STID.PRIO ([QEMUHEX] hex_interrupts.c is_lowest_prio over
;; hex_is_qualified_for_int: GIE and IAD are the core's, the same for all; SSR.IE, not SSR.EX and
;; IMASK are each thread's; QEMU's lock waits are refused here, sys.lisp)
(defun isa.hexagon:hex-int-lowest-p (n prio)
  (declare (type (unsigned-byte 8) n prio))
  (let ((low t))
    (dotimes (k +dsp-threads+)
      (unless (= k *dsp-owner*)
        (let* ((s (hex-s (dsp-thread k))) (ssr (aref s 6)))
          (when (and (logbitp 18 ssr) (not (logbitp 17 ssr)) (not (logbitp n (aref s 10)))
                     (< prio (ldb (byte 8 16) (aref s 2))))
            (setq low nil)))))
    low))

(defun start-threads (self mask)
  "start(): each thread of MASK but SELF from its soft reset"
  (declare (type u32 self mask))
  (dotimes (k +dsp-threads+)
    (when (and (/= k self) (logbitp k mask))
      (let ((th (dsp-thread k)) (me (dsp-thread self)))
        (setf (aref (hex-s th) 6) (ash 1 17)                  ; SSR: EX, cause 0
              (hex-pc th) (aref (hex-s me) 16)                     ; EVB (the core's: SELF holds it now)
              (hex-stop th) 0 (hex-exc th) 0)
        (setf (aref (hex-s me) +modectl+) (logior (aref (hex-s me) +modectl+) (ash 1 k))))))
  0)

(defun resume-threads (self mask)
  "resume(): each waiting thread of MASK out of wait"
  (declare (type u32 self mask))
  (let ((me (dsp-thread self)))
    (dotimes (k +dsp-threads+)
      (when (and (logbitp k mask) (logbitp (+ 16 k) (aref (hex-s me) +modectl+)))
        (setf (aref (hex-s me) +modectl+) (logandc2 (aref (hex-s me) +modectl+) (ash 1 (+ 16 k))))
        (let ((th (dsp-thread k))) (when (= (hex-stop th) 4) (setf (hex-stop th) 0))))))
  0)

(defun run-thread (k budget)
  "thread K's turn of up to BUDGET packets -> +run-go+, +run-exit+ or +run-fault+; *dsp-idle* counts a
   thread that did nothing"
  (declare (type u32 k budget))
  (switch-to k)
  (setq *turn-p0* (hex-packets (dsp-thread k)))
  (let* ((cpu (dsp-thread k)) (n (hx run cpu budget)) (st (hex-stop cpu)))
    (setq *dsp-packets* (+ *dsp-packets* n) *turn-n* n)
    (setf (isa.hexagon::hex-resv-on cpu) 0)
    (let ((sm (hex-startmask cpu)) (rm (hex-resumemask cpu)))
      (setf (hex-startmask cpu) 0 (hex-resumemask cpu) 0)
      (unless (= sm 0) (start-threads k sm))
      (unless (= rm 0) (resume-threads k rm)))
    (cond
      ((/= (hex-nmimask cpu) 0)
       (say 0 "dsp: thread " (udec k) " nmi " (hex (hex-nmimask cpu) 2) ": not described yet")
       +run-fault+)
      ((= st 0) +run-go+)
      ;; trap0 with SSR.EX set is a double exception: no call (QEMU's order)
      ((and (= st 6) (logbitp 17 (aref (hex-s cpu) 6)))
       (setf (hex-stop cpu) 0)
       (hx deliver cpu)
       +run-go+)
      ((= st 6)
       (let ((r (semihost cpu)))
         (when (= r +run-go+)
           ;; then the trap as QEMU delivers it: cause 0, ELR the next packet
           (setf (hex-exc cpu) +exc-trap0+ (hex-trapno cpu) 0 (hex-stop cpu) 0)
           (hx deliver cpu))
         r))
      ((= st 1) (setq *dsp-idle* (+ *dsp-idle* 1)) +run-go+)
      ((= st 4) (setq *dsp-idle* (+ *dsp-idle* 1)) +run-go+)
      ((= st 5)
       ;; stop(): MODECTL.E off; the run ends when no thread is on
       (setf (aref (hex-s cpu) +modectl+) (logandc2 (aref (hex-s cpu) +modectl+) (ash 1 k)))
       +run-go+)
      ((= st 3)
       (say 0 "dsp: thread " (udec k) " refused at pc " (hex (hex-pc cpu) 8) ": what " (udec (hex-refused cpu))
            " (src/isa/hexagon/state.lisp, +refused-...+)")
       +run-fault+)
      (t (say 0 "dsp: thread " (udec k) " stop " (udec st) " exc " (hex (hex-exc cpu) 4) " at pc "
              (hex (hex-pc cpu) 8))
         +run-fault+))))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *dsp-slices* (+ *dsp-slices* 1) *dsp-idle* 0)
  ;; the timers due at the round's start fire (dev.lisp); the round ends at the next deadline
  (dev-tick)
  (let ((r +run-go+) (on 0) (most 0) (budget (dev-budget +slice+)))
    (declare (type u32 on most budget))
    (dotimes (k +dsp-threads+)
      (when (= r +run-go+)
        ;; a thread runs while MODECTL.E has it (the core's copy is the owner's)
        (when (and (logbitp k (aref (hex-s (dsp-thread *dsp-owner*)) +modectl+))
                   (/= (hex-stop (dsp-thread k)) 5))
          (setq on (1+ on))
          (setq r (run-thread k budget))
          (setq most (max most *turn-n*)))))
    ;; the threads ran in parallel: the clock advances by the most packets one ran
    (setq *dsp-time* (+ *dsp-time* most))
    (cond ((/= r +run-go+) r)
          ((= (logand (aref (hex-s (dsp-thread *dsp-owner*)) +modectl+) #xFFFF) 0)
           (setq *dsp-status* (aref (hex-r *cpu*) 2))
           (say 1 "dsp: every thread stopped; status thread 0's R2")
           +run-exit+)
          ;; every thread waits or jumps to itself: the clock goes to the next deadline, if any
          ((and (> on 0) (>= *dsp-idle* on) (/= (dev-deadline) 0))
           (setq *dsp-time* (max *dsp-time* (dev-deadline)))
           +run-go+)
          ((and (> on 0) (>= *dsp-idle* on))
           (say 1 "dsp: every thread waits or jumps to itself, and no timer is armed")
           +run-exit+)
          (t +run-go+))))

(defun machine-exit-status () *dsp-status*)

(defun machine-state-check (r)
  (declare (type (signed-byte 32) r))
  r)

(defun machine-status ()
  (say 0 "ok frame " (udec *dsp-slices*) " packets " (udec *dsp-packets*) " pc " (hex (hex-pc *cpu*) 8)))

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: packets " (udec *dsp-packets*))
  (when (= *opt-regs* 1)
    (let ((cpu *cpu*))
      (dotimes (i 32)
        (host-write-string "r") (host-write-udec i) (host-write-string " ")
        (host-write-udec (aref (hex-r cpu) i)) (host-newline))
      (host-write-string "pc ") (host-write-udec (hex-pc cpu)) (host-newline)
      (host-write-string "ssr ") (host-write-udec (aref (hex-s cpu) 6)) (host-newline)
      (host-write-string "elr ") (host-write-udec (aref (hex-s cpu) 3)) (host-newline))))

(define-machine-entry)
