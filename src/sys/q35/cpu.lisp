;;;; cpu.lisp - the Q35 machine's CPU: its memory and port accesses through the board, its interrupts, its run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The i386 guest with its system level (src/isa/i386, the i386-sys
;;;; switch), interpreted. The hooks it leaves to a machine, defined again
;;;; here: the linear accesses (i386-bus-*: through paging, i386-xlate, to
;;;; the physical map, mem.lisp), the page walks' physical accesses, the
;;;; I/O ports (board.lisp), the TSC (*TICKS*) and the code's version for
;;;; the decode cache (mem.lisp's page counts).
;;;;
;;;; The run loop takes interrupts before an instruction ([SDM3] 7.8.3:
;;;; IF set, no MOV SS or STI shadow): the local APIC's first, then the
;;;; 8259 pair's through LINT0. A halted CPU waits to the next timer event.
;;;; A reset (CF9h, port 92h, the i8042) restarts the machine with RAM kept.

(in-package :sys.q35)

(defconstant +cpu-go+ 0)       ; the slice ran out
(defconstant +cpu-stop+ 1)     ; the CPU stopped on what is not described (said)
(defconstant +cpu-off+ 2)      ; the machine powered off (ACPI S5)

(declaim (type u32 *cpu-stopped* *cpu-faulted* *resets* *halts* *smis* *intrs* *intrs64*))
;; the external interrupts taken, and those of 64-bit mode (--log 3 says the first 64)
(defparameter *intrs* 0)
(defparameter *intrs64* 0)
(defparameter *cpu-stopped* 0)
(defparameter *cpu-faulted* 0)
(defparameter *resets* 0)
(defparameter *halts* 0)
(defparameter *smis* 0)

;; where the last 256 runs of instructions ended (CS << 48 | RIP of a run's last instruction before a
;; transfer), said at a stop with --log 2 or more
(declaim (type (simple-array u64 (256)) *trail*) (type u32 *trail-at*))
(defparameter *trail* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *trail-at* 0)

(defun say-trail ()
  (dotimes (k 256)
    (let ((e (aref *trail* (logand (+ *trail-at* k) 255))))
      (declare (type u64 e))
      (unless (= e 0)
        (say 2 "q35: trail " (hex (ash e -48) 4) ":" (hex (logand e #xFFFFFFFFFFFF) 12)))))
  nil)

;;; ---- the CPU's accesses ----------------------------------------------------------------------------

(defun lin-read (a size)
  "SIZE bytes (1, 2, 4) at linear address A; 0 with #PF raised when a page is not present"
  (declare (type u64 a) (type u32 size))
  (cond ((not (logbitp 31 (i386-cr0 *cpu*))) (q35-phys-read a size))
        ((> (+ (logand a #xFFF) size) #x1000)
         (let ((v 0))
           (declare (type u32 v))
           (dotimes (k size)
             (let ((pa (i386-xlate *cpu* (wrap 64 (+ a k)) 0)))
               (declare (type u64 pa))
               (unless (= pa +no-phys+) (setq v (logior v (ash (q35-phys-read pa 1) (* 8 k)))))))
           v))
        (t (let ((pa (i386-xlate *cpu* a 0)))
             (declare (type u64 pa))
             (if (= pa +no-phys+) 0 (q35-phys-read pa size))))))

(defun lin-write (a size v)
  (declare (type u64 a) (type u32 size v))
  (cond ((not (logbitp 31 (i386-cr0 *cpu*))) (q35-phys-write a size v))
        ((> (+ (logand a #xFFF) size) #x1000)
         ;; both pages translated before a byte is written: a #PF on the second writes nothing
         (let ((p0 (i386-xlate *cpu* a +acc-write+)) (p1 (i386-xlate *cpu* (wrap 64 (+ a size -1)) +acc-write+)))
           (declare (type u64 p0 p1))
           (unless (or (= p0 +no-phys+) (= p1 +no-phys+))
             (dotimes (k size)
               (q35-phys-write (i386-xlate *cpu* (wrap 64 (+ a k)) +acc-write+) 1 (ldb (byte 8 (* 8 k)) v))))))
        (t (let ((pa (i386-xlate *cpu* a +acc-write+)))
             (declare (type u64 pa))
             (unless (= pa +no-phys+) (q35-phys-write pa size v)))))
  nil)

(in-package :isa.i386)

(defun i386-bus-read8 (a) (declare (type u32 a)) (sys.q35::lin-read a 1))
(defun i386-bus-read16 (a) (declare (type u32 a)) (sys.q35::lin-read a 2))
(defun i386-bus-read32 (a) (declare (type u32 a)) (sys.q35::lin-read a 4))
(defun i386-bus-read64 (a)
  (declare (type u32 a))
  (logior (sys.q35::lin-read a 4) (ash (sys.q35::lin-read (wrap 32 (+ a 4)) 4) 32)))
(defun i386-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (sys.q35::lin-write a 1 v))
(defun i386-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (sys.q35::lin-write a 2 v))
(defun i386-bus-write32 (a v) (declare (type u32 a) (type u32 v)) (sys.q35::lin-write a 4 v))
(defun i386-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (sys.q35::lin-write a 4 (wrap 32 v))
  (sys.q35::lin-write (wrap 32 (+ a 4)) 4 (bit-field v 32 32)))

;; the system level's own accesses (sys.lisp): linear addresses of 64 bits
(defun i386-lread (cpu w a)
  (declare (type i386 cpu) (type u8 w) (type u64 a) (ignorable cpu))
  (sys.q35::lin-read a (ash w -3)))
(defun i386-lwrite (cpu w a v)
  (declare (type i386 cpu) (type u8 w) (type u64 a) (type u32 v) (ignorable cpu))
  (sys.q35::lin-write a (ash w -3) v)
  nil)

;; the system level's physical accesses (paging.lisp)
(defun i386-phys-read32 (pa) (declare (type u64 pa)) (sys.q35:q35-phys-read pa 4))
(defun i386-phys-read64 (pa)
  (declare (type u64 pa))
  (logior (sys.q35:q35-phys-read pa 4) (ash (sys.q35:q35-phys-read (+ pa 4) 4) 32)))
(defun i386-phys-write32 (pa v) (declare (type u64 pa) (type u32 v)) (sys.q35:q35-phys-write pa 4 v) nil)

(defun i386-port-in (cpu w port)
  (declare (type i386 cpu) (type u8 w) (type u32 port) (ignorable cpu))
  (sys.q35::port-read (logand port #xFFFF) (ash w -3)))
(defun i386-port-out (cpu w port v)
  (declare (type i386 cpu) (type u8 w) (type u32 port v) (ignorable cpu))
  (sys.q35::port-write (logand port #xFFFF) (ash w -3) v)
  nil)

(defun x86-tsc (cpu) (declare (type i386 cpu) (ignorable cpu)) sys.q35:*ticks*)

(defun i386-code-version (cpu lin)
  "the version of the code at linear LIN: its physical page, the map's count and the page's writes; the page marked
   as holding code (a write to it changes its count)"
  (declare (type i386 cpu) (type u64 lin))
  (let ((pa (if (logbitp 31 (i386-cr0 cpu)) (i386-xlate cpu lin +acc-fetch+) (logand lin sys.q35:*a20-mask*))))
    (declare (type u64 pa))
    (if (= pa +no-phys+)
        0
        (let ((p (ash pa -12)))
          (declare (type u64 p))
          ;; the page (25 bits: RAM below 128 GiB), the map's count (19 bits), the page's count (20 bits)
          (if (< pa sys.q35::+ram-max-top+)
              (logior (ash p 39) (ash (logand sys.q35::*code-gen* #x7FFFF) 20)
                      (logand (sys.q35::code-version p) #xFFFFF))
              (logior (ash (logand p #x1FFFFFF) 39) (ash (logand sys.q35::*code-gen* #x7FFFF) 20)))))))

(in-package :isa.x86)

;; 64-bit mode's accesses (the x86 guest's forms, src/isa/x86/bus.lisp): linear, through the same paging
(defun x86-bus-read8 (a) (declare (type u64 a)) (sys.q35::lin-read a 1))
(defun x86-bus-read16 (a) (declare (type u64 a)) (sys.q35::lin-read a 2))
(defun x86-bus-read32 (a) (declare (type u64 a)) (sys.q35::lin-read a 4))
(defun x86-bus-read64 (a)
  (declare (type u64 a))
  (logior (sys.q35::lin-read a 4) (ash (sys.q35::lin-read (wrap 64 (+ a 4)) 4) 32)))
(defun x86-bus-write8 (a v) (declare (type u64 a) (type u8 v)) (sys.q35::lin-write a 1 v))
(defun x86-bus-write16 (a v) (declare (type u64 a) (type u16 v)) (sys.q35::lin-write a 2 v))
(defun x86-bus-write32 (a v) (declare (type u64 a) (type u32 v)) (sys.q35::lin-write a 4 v))
(defun x86-bus-write64 (a v)
  (declare (type u64 a) (type u64 v))
  ;; both halves' pages translated first: a #PF on the second writes nothing
  (let ((p (isa.i386:i386-xlate sys.q35:*cpu* (wrap 64 (+ a 7)) isa.i386::+acc-write+)))
    (declare (type u64 p))
    (unless (= p isa.i386::+no-phys+)
      (sys.q35::lin-write a 4 (wrap 32 v))
      (sys.q35::lin-write (wrap 64 (+ a 4)) 4 (bit-field v 32 32))))
  nil)

(in-package :sys.q35)

;;; ---- the CPU's step: its mode's guest ---------------------------------------------------------

(declaim (type u32 *mode-changes*))
(defparameter *mode-changes* 0)

(defun cpu-step ()
  "one instruction of the mode the CPU is in: 64-bit mode's on the x86 guest, the others' on the i386 guest, the
   registers moved across at a change (src/isa/i386/long.lisp) -> I386-STEP's code; with --log 3 the first 64
   changes of mode and each fault of 64-bit mode said"
  (if (isa.i386::lm-64-p *cpu*)
      (let ((e isa.i386::*lm-exceptions*))
        (declare (type u32 e))
        (when (= isa.i386::*i386-lm-current* 0)
          (isa.i386::lm-to64)
          (setq *mode-changes* (+ *mode-changes* 1))
          (when (< *mode-changes* 64)
            (say 3 "q35: 64-bit mode at " (hex (aref (i386-sel *cpu*) 1) 4) ":"
                 (hex (isa.x86::x86-rip isa.i386::*lm-x86*) 16))))
        (prog1 (isa.i386::lm-step)
          (unless (= e isa.i386::*lm-exceptions*)
            (say 3 "q35: 64-bit fault " (udec isa.i386::*lm-last-vector*) " code " (hex isa.i386::*lm-last-code* 8)
                 " at " (hex isa.i386::*lm-last-rip* 16) " cr2 " (hex (isa.i386::i386-cr2 *cpu*) 16)))))
      (progn
        (when (= isa.i386::*i386-lm-current* 1)
          (isa.i386::lm-to32)
          (setq *mode-changes* (+ *mode-changes* 1))
          (when (< *mode-changes* 64)
            (say 3 "q35: out of 64-bit mode at " (hex (aref (i386-sel *cpu*) 1) 4) ":" (hex (i386-eip *cpu*) 8))))
        (i386-step *cpu*))))

(defun cpu-ip ()
  "the instruction's address: CS's offset (RIP in 64-bit mode)"
  (if (= isa.i386::*i386-lm-current* 1) (isa.x86::x86-rip isa.i386::*lm-x86*) (i386-eip *cpu*)))

;;; ---- interrupts ---------------------------------------------------------------------------------------

(defun pic-ack ()
  "the 8259 pair's acknowledge -> the vector, or -1 when no request is pending (a spurious IRQ7 gives its vector)"
  (let ((n (i8259-pending *pic-m*)))
    (declare (type (signed-byte 32) n))
    (if (< n 0)
        -1
        (let ((v (if (= n 2)
                     (let ((m (i8259-pending *pic-s*)))
                       (declare (type (signed-byte 32) m))
                       (i8259-ack *pic-m* 2)
                       (if (< m 0) (logior (logand (i8259-base *pic-s*) #xF8) 7) (i8259-ack *pic-s* m)))
                     (i8259-ack *pic-m* n))))
          (declare (type u32 v))
          (pic-update)
          v))))

(defun cpu-interrupt ()
  "an external interrupt taken now if one is pending and the CPU takes it -> 1 when the CPU shut down, else 0"
  (let ((ready (i386-intr-ready-p *cpu*)) (v -1))
    (declare (type (signed-byte 32) v))
    (when ready
      (let ((l (lapic-pending *lapic*)))
        (declare (type (signed-byte 32) l))
        (if (>= l 0)
            (progn (lapic-ack *lapic* l) (setq v l))
            (when (and (lapic-extint-p *lapic*) (>= (i8259-pending *pic-m*) 0))
              (setq v (pic-ack))))))
    (if (< v 0)
        0
        (progn
          (setq *intrs* (+ *intrs* 1))
          (when (= isa.i386::*i386-lm-current* 1) (setq *intrs64* (+ *intrs64* 1)))
          (when (and (= isa.i386::*i386-lm-current* 1) (<= *intrs64* 64))
            (say 3 "q35: interrupt " (hex v 2) " at " (hex (isa.x86::x86-rip isa.i386::*lm-x86*) 16)))
          (setf (i386-halted *cpu*) 0)
          (if (= (i386-intr *cpu* v) +i386-shutdown+) 1 0)))))

(defun wakeable-p ()
  "a halted CPU has an interrupt to take (IF set and one pending)"
  (and (logbitp 9 (i386-eflags *cpu*))
       (or (>= (lapic-pending *lapic*) 0)
           (and (lapic-extint-p *lapic*) (>= (i8259-pending *pic-m*) 0)))))

;;; ---- the log ------------------------------------------------------------------------------------------

(defun say-cpu ()
  "the CPU's registers, one line (two in 64-bit mode)"
  (let ((c *cpu*))
    (if (= isa.i386::*i386-lm-current* 1)
        (let ((x isa.i386::*lm-x86*))
          (say 0 "q35: cs:rip " (hex (aref (i386-sel c) 1) 4) ":" (hex (isa.x86::x86-rip x) 16)
               " rax " (hex (aref (isa.x86::x86-gprs x) 0) 16) " rcx " (hex (aref (isa.x86::x86-gprs x) 1) 16)
               " rdx " (hex (aref (isa.x86::x86-gprs x) 2) 16) " rbx " (hex (aref (isa.x86::x86-gprs x) 3) 16)
               " rsp " (hex (aref (isa.x86::x86-gprs x) 4) 16) " rbp " (hex (aref (isa.x86::x86-gprs x) 5) 16))
          (say 0 "q35: rsi " (hex (aref (isa.x86::x86-gprs x) 6) 16) " rdi " (hex (aref (isa.x86::x86-gprs x) 7) 16)
               " r8 " (hex (aref (isa.x86::x86-gprs x) 8) 16) " r9 " (hex (aref (isa.x86::x86-gprs x) 9) 16)
               " rflags " (hex (isa.i386::lm-rflags) 8) " cr0 " (hex (i386-cr0 c) 8) " cr3 " (hex (isa.i386::i386-cr3 c) 16)
               " efer " (hex (isa.i386::i386-efer c) 4)))
        (say 0 "q35: cs:eip " (hex (aref (i386-sel c) 1) 4) ":" (hex (i386-eip c) 8)
             " eax " (hex (aref (i386-gprs c) 0) 8) " ecx " (hex (aref (i386-gprs c) 1) 8)
             " edx " (hex (aref (i386-gprs c) 2) 8) " ebx " (hex (aref (i386-gprs c) 3) 8)
             " esp " (hex (aref (i386-gprs c) 4) 8) " ebp " (hex (aref (i386-gprs c) 5) 8)
             " esi " (hex (aref (i386-gprs c) 6) 8) " edi " (hex (aref (i386-gprs c) 7) 8)
             " eflags " (hex (i386-eflags c) 8) " cr0 " (hex (i386-cr0 c) 8))))
  nil)

(defun say-stop (r)
  "why the CPU stopped (I386-STEP's R)"
  (declare (type u32 r))
  (let* ((c *cpu*) (lm (= isa.i386::*i386-lm-current* 1))
         (pc (if lm (cpu-ip) (wrap 32 (+ (aref (i386-sbase c) 1) (i386-eip c))))))
    (declare (type u64 pc))
    (host-write-string "q35: the CPU stops at ")
    (host-write-hex pc (if lm 16 8))
    (host-write-string ": ")
    (cond ((= r +i386-undecoded+) (host-write-string "an instruction the decoder has no form for"))
          ((= r +i386-unread+)
           (host-write-string "a form whose page is not read: ")
           (if lm (isa.x86::x86-say-form isa.x86::*x86-last-form*) (i386-say-form *i386-last-form*)))
          ((= r +i386-hireg+) (host-write-string "AH-BH with a register the form also names"))
          ((= r +i386-refused+) (i386-say-refusal))
          ((= r +i386-shut+) (host-write-string "a triple fault (shutdown)"))
          ((= r +i386-port+) (host-write-string "an I/O port the machine refused"))
          (t (host-write-string "stop ") (host-write-udec r)))
    (host-write-string "; bytes")
    (dotimes (k 8)
      (host-write-string " ")
      (host-write-hex (lin-read (wrap 64 (+ pc k)) 1) 2))
    (host-newline)
    (say-cpu)
    (say-trail))
  nil)

;;; ---- the run loop ------------------------------------------------------------------------------------

(defun cpu-run (until)
  "the machine to *TICKS* UNTIL -> +CPU-GO+, +CPU-STOP+ or +CPU-OFF+"
  (declare (type u64 until))
  (loop
    (when (>= *ticks* until) (return +cpu-go+))
    (when (= *reset-req* 1)
      (setq *reset-req* 0 *resets* (+ *resets* 1))
      (say 1 "q35: reset")
      (q35-reset))
    (let ((sleep (acpipm-take-sleep *pm*)))
      (declare (type u32 sleep))
      ;; SLP_TYP 0 is S5 in QEMU's q35 DSDT *unverified*: the machine is off
      (when (and (/= sleep 0) (= (- sleep 8) 0))
        (say 1 "q35: ACPI S5: powered off")
        (return +cpu-off+)))
    (let* ((ev (next-event)) (stop (min until (+ *ticks* ev))))
      (declare (type u64 ev stop))
      (if (= (i386-halted *cpu*) 1)
          (progn
            (if (wakeable-p)
                (when (= (cpu-interrupt) 1) (say-stop +i386-shut+) (setq *cpu-faulted* 1) (return +cpu-stop+))
                (setq *halts* (+ *halts* 1) *ticks* stop)))
          (let ((n 0))
            (declare (type u64 n))
            (loop while (< *ticks* stop)
                  do (when (and (= *smi-pending* 1) (= (i386-smm *cpu*) 0))
                       ;; an SMI before the next instruction ([SDM3] 34.2), before any interrupt
                       (setq *smi-pending* 0 *smis* (+ *smis* 1))
                       (i386-smi *cpu*))
                     (when (and (= (i386-shadow *cpu*) 0) (logbitp 9 (i386-eflags *cpu*)) (= (i386-smm *cpu*) 0))
                       (when (= (cpu-interrupt) 1)
                         (say-stop +i386-shut+) (setq *cpu-faulted* 1) (return-from cpu-run +cpu-stop+)))
                     (when (= (i386-halted *cpu*) 1) (return))
                     (let ((at (logior (ash (aref (i386-sel *cpu*) 1) 48) (logand (cpu-ip) #xFFFFFFFFFFFF)))
                           (last (aref *trail* (logand (- *trail-at* 1) 255))))
                       (declare (type u64 at last))
                       ;; a transfer: CS changed, or EIP moved more than an instruction's length
                       (unless (and (= (ash at -48) (ash last -48)) (> at last) (< (- at last) 16))
                         (setf (aref *trail* *trail-at*) at *trail-at* (logand (+ *trail-at* 1) 255)))
                       (setf (aref *trail* (logand (- *trail-at* 1) 255)) at))
                     (let ((r (cpu-step)))
                       (declare (type u32 r))
                       (setq *ticks* (+ *ticks* 1) *insns* (+ *insns* 1) n (1+ n))
                       (unless (= r +i386-ok+)
                         (say-stop r)
                         (setq *cpu-faulted* 1)
                         (return-from cpu-run +cpu-stop+)))
                     (when (= *reset-req* 1) (return)))
            (devices-tick n)))
      (timers-sync))))
