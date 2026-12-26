;;;; loop.lisp - 68k Macintosh power-on reset and deterministic frame run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.mac)

;; Compile-time CPU model dispatch across 68000, 68020, 68030, 68LC040, 68040
(defmacro mac-cpu-reset (cpu)
  `(with-machine-model (mac)
     (feature-case
       (:cpu-68000   ,(if (member :m68000 (m68k-models))   `(isa.m68k::m68000-reset ,cpu)   `(isa.m68k::m68040-reset ,cpu)))
       (:cpu-68020   ,(if (member :m68020 (m68k-models))   `(isa.m68k::m68020-reset ,cpu)   `(isa.m68k::m68040-reset ,cpu)))
       (:cpu-68030   ,(if (member :m68030 (m68k-models))   `(isa.m68k::m68030-reset ,cpu)   `(isa.m68k::m68040-reset ,cpu)))
       (:cpu-68lc040 ,(if (member :m68lc040 (m68k-models)) `(isa.m68k::m68lc040-reset ,cpu) `(isa.m68k::m68040-reset ,cpu)))
       (t            ,(if (member :m68040 (m68k-models))   `(isa.m68k::m68040-reset ,cpu)   `(,(isa.m68k::m68k-sym (first (m68k-models)) 'reset) ,cpu))))))

(defmacro mac-cpu-step (cpu)
  `(with-machine-model (mac)
     (feature-case
       (:cpu-68000   ,(if (member :m68000 (m68k-models))   `(isa.m68k::m68000-step ,cpu)   `(isa.m68k::m68040-step ,cpu)))
       (:cpu-68020   ,(if (member :m68020 (m68k-models))   `(isa.m68k::m68020-step ,cpu)   `(isa.m68k::m68040-step ,cpu)))
       (:cpu-68030   ,(if (member :m68030 (m68k-models))   `(isa.m68k::m68030-step ,cpu)   `(isa.m68k::m68040-step ,cpu)))
       (:cpu-68lc040 ,(if (member :m68lc040 (m68k-models)) `(isa.m68k::m68lc040-step ,cpu) `(isa.m68k::m68040-step ,cpu)))
       (t            ,(if (member :m68040 (m68k-models))   `(isa.m68k::m68040-step ,cpu)   `(,(isa.m68k::m68k-sym (first (m68k-models)) 'step) ,cpu))))))

(defun q8-install-default-vectors ()
  "install default 68k vectors in low RAM when booting a flat binary without ROM"
  ;; Default RTE stub at $000600
  (mem-write 8 (+ +ram+ #x0600) #x4E)
  (mem-write 8 (+ +ram+ #x0601) #x73)
  (let ((ssp (if (> *ram-size* #x20000) (- *ram-size* #x10000) (- *ram-size* #x6000))))
    (declare (type u32 ssp))
    (q8-ram-write32 #x0000 ssp)
    (q8-ram-write32 #x0004 *entry*)
    (loop for vec from 2 below 256 do
      (q8-ram-write32 (* vec 4) #x00000600)))
  nil)

(defun q8-power-on (&optional (clear-ram 1))
  "reset CPU, DJMEMC/RBV/OSS, DAFB, VIA1/VIA2, ADB/CUDA/RTC, ASC/EASC, SCSI, SONIC, ESCC and SWIM2"
  (declare (type u8 clear-ram))
  (setq *ram-size* (with-machine-model (mac) (model-value :ram-size))
        *cycles* 0 *insns* 0 *frames* 0 *q8-stop* 0 *frame-done* 0
        *scanline* 0 *line-cycle* 0 *unmapped* 0 *mac-nmi* 0
        *rom-overlay* (if (> *rom-size* 0) 1 0))
  (when (= clear-ram 1)
    (dotimes (i (ash *ram-size* -3)) (mem-write 64 (+ +ram+ (* i 8)) 0 :le))
    (dotimes (i (ash +vram-size+ -3)) (mem-write 64 (+ +vram+ (* i 8)) 0 :le)))
  (memc-power-on)
  (adb-power-on)
  (asc-power-on)
  (scsi-power-on)
  (sonic-power-on)
  (scc-power-on)
  (swim-power-on)
  (dafb-power-on)
  (via-power-on)
  (when (= *rom-overlay* 0)
    (q8-install-default-vectors))
  (setf (m68k-irq *cpu*) 0
        (m68k-irqlast *cpu*) 0
        (m68k-ivec *cpu*) +ivec-autovector+
        (m68k-exc *cpu*) 0
        (m68k-stop *cpu*) 0)
  (mac-cpu-reset *cpu*)
  (when (= *rom-overlay* 0)
    (setf (m68k-sr *cpu*) #x2000))
  nil)

(defun q8-step (cpu)
  (declare (type m68k cpu))
  (mac-cpu-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  ;; While STOP waits for an interrupt, advance to the end of the current scanline
  (when (= (m68k-stop cpu) 1)
    (let* ((cpl (mac-cycles-per-line))
           (rem (if (< *line-cycle* cpl)
                    (- cpl *line-cycle*)
                    +bus-clocks+)))
      (declare (type u32 cpl rem))
      (q8-cycles rem)))
  nil)

(defun q8-run ()
  "run until a frame ends, a limit is reached, or the 68k CPU halts/refuses"
  (let ((cpu *cpu*))
    (declare (type m68k cpu))
    (run-until-frame-end (*q8-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
      (m68k-step-or-fault cpu (q8-step cpu) q8-peek16 *q8-stop* #xFFFFFFFF 8)))
  nil)
