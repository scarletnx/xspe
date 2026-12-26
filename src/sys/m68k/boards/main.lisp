;;;; main.lisp - m68k ColdFire & NeXTcube board family executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.m68kb)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :run))

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-regs* *opt-rom*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-regs* 0)
(defparameter *opt-rom* arg-none)

(define-machine-options "IMAGE: big-endian ELF32 (EM_68K) or flat binary"
  (:number "--model" *opt-model* "N" "select subscribed board revision index (default 0)")
  (:number "--entry" *opt-entry* "ADDR" "override start address (decimal or #x hex)")
  (:path "--rom" *opt-rom* "FILE" "optional NeXTcube boot ROM image")
  (:flag "--regs" *opt-regs* "print D0..D7, A0..A7, SR and PC at exit"))

(define-state :packages (:sys.m68kb :dev.io.mc6850 :dev.bus.pci :dev.storage.blk))

(defconstant +mb-slice+ 100000)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3))
  (set-active-model-index m68kb (wrap 8 *opt-model*))
  (unless (with-machine-model (m68kb) (model-has :nextcube))
    (setq *opt-no-gpu* 1))
  nil)

(defun mb-clock-usec ()
  (let ((hz (with-machine-model (m68kb) (model-value :clock-hz))))
    (declare (type u32 hz))
    (floor (* *mb-cycles* 1000000) hz)))

(define-machine-counters :frames *mb-frames* :insns *mb-insns* :clock (mb-clock-usec)
                         :loaded ((apply-options)))

(defun machine-open ()
  (when (with-machine-model (m68kb) (model-has :nextcube))
    (present:present-video-mode 1120 832 4 3))
  0)

(defun machine-peek (address)
  (declare (type u32 address))
  (mb-peek32 address))

(defun mb-reset ()
  (mb-dev-reset)
  (let ((ram-sz (with-machine-model (m68kb) (model-value :ram-size))))
    (declare (type u32 ram-sz))
    (dotimes (i (ash ram-sz -3))
      (mem-write 64 (+ +ram-backing+ (* i 8)) 0 :be)))
  (dotimes (i (ash #x40000 -3))
    (mem-write 64 (+ +vram-backing+ (* i 8)) 0 :be))
  (setq *mb-cycles* 0 *mb-insns* 0 *mb-frames* 0 *mb-stop* 0 *mb-status* 0
        *mb-rom-size* 0 *next-rom-ovl* 0
        *mb-entry* (with-machine-model (m68kb) (model-value :default-entry)))
  nil)

;; Compile-time CPU model dispatch: uses native ColdFire CPU models (cfv2/cfv4e)
;; whenever loaded in XSPE_M68K_MODELS, falling back cleanly to m68040 otherwise.
(defmacro mb-cpu-reset (cpu)
  `(with-machine-model (m68kb)
     (feature-case
       (:cfv4e ,(if (member :cfv4e (m68k-models)) `(isa.m68k::cfv4e-reset ,cpu) `(isa.m68k::m68040-reset ,cpu)))
       (:cfv2  ,(if (member :cfv2 (m68k-models))  `(isa.m68k::cfv2-reset ,cpu)  `(isa.m68k::m68040-reset ,cpu)))
       (t (isa.m68k::m68040-reset ,cpu)))))

(defmacro mb-cpu-step (cpu)
  `(with-machine-model (m68kb)
     (feature-case
       (:cfv4e ,(if (member :cfv4e (m68k-models)) `(isa.m68k::cfv4e-step ,cpu) `(isa.m68k::m68040-step ,cpu)))
       (:cfv2  ,(if (member :cfv2 (m68k-models))  `(isa.m68k::cfv2-step ,cpu)  `(isa.m68k::m68040-step ,cpu)))
       (t (isa.m68k::m68040-step ,cpu)))))

(defun mb-start-cpu ()
  (setf (m68k-irq *cpu*) 0 (m68k-irqlast *cpu*) 0
        (m68k-ivec *cpu*) +ivec-autovector+
        (m68k-exc *cpu*) 0 (m68k-stop *cpu*) 0)
  (if (and (with-machine-model (m68kb) (model-has :nextcube)) (= *next-rom-ovl* 1))
      (mb-cpu-reset *cpu*)
      (let* ((ram-addr (with-machine-model (m68kb) (model-value :ram-addr)))
             (ram-sz (with-machine-model (m68kb) (model-value :ram-size)))
             (sram-addr (with-machine-model (m68kb) (model-value :sram-addr)))
             (mbar-init (with-machine-model (m68kb) (model-value :mbar-init)))
             (sp (wrap 32 (+ ram-addr (- ram-sz #x1000)))))
        (declare (type u32 ram-addr ram-sz sram-addr mbar-init sp))
        (mb-cpu-reset *cpu*)
        (setf (m68k-pc *cpu*) *mb-entry*
              (m68k-npc *cpu*) *mb-entry*
              (m68k-isp *cpu*) sp
              (aref (m68k-a *cpu*) 7) sp
              (m68k-vbr *cpu*) ram-addr
              (m68k-sr *cpu*) #x2700
              (m68k-mbar *cpu*) mbar-init
              (m68k-rambar0 *cpu*) (if (/= sram-addr 0) (logior sram-addr 1) 0))))
  nil)

(defun machine-boot ()
  (apply-options)
  (mb-reset)
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-rom* arg-none)
      (setq r (mb-load-rom *opt-rom*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (setq r (mb-load-image *opt-image*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *mb-entry* (wrap 32 *opt-entry*)))
      (mb-start-cpu)
      (say 1 "m68kb: start PC=" (hex (m68k-pc *cpu*) 8)
           " SP=" (hex (aref (m68k-a *cpu*) 7) 8)))
    r))

(defun mb-step ()
  (let ((cpu *cpu*))
    (declare (type m68k cpu))
    (mb-cpu-step cpu)
    (setq *mb-insns* (wrap 64 (+ *mb-insns* 1))
          *mb-cycles* (wrap 64 (+ *mb-cycles* 4)))
    (with-machine-model (m68kb)
      (feature-case
        (:mcf5208 (pit-tick 4))
        (:m5206 (tmr5206-tick 4))
        (:mcf5475 (slt-tick 4))
        (:mc6850 (mc6850-tick *acia* 4) (acia-sync-irq))
        (t nil)))
    (when (>= (m68k-stop cpu) 2)
      (m68k-report-stop cpu (if (= (m68k-stop cpu) 3) (mb-peek16 (m68k-pc cpu)) 0) 8)
      (setq *mb-stop* 2 *mb-status* 1)))
  nil)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *mb-frames* (wrap 64 (+ *mb-frames* 1)))
  (let ((k 0))
    (declare (type u32 k))
    (loop while (and (< k +mb-slice+) (= *mb-stop* 0)) do
      (mb-step)
      (setq k (+ k 1))))
  (when (with-machine-model (m68kb) (model-has :nextcube))
    (setf (fb-frames *next-fb*) *mb-frames*)
    (next-vram-hash))
  (cond
    ((= *mb-stop* 0) +run-go+)
    ((= *mb-stop* 1) +run-exit+)
    (t +run-fault+)))

(defun machine-exit-status () *mb-status*)

(defun machine-status ()
  (say 0 "ok frame " (udec *mb-frames*) " insns " (udec *mb-insns*)
       " pc " (hex (m68k-pc *cpu*) 8) " sr " (hex (m68k-sr *cpu*) 4))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: insns " (udec *mb-insns*) " cycles " (udec *mb-cycles*)
       " tx " (udec *mb-tx-chars*) " pc " (hex (m68k-pc *cpu*) 8))
  (when (= *opt-regs* 1)
    (dotimes (i 8)
      (host-write-string "d") (host-write-udec i) (host-write-string " ")
      (host-write-udec (aref (m68k-d *cpu*) i)) (host-newline))
    (dotimes (i 8)
      (host-write-string "a") (host-write-udec i) (host-write-string " ")
      (host-write-udec (aref (m68k-a *cpu*) i)) (host-newline))
    (host-write-string "sr ") (host-write-udec (m68k-sr *cpu*)) (host-newline)
    (host-write-string "pc ") (host-write-udec (m68k-pc *cpu*)) (host-newline))
  nil)

(define-machine-entry)
