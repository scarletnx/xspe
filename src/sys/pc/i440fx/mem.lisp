;;;; mem.lisp - PC physical memory: RAM split, PAM/SMRAM decoding, BIOS/pflash, A20, code-page versions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Intel 82441FX PAM0..PAM6 and SMRAM routing ([440FX] 3.2.18-3.2.23) on
;;;; i440fx/xenfv; flat BIOS ROM at 0E0000h..0FFFFFh and top of 4 GiB on isapc
;;;; ([IBMAT], [QEMU-PC] *(unverified)*).

(in-package :sys.pc)

(declaim (type u32 *ram-top* *a20-mask* *bios-ea* *bios-size* *code-gen* *vars-base*)
         (type u64 *ram-size* *ram-high*)
         (type dev.storage.pflash:pflash *vars*))
(defparameter *ram-size* #x8000000)
(defparameter *ram-top* #x8000000)
(defparameter *ram-high* #x100000000)
(defparameter *a20-mask* #xFFFFFFFF)
(defparameter *bios-ea* 0)
(defparameter *bios-size* 0)
(defparameter *code-gen* 1)
(defparameter *vars* (dev.storage.pflash:make-pflash))
(defparameter *vars-base* 0)

(defun map-changed ()
  "Invalidate decode cache versions after a memory-map change."
  (setq *code-gen* (wrap 32 (+ *code-gen* 1)))
  nil)

(defun ram-split (mib)
  "Compute *RAM-SIZE*, *RAM-TOP* (below 4 GiB), and *RAM-HIGH* (above 4 GiB) for MIB MiB."
  (declare (type u64 mib))
  (with-machine-model (pc)
    (let* ((max-mib (model-value :max-ram-mib))
           (clamped (min mib max-mib))
           (size (* clamped #x100000))
           (hole (model-value :pci-hole)))
      (declare (type u64 max-mib clamped size hole))
      (setq *ram-size* size)
      (if (and (model-has :pci) (> size hole))
          (setq *ram-top* (wrap 32 hole)
                *ram-high* (+ #x100000000 (- size hole)))
          (setq *ram-top* (wrap 32 (min size hole))
                *ram-high* #x100000000))))
  nil)

(defun ram-end ()
  "Highest physical RAM address (for DMA bounds)."
  (max *ram-top* *ram-high*))

(defun a20 (pa)
  "Apply the A20 gate to addresses below 4 GiB."
  (declare (type u64 pa))
  (if (> pa #xFFFFFFFF) pa (logand pa *a20-mask*)))

(defun a20-set (open)
  (declare (type u32 open))
  (let ((m (if (= open 1) #xFFFFFFFF #xFFEFFFFF)))
    (declare (type u32 m))
    (unless (= m *a20-mask*)
      (setq *a20-mask* m)
      (map-changed)))
  nil)

(defun code-version (p)
  "Version word of RAM page P (marked with bit 31 as holding decoded code)."
  (declare (type u64 p))
  (let* ((a (+ +ver-base+ (* 4 p)))
         (v (wmem-read 32 a :le)))
    (declare (type u64 a) (type u32 v))
    (unless (logbitp 31 v)
      (wmem-write 32 a (logior v #x80000000) :le))
    (logand v #xFFFFFF)))

(defun code-touched (pa)
  "Increment page version when a write hits a page that code was decoded from."
  (declare (type u64 pa))
  (when (< pa +ram-max-top+)
    (let* ((a (+ +ver-base+ (* 4 (ash pa -12))))
           (v (wmem-read 32 a :le)))
      (declare (type u64 a) (type u32 v))
      (when (logbitp 31 v)
        (wmem-write 32 a (logand (+ v 1) #xFFFFFF) :le))))
  nil)

(defun ram-touched (pa bytes)
  (declare (type u64 pa) (type u32 bytes))
  (code-touched pa)
  (when (/= (ash pa -12) (ash (+ pa bytes -1) -12))
    (code-touched (+ pa bytes -1)))
  nil)

(defun bios-byte-at (off)
  (declare (type u32 off))
  (if (< off *bios-size*) (mem-read 8 (+ *bios-ea* off)) #xFF))

(defun bios-read (off bytes)
  (declare (type u32 off bytes))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (k bytes)
      (setq v (logior v (ash (bios-byte-at (+ off k)) (* 8 k)))))
    v))

(defun smram-p ()
  "True when 0A0000h..0BFFFFh routes to DRAM (82441FX SMRAM register, [440FX] Table 4)."
  (with-machine-model (pc)
    (if (model-has :i440fx)
        (and (pmc-smram-enabled-p *pmc*)
             (or (and (pmc-smram-open-p *pmc*) (not (pmc-smram-closed-p *pmc*)))
                 (= (i386-smm *cpu*) 1)))
        nil)))

(defun pam-read-ram-p (pa)
  "True when shadow address PA in 0C0000h..0FFFFFh reads from DRAM."
  (declare (type u64 pa))
  (with-machine-model (pc)
    (if (model-has :i440fx)
        (logbitp 0 (pmc-pam-decode *pmc* pa))
        nil)))

(defun pam-write-ram-p (pa)
  "True when shadow address PA in 0C0000h..0FFFFFh writes to DRAM."
  (declare (type u64 pa))
  (with-machine-model (pc)
    (if (model-has :i440fx)
        (logbitp 1 (pmc-pam-decode *pmc* pa))
        nil)))

(defun mem-reset ()
  (setq *a20-mask* #xFFFFFFFF)
  (dev.storage.pflash:pflash-reset *vars*)
  (map-changed)
  nil)
