;;;; bus.lisp - PowerPC pSeries / PowerNV 64-bit physical address map and Book III bus hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Routes all PowerPC cellhv loads, stores, fetches, and atomics through
;;;; ppc64-translate (src/isa/ppc/slb.lisp) to RAM and model-selected MMIO
;;;; devices (sPAPR PHB vs PowerNV XSCOM/PSI/LPC/XICS/XIVE TIMA).

(in-package :sys.pseries)

(defconstant +no-pa+ #xFFFFFFFFFFFFFFFF)

(defun pseries-bus-reset ()
  (setq *unmapped* 0)
  (spapr-reset)
  (opal-reset)
  nil)

(defun pseries-phys-read (pa size)
  "Read SIZE bytes (1/2/4/8) big-endian from 64-bit physical address PA."
  (declare (type u64 pa) (type u32 size))
  (with-machine-model (pseries)
    (let ((xscom (model-value :xscom-base))
          (lpc (model-value :lpc-base))
          (psi (model-value :psi-base))
          (icp (model-value :icp-base))
          (tima (model-value :tima-base))
          (phb (model-value :phb-mmio)))
      (declare (type u64 xscom lpc psi icp tima phb))
      (cond
        ;; Guest RAM at 0 .. *ram-size*
        ((< pa *ram-size*)
         (let ((a (wrap 32 pa)))
           (declare (type u32 a))
           (case size
             (1 (mem-read 8 a))
             (2 (mem-read 16 a :be))
             (4 (mem-read 32 a :be))
             (t (mem-read 64 a :be)))))
        ;; PowerNV XSCOM PCB window (512 MiB; PCB addr = off >> 3)
        ((and (/= xscom 0) (>= pa xscom) (< pa (+ xscom #x20000000)))
         (let ((v (xscom-read64 (wrap 32 (ash (- pa xscom) -3)))))
           (declare (type u64 v))
           (if (= size 8) v (ldb (byte (* size 8) 0) v))))
        ;; PowerNV LPC window (4 GiB)
        ((and (/= lpc 0) (>= pa lpc) (< pa (+ lpc #x100000000)))
         (lpc-read (wrap 32 (- pa lpc)) size))
        ;; PowerNV PSI Host Bridge (4 KiB)
        ((and (/= psi 0) (>= pa psi) (< pa (+ psi #x1000)))
         (let ((v (psi-read64 (wrap 32 (- pa psi)))))
           (declare (type u64 v))
           (if (= size 8) v (ldb (byte (* size 8) 0) v))))
        ;; PowerNV POWER8 XICS ICP (4 KiB)
        ((and (/= icp 0) (>= pa icp) (< pa (+ icp #x1000)))
         (let ((off (wrap 32 (- pa icp))))
           (declare (type u32 off))
           (cond ((= off #x04) (spapr-xirr-accept))
                 ((= off #x0C) *icp-mfrr*)
                 (t 0))))
        ;; PowerNV POWER9/10 XIVE TIMA (64 KiB)
        ((and (/= tima 0) (>= pa tima) (< pa (+ tima #x10000)))
         (tima-read (wrap 32 (- pa tima)) size))
        ;; PHB PCI config/MMIO window (64 KiB)
        ((and (/= phb 0) (>= pa phb) (< pa (+ phb #x10000)))
         (pci-cfg-read *phb-host-cfg* (wrap 32 (logand (- pa phb) #xFC))))
        (t
         (setq *unmapped* (+ *unmapped* 1))
         0)))))

(defun pseries-phys-write (pa size val)
  "Write SIZE bytes (1/2/4/8) big-endian VAL to 64-bit physical address PA."
  (declare (type u64 pa val) (type u32 size))
  (with-machine-model (pseries)
    (let ((xscom (model-value :xscom-base))
          (lpc (model-value :lpc-base))
          (psi (model-value :psi-base))
          (icp (model-value :icp-base))
          (tima (model-value :tima-base))
          (phb (model-value :phb-mmio)))
      (declare (type u64 xscom lpc psi icp tima phb))
      (cond
        ((< pa *ram-size*)
         (let ((a (wrap 32 pa)))
           (declare (type u32 a))
           (case size
             (1 (mem-write 8 a (wrap 8 val)))
             (2 (mem-write 16 a (wrap 16 val) :be))
             (4 (mem-write 32 a (wrap 32 val) :be))
             (t (mem-write 64 a val :be)))))
        ((and (/= xscom 0) (>= pa xscom) (< pa (+ xscom #x20000000)))
         (xscom-write64 (wrap 32 (ash (- pa xscom) -3)) val))
        ((and (/= lpc 0) (>= pa lpc) (< pa (+ lpc #x100000000)))
         (lpc-write (wrap 32 (- pa lpc)) size val))
        ((and (/= psi 0) (>= pa psi) (< pa (+ psi #x1000)))
         (psi-write64 (wrap 32 (- pa psi)) val))
        ((and (/= icp 0) (>= pa icp) (< pa (+ icp #x1000)))
         (let ((off (wrap 32 (- pa icp))))
           (declare (type u32 off))
           (cond ((= off #x04) (setq *icp-cppr* (wrap 8 (ash val -24)) *icp-xisr* 0))
                 ((= off #x0C) (setq *icp-mfrr* (wrap 8 val))))))
        ((and (/= tima 0) (>= pa tima) (< pa (+ tima #x10000)))
         (tima-write (wrap 32 (- pa tima)) size val))
        ((and (/= phb 0) (>= pa phb) (< pa (+ phb #x10000)))
         (pci-cfg-write *phb-host-cfg* (wrap 32 (logand (- pa phb) #xFC)) (wrap 32 val) #xFFFFFFFF))
        (t (setq *unmapped* (+ *unmapped* 1))))))
  nil)

;;; ---- Book III page-table and CPU bus hooks (src/isa/ppc/bus.lisp, slb.lisp)

(defun ppc64-phys-read64 (pa)
  (declare (type u64 pa))
  (pseries-phys-read pa 8))

(defun ppc64-phys-write64 (pa v)
  (declare (type u64 pa v))
  (pseries-phys-write pa 8 v))

(defun ppc64-phys-cas64 (pa old new)
  (declare (type u64 pa old new))
  (let ((cur (pseries-phys-read pa 8)))
    (declare (type u64 cur))
    (when (= cur old) (pseries-phys-write pa 8 new))
    cur))

(defun data-pa (ea store)
  (declare (type u64 ea) (type u32 store))
  (let ((pa (ppc64-translate *cpu* ea (if (= store 1) +acc-store+ +acc-load+))))
    (declare (type u64 pa))
    (if (= pa +ppc64-fault+) +no-pa+ pa)))

(defun ppc-bus-read8 (a)
  (declare (type u64 a))
  (let ((pa (data-pa a 0))) (if (= pa +no-pa+) 0 (wrap 8 (pseries-phys-read pa 1)))))

(defun ppc-bus-read16 (a)
  (declare (type u64 a))
  (let ((pa (data-pa a 0))) (if (= pa +no-pa+) 0 (wrap 16 (pseries-phys-read pa 2)))))

(defun ppc-bus-read32 (a)
  (declare (type u64 a))
  (let ((pa (data-pa a 0))) (if (= pa +no-pa+) 0 (wrap 32 (pseries-phys-read pa 4)))))

(defun ppc-bus-read64 (a)
  (declare (type u64 a))
  (let ((pa (data-pa a 0))) (if (= pa +no-pa+) 0 (pseries-phys-read pa 8))))

(defun ppc-bus-read128 (a)
  (declare (type u64 a))
  (let ((pa (data-pa a 0)))
    (declare (type u64 pa))
    (if (= pa +no-pa+)
        0
        (logior (wrap 128 (ash (pseries-phys-read pa 8) 64))
                (pseries-phys-read (+ pa 8) 8)))))

(defun ppc-bus-write8 (a v)
  (declare (type u64 a) (type u8 v))
  (let ((pa (data-pa a 1))) (unless (= pa +no-pa+) (pseries-phys-write pa 1 v))))

(defun ppc-bus-write16 (a v)
  (declare (type u64 a) (type u16 v))
  (let ((pa (data-pa a 1))) (unless (= pa +no-pa+) (pseries-phys-write pa 2 v))))

(defun ppc-bus-write32 (a v)
  (declare (type u64 a) (type u32 v))
  (let ((pa (data-pa a 1))) (unless (= pa +no-pa+) (pseries-phys-write pa 4 v))))

(defun ppc-bus-write64 (a v)
  (declare (type u64 a v))
  (let ((pa (data-pa a 1))) (unless (= pa +no-pa+) (pseries-phys-write pa 8 v))))

(defun ppc-bus-write128 (a v)
  (declare (type u64 a) (type u128 v))
  (let ((pa (data-pa a 1)))
    (unless (= pa +no-pa+)
      (pseries-phys-write pa 8 (ldb (byte 64 64) v))
      (pseries-phys-write (+ pa 8) 8 (ldb (byte 64 0) v)))))

(defun ppc-bus-fetch32 (a)
  (declare (type u64 a))
  (let ((pa (ppc64-translate *cpu* a +acc-fetch+)))
    (declare (type u64 pa))
    (if (= pa +ppc64-fault+) 0 (wrap 32 (pseries-phys-read pa 4)))))

(defun ppc-bus-cas32 (a old new)
  (declare (type u64 a) (type u32 old new))
  (let ((pa (data-pa a 1)))
    (declare (type u64 pa))
    (if (= pa +no-pa+) 0
        (let ((cur (wrap 32 (pseries-phys-read pa 4))))
          (declare (type u32 cur))
          (when (= cur old) (pseries-phys-write pa 4 new))
          cur))))

(defun ppc-bus-cas64 (a old new)
  (declare (type u64 a old new))
  (let ((pa (data-pa a 1)))
    (declare (type u64 pa))
    (if (= pa +no-pa+) 0 (ppc64-phys-cas64 pa old new))))
