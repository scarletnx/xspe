;;;; bus.lisp - SPARC64 sun4u / sun4v / Niagara 64-bit physical address map.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sun4u)

(defun sun4u-bus-reset ()
  (setq *unmapped* 0)
  (sun4u-dev-reset)
  nil)

(defun sun4u-mmio-p (pa)
  "Non-zero when 64-bit physical address PA is outside main DRAM."
  (declare (type u64 pa))
  (if (>= pa *ram-size*) 1 0))

(defun sun4u-phys-read (pa size)
  "Read SIZE bytes (1/2/4/8) big-endian from 64-bit physical address PA."
  (declare (type u64 pa) (type u32 size))
  (with-machine-model (sun4u)
    (let ((pbm (model-value :pbm-base))
          (pcfg (model-value :pci-cfg-base))
          (pio (model-value :pci-io-base))
          (ubase (model-value :uart-base))
          (prom (model-value :prom-base)))
      (declare (type u64 pbm pcfg pio ubase prom))
      (cond
        ;; Guest DRAM at PA 0 .. *ram-size*
        ((< pa *ram-size*)
         (let ((a (wrap 32 pa)))
           (declare (type u32 a))
           (case size
             (1 (mem-read 8 a))
             (2 (mem-read 16 a :be))
             (4 (mem-read 32 a :be))
             (t (mem-read 64 a :be)))))
        ;; Direct NS16550A console (Niagara 0x1F10000000 or EBus COM1)
        ((and (/= ubase 0) (>= pa ubase) (< pa (+ ubase 8)))
         (uart-read *uart0* (wrap 32 (- pa ubase))))
        ;; Sabre PBM / Niagara IOB control registers
        ((and (/= pbm 0) (>= pa pbm) (< pa (+ pbm #x10000)))
         (let ((off (wrap 32 (- pa pbm))))
           (declare (type u32 off))
           (case off
             (#x0000 *pbm-ctrl*)
             (#x0200 *pbm-iommu-ctrl*)
             (#x0208 *pbm-iommu-tsb*)
             (t *iob-ctrl*))))
        ;; Sabre / Simba PCI configuration space
        ((and (/= pcfg 0) (>= pa pcfg) (< pa (+ pcfg #x1000000)))
         (sun4u-pci-cfg-read (wrap 32 (- pa pcfg))))
        ;; Sabre / EBus PCI I/O space
        ((and (/= pio 0) (>= pa pio) (< pa (+ pio #x10000)))
         (sun4u-io-read (wrap 32 (- pa pio)) size))
        ;; OpenBIOS / OBP PROM flash
        ((and (/= prom 0) (>= pa prom) (< pa (+ prom +rom-max+)))
         (let ((off (wrap 32 (- pa prom))))
           (declare (type u32 off))
           (if (> (pflash-size *prom*) 0)
               (pflash-read *prom* off (min size 4))
               (case size
                 (1 (mem-read 8 (+ +rom-mem+ off)))
                 (2 (mem-read 16 (+ +rom-mem+ off) :be))
                 (4 (mem-read 32 (+ +rom-mem+ off) :be))
                 (t (mem-read 64 (+ +rom-mem+ off) :be))))))
        ;; PCI VGA LFB / MMIO BARs
        ((and (model-has :vga) (vga-lfb-p *vga* pa))
         (vga-lfb-read *vga* (wrap 32 (- pa (vga-bar0 *vga*))) (min size 4)))
        ((and (model-has :vga) (vga-mmio-p *vga* pa))
         (vga-mmio-read *vga* (wrap 32 (- pa (vga-bar2 *vga*))) (min size 4)))
        (t
         (setq *unmapped* (+ *unmapped* 1))
         0)))))

(defun sun4u-phys-write (pa size val)
  "Write SIZE bytes (1/2/4/8) big-endian VAL to 64-bit physical address PA."
  (declare (type u64 pa val) (type u32 size))
  (with-machine-model (sun4u)
    (let ((pbm (model-value :pbm-base))
          (pcfg (model-value :pci-cfg-base))
          (pio (model-value :pci-io-base))
          (ubase (model-value :uart-base))
          (prom (model-value :prom-base)))
      (declare (type u64 pbm pcfg pio ubase prom))
      (cond
        ((< pa *ram-size*)
         (let ((a (wrap 32 pa)))
           (declare (type u32 a))
           (case size
             (1 (mem-write 8 a (wrap 8 val)))
             (2 (mem-write 16 a (wrap 16 val) :be))
             (4 (mem-write 32 a (wrap 32 val) :be))
             (t (mem-write 64 a val :be)))))
        ((and (/= ubase 0) (>= pa ubase) (< pa (+ ubase 8)))
         (uart-write *uart0* (wrap 32 (- pa ubase)) (wrap 8 val))
         (sun4u-uart-drain))
        ((and (/= pbm 0) (>= pa pbm) (< pa (+ pbm #x10000)))
         (let ((off (wrap 32 (- pa pbm))))
           (declare (type u32 off))
           (case off
             (#x0000 (setq *pbm-ctrl* val))
             (#x0200 (setq *pbm-iommu-ctrl* val))
             (#x0208 (setq *pbm-iommu-tsb* val))
             (t (setq *iob-ctrl* val)))))
        ((and (/= pcfg 0) (>= pa pcfg) (< pa (+ pcfg #x1000000)))
         (sun4u-pci-cfg-write (wrap 32 (- pa pcfg)) (wrap 32 val)))
        ((and (/= pio 0) (>= pa pio) (< pa (+ pio #x10000)))
         (sun4u-io-write (wrap 32 (- pa pio)) size (wrap 32 val)))
        ((and (/= prom 0) (>= pa prom) (< pa (+ prom +rom-max+)))
         (when (> (pflash-size *prom*) 0)
           (pflash-write *prom* (wrap 32 (- pa prom)) (min size 4) (wrap 32 val))))
        ((and (model-has :vga) (vga-lfb-p *vga* pa))
         (vga-lfb-write *vga* (wrap 32 (- pa (vga-bar0 *vga*))) (min size 4) (wrap 32 val)))
        ((and (model-has :vga) (vga-mmio-p *vga* pa))
         (vga-mmio-write *vga* (wrap 32 (- pa (vga-bar2 *vga*))) (min size 4) (wrap 32 val)))
        (t (setq *unmapped* (+ *unmapped* 1))))))
  nil)
