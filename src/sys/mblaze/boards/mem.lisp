;;;; mem.lisp - MicroBlaze board family memory map (DEFBUSMAP) wired to isa.microblaze::mb-bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.mblaze)

(defmacro def-mblaze-busmap (order)
  `(defbusmap mblaze-map (:sizes (8 16 32) :order ,order :peek (8)
                          :default (:read (progn (setq *mbz-unmapped* (wrap 32 (+ *mbz-unmapped* bytes))) 0)
                                    :write (setq *mbz-unmapped* (wrap 32 (+ *mbz-unmapped* bytes)))
                                    :peek 0)
                          :for ((isa.microblaze::mb-bus)))
     ;; ---- Shared LMB BRAM (s3adsp & ml605) ----
     (lmb-bram    #x00000000 #x00010000 :ram +bram-backing+
                                        :when (with-machine-model (mblaze) (model-has :xps)))
     ;; ---- Spartan-3A DSP 1800A (s3adsp) ----
     (s3-ddr2     #x90000000 #x04000000 :ram +ddr-backing+
                                        :when (with-machine-model (mblaze) (model-has :s3adsp)))
     (s3-flash    #xA0000000 #x01000000 :read xflash-read :write xflash-write
                                        :when (with-machine-model (mblaze) (model-has :s3adsp)))
     ;; ---- Virtex-6 ML605 (ml605) ----
     (ml-ddr3     #x50000000 #x04000000 :ram +ddr-backing+
                                        :when (with-machine-model (mblaze) (model-has :ml605)))
     (ml-flash    #x86000000 #x01000000 :read xflash-read :write xflash-write
                                        :when (with-machine-model (mblaze) (model-has :ml605)))
     (ml-u16550   #x83E01000 #x00001000 :read (uart-read *axi-uart* off)
                                        :write (uart-write *axi-uart* off (logand v #xFF))
                                        :after-write (x16550-sync-irq)
                                        :when (with-machine-model (mblaze) (model-has :uart16550)))
     ;; ---- Shared XPS/AXI INTC, Timer and UARTLite ----
     (xps-intc    #x81800000 #x00010000 :read xintc-read :write xintc-write
                                        :when (with-machine-model (mblaze) (model-has :xps)))
     (xps-timer   #x83C00000 #x00010000 :read xtmr-read :write xtmr-write
                                        :when (with-machine-model (mblaze) (model-has :xps)))
     (xps-uartl   #x84000000 #x00010000 :read xuartl-read :write xuartl-write
                                        :when (with-machine-model (mblaze) (model-has :uartlite)))
     ;; ---- ZynqMP PMU (zynqpmu) ----
     (pmu-rom     #xFFD00000 #x00020000 :rom +rom-backing+
                                        :when (with-machine-model (mblaze) (model-has :zynqpmu)))
     (pmu-iom     #xFFD40000 #x00010000 :read iom-read :write iom-write
                                        :when (with-machine-model (mblaze) (model-has :iom)))
     (pmu-global  #xFFD80000 #x00010000 :read pmu-global-read :write pmu-global-write
                                        :when (with-machine-model (mblaze) (model-has :zynqpmu)))
     (pmu-ram     #xFFDC0000 #x00020000 :ram +bram-backing+
                                        :when (with-machine-model (mblaze) (model-has :zynqpmu)))))

(with-isa (microblaze)
  (feature-case
    (:little-endian (def-mblaze-busmap :le))
    (t (def-mblaze-busmap :be))))

(defun mbz-peek32 (addr)
  (declare (type u32 addr))
  (let ((b0 (mblaze-map-peek8 addr))
        (b1 (mblaze-map-peek8 (wrap 32 (+ addr 1))))
        (b2 (mblaze-map-peek8 (wrap 32 (+ addr 2))))
        (b3 (mblaze-map-peek8 (wrap 32 (+ addr 3)))))
    (declare (type u8 b0 b1 b2 b3))
    (with-isa (microblaze)
      (feature-case
        (:little-endian (logior b0 (ash b1 8) (ash b2 16) (ash b3 24)))
        (t (logior (ash b0 24) (ash b1 16) (ash b2 8) b3))))))
