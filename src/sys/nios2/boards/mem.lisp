;;;; mem.lisp - Nios II board family physical memory map (DEFBUSMAP) wired to isa.nios2::nios2-bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nios2b)

(defbusmap nios2b-map (:sizes (8 16 32) :order :le :peek (8)
                       :default (:read (progn (setq *n2-unmapped* (wrap 32 (+ *n2-unmapped* bytes))) 0)
                                 :write (setq *n2-unmapped* (wrap 32 (+ *n2-unmapped* bytes)))
                                 :peek 0)
                       :for ((isa.nios2::nios2-bus)))
  ;; ---- MAX 10 10M50 GHRD (m50ghrd) ----
  (m50-tcm    #x00000000 #x00010000 :ram +tcm-backing+
                                    :when (with-machine-model (nios2b) (model-has :m50ghrd)))
  (m50-ddr3   #x08000000 #x04000000 :ram +ram-backing+
                                    :when (with-machine-model (nios2b) (model-has :m50ghrd)))
  (m50-jtag   #x18001400 #x00000008 :read jtag-read :write jtag-write
                                    :when (with-machine-model (nios2b) (model-has :m50ghrd)))
  (m50-sysid  #x18001420 #x00000008 :read sysid-read :write sysid-write
                                    :when (with-machine-model (nios2b) (model-has :m50ghrd)))
  (m50-timer  #x18001440 #x00000020 :read atmr-read :write atmr-write
                                    :when (with-machine-model (nios2b) (model-has :m50ghrd)))
  (m50-u16550 #x18001600 #x00000100 :read (uart-read *n2-16550* off)
                                    :write (uart-write *n2-16550* off (logand v #xFF))
                                    :after-write (n2-16550-sync-irq)
                                    :when (with-machine-model (nios2b) (model-has :m50ghrd)))
  ;; ---- Generic No-MMU (nommu) ----
  (nm-sdram   #x00000000 #x02000000 :ram +ram-backing+
                                    :when (with-machine-model (nios2b) (model-has :nommu)))
  (nm-timer   #x02120800 #x00000020 :read atmr-read :write atmr-write
                                    :when (with-machine-model (nios2b) (model-has :nommu)))
  (nm-auart   #x02120820 #x00000020 :read auart-read :write auart-write
                                    :when (with-machine-model (nios2b) (model-has :nommu)))
  (nm-jtag    #x021208B0 #x00000008 :read jtag-read :write jtag-write
                                    :when (with-machine-model (nios2b) (model-has :nommu))))

(defun n2b-peek32 (addr)
  (declare (type u32 addr))
  (let ((pa (if (and (>= addr #xC0000000) (with-machine-model (nios2b) (model-has :mmu)))
                (logand addr #x1FFFFFFF)
                addr)))
    (declare (type u32 pa))
    (logior (nios2b-map-peek8 pa)
            (ash (nios2b-map-peek8 (wrap 32 (+ pa 1))) 8)
            (ash (nios2b-map-peek8 (wrap 32 (+ pa 2))) 16)
            (ash (nios2b-map-peek8 (wrap 32 (+ pa 3))) 24))))
