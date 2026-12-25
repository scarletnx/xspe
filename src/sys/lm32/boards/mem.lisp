;;;; mem.lisp - LatticeMico32 board family physical memory map wired to isa.lm32::lm32-bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.lm32b)

(defbusmap lm32b-map (:sizes (8 16 32) :order :be :peek (8)
                      :default (:read (progn (setq *lm-unmapped* (wrap 32 (+ *lm-unmapped* bytes))) 0)
                                :write (setq *lm-unmapped* (wrap 32 (+ *lm-unmapped* bytes)))
                                :peek 0)
                      :for ((isa.lm32::lm32-bus)))
  ;; ---- Milkymist One SoC (milkymst) ----
  (mm-flash   #x00000000 #x02000000 :read lmflash-read :write lmflash-write
                                    :when (with-machine-model (lm32b) (model-has :milkymist)))
  (mm-sdram   #x40000000 #x04000000 :ram +ram-backing+
                                    :when (with-machine-model (lm32b) (model-has :milkymist)))
  (mm-uart    #x60000000 #x00000100 :read mmuart-read :write mmuart-write
                                    :when (with-machine-model (lm32b) (model-has :mm-uart)))
  (mm-sysctl  #x60001000 #x00000100 :read mmsys-read :write mmsys-write
                                    :when (with-machine-model (lm32b) (model-has :mm-sysctl)))
  ;; ---- LM32 EVR & uClinux shared Flash & RAM ----
  (lm-flash   #x04000000 #x02000000 :read lmflash-read :write lmflash-write
                                    :when (with-machine-model (lm32b) (model-has :lm32-uart)))
  (lm-ram     #x08000000 #x04000000 :ram +ram-backing+
                                    :when (with-machine-model (lm32b) (model-has :lm32-uart)))
  ;; ---- lm32-evr peripherals ----
  (evr-sys    #x80000000 #x00000100 :read lmsys-read :write lmsys-write
                                    :when (with-machine-model (lm32b) (model-has :evr)))
  (evr-uart   #x80006000 #x00000100 :read lmuart-read :write lmuart-write
                                    :when (with-machine-model (lm32b) (model-has :evr)))
  (evr-tmr1   #x80008000 #x00000100 :read (lmtmr-read 1 off bytes) :write (lmtmr-write 1 off bytes v)
                                    :when (with-machine-model (lm32b) (model-has :evr)))
  ;; ---- lm32-uclinux peripherals ----
  (uc-uart    #x80000000 #x00000100 :read lmuart-read :write lmuart-write
                                    :when (with-machine-model (lm32b) (model-has :uclinux)))
  (uc-tmr1    #x80010000 #x00000100 :read (lmtmr-read 1 off bytes) :write (lmtmr-write 1 off bytes v)
                                    :when (with-machine-model (lm32b) (model-has :uclinux)))
  (uc-tmr2    #x80012000 #x00000100 :read (lmtmr-read 2 off bytes) :write (lmtmr-write 2 off bytes v)
                                    :when (with-machine-model (lm32b) (model-has :uclinux)))
  (uc-sys     #x80020000 #x00000100 :read lmsys-read :write lmsys-write
                                    :when (with-machine-model (lm32b) (model-has :uclinux)))
  ;; ---- Shared Timer0 (#x80002000 on both evr and uclinux) ----
  (lm-tmr0    #x80002000 #x00000100 :read (lmtmr-read 0 off bytes) :write (lmtmr-write 0 off bytes v)
                                    :when (with-machine-model (lm32b) (model-has :lm32-timer))))

(defun lmb-peek32 (addr)
  (declare (type u32 addr))
  (logior (ash (lm32b-map-peek8 addr) 24)
          (ash (lm32b-map-peek8 (wrap 32 (+ addr 1))) 16)
          (ash (lm32b-map-peek8 (wrap 32 (+ addr 2))) 8)
          (lm32b-map-peek8 (wrap 32 (+ addr 3)))))
