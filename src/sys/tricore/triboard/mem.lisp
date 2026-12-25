;;;; mem.lisp - TriCore TriBoard memory map (DEFBUSMAP) wired to isa.tricore::tc-bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.tribrd)

(defbusmap tribrd-map (:sizes (8 16 32 64) :order :le :peek (8)
                       :default (:read (progn (setq *tc-unmapped* (wrap 32 (+ *tc-unmapped* bytes))) 0)
                                 :write (setq *tc-unmapped* (wrap 32 (+ *tc-unmapped* bytes)))
                                 :peek 0)
                       :for ((isa.tricore::tc-bus)))
  ;; CPU0 DSPR (#x70000000 and local alias #xD0000000) & PSPR (#x70100000 and #xC0000000)
  (dspr0      #x70000000 #x0001C000 :ram +dspr0-backing+)
  (pspr0      #x70100000 #x00006000 :ram +pspr0-backing+)
  (pspr0-loc  #xC0000000 #x00006000 :ram +pspr0-backing+)
  (dspr0-loc  #xD0000000 #x0001C000 :ram +dspr0-backing+)
  ;; PFLASH0+1 cached (#x80000000) and non-cached (#xA0000000)
  (pf-c-2m    #x80000000 #x00200000 :rom +pflash-backing+
                                    :when (with-machine-model (tribrd) (model-has :testbrd)))
  (pf-nc-2m   #xA0000000 #x00200000 :rom +pflash-backing+
                                    :when (with-machine-model (tribrd) (model-has :testbrd)))
  (pf-c-4m    #x80000000 #x00400000 :rom +pflash-backing+
                                    :when (with-machine-model (tribrd) (model-has :pflash1)))
  (pf-nc-4m   #xA0000000 #x00400000 :rom +pflash-backing+
                                    :when (with-machine-model (tribrd) (model-has :pflash1)))
  ;; Boot ROM (#x8FFF8000 / #xAFFF8000) on AURIX TC277
  (brom-c     #x8FFF8000 #x00008000 :rom +brom-backing+
                                    :when (with-machine-model (tribrd) (model-has :aurix)))
  (brom-nc    #xAFFF8000 #x00008000 :rom +brom-backing+
                                    :when (with-machine-model (tribrd) (model-has :aurix)))
  ;; LMU SRAM cached (#x90000000) and non-cached (#xB0000000)
  (lmu-c      #x90000000 #x00200000 :ram +lmu-backing+)
  (lmu-nc     #xB0000000 #x00200000 :ram +lmu-backing+)
  ;; DFLASH (#xAF000000)
  (dflash     #xAF000000 #x00100000 :ram +dflash-backing+)
  ;; AURIX On-chip Peripherals
  (stm0       #xF0000000 #x00000100 :read stm-read :write stm-write)
  (asclin0    #xF0000600 #x00000100 :read asclin-read :write asclin-write)
  (scu        #xF0036000 #x00000400 :read scu-read :write scu-write)
  (ir         #xF0037000 #x00002000 :read ir-read :write ir-write))

(defun tri-peek32 (addr)
  (declare (type u32 addr))
  (logior (tribrd-map-peek8 addr)
          (ash (tribrd-map-peek8 (wrap 32 (+ addr 1))) 8)
          (ash (tribrd-map-peek8 (wrap 32 (+ addr 2))) 16)
          (ash (tribrd-map-peek8 (wrap 32 (+ addr 3))) 24)))
