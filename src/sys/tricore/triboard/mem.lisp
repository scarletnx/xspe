;;;; mem.lisp - TriCore TriBoard memory map (DEFBUSMAP) wired to isa.tricore::tc-bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [QEMU-TRICORE] hw/tricore/tricore_testboard.c and tc27x_soc.c.

(in-package :sys.tribrd)

(defbusmap tribrd-map (:sizes (8 16 32 64) :order :le :peek (8)
                       :default (:read (progn (setq *tc-unmapped* (wrap 32 (+ *tc-unmapped* bytes))) 0)
                                 :write (setq *tc-unmapped* (wrap 32 (+ *tc-unmapped* bytes)))
                                 :peek 0)
                       :for ((isa.tricore::tc-bus)))
  ;; QEMU tricore_testboard: six RAMs and the test device
  (ext-code   #x80000000 #x00200000 :ram +pflash-backing+
              :when (with-machine-model (tribrd) (model-has :testbrd)))
  (ext-data   #xA1000000 #x00400000 :ram +edram-backing+
              :when (with-machine-model (tribrd) (model-has :testbrd)))
  (int-data   #xD0000000 #x0000C000 :ram (+ +iram-backing+ #x10000)
              :when (with-machine-model (tribrd) (model-has :testbrd)))
  (int-code   #xD4000000 #x0000C000 :ram +iram-backing+
              :when (with-machine-model (tribrd) (model-has :testbrd)))
  (testdev    #xF0000000 #x00000004 :read testdev-read :write testdev-write
              :when (with-machine-model (tribrd) (model-has :testbrd)))
  (pcp-data   #xF0050000 #x00004000 :ram (+ +iram-backing+ #x20000)
              :when (with-machine-model (tribrd) (model-has :testbrd)))
  (pcp-text   #xF0060000 #x00008000 :ram (+ +iram-backing+ #x30000)
              :when (with-machine-model (tribrd) (model-has :testbrd)))
  ;; TC27x: the three CPUs' scratch-pad RAMs, caches and tags; C0000000h and D0000000h are the CPU's own
  (dspr2      #x50000000 #x00020000 :ram +cpu2-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (dtag2      #x500C0000 #x00000C00 :ram (+ +cpu2-backing+ #x30000)
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (pspr2      #x50100000 #x0000C000 :ram (+ +cpu2-backing+ #x20000)
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (ptag2      #x501C0000 #x00001800 :ram (+ +cpu2-backing+ #x34000)
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (dspr1      #x60000000 #x00020000 :ram +cpu1-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (dtag1      #x600C0000 #x00000C00 :ram (+ +cpu1-backing+ #x30000)
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (pspr1      #x60100000 #x0000C000 :ram (+ +cpu1-backing+ #x20000)
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (ptag1      #x601C0000 #x00001800 :ram (+ +cpu1-backing+ #x34000)
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (dspr0      #x70000000 #x0001C000 :ram +cpu0-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (pspr0      #x70100000 #x00008000 :ram (+ +cpu0-backing+ #x20000)
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (ptag0      #x701C0000 #x00000C00 :ram (+ +cpu0-backing+ #x30000)
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (pspr-own   #xC0000000 #x00006000 :ram (+ +cpu0-backing+ #x20000)
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (dspr-own   #xD0000000 #x0001C000 :ram +cpu0-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  ;; Flash (the loader writes it, a store does not), boot ROM and shared RAMs: cached, and 20000000h up not
  (pflash     #x80000000 #x00400000 :rom +pflash-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (pflash-u   #xA0000000 #x00400000 :rom +pflash-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (olda       #x8FE70000 #x00008000 :ram +olda-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (olda-u     #xAFE70000 #x00008000 :ram +olda-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (brom       #x8FFF8000 #x00008000 :rom +brom-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (brom-u     #xAFFF8000 #x00008000 :rom +brom-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (lmu        #x90000000 #x00008000 :ram +lmu-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (lmu-u      #xB0000000 #x00008000 :ram +lmu-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (emem       #x9F000000 #x00100000 :ram +emem-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (emem-u     #xBF000000 #x00100000 :ram +emem-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (dflash0    #xAF000000 #x00104000 :ram +dflash0-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (dflash1    #xAF110000 #x00010000 :ram +dflash1-backing+
              :when (with-machine-model (tribrd) (model-has :aurix)))
  ;; TC27x devices
  (stm0       #xF0000000 #x00000100 :read stm-read :write stm-write
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (asclin0    #xF0000600 #x00000100 :read asclin-read :write asclin-write
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (scu        #xF0036000 #x00000400 :read scu-read :write scu-write
              :when (with-machine-model (tribrd) (model-has :aurix)))
  (ir         #xF0037000 #x00002000 :read ir-read :write ir-write
              :when (with-machine-model (tribrd) (model-has :aurix))))

(defun tri-peek32 (addr)
  (declare (type u32 addr))
  (logior (tribrd-map-peek8 addr)
          (ash (tribrd-map-peek8 (wrap 32 (+ addr 1))) 8)
          (ash (tribrd-map-peek8 (wrap 32 (+ addr 2))) 16)
          (ash (tribrd-map-peek8 (wrap 32 (+ addr 3))) 24)))
