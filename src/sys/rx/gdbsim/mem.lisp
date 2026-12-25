;;;; mem.lisp - Renesas RX62N GDBSim physical memory map (DEFBUSMAP) wired to isa.rx::rx-bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.rxgdb)

(defbusmap rxgdb-map (:sizes (8 16 32) :order :le :peek (8)
                      :default (:read (progn (setq *rx-unmapped* (wrap 32 (+ *rx-unmapped* bytes))) 0)
                                :write (setq *rx-unmapped* (wrap 32 (+ *rx-unmapped* bytes)))
                                :peek 0)
                      :for ((isa.rx::rx-bus)))
  ;; Internal SRAM: 64 KiB (R5F562N7) or 96 KiB (R5F562N8)
  (sram-64k #x00000000 #x00010000 :ram +sram-backing+
                                  :when (with-machine-model (rxgdb) (model-has :r5f562n7)))
  (sram-96k #x00000000 #x00018000 :ram +sram-backing+
                                  :when (with-machine-model (rxgdb) (model-has :r5f562n8)))
  ;; RX62N On-chip Peripherals
  (icu      #x00087000 #x00001000 :read icu-read :write icu-write)
  (cmt01    #x00088000 #x00000010 :read cmt-read :write cmt-write)
  (tpu      #x00088100 #x00000080 :read tpu-read :write tpu-write)
  (sci0     #x00088240 #x00000008 :read (sci-read 0 off bytes) :write (sci-write 0 off bytes v))
  (sci1     #x00088248 #x00000008 :read (sci-read 1 off bytes) :write (sci-write 1 off bytes v))
  (sci2     #x00088250 #x00000008 :read (sci-read 2 off bytes) :write (sci-write 2 off bytes v))
  ;; 32 KiB Data Flash & 16 MiB External SDRAM (GDBSim)
  (dflash   #x00100000 #x00008000 :ram +dflash-backing+)
  (sdram    #x08000000 #x01000000 :ram +sdram-backing+)
  ;; On-chip ROM/Flash: 384 KiB (R5F562N7) or 512 KiB (R5F562N8)
  (rom-384k #xFFFA0000 #x00060000 :rom +rom-backing+
                                  :when (with-machine-model (rxgdb) (model-has :r5f562n7)))
  (rom-512k #xFFF80000 #x00080000 :rom +rom-backing+
                                  :when (with-machine-model (rxgdb) (model-has :r5f562n8))))

(defun rxg-peek32 (addr)
  (declare (type u32 addr))
  (logior (rxgdb-map-peek8 addr)
          (ash (rxgdb-map-peek8 (wrap 32 (+ addr 1))) 8)
          (ash (rxgdb-map-peek8 (wrap 32 (+ addr 2))) 16)
          (ash (rxgdb-map-peek8 (wrap 32 (+ addr 3))) 24)))
