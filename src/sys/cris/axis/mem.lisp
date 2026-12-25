;;;; mem.lisp - Axis CRIS DevBoard 88 (ETRAX FS) physical memory map wired to isa.cris::cris-bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.axisb)

(defbusmap axisb-map (:sizes (8 16 32) :order :le :peek (8)
                      :default (:read (progn (setq *ax-unmapped* (wrap 32 (+ *ax-unmapped* bytes))) 0)
                                :write (setq *ax-unmapped* (wrap 32 (+ *ax-unmapped* bytes)))
                                :peek 0)
                      :for ((isa.cris::cris-bus)))
  (nor-flash #x00000000 #x00800000 :rom +flash-backing+)
  (nand-io   #x10000000 #x00010000 :read nand-read :write nand-write)
  (int-sram  #x38000000 #x00020000 :ram +sram-backing+)
  (ddr-ram   #x40000000 #x04000000 :ram +ram-backing+)
  (et-gpio   #xB001A000 #x00001000 :read axis-gpio-read :write axis-gpio-write)
  (et-pic    #xB001C000 #x00001000 :read pic-read :write pic-write)
  (et-timer  #xB001E000 #x00001000 :read etmr-read :write etmr-write)
  (et-ser0   #xB0026000 #x00001000 :read ser0-read :write ser0-write)
  (et-eth    #xB0034000 #x00001000 :read eth-read :write eth-write))

(defun ax-peek32 (addr)
  (declare (type u32 addr))
  (logior (axisb-map-peek8 addr)
          (ash (axisb-map-peek8 (wrap 32 (+ addr 1))) 8)
          (ash (axisb-map-peek8 (wrap 32 (+ addr 2))) 16)
          (ash (axisb-map-peek8 (wrap 32 (+ addr 3))) 24)))
