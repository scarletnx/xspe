;;;; mem.lisp - m68k ColdFire & NeXTcube memory map (DEFBUSMAP) and M68K bus callbacks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.m68kb)

(defbusmap m68kb-map (:sizes (8 16 32) :order :be :peek (8)
                      :default (:read (progn (setq *mb-unmapped* (wrap 32 (+ *mb-unmapped* bytes))) 0)
                                :write (setq *mb-unmapped* (wrap 32 (+ *mb-unmapped* bytes)))
                                :peek 0))
  ;; ---- MCF5208EVB (ColdFire V2) ----
  (cf5208-ram   #x40000000 #x02000000 :ram +ram-backing+  :when (with-machine-model (m68kb) (model-has :mcf5208)))
  (cf5208-sram  #x80000000 #x00004000 :ram +sram-backing+ :when (with-machine-model (m68kb) (model-has :mcf5208)))
  (cf5208-fec   #xFC030000 #x00001000 :read fec-read :write fec-write
                                      :when (with-machine-model (m68kb) (model-has :mcf5208)))
  (cf5208-intc0 #xFC048000 #x00001000 :read cf-intc0-read :write cf-intc0-write
                                      :when (with-machine-model (m68kb) (model-has :mcf5208)))
  (cf5208-uart0 #xFC060000 #x00001000 :read (cfu-read 0 off bytes) :write (cfu-write 0 off bytes v)
                                      :when (with-machine-model (m68kb) (model-has :mcf5208)))
  (cf5208-uart1 #xFC064000 #x00001000 :read (cfu-read 1 off bytes) :write (cfu-write 1 off bytes v)
                                      :when (with-machine-model (m68kb) (model-has :mcf5208)))
  (cf5208-uart2 #xFC068000 #x00001000 :read (cfu-read 2 off bytes) :write (cfu-write 2 off bytes v)
                                      :when (with-machine-model (m68kb) (model-has :mcf5208)))
  (cf5208-pit0  #xFC080000 #x00001000 :read (pit-read 0 off bytes) :write (pit-write 0 off bytes v)
                                      :when (with-machine-model (m68kb) (model-has :mcf5208)))
  (cf5208-pit1  #xFC084000 #x00001000 :read (pit-read 1 off bytes) :write (pit-write 1 off bytes v)
                                      :when (with-machine-model (m68kb) (model-has :mcf5208)))
  ;; ---- Arnewsh 5206 (ColdFire V2 MCF5206) ----
  (an5206-ram   #x00000000 #x01000000 :ram +ram-backing+  :when (with-machine-model (m68kb) (model-has :an5206)))
  (an5206-sim   #x10000000 #x00000100 :read sim5206-read :write sim5206-write
                                      :when (with-machine-model (m68kb) (model-has :an5206)))
  (an5206-tmr1  #x10000100 #x00000020 :read (pit-read 0 off bytes) :write (pit-write 0 off bytes v)
                                      :when (with-machine-model (m68kb) (model-has :an5206)))
  (an5206-tmr2  #x10000120 #x00000020 :read (pit-read 1 off bytes) :write (pit-write 1 off bytes v)
                                      :when (with-machine-model (m68kb) (model-has :an5206)))
  (an5206-uart1 #x10000140 #x00000040 :read (cfu-read 0 off bytes) :write (cfu-write 0 off bytes v)
                                      :when (with-machine-model (m68kb) (model-has :an5206)))
  (an5206-uart2 #x10000180 #x00000040 :read (cfu-read 1 off bytes) :write (cfu-write 1 off bytes v)
                                      :when (with-machine-model (m68kb) (model-has :an5206)))
  (an5206-sram  #x20000000 #x00000200 :ram +sram-backing+ :when (with-machine-model (m68kb) (model-has :an5206)))
  ;; ---- NeXTcube (MC68040) ----
  (next-boot    #x00000000 #x00020000 :rom +rom-backing+
                                      :when (and (with-machine-model (m68kb) (model-has :nextcube))
                                                 (= *next-rom-ovl* 1)))
  (next-rom     #x01000000 #x00020000 :rom +rom-backing+ :when (with-machine-model (m68kb) (model-has :nextcube)))
  (next-io      #x02000000 #x00020000 :read next-io-read :write next-io-write
                                      :when (with-machine-model (m68kb) (model-has :nextcube)))
  (next-ram     #x04000000 #x04000000 :ram +ram-backing+ :when (with-machine-model (m68kb) (model-has :nextcube)))
  (next-vram    #x0B000000 #x00040000 :ram +vram-backing+ :when (with-machine-model (m68kb) (model-has :nextcube)))
  ;; ---- MVME101-style 68k retro board (MC6850 ACIA) ----
  (mvme101-ram  #x00000000 #x01000000 :ram +ram-backing+ :when (with-machine-model (m68kb) (model-has :mvme101)))
  (mvme101-acia #x00FF0000 #x00000010 :read acia-io-read :write acia-io-write
                                      :when (with-machine-model (m68kb) (model-has :mvme101))))

(defun mb-peek16 (a)
  (declare (type u32 a))
  (logior (ash (m68kb-map-peek8 a) 8)
          (m68kb-map-peek8 (wrap 32 (+ a 1)))))

(defun mb-peek32 (a)
  (declare (type u32 a))
  (logior (ash (mb-peek16 a) 16)
          (mb-peek16 (wrap 32 (+ a 2)))))

;;; ---- M68K bus callbacks (src/isa/m68k/bus.lisp) ----------------------------

(defun isa.m68k:m68k-bus-read8 (a)
  (declare (type u32 a))
  (m68kb-map-read8 a))

(defun isa.m68k:m68k-bus-read16 (a)
  (declare (type u32 a))
  (m68kb-map-read16 a))

(defun isa.m68k:m68k-bus-read32 (a)
  (declare (type u32 a))
  (m68kb-map-read32 a))

(defun isa.m68k:m68k-bus-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (m68kb-map-write8 a v)
  nil)

(defun isa.m68k:m68k-bus-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (m68kb-map-write16 a v)
  nil)

(defun isa.m68k:m68k-bus-write32 (a v)
  (declare (type u32 a v))
  (m68kb-map-write32 a v)
  nil)

(defun isa.m68k:m68k-bus-peek16 (a)
  (declare (type u32 a))
  (mb-peek16 a))

(defun isa.m68k:m68k-bus-iack (level ivec)
  (declare (type u8 level) (type u16 ivec) (ignore level))
  (if (= ivec +ivec-autovector+) +ivec-autovector+ ivec))
