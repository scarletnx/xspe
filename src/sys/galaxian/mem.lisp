;;;; mem.lisp - Galaxian-class Z80 64 KiB memory map, latches, watchdog & AY-3-8910 PSG.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.galaxian)

;;; ---- Z80 bus (redefining src/isa/z80/bus.lisp) -------------------------------------------------

(defbusmap isa.z80::z80-bus (:bits 16 :sizes (8) :open #xFF :rom-p isa.z80::z80-rec-code-p)
  (rom    #x0000 #x4000 :rom +zrom+ :wraps *zrom-size* :when (> *zrom-size* 0))
  (no-rom #x0000 #x4000 :read 0)
  (wram   #x4000 #x0800 :ram +wram+)
  (vram   #x5000 #x0400 :ram +vram+)
  (objram #x5800 #x0100 :ram +objram+)
  (p1     #x6000 1 :value *in-p1* :access :ro)
  (p2     #x6800 1 :value *in-p2* :access :ro)
  (dip    #x7000 1 :value *in-dip* :access :ro)
  (nmi-en #x7001 1 :value *nmi-en* :store-mask 1 :access :wo)
  (stars  #x7004 1 :value *stars-on* :store-mask 1 :access :wo)
  (flip-x #x7006 1 :value *flip-x* :store-mask 1 :access :wo)
  (flip-y #x7007 1 :value *flip-y* :store-mask 1 :access :wo)
  ;; a read kicks the watchdog, a write sets the pitch
  (watchdog #x7800 1 :read #xFF :after-read (setq *watchdog-kicks* (wrap 64 (+ *watchdog-kicks* 1))))
  (pitch  #x7800 1 :value *pitch-reg* :access :wo)
  (ay-addr #x8000 1 :write (ay-write-addr v))
  (ay-data #x8001 1 :write (ay-write-data v))
  (ay-read #x8002 1 :read (ay-read-data)))

;; the monitor's read is the CPU's own, the watchdog's kick with it
(defun gx-peek8 (a)
  (declare (type u16 a))
  (isa.z80::z80-bus-read8 a))

(defun isa.z80::z80-io-read8 (port)
  (declare (type u32 port) (ignore port))
  #xFF)

(defun isa.z80::z80-io-write8 (port v)
  (declare (type u32 port) (type u8 v) (ignore port v))
  nil)

;;; BY HAND (#1259): the recompiler's fetch, the ROM alone under 14 address bits. Wanted: a declared fetch.
(defun isa.z80::z80-rec-peek8 (addr)
  (declare (type u32 addr))
  (let ((a (logand addr #x3FFF)))
    (declare (type u16 a))
    (if (> *zrom-size* 0)
        (mem-read 8 (+ +zrom+ (mod a *zrom-size*)))
        #xFF)))
