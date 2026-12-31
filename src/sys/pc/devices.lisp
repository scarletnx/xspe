;;;; devices.lisp - the devices a row of models.lisp can name and what the board gets from each.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Chipsets and super I/Os are known by their descriptions (src/dev/bus/chipset, src/dev/io/superio) and need no
;;;; form here. A name with neither is missing: its PCs do not start and say so.

(in-package :sys.pc)

;;; ---- the PC/XT's keyboard port and 8255 ----
(define-pc-device (:kbc-pc :kbc-pc82) :features (:kbc :pc-switches))
(define-pc-device (:kbc-xt :kbc-xt86 :kbc-xtclone :kbc-pravetz) :features (:kbc :xt-switches))

;;; ---- the PC/AT's keyboard controller, clock, control port ----
(define-pc-device (:kbc-at :kbc-at-upi42) :features (:kbc))
(define-pc-device (:nvr-at :nvr-at-sec) :features (:rtc))
(define-pc-device (:port-92 :port-92-pci :port-92-key) :features (:port-92))

;;; ---- the peripherals of ISA cards, at their usual addresses on every board ----
(define-pc-device (:fdc-xt :fdc-at :fdc-at-nsc :fdc-at-nsc-dp8473 :fdc-at-compaq) :features (:fdc))
(define-pc-device (:ns8250 :ns16450 :ns16550) :features (:uart))
(define-pc-device :lpt-port :features (:lpt))
(define-pc-device (:ide-isa :ide-vlb :ide-pci) :features (:ide-pri))
(define-pc-device (:ide-isa-2ch :ide-vlb-2ch :ide-pci-2ch) :features (:ide-pri :ide-sec))
(define-pc-device :ide-isa-sec :features (:ide-sec))
(define-pc-device :cga :features (:cga))

;;; ---- the firmware's flash chip (src/dev/storage/romflash): the part, and A16 inverted on AMI's boards ----
(defmacro define-flash-devices (&rest l)
  `(progn ,@(loop for (names part inv) in l
                  collect `(define-pc-device ,names :features (:flash)
                             :flash-part ,(dev.storage.romflash:flash-part part) :flash-inv ,(or inv 0)))))
(define-flash-devices
  ((:intel-flash-bxt) :28f00xbx-t)
  ((:intel-flash-bxt-ami) :28f00xbx-t #x10000)
  ((:micron-flash-x00-t) :28f00x-mt)
  ((:sst-flash-29ee010) :29ee010)
  ((:sst-flash-29ee020) :29ee020)
  ((:winbond-flash-w29c010 :winbond-flash-w29c011a) :w29c010)
  ((:winbond-flash-w29c020) :w29c020)
  ((:sst-flash-39sf010 :sst-flash-39sf020 :sst-flash-39sf040) :39sf0x0)
  ((:amd-flash-29f020a :amd-flash-29f002nbt) :am29f0x0)
  ((:catalyst-flash :catalyst-28f020-flash) :cat28f0x0)
  ((:amd-am28f010-flash) :am28f010))

;;; ---- IDE controllers whose registers src/dev/bus/chipset/ide.lisp describes ----
(define-pc-device (:ide-cmd640-pci :ide-cmd640-pci-legacy-only :ide-cmd640-vlb :ide-rz1000-pci)
  :features (:chipset :ide-pri :ide-sec))
(define-pc-device (:ide-cmd640-pci-single-channel :ide-cmd640-pci-single-channel-legacy-only :ide-cmd640-vlb-pri
                   :ide-rz1000-pci-single-channel)
  :features (:chipset :ide-pri))

;;; ---- straps read at a port of their own: the value after reset, what a write keeps and what it cannot clear ----
;;; ([86BOX] src/device/phoenix_486_jumper.c, tulip_jumper.c, commit 3434f88; read with a display card in a slot)
(define-pc-device :phoenix-486-jumper :strap-port #x78 :strap-reset #xDF :strap-and #xFF)
(define-pc-device :phoenix-486-jumper-pci :strap-port #x78 :strap-reset 0 :strap-and #xBF)
(define-pc-device :phoenix-486-jumper-pci-pb600 :strap-port #x78 :strap-reset #x02 :strap-and #xBF :strap-or #x02)
(define-pc-device :phoenix-486-jumper-monsoon :strap-port #x78 :strap-reset #x3C :strap-and #xEF :strap-or #x3C)
(define-pc-device :phoenix-486-jumper-pb400 :strap-port #x78 :strap-reset #xF3 :strap-and #xFB)
(define-pc-device :phoenix-486-jumper-pb430 :strap-port #x78 :strap-reset #xDF :strap-and #xDF :strap-or #x9F)
(define-pc-device :tulip-jumper :strap-port #xD80 :strap-reset #xBF :strap-or #xBF)

;;; ---- hardware monitors at 290h (src/dev/misc/hwmon): the kind + 1 ----
(define-pc-device :lm78 :hwmon 1)
(define-pc-device (:w83781d :w83781d-p5a) :hwmon 2)
(define-pc-device :w83782d :hwmon 3)
