;;;; package.lisp - the DEV.STORAGE.ROMFLASH package: the 5 V flash chips that hold a PC's firmware.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.romflash
  (:use :cl :core :lib :dev)
  (:export
    #:romflash #:make-romflash #:romflash-attach #:romflash-reset #:romflash-read #:romflash-write #:romflash-array-p
    #:romflash-writes #:flash-part #:*flash-parts*))
