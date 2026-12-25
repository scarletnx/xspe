;;;; package.lisp - the DEV.STORAGE.MSCP package: DEC MSCP / UDA50 / RQDX1-3 / KDA50 / KDB50 / RUX50 disk controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.mscp
  (:use :cl :core :lib :dev :dev.storage.blk)
  (:export
    ;; Controller type constants
    #:+mscp-ctlr-uda50+ #:+mscp-ctlr-rqdx1+ #:+mscp-ctlr-rqdx3+
    #:+mscp-ctlr-kda50+ #:+mscp-ctlr-kdb50+ #:+mscp-ctlr-rux50+
    ;; Drive type constants
    #:+mscp-ra60+ #:+mscp-ra70+ #:+mscp-ra80+ #:+mscp-ra81+ #:+mscp-ra82+
    #:+mscp-ra90+ #:+mscp-ra92+ #:+mscp-rd51+ #:+mscp-rd52+ #:+mscp-rd53+
    #:+mscp-rd54+ #:+mscp-rx33+ #:+mscp-rx50+ #:+mscp-rc25+
    ;; Struct & public API
    #:mscp #:make-mscp #:mscp-reset #:mscp-read #:mscp-write
    #:mscp-read-part #:mscp-write-part #:mscp-tick #:mscp-irq-p
    #:mscp-irq-vec #:mscp-set-controller #:mscp-set-drive-type
    #:mscp-attach #:mscp-detach #:mscp-set-wp
    #:mscp-dma-read8 #:mscp-dma-write8))
