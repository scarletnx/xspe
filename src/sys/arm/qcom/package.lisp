;;;; package.lisp - the SYS.ARM.QCOM package: Qualcomm Snapdragon ARM64 mobile SoCs (SM8975).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.qcom
  (:use :cl :core :lib :dev :isa.a64
        :dev.irq.gic :dev.io.serial :dev.io.gpio :dev.bus.pci :dev.storage.blk :dev.soc.qcom)
  (:export
    #:qcom
    #:*cpu* #:*soc* #:*ram-size* #:*insns* #:*cycles* #:*slices*
    #:*stop* #:*exit-status* #:*entry* #:*dtb-addr* #:*start-el*
    #:+stop-none+ #:+stop-exit+ #:+stop-fault+
    #:qcom-reset #:qcom-boot #:qcom-step #:qcom-run-slice
    #:qcom-load-image #:qcom-attach-ufs #:qcom-peek32 #:qcom-pc))

(in-package :sys.arm.qcom)

(define-model-family qcom :role :machine)
