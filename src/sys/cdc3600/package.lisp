;;;; package.lisp - the SYS.CDC3600 package: CDC 3600 48-bit banked core, data channels & peripherals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.cdc3600
  (:use :cl :core :lib :isa.cdc48)
  (:export
    #:*cpu* #:*insns* #:*slices* #:*loaded* #:*insn-limit* #:*slice-limit*
    #:*c3600-stop* #:*slice-done*
    #:+mwords+ #:+nbanks+ #:+bank-words+
    #:c3600-word #:c3600-set-word #:c3600-bcd-to-ascii
    #:*tty-out* #:*tty-out-len* #:*tty-host-echo* #:c3600-tty-reset
    #:c3600-pt-load-bytes #:c3600-card-load-bytes
    #:c3600-io-reset #:c3600-tick-channels
    #:c3600-load-octal-bytes #:c3600-power-on #:c3600-step #:c3600-run))
