;;;; package.lisp - the SYS.CDC3300 package: CDC 3300 24-bit paged core, data channels & peripherals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.cdc3300
  (:use :cl :core :lib :isa.cdc48)
  (:export
    #:*cpu* #:*insns* #:*slices* #:*loaded* #:*insn-limit* #:*slice-limit*
    #:*c3300-stop* #:*slice-done*
    #:+mwords+ #:+npages+ #:+page-words+ #:+nbanks+ #:+bank-words+
    #:c3300-word #:c3300-set-word #:c3300-bcd-to-ascii
    #:*tty-out* #:*tty-out-len* #:*tty-host-echo* #:c3300-tty-reset
    #:c3300-pt-load-bytes #:c3300-card-load-bytes
    #:c3300-io-reset #:c3300-tick-channels
    #:c3300-load-octal-bytes #:c3300-power-on #:c3300-step #:c3300-run))
