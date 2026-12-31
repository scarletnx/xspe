;;;; package.lisp - the SYS.NX.CCPLEX package: the T210's four Cortex-A57s on the SoC's bus (lle).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.nx.ccplex
  (:use :cl :core :lib :isa.a64 :dev :dev.irq.gic :sys.nx :sys.nx.soc)
  (:export #:+ccplex-cores+ #:*ccplex* #:*ccplex-insns* #:*ccplex-on* #:*ccplex-rate*
           #:*ccplex-quantum* #:*ccplex-span* #:*ccplex-count-look*
           #:*ccplex-idle-skip* #:*ccplex-wait-skips* #:*ccplex-wait-insns*
           #:ccplex-reset #:ccplex-step #:ccplex-skip-quiet #:ccplex-next-timer-us
           #:ccplex-run #:ccplex-run-to-touch #:ccplex-run-span #:ccplex-run-tick
           #:ccplex-say-core #:ccplex-say-summary))
