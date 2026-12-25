;;;; package.lisp - the DEV.STORAGE.CDC6681 package: CDC 6681/7154 disk & 607/669/679 tape controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.cdc6681
  (:use :cl :core :lib :dev)
  (:export
    #:+cdc6681-pru-words12+ #:+cdc6681-mode-disk+ #:+cdc6681-mode-tape+
    #:+cdc6681-fn-status+ #:+cdc6681-fn-seek+ #:+cdc6681-fn-read+ #:+cdc6681-fn-write+
    #:+cdc6681-fn-detail+ #:+cdc6681-fn-release+
    #:+cdc6681-tfn-read+ #:+cdc6681-tfn-write+ #:+cdc6681-tfn-wtm+ #:+cdc6681-tfn-bsr+
    #:+cdc6681-tfn-rewind+ #:+cdc6681-tfn-unload+ #:+cdc6681-tfn-status+
    #:cdc6681 #:make-cdc6681 #:cdc6681-reset #:cdc6681-read #:cdc6681-write
    #:cdc6681-tick #:cdc6681-irq-p
    #:cdc6681-func #:cdc6681-in12 #:cdc6681-out12
    #:cdc6681-set-geom #:cdc6681-set-wp
    #:cdc6681-pru-get #:cdc6681-pru-set #:cdc6681-tape-get #:cdc6681-tape-set
    #:cdc6681-disk-status #:cdc6681-tape-status))
