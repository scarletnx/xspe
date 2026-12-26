;;;; dev.lisp - DMA writes to the active channel control register.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.hyperscan)

(spg290-reset *soc* 0)
(hs-bus-write32 0 9)
(hs-bus-write32 #x08090000 0)
(hs-bus-write32 #x08090004 #x0809000C)
(hs-bus-write32 #x08090008 4)
(hs-bus-write32 #x0809000C 9)
(unless (and (= *dma-xfers* 1) (= (hs-bus-read32 #x08090008) 0)
             (= (logand (hs-bus-read32 #x0809000C) 1) 0))
  (error "recursive APB DMA"))
(host-write-string "hyperscan DMA ok")
(host-newline)
