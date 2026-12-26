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

;; Expire at ticks 150, 450 and 750, then exactly at 1050.
(hs-bus-write32 #x08160008 300)
(hs-bus-write32 #x0816000C 150)
(hs-bus-write32 #x08160000 3)
(hs-bus-write32 #x08210104 300)
(hs-bus-write32 #x08210108 150)
(hs-bus-write32 #x08210100 1)
(spg290-tick *soc* 1000)
(unless (and (= (hs-bus-read32 #x0816000C) 50) (= (hs-bus-read32 #x08210108) 50)
             (= (hs-bus-read32 #x08160010) 1) (= (hs-bus-read32 #x08210110) 1))
  (error "lost timer remainder"))
(spg290-tick *soc* 50)
(unless (and (= (hs-bus-read32 #x0816000C) 300) (= (hs-bus-read32 #x08210108) 300))
  (error "wrong timer reload"))
(host-write-string "hyperscan timers ok")
(host-newline)
