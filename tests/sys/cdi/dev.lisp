;;;; dev.lisp - DMA writes to the active channel control register.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cdi)

(scc-reset)
(cdi-bus-write8 #x1000 #x80)
(setf (aref *dma-mar* 0) #x1000
      (aref *dma-dar* 0) #x80004007
      (aref *dma-mtc* 0) 1)
(cdi-bus-write8 #x80004007 #x80)
(unless (and (= *scc-dma-xfers* 1) (= (aref *dma-mtc* 0) 0)
             (= (aref *dma-ccr* 0) 0) (logbitp 7 (aref *dma-csr* 0)))
  (error "recursive SCC DMA"))
(host-write-string "cdi DMA ok")
(host-newline)
