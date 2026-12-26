;;;; dev.lisp - DMA writes to the active channel control register.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.next)

(dma-reset)
(next-bus-write8 #x04000000 0)
(setf (aref *dma-next* +dma-m2r+) #x04000000
      (aref *dma-limit* +dma-m2r+) #x04000001
      (aref *dma-next* +dma-r2m+) #x020001C0
      (aref *dma-limit* +dma-r2m+) #x020001C1)
(dma-csr-write #x1D0 +csr-set-en+)
(dma-csr-write #x1C0 +csr-set-en+)
(unless (and (= *dma-xfers* 2) (= (dma-csr-read #x1D0) +csr-complete+)
             (= (dma-csr-read #x1C0) +csr-complete+))
  (error "recursive memory copy"))
(host-write-string "next DMA ok")
(host-newline)
