;;;; bar1.lisp - BAR1 of the GM20B through a guest's page tables (src/dev/soc/tegra/gm20b.lisp), behind an SMMU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The SMMU of the test: device address 8000_0000h + X is at 8100_0000h + X, but for the page 8000_9000h, which it
;;;; does not have: BAR1 takes that address as it is, as TMC-TRANSLATE does.

(in-package :dev.soc.tegra)

(defconstant +iova+ #x80000000)
(defconstant +pa+ #x81000000)
(defun tgm20b-iova (a)
  (declare (type u64 a))
  (if (= (logand a #xFFFFFFFFF000) #x80009000) +tmc-fault+ (+ (- a +iova+) +pa+)))

(defun chk (what got want)
  (declare (type u32 got want))
  (host-write-string (if (= got want) "ok " "FAIL ")) (host-write-string what) (host-write-string ": ")
  (host-write-hex got 8)
  (unless (= got want) (host-write-string " want ") (host-write-hex want 8))
  (host-newline))

(defun put (x v) (declare (type u32 x v)) (dev-dma-write32 (+ +pa+ x) v) nil)
(defun entry (x to low) (declare (type u32 x to low)) (put x (logior low (ash (ash (+ +iova+ to) -12) 4))) nil)

(define-entry core::main "main" ()
  (host-wmem-reserve 39)
  (tgm20b-reset)
  ;; the instance block at 1000h, its directory at 2000h; the first entry's big pages' table at 3000h, its small at 4000h
  (tgm20b-write #x1704 (logior #x80000000 (ash (+ +iova+ #x1000) -12)) #xFFFFFFFF)
  (entry #x2000 #x3000 1)
  (entry #x2004 #x4000 3)
  (entry (+ #x3000 (* 8 1)) #x100000 1)       ; big page 1
  (entry (+ #x3000 (* 8 511)) #x200000 1)
  (entry (+ #x3000 (* 8 512)) #x300000 1)
  (entry (+ #x4000 (* 8 #x12)) #x10000 1)     ; small page 12h: under a big page of 64 KiB, not of 128 KiB
  (entry (+ #x4000 (* 8 #x25)) #x11000 7)     ; 25h, privileged and read only: BAR1 does not mind
  (entry (+ #x4000 (* 8 #x26)) #x9000 1)      ; 26h: the page that the SMMU does not have
  (put #x100004 1) (put #x102004 2) (put #x200004 3) (put #x300004 4) (put #x10004 5) (put #x11004 6)
  (dev-dma-write32 #x80009004 7)
  (dev-dma-write32 (+ +pa+ #x1204) 0)

  (host-write-string "big pages of 64 KiB") (host-newline)
  (dev-dma-write32 (+ +pa+ #x1200) (logior (+ +iova+ #x2000) #x803))
  (chk "a big page" (tgm20b-bar1-read #x10004) 1)
  (chk "a big page over a small one" (tgm20b-bar1-read #x12004) 2)
  (chk "the big page 511" (tgm20b-bar1-read (+ (* 511 #x10000) 4)) 3)
  (chk "a small page" (tgm20b-bar1-read #x25004) 6)
  (tgm20b-bar1-write #x25004 #xAB #xFF)
  (chk "written" (dev-dma-read32 (+ +pa+ #x11004)) #xAB)
  (chk "a page that the SMMU does not have" (tgm20b-bar1-read #x26004) 7)
  (chk "no page" (tgm20b-bar1-read #x27004) 0)

  ;; bits 3:2 of the directory's entry: the big pages' table is a half, a quarter
  (chk "the big page 512, of a whole table" (tgm20b-bar1-read (+ (* 512 #x10000) 4)) 4)
  (entry #x2000 #x3000 5)
  (chk "a half has the big page 511" (tgm20b-bar1-read (+ (* 511 #x10000) 4)) 3)
  (chk "and not 512" (tgm20b-bar1-read (+ (* 512 #x10000) 4)) 0)
  (entry #x2000 #x3000 9)
  (chk "a quarter has not 511" (tgm20b-bar1-read (+ (* 511 #x10000) 4)) 0)
  (entry #x2000 #x3000 1)

  (host-write-string "big pages of 128 KiB") (host-newline)
  (dev-dma-write32 (+ +pa+ #x1200) (logior (+ +iova+ #x2000) 3))
  (chk "the same entry covers 20000h on" (tgm20b-bar1-read #x22004) 2)
  (chk "and the small page is there" (tgm20b-bar1-read #x12004) 5)
  (tgm20b-bar1-write (- #x1000000 #x1FFFC) 9 #xFFFFFFFF)
  (chk "BAR1's last big page is not mapped" (dev-dma-read32 (+ +pa+ #x300004)) 4))
