;;;; loader.lisp - Atari XEGS .XEX executable, .CAR header, 8K/16K/32K/64K/128K XEGS cart, and 32 KiB system ROM loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Supports [ATARI-XEGS] [MAME a800/a800.cpp]:
;;;;   - Atari DOS .XEX segmented binaries (FF FF start end data... + RUNAD $02E0)
;;;;   - Atari800 .CAR 16-byte header ("CART", big-endian u32 type at offset 4:
;;;;       1=8K, 2=16K, 13=XEGS-32K, 14=XEGS-64K, 15=XEGS-128K,
;;;;       33=SWXEGS-32K, 34=SWXEGS-64K, 35=SWXEGS-128K)
;;;;   - Raw 8K / 16K / 32K / 64K / 128K cartridge ROMs
;;;;   - 32 KiB XEGS system ROM (8K Missile Command + 8K BASIC + 16K XL/XE OS & Self-Test)

(in-package :sys.xegs)

(defconstant +cart-none+   0)
(defconstant +cart-8k+     1)
(defconstant +cart-16k+    2)
(defconstant +cart-xegs+   3) ; non-switchable XEGS bankswitched (32/64/128 KiB)
(defconstant +cart-swxegs+ 4) ; switchable XEGS bankswitched (bit 7 of D500h disables cart)

(declaim (type u8 *cart-kind* *cart-mapper* *cart-bank* *cart-bank-mask*))
(defparameter *cart-kind* +cart-none+)
(defparameter *cart-mapper* 0) ; 0=auto, 1=XEGS non-switchable, 2=XEGS switchable
(defparameter *cart-bank* 0)
(defparameter *cart-bank-mask* 0)

(defun xegs-load-rom-image (buf off len kind)
  "copy LEN bytes from BUF+OFF into +CART-ROM+ and configure XEGS cart mapper KIND"
  (declare (type u32 buf off len) (type u8 kind))
  (let ((n (min len #x20000)))
    (declare (type u32 n))
    (dotimes (i n) (mem-write 8 (+ +cart-rom+ i) (mem-read 8 (+ buf off i))))
    (setq *cart-size* n
          *cart-kind* kind
          *cart-on* (if (= kind +cart-none+) 0 1)
          *cart-bank* 0
          *cart-bank-mask* (let ((nb (ash n -13)))
                             (declare (type u32 nb))
                             (if (> nb 1) (wrap 8 (- nb 1)) 0)))
    ;; Entry vector from fixed top 8 KiB bank (BFFE..BFFFh = last 2 bytes - 4)
    (when (>= n 6)
      (let ((e (logior (mem-read 8 (+ +cart-rom+ (- n 6)))
                       (ash (mem-read 8 (+ +cart-rom+ (- n 5))) 8))))
        (declare (type u16 e))
        (setq *entry-addr* (if (/= e 0) e (if (= kind +cart-8k+) #xA000 #x8000))))))
  0)

(defun xegs-load-bytes (buf len)
  "load Atari .XEX executable, .CAR cartridge, or raw 8K..128K ROM"
  (declare (type u32 buf len))
  (when (< len 4) (return-from xegs-load-bytes 1))
  (setq *cart-size* 0 *cart-kind* +cart-none+ *cart-on* 0 *cart-bank* 0 *entry-addr* #x2000)
  (cond
    ;; Atari DOS .XEX (FF FF ...)
    ((and (= (mem-read 8 buf) #xFF) (= (mem-read 8 (+ buf 1)) #xFF))
     (let ((pos 2) (first-start #x2000) (have-first 0))
       (declare (type u32 pos) (type u16 first-start) (type u8 have-first))
       (loop while (<= (+ pos 4) len) do
         (when (and (= (mem-read 8 (+ buf pos)) #xFF)
                    (= (mem-read 8 (+ buf pos 1)) #xFF))
           (setq pos (+ pos 2)))
         (when (> (+ pos 4) len) (return))
         (let* ((s (logior (mem-read 8 (+ buf pos)) (ash (mem-read 8 (+ buf pos 1)) 8)))
                (e (logior (mem-read 8 (+ buf pos 2)) (ash (mem-read 8 (+ buf pos 3)) 8))))
           (declare (type u16 s e))
           (setq pos (+ pos 4))
           (when (< e s) (return))
           (when (= have-first 0) (setq first-start s have-first 1))
           (let ((cnt (+ (- (the u32 e) (the u32 s)) 1)))
             (declare (type u32 cnt))
             (dotimes (i cnt)
               (when (< pos len)
                 (mem-write 8 (+ +ram+ (wrap 16 (+ s i))) (mem-read 8 (+ buf pos)))
                 (setq pos (+ pos 1)))))))
       (let ((runad (logior (mem-read 8 (+ +ram+ #x02E0))
                            (ash (mem-read 8 (+ +ram+ #x02E1)) 8))))
         (declare (type u16 runad))
         (setq *entry-addr* (if (/= runad 0) runad first-start))))
     0)
    ;; Atari800 .CAR header ("CART" at offset 0..3, 16-byte header)
    ((and (>= len 20)
          (= (mem-read 8 buf) #x43) (= (mem-read 8 (+ buf 1)) #x41)
          (= (mem-read 8 (+ buf 2)) #x52) (= (mem-read 8 (+ buf 3)) #x54))
     (let* ((ctype (logior (ash (mem-read 8 (+ buf 4)) 24)
                           (ash (mem-read 8 (+ buf 5)) 16)
                           (ash (mem-read 8 (+ buf 6)) 8)
                           (mem-read 8 (+ buf 7))))
            (kind (case ctype
                    (1 +cart-8k+)
                    (2 +cart-16k+)
                    ((13 14 15) +cart-xegs+)
                    ((33 34 35) +cart-swxegs+)
                    (t (if (<= (- len 16) #x2000) +cart-8k+
                           (if (<= (- len 16) #x4000) +cart-16k+ +cart-xegs+))))))
       (declare (type u32 ctype) (type u8 kind))
       (xegs-load-rom-image buf 16 (- len 16) kind)))
    ;; Raw ROM image (8K, 16K, 32K, 64K, 128K)
    (t
     (let ((kind (cond
                   ((= *cart-mapper* 1) +cart-xegs+)
                   ((= *cart-mapper* 2) +cart-swxegs+)
                   ((<= len #x2000) +cart-8k+)
                   ((<= len #x4000) +cart-16k+)
                   (t +cart-xegs+))))
       (declare (type u8 kind))
       (xegs-load-rom-image buf 0 len kind)))))

(defun xegs-load (arg)
  (declare (type u32 arg))
  (let ((buf (stage-alloc #x20020)))
    (declare (type u32 buf))
    (arg-file-load (size arg buf 1 #x20020) "run" "Atari XEGS .XEX / .CAR / ROM image"
      (xegs-load-bytes buf size))))

(defun sysrom-load-bytes (buf len)
  "load 32 KiB XEGS system ROM (8K Missile Command + 8K BASIC + 16K OS/Self-Test) or 16 KiB OS ROM"
  (declare (type u32 buf len))
  (when (= len 0) (return-from sysrom-load-bytes 1))
  (dotimes (i #x8000) (mem-write 8 (+ +sys-rom+ i) #xFF))
  (if (<= len #x4000)
      ;; 16 KiB standalone XL/XE OS ROM placed at +sys-rom+ + 4000h
      (dotimes (i len) (mem-write 8 (+ +sys-rom+ #x4000 i) (mem-read 8 (+ buf i))))
      (let ((n (min len #x8000)))
        (declare (type u32 n))
        (dotimes (i n) (mem-write 8 (+ +sys-rom+ i) (mem-read 8 (+ buf i))))))
  (setq *sysrom-size* (min len #x8000))
  0)

(defun sysrom-load (arg)
  (declare (type u32 arg))
  (let ((buf (stage-alloc #x8000)))
    (declare (type u32 buf))
    (arg-file-load (size arg buf 1 #x8000) "rom" "Atari XEGS 32 KiB system ROM"
      (sysrom-load-bytes buf size))))
