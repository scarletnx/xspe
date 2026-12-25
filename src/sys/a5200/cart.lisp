;;;; cart.lisp - Atari 5200 cartridge loader & mappers (4K/8K, 16K 1-chip/2-chip, 32K, Bounty Bob 40K).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Cartridge space is 4000h..BFFFh (32 KiB) [A5200-HM] [MAME a5200.cpp]:
;;;;   - 4 KiB / 8 KiB: mirrored across 4000h..BFFFh
;;;;   - 16 KiB 1-chip: 4000h..7FFFh mirrored at 8000h..BFFFh
;;;;   - 16 KiB 2-chip: ROM[0000h..1FFFh] at 4000h..5FFFh & 6000h..7FFFh;
;;;;                    ROM[2000h..3FFFh] at 8000h..9FFFh & A000h..BFFFh
;;;;   - 32 KiB standard: linear 4000h..BFFFh
;;;;   - Bounty Bob Strikes Back (40 KiB, [MAME] a800.cpp a5200_bbsb *(unverified)*):
;;;;       4000h..4FFFh: 4 KiB bank0 (0..3, ROM 0000h..3FFFh), switched on 4FF6h..4FF9h
;;;;       5000h..5FFFh: 4 KiB bank1 (0..3, ROM 4000h..7FFFh), switched on 5FF6h..5FF9h
;;;;       6000h..7FFFh: open bus (FFh)
;;;;       8000h..9FFFh: fixed 8 KiB (ROM 8000h..9FFFh), mirrored at A000h..BFFFh

(in-package :sys.a5200)

(defconstant +cart-none+   0)
(defconstant +cart-32k+    1)
(defconstant +cart-16k-1c+ 2)
(defconstant +cart-16k-2c+ 3)
(defconstant +cart-bbsb+   4)

(declaim (type u8 *cart-kind* *cart-mapper* *bbsb-bank0* *bbsb-bank1*))
(defparameter *cart-kind* +cart-none+)
(defparameter *cart-mapper* 0) ; 0=auto, 1=32K, 2=16K-1chip, 3=16K-2chip, 4=BBSB-40K
(defparameter *bbsb-bank0* 0)
(defparameter *bbsb-bank1* 0)

(defun cart-reset ()
  (setq *bbsb-bank0* 0 *bbsb-bank1* 0)
  nil)

(defun cart-detect-16k-2chip ()
  "heuristic: a 16K 2-chip cart puts its title/entry vector at 3FFEh..3FFFh (mapped to BFFEh..BFFFh)
   and often mirrors 2000h..3FFFh; check if reset vector at 3FFEh points into 4000h..BFFFh"
  (let* ((v-lo (mem-read 8 (+ +cart-rom+ #x3FFE)))
         (v-hi (mem-read 8 (+ +cart-rom+ #x3FFF)))
         (vec (logior v-lo (ash v-hi 8))))
    (declare (type u8 v-lo v-hi) (type u16 vec))
    ;; If vector falls in 4000h..7FFFh and 6000h..7FFFh doesn't look distinct, prefer 1-chip;
    ;; default auto for 16K is 1-chip unless --mapper 3 selects 2-chip
    (if (and (>= vec #x8000) (< vec #xA000)) +cart-16k-2c+ +cart-16k-1c+)))

(defun cart-peek (a)
  "read byte from Atari 5200 cartridge window 4000h..BFFFh with no bankswitch side effects"
  (declare (type u32 a))
  (let ((off (logand (- a #x4000) #x7FFF)))
    (declare (type u32 off))
    (cond
      ((= *cart-kind* +cart-none+) #xFF)
      ((= *cart-kind* +cart-32k+)
       (if (> *cart-size* 0)
           (mem-read 8 (+ +cart-rom+ (mod off *cart-size*)))
           #xFF))
      ((= *cart-kind* +cart-16k-1c+)
       (mem-read 8 (+ +cart-rom+ (logand off #x3FFF))))
      ((= *cart-kind* +cart-16k-2c+)
       (if (< off #x4000)
           (mem-read 8 (+ +cart-rom+ (logand off #x1FFF)))
           (mem-read 8 (+ +cart-rom+ #x2000 (logand off #x1FFF)))))
      ((= *cart-kind* +cart-bbsb+)
       (cond
         ((< off #x1000) (mem-read 8 (+ +cart-rom+ (ash *bbsb-bank0* 12) (logand off #x0FFF))))
         ((< off #x2000) (mem-read 8 (+ +cart-rom+ #x4000 (ash *bbsb-bank1* 12) (logand off #x0FFF))))
         ((< off #x4000) #xFF)
         (t              (mem-read 8 (+ +cart-rom+ #x8000 (logand off #x1FFF))))))
      (t #xFF))))

(defun cart-snoop-bbsb (a)
  "check Bounty Bob Strikes Back bankswitch hotspots 4FF6h..4FF9h and 5FF6h..5FF9h"
  (declare (type u32 a))
  (when (= *cart-kind* +cart-bbsb+)
    (cond ((and (>= a #x4FF6) (<= a #x4FF9)) (setq *bbsb-bank0* (wrap 8 (- a #x4FF6))))
          ((and (>= a #x5FF6) (<= a #x5FF9)) (setq *bbsb-bank1* (wrap 8 (- a #x5FF6))))))
  nil)

(defun cart-read (a)
  (declare (type u32 a))
  (cart-snoop-bbsb a)
  (cart-peek a))

(defun cart-write (a v)
  (declare (type u32 a) (type u8 v) (ignore v))
  (cart-snoop-bbsb a)
  nil)

(defun cart-load-bytes (buf len)
  "load Atari 5200 cartridge image (4K/8K/16K/32K/40K) from BUF"
  (declare (type u32 buf len))
  (when (or (= len 0) (> len #xA000)) (return-from cart-load-bytes 1))
  (dotimes (i len) (mem-write 8 (+ +cart-rom+ i) (mem-read 8 (+ buf i))))
  (setq *cart-size* len *bbsb-bank0* 0 *bbsb-bank1* 0)
  (setq *cart-kind*
        (cond
          ((= *cart-mapper* 1) +cart-32k+)
          ((= *cart-mapper* 2) +cart-16k-1c+)
          ((= *cart-mapper* 3) +cart-16k-2c+)
          ((= *cart-mapper* 4) +cart-bbsb+)
          ((= len #xA000) +cart-bbsb+)
          ((= len #x4000) (cart-detect-16k-2chip))
          (t +cart-32k+)))
  0)

(defun cart-load (arg)
  (declare (type u32 arg))
  (let ((buf (stage-alloc #xA000)))
    (declare (type u32 buf))
    (arg-file-load (size arg buf 1 #xA000) "cart" "Atari 5200 cartridge ROM"
      (cart-load-bytes buf size))))

(defun bios-load-bytes (buf len)
  (declare (type u32 buf len))
  (when (= len 0) (return-from bios-load-bytes 1))
  (let ((n (min len #x0800)))
    (declare (type u32 n))
    (dotimes (i n) (mem-write 8 (+ +bios-rom+ i) (mem-read 8 (+ buf i))))
    (setq *bios-size* n))
  0)

(defun bios-load (arg)
  (declare (type u32 arg))
  (arg-file-load (size arg +bios-rom+ 1 #x0800) "bios" "Atari 5200 2 KiB BIOS ROM"
    (setq *bios-size* size)
    0))
