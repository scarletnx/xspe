;;;; loader.lisp - Tiger Game.com internal ROM and dual cartridge slot (.tgc/.bin) loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gamecom)

(defun irom-install-stub ()
  "Install minimal HLE reset stub at 1000h when no internal BIOS ROM is supplied:
   reset vector -> 1010h, JMP 2000h (cartridge slot 0 entry)."
  (dotimes (i #x1000) (mem-write 8 (+ +irom+ i) #xFF))
  ;; Big-endian reset vector at 1000h -> 1010h
  (mem-write 8 (+ +irom+ #x00) #x10)
  (mem-write 8 (+ +irom+ #x01) #x10)
  ;; Default IRQ vectors (1002h..100Fh) -> 1014h (IRET)
  (dotimes (k 7)
    (mem-write 8 (+ +irom+ 2 (* k 2)) #x10)
    (mem-write 8 (+ +irom+ 3 (* k 2)) #x14))
  ;; 1010h: JMP 2000h (E0 20 00)
  (mem-write 8 (+ +irom+ #x10) #xE0)
  (mem-write 8 (+ +irom+ #x11) #x20)
  (mem-write 8 (+ +irom+ #x12) #x00)
  ;; 1014h: IRET (F7)
  (mem-write 8 (+ +irom+ #x14) #xF7)
  nil)

(defun irom-load (arg)
  "Load optional 4 KiB Game.com internal ROM from command-line argument ARG."
  (declare (type u32 arg))
  (let ((buf (stage-alloc #x1000)))
    (declare (type u32 buf))
    (arg-file-load (size arg buf 1 #x1000) "gamecom" "internal ROM image"
      (progn
        (dotimes (i #x1000)
          (mem-write 8 (+ +irom+ i) (if (< i size) (mem-read 8 (+ buf i)) #xFF)))
        (setq *irom-loaded* 1)
        (say 1 "gamecom: loaded internal ROM (" (udec size) " bytes)")
        0))))

(defun cart-load-slot (arg base is-slot1)
  (declare (type u32 arg base) (type u8 is-slot1))
  (let ((buf (stage-alloc +cart-max+)))
    (declare (type u32 buf))
    (arg-file-load (size arg buf 1 +cart-max+) "gamecom" "Game.com cartridge ROM (.tgc/.bin)"
      (progn
        (dotimes (i size)
          (mem-write 8 (+ base i) (mem-read 8 (+ buf i))))
        (if (= is-slot1 0)
            (setq *slot0-size* size)
            (setq *slot1-size* size))
        (say 1 "gamecom: loaded slot" (udec is-slot1) " cartridge (" (udec size) " bytes)")
        0))))

(defun cart-load-slot0 (arg) (declare (type u32 arg)) (cart-load-slot arg +slot0+ 0))
(defun cart-load-slot1 (arg) (declare (type u32 arg)) (cart-load-slot arg +slot1+ 1))
