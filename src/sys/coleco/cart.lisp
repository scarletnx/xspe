;;;; cart.lisp - ColecoVision standard (<=32 KiB) & MegaCart (<=1 MiB) ROM and BIOS loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.coleco)

(defun cart-parse-entry ()
  "configure standard vs MegaCart banking and read 55h AAh / AAh 55h START_GAME vector at 800Ah"
  (if (> *cart-size* #x8000)
      (let* ((banks (wrap 8 (max 2 (min 64 (ash (+ *cart-size* #x3FFF) -14)))))
             (fixed (ash (the u32 (- banks 1)) 14)))
        (declare (type u8 banks) (type u32 fixed))
        (setq *mega-mode* 1
              *mega-banks* banks
              *mega-bank* 0
              *mega-bank-off* 0
              *mega-fixed-off* fixed))
      (setq *mega-mode* 0
            *mega-banks* 0
            *mega-bank* 0
            *mega-bank-off* 0
            *mega-fixed-off* 0))
  (let* ((hdr (+ +cart+ *mega-fixed-off*))
         (b0 (mem-read 8 hdr))
         (b1 (mem-read 8 (+ hdr 1))))
    (declare (type u32 hdr) (type u8 b0 b1))
    (if (and (>= *cart-size* 12)
             (or (and (= b0 #x55) (= b1 #xAA))
                 (and (= b0 #xAA) (= b1 #x55))))
        (let ((ent (logior (mem-read 8 (+ hdr #x0A))
                           (ash (mem-read 8 (+ hdr #x0B)) 8))))
          (declare (type u16 ent))
          (setq *cart-entry* (if (>= ent #x8000) ent #x8000)))
        (setq *cart-entry* #x8000)))
  nil)

(defun cart-load-bytes (src len)
  "load a standard (1..32 KiB) or MegaCart (up to 1 MiB) cartridge image from staging address SRC"
  (declare (type u32 src len))
  (when (or (= len 0) (> len #x100000))
    (return-from cart-load-bytes 1))
  (let ((pad (if (> len #x8000) (ash (ash (+ len #x3FFF) -14) 14) #x8000)))
    (declare (type u32 pad))
    (dotimes (i pad) (mem-write 8 (+ +cart+ i) #xFF)))
  (dotimes (i len) (mem-write 8 (+ +cart+ i) (mem-read 8 (+ src i))))
  (setq *cart-size* len)
  (cart-parse-entry)
  0)

(defun cart-load (arg)
  "load ColecoVision cartridge ROM (.col, .rom, up to 1 MiB) from command-line argument ARG -> 0 or error"
  (declare (type u32 arg))
  (arg-file-load (size arg +cart+ 1 #x100000) "run" "ColecoVision cartridge ROM"
    (setq *cart-size* size)
    (cart-parse-entry)
    0))

(defun bios-load (arg)
  "load optional 8 KiB ColecoVision BIOS ROM from command-line argument ARG -> 0 or error"
  (declare (type u32 arg))
  (arg-file-load (size arg +bios+ #x2000 #x2000) "run" "ColecoVision BIOS ROM"
    (setq *bios-size* size)
    0))
