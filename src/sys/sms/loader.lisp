;;;; loader.lisp - Sega Master System cartridge ROM loader (.sms / .rom, up to 1 MiB).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sms)

(defun detect-mapper (sz)
  "auto-detect Codemasters ROMs via complementary checksum at 7FE6h/7FE8h [MAME sega8/rom.cpp]; default Sega (0)"
  (declare (type u32 sz))
  (if (>= sz #x8000)
      (let ((csum (logior (mem-read 8 (+ +cart+ #x7FE6)) (ash (mem-read 8 (+ +cart+ #x7FE7)) 8)))
            (comp (logior (mem-read 8 (+ +cart+ #x7FE8)) (ash (mem-read 8 (+ +cart+ #x7FE9)) 8))))
        (declare (type u16 csum comp))
        (if (and (/= csum 0) (= (logand (+ csum comp) #xFFFF) 0)) 1 0))
      0))

(defun cart-load-bytes (buf len)
  "load a Master System ROM from guest staging buffer BUF (LEN bytes) into +cart+"
  (declare (type u32 buf len))
  (when (= len 0) (return-from cart-load-bytes 1))
  (let ((off 0) (sz len))
    (declare (type u32 off sz))
    (when (and (> sz 512) (= (logand sz #x3FF) 512))
      (setq off 512 sz (- sz 512)))
    (when (> sz +cart-max+) (setq sz +cart-max+))
    (dotimes (i sz)
      (mem-write 8 (+ +cart+ i) (mem-read 8 (+ buf off i))))
    (setq *cart-size* sz
          *mapper-kind* (detect-mapper sz))
    (say 1 "sms: loaded cartridge (" (udec *cart-size*) " bytes, mapper " (udec *mapper-kind*) ")")
    0))

(defun cart-load (arg)
  (declare (type u32 arg))
  (let ((buf (stage-alloc (+ +cart-max+ 512))))
    (declare (type u32 buf))
    (arg-file-load (size arg buf 1 (+ +cart-max+ 512)) "run" "Master System ROM image"
      (cart-load-bytes buf size))))
