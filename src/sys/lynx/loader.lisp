;;;; loader.lisp - Atari Lynx .lnx / .lyx / .o loader and optional 512 B boot ROM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Formats supported [MAME src/mame/atari/lynx.cpp]:
;;;;   - .lnx: 64-byte header starting with "LYNX", bank0/bank1 page sizes (u16 LE at +4/+6), rotation (+58)
;;;;   - .o (BLL / homebrew): 10-byte header (80h 08h, load addr u16 BE, len u16 BE, "BS93") -> RAM load
;;;;   - .lyx / raw: headerless bank0 image (page size inferred as size / 256)

(in-package :sys.lynx)

(defun bios-install-stub ()
  "Install minimal HLE 512 B Boot ROM stub at FE00h-FFFFh when --bios is omitted.
   Switches MAPCTL to #x0C (RAM vectors/ROM) and jumps to *BLL-ENTRY* (or $0200)."
  (dotimes (i #x200) (mem-write 8 (+ +bootrom+ i) #xEA))
  ;; FE00h: SEI (78), LDA #$0C (A9 0C), STA $FFF9 (8D F9 FF), JMP *bll-entry* (4C lo hi)
  (mem-write 8 (+ +bootrom+ #x00) #x78)
  (mem-write 8 (+ +bootrom+ #x01) #xA9)
  (mem-write 8 (+ +bootrom+ #x02) #x0C)
  (mem-write 8 (+ +bootrom+ #x03) #x8D)
  (mem-write 8 (+ +bootrom+ #x04) #xF9)
  (mem-write 8 (+ +bootrom+ #x05) #xFF)
  (mem-write 8 (+ +bootrom+ #x06) #x4C)
  (mem-write 8 (+ +bootrom+ #x07) (wrap 8 *bll-entry*))
  (mem-write 8 (+ +bootrom+ #x08) (wrap 8 (ash *bll-entry* -8)))
  ;; FE10h: RTI (40)
  (mem-write 8 (+ +bootrom+ #x10) #x40)
  ;; Vectors: NMI=FE10h, RESET=FE00h, IRQ=FE10h
  (mem-write 8 (+ +bootrom+ #x1FA) #x10) (mem-write 8 (+ +bootrom+ #x1FB) #xFE)
  (mem-write 8 (+ +bootrom+ #x1FC) #x00) (mem-write 8 (+ +bootrom+ #x1FD) #xFE)
  (mem-write 8 (+ +bootrom+ #x1FE) #x10) (mem-write 8 (+ +bootrom+ #x1FF) #xFE)
  nil)

(defun bios-load (arg)
  "Load optional 512-byte Atari Lynx Boot ROM (FE00h-FFFFh)."
  (declare (type u32 arg))
  (let ((buf (stage-alloc #x200)))
    (declare (type u32 buf))
    (arg-file-load (size arg buf #x200 #x200) "lynx" "Atari Lynx 512 B Boot ROM"
      (progn
        (dotimes (i #x200)
          (mem-write 8 (+ +bootrom+ i) (mem-read 8 (+ buf i))))
        (setq *bootrom-loaded* 1)
        (say 1 "lynx: loaded 512 B boot ROM")
        0))))

(defun cart-load-bytes (buf len)
  "Parse and load .lnx, .o (BLL), or raw .lyx image from staging buffer BUF (LEN bytes)."
  (declare (type u32 buf len))
  (when (< len 10) (return-from cart-load-bytes 1))
  (setq *bll-loaded* 0 *cart0-size* 0 *cart1-size* 0 *cart-rot* 0 *bll-entry* #x0200)
  (let ((b0 (mem-read 8 buf))
        (b1 (mem-read 8 (+ buf 1)))
        (b2 (mem-read 8 (+ buf 2)))
        (b3 (mem-read 8 (+ buf 3))))
    (declare (type u8 b0 b1 b2 b3))
    (cond
      ;; .lnx: 64-byte header starting with "LYNX" (4C 59 4E 58)
      ((and (>= len 64) (= b0 #x4C) (= b1 #x59) (= b2 #x4E) (= b3 #x58))
       (let* ((p0 (logior (mem-read 8 (+ buf 4)) (ash (mem-read 8 (+ buf 5)) 8)))
              (p1 (logior (mem-read 8 (+ buf 6)) (ash (mem-read 8 (+ buf 7)) 8)))
              (rot (mem-read 8 (+ buf 58)))
              (data-len (- len 64))
              (sz0 (min +cart-max+ (if (> p0 0) (min data-len (* p0 256)) data-len)))
              (rem (- data-len sz0))
              (sz1 (min +cart-max+ (if (> p1 0) (min rem (* p1 256)) 0))))
         (declare (type u16 p0 p1) (type u8 rot) (type u32 data-len sz0 rem sz1))
         (dotimes (i sz0) (mem-write 8 (+ +cart0+ i) (mem-read 8 (+ buf 64 i))))
         (dotimes (i sz1) (mem-write 8 (+ +cart1+ i) (mem-read 8 (+ buf 64 sz0 i))))
         (setq *cart0-page* (if (> p0 0) p0 (max 1 (floor sz0 256)))
               *cart1-page* p1
               *cart0-size* sz0
               *cart1-size* sz1
               *cart-rot* rot)
         (say 1 "lynx: loaded .lnx (" (udec sz0) " B bank0, page=" (udec *cart0-page*)
              ", " (udec sz1) " B bank1, rot=" (udec rot) ")"))
       0)
      ;; .o (BLL homebrew): 80h 08h load_hi load_lo len_hi len_lo "BS93"
      ((and (= b0 #x80) (= b1 #x08)
            (= (mem-read 8 (+ buf 6)) #x42) (= (mem-read 8 (+ buf 7)) #x53))
       (let* ((load-addr (logior (ash b2 8) b3))
              (body-len (min (- len 10) (- #x10000 load-addr))))
         (declare (type u16 load-addr) (type u32 body-len))
         (dotimes (i body-len)
           (mem-write 8 (+ +ram+ (wrap 16 (+ load-addr i))) (mem-read 8 (+ buf 10 i))))
         (setq *bll-loaded* 1 *bll-entry* load-addr)
         (say 1 "lynx: loaded .o BLL executable (" (udec body-len) " B at $" (hex load-addr 4) ")"))
       0)
      ;; Raw headerless .lyx ROM
      (t
       (let ((sz (min len +cart-max+)))
         (declare (type u32 sz))
         (dotimes (i sz) (mem-write 8 (+ +cart0+ i) (mem-read 8 (+ buf i))))
         (setq *cart0-size* sz
               *cart0-page* (max 1 (floor sz 256)))
         (say 1 "lynx: loaded .lyx raw ROM (" (udec sz) " B, page=" (udec *cart0-page*) ")"))
       0))))

(defun cart-load (arg)
  (declare (type u32 arg))
  (let ((buf (stage-alloc (+ +cart-max+ 64))))
    (declare (type u32 buf))
    (arg-file-load (size arg buf 10 (+ +cart-max+ 64)) "lynx" "Atari Lynx image (.lnx/.lyx/.o)"
      (cart-load-bytes buf size))))
