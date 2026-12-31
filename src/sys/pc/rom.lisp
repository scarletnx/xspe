;;;; rom.lisp - a board's firmware files (--roms DIR), put at their places in the last MiB as its row says.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The image is 1 MiB, the addresses 00000h-FFFFFh of the ROM's own decode, FFh where no file is. A processor of 24
;;;; or 32 address bits sees it again below 16 MiB or 4 GiB, where it starts ([IBMAT] *(unverified)*).
;;;; The modes are those of 86Box's bios_load (src/mem/rom.c, [86BOX]).

(in-package :sys.pc)

(defconstant +rom-image+ #x100000)
(declaim (type u32 *opt-roms* *opt-version* *rom-ea* *rom-low*))
(defparameter *opt-roms* #xFFFFFFFF)
(defparameter *opt-version* #xFFFFFFFF)
(defparameter *rom-ea* 0)
(defparameter *rom-low* #x100000)       ; the lowest address a firmware file has

;; STRING's characters to EA on: a macro, the static subset has no strings
(defmacro put-chars (ea string)
  (let ((a (gensym "EA")))
    `(let ((,a ,ea))
       (declare (type u32 ,a))
       ,@(loop for c across string for k from 0 collect `(mem-write 8 (+ ,a ,k) ,(char-code c))))))

(defun roms-file-open (s last)
  "firmware file S (a string of *PC-STR*, below --roms's machines/), or -1 with its name said; LAST, when not 0,
   stands for the name's last character"
  (declare (type u32 s last))
  (when (= *opt-roms* #xFFFFFFFF) (return-from roms-file-open -1))
  (let* ((p (stage-alloc 4096)) (n (host-arg *opt-roms* p 3000)) (k 0)
         (o (aref *pc-str* (* 2 s))) (l (str-len s)))
    (declare (type u32 p k o l) (type (signed-byte 32) n))
    (when (<= n 0) (return-from roms-file-open -1))
    (setq k (wrap 32 n))
    (put-chars (+ p k) "/machines/")
    (setq k (+ k 10))
    (dotimes (i l) (mem-write 8 (+ p k i) (aref *pc-text* (+ o i))))
    (setq k (+ k l))
    (unless (= last 0) (mem-write 8 (+ p k -1) last))
    (mem-write 8 (+ p k) 0)
    (let ((h (host-file-open p k)))
      (declare (type (signed-byte 32) h))
      (when (< h 0) (say 0 "pc: firmware file " (text p k) " cannot be opened"))
      h)))

(defun rom-lane (s addr size at step lane)
  "the bytes of file S from offset AT to ADDR + LANE, ADDR + LANE + STEP .. below ADDR + SIZE; 1, or 0 with no file"
  (declare (type u32 s addr size at step lane))
  (let ((h (roms-file-open s 0)))
    (declare (type (signed-byte 32) h))
    (when (< h 0) (return-from rom-lane 0))
    (let* ((n (floor size step)) (ea (stage-alloc n)) (all (host-file-size h)))
      (declare (type u32 n ea) (type (signed-byte 64) all))
      (dotimes (k n) (mem-write 8 (+ ea k) #xFF))
      (when (> all (sext 64 at))
        (host-file-read h at ea (wrap 32 (min n (- all (sext 64 at))))))
      (host-file-close h)
      (dotimes (k n)
        (let ((a (+ addr lane (* k step))))
          (declare (type u32 a))
          (when (< a +rom-image+) (mem-write 8 (+ *rom-ea* a) (mem-read 8 (+ ea k)))))))
    1))

(defun rom-swap-64k (addr size)
  "each pair of 64 KiB blocks from ADDR changes places (a file with its address line 16 inverted)"
  (declare (type u32 addr size))
  (dotimes (b (floor size #x20000))
    (dotimes (k #x10000)
      (let* ((x (+ *rom-ea* addr (* b #x20000) k)) (y (+ x #x10000)) (v (mem-read 8 x)))
        (declare (type u32 x y) (type u8 v))
        (mem-write 8 x (mem-read 8 y))
        (mem-write 8 y v))))
  nil)

;; An Intel flash update file (.BIO, .BI1 ..): the text it starts with, then at 20h records of 16-byte units: the whole
;; image's size, a type, a date, this part's place and size with a word whose high byte is 0 when another part
;; follows, the next part's file name, a version; the bytes after them. [86BOX] src/mem/rom.c, bios_load_intel_file.
(defun text-units (ea at more)
  "the 16-byte units the string at EA + AT takes, with MORE bytes before it, in bytes"
  (declare (type u32 ea at more))
  (let ((n 0))
    (declare (type u32 n))
    (loop (when (or (= (mem-read 8 (+ ea at n)) 0) (>= n 255)) (return)) (setq n (+ n 1)))
    (+ (logand (+ n more 1) #xFFFFFFF0) 16)))

(defun rom-load-intel (s size invert)
  "every part of the flash update whose first file is S; 1, or 0"
  (declare (type u32 s size invert))
  (let ((last 0) (whole 0) (ea (stage-alloc #x40000)))
    (declare (type u32 last whole ea))
    (dotimes (part 16)
      (let ((h (roms-file-open s last)))
        (declare (type (signed-byte 32) h))
        (when (< h 0) (return-from rom-load-intel 0))
        (let* ((all (wrap 32 (min (host-file-size h) #x40000))) (at #x20) (more 0) (pos 0) (len 0) (to 0))
          (declare (type u32 all at more pos len to))
          (host-file-read h 0 ea all)
          (host-file-close h)
          (when (= part 0)
            (setq whole (logand (+ (mem-read 32 (+ ea #x21) :le) #xFFFF) #xFFFF0000))
            (when (or (= whole 0) (> whole size))
              (say 0 "pc: the flash update is for " (udec whole) " bytes of ROM, the board has " (udec size))
              (return-from rom-load-intel 0)))
          (setq at (+ at (text-units ea (+ at 8) 8)))
          (setq at (+ at (text-units ea at 0)))
          (setq pos (mem-read 32 (+ ea at) :le) len (mem-read 32 (+ ea at 4) :le)
                more (if (= (mem-read 8 (+ ea at 9)) 0) 1 0)
                at (+ at 16))
          (when (= more 1)
            (let ((n 0))
              (declare (type u32 n))
              (loop (when (or (= (mem-read 8 (+ ea at n)) 0) (>= n 255)) (return)) (setq n (+ n 1)))
              (setq last (mem-read 8 (+ ea at (max n 1) -1)))))
          (setq at (+ at (text-units ea at 0)))
          (setq at (+ at (text-units ea at 0)))
          (setq to (logxor (wrap 32 (+ (- #x100000 whole) pos)) (if (= invert 1) #x10000 0)))
          (dotimes (k (min len (- all (min at all))))
            (when (< (+ to k) +rom-image+) (mem-write 8 (+ *rom-ea* to k) (mem-read 8 (+ ea at k)))))
          (setq *rom-low* (min *rom-low* (- #x100000 whole)))
          (when (= more 0) (return-from rom-load-intel 1)))))
    0))

(defun rom-load-form (e)
  "load entry E of *PC-ROM*; 1, or 0 when a file is not there"
  (declare (type u32 e))
  (let* ((b (* 9 e)) (mode (aref *pc-rom* b)) (addr (aref *pc-rom* (+ b 1))) (want (aref *pc-rom* (+ b 2)))
         (at (aref *pc-rom* (+ b 3))) (files (aref *pc-rom* (+ b 4))) (size (min want (- +rom-image+ addr))) (ok 1))
    (declare (type u32 b mode addr want at files size ok))
    (when (or (= mode 8) (= mode 9))
      (return-from rom-load-form
        (let ((r (rom-load-intel (aref *pc-rom* (+ b 5)) want (if (= mode 9) 1 0))))
          (declare (type u32 r))
          (when (and (= r 1) (> files 1))
            ;; the boot block in a file of its own, the last 16 KiB or what it has
            (setq r (rom-lane (aref *pc-rom* (+ b 6)) (- #x100000 #x4000) #x4000 0 1 0)))
          r)))
    (setq *rom-low* (min *rom-low* addr))
    (dotimes (i files)
      (setq ok (logand ok (rom-lane (aref *pc-rom* (+ b 5 i)) addr size at files i))))
    (when (= mode 3) (rom-swap-64k addr size))
    (when (and (or (= mode 1) (= mode 5)) (>= want #x10000) (< size want))
      ;; the same file again and again below it, to WANT bytes in all
      (dotimes (i (- (floor want size) 1))
        (dotimes (k size)
          (mem-write 8 (+ *rom-ea* (- #x100000 want) (* i size) k) (mem-read 8 (+ *rom-ea* addr k)))))
      (setq *rom-low* (min *rom-low* (- #x100000 want))))
    ok))

(defun rom-version ()
  "the entry of *PC-VER* the user asked for (--bios-version), the row's first without it, or -1"
  (let ((v0 (pc-row-field :ver)) (n (pc-row-field :vers)))
    (declare (type u32 v0 n))
    (when (= *opt-version* #xFFFFFFFF) (return-from rom-version (sext 32 v0)))
    (let* ((p (stage-alloc 256)) (l (host-arg *opt-version* p 256)))
      (declare (type u32 p) (type (signed-byte 32) l))
      (dotimes (k n)
        (when (str-is (aref *pc-ver* (* 4 (+ v0 k))) p (wrap 32 (max l 0))) (return-from rom-version (sext 32 (+ v0 k)))))
      (say 0 "pc: --bios-version " (text p (max l 0)) ": this PC has no such firmware")
      (dotimes (k n)
        (host-write-string "  ") (str-put (aref *pc-ver* (* 4 (+ v0 k)))) (host-write-string "  ")
        (str-put (aref *pc-ver* (+ (* 4 (+ v0 k)) 1))) (host-newline))
      -1)))

(defun rom-load ()
  "the board's firmware into a fresh image; 1, or 0 when a file or the version is not there"
  (let ((v (rom-version)) (ok 1))
    (declare (type (signed-byte 32) v) (type u32 ok))
    (when (< v 0) (return-from rom-load 0))
    (setq *rom-ea* (stage-alloc +rom-image+) *rom-low* #x100000)
    (dotimes (k +rom-image+) (mem-write 8 (+ *rom-ea* k) #xFF))
    (let ((r0 (aref *pc-ver* (+ (* 4 v) 2))) (n (aref *pc-ver* (+ (* 4 v) 3))))
      (declare (type u32 r0 n))
      (dotimes (k n) (setq ok (logand ok (rom-load-form (+ r0 k))))))
    (when (pc-has :flash) (board-flash-attach))
    ok))
