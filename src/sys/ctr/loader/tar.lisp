;;;; tar.lisp - a bundle, a tar of a game file beside other entries (Azahar's .bcia, .bcci, .bcxi): the game read where it lies in it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Ported from ScarletNX's src/3ds/loader/tar.c [SCARLETNX], which reads a
;;;; bundle as Azahar's TarArchive (common/tar_file.cpp, over microtar) does,
;;;; with the POSIX ustar header: "ustar" at 257 of a header of 512 bytes; the name (100
;;;; bytes) at 0, the size (12 octal digits, NULs and spaces around them) at
;;;; 124, the checksum (8 octal digits: the header's bytes summed, its own field
;;;; as spaces) at 148, the type at 156 ('0' or NUL a regular file), the
;;;; name's prefix (155 bytes) at 345. Each entry's data follows its header,
;;;; rounded up to 512 bytes; two zero blocks end the archive. The game is the
;;;; first entry whose name ends in a game's extension (.cia, .cci, .3ds, .cxi,
;;;; .app, .hbb, without case). Everything is checked: each header against its
;;;; checksum, each entry's data whole in the file, its name ended in its
;;;; field; a name met twice, a GNU base-256 size, more than 50 entries (what
;;;; Azahar's TarArchive reads) and a bundle with no game are refused by name,
;;;; so a malformed bundle is never read loosely.

(in-package :sys.ctr)

(defconstant +tar-entries+ 50)
(defconstant +tar-name+ 256)           ; an entry's name with its prefix (at most 255 bytes) in the names' table

(declaim (type u64 *ld-base* *ld-size*) (type u32 *tar-names*))
(defparameter *ld-base* 0)             ; where the game being read lies in its host file (a bundle's entry), its size
(defparameter *ld-size* 0)
(defparameter *tar-names* 0)           ; the entries' names, +TAR-NAME+ bytes each, staged

(defun tar-octal (h at n)
  "the octal number in the N bytes at AT of the header H, NULs and spaces around its digits -> it, or
   #xFFFFFFFFFFFFFFFF when the field holds another byte, no digit, or a number past 2^40"
  (declare (type u32 h at n))
  (let ((v 0) (digits 0) (bad 0))
    (declare (type u64 v) (type u32 digits bad))
    (dotimes (i n)
      (let ((c (rd8 (+ h at i))))
        (declare (type u32 c))
        (cond ((or (= c 0) (= c 32)) nil)
              ((and (>= c 48) (<= c 55) (< v #x8000000000)) (setq v (+ (* v 8) (- c 48)) digits (+ digits 1)))
              (t (setq bad 1)))))
    (if (or (= bad 1) (= digits 0)) #xFFFFFFFFFFFFFFFF v)))

(defun tar-sum-ok-p (h)
  "T when the header H's checksum field holds the sum of its bytes, the field itself counted as spaces"
  (declare (type u32 h))
  (let ((sum 0))
    (declare (type u64 sum))
    (dotimes (i 512) (setq sum (+ sum (if (and (>= i 148) (< i 156)) 32 (rd8 (+ h i))))))
    (= (tar-octal h 148 8) sum)))

(defun tar-suffix-p (name n)
  "T when the N bytes at NAME end in a game's extension"
  (declare (type u32 name n))
  (and (>= n 4) (= (rd8 (+ name n -4)) 46)
       (let ((a (upcase8 (rd8 (+ name n -3)))) (b (upcase8 (rd8 (+ name n -2)))) (c (upcase8 (rd8 (+ name n -1)))))
         (declare (type u32 a b c))
         (or (and (= a 67) (= b 73) (= c 65))         ; CIA
             (and (= a 67) (= b 67) (= c 73))         ; CCI
             (and (= a 51) (= b 68) (= c 83))         ; 3DS
             (and (= a 67) (= b 88) (= c 73))         ; CXI
             (and (= a 65) (= b 80) (= c 80))         ; APP
             (and (= a 72) (= b 66) (= c 66))))))     ; HBB

(defun bundle-find (fh size)
  "the host file FH (SIZE bytes): when it is a bundle, its game's place in *LD-BASE* and *LD-SIZE* -> FMT-OK; a
   file that is no bundle is the game itself (*LD-BASE* 0) -> FMT-OK; a malformed bundle -> an error (said)"
  (declare (type u32 fh) (type u64 size))
  (setq *ld-base* 0 *ld-size* size)
  (let ((h (stage-alloc 512)) (r fmt-ok))
    (declare (type u32 h) (type s32 r))
    (when (and (/= h 0) (>= size 512) (= (src-read fh 0 h 512) 512) (bytes= (+ h 257) "ustar"))
      (let ((at 0) (entries 0) (names 0) (game 0) (game-at 0) (game-size 0) (done 0))
        (declare (type u64 at game-at game-size) (type u32 entries names game done))
        (when (= *tar-names* 0) (setq *tar-names* (stage-alloc (* +tar-entries+ +tar-name+))))
        (loop while (and (= done 0) (= r fmt-ok)) do
          (if (or (< (- size at) 512) (/= (src-read fh at h 512) 512))
              (progn (say 0 "ctr: the bundle ends inside an entry's header") (setq r fmt-e-format))
              (let ((empty 1))
                (declare (type u32 empty))
                (dotimes (i 512) (unless (= (rd8 (+ h i)) 0) (setq empty 0)))
                (if (= empty 1)
                    (setq done 1)       ; the zero blocks that end it
                    (let ((len (tar-octal h 124 12)) (data (+ at 512)))
                      (declare (type u64 len data))
                      (setq entries (+ entries 1))
                      (cond ((not (tar-sum-ok-p h))
                             (say 0 "ctr: a bundle entry's header checksum is wrong (at " (hex at 1) ")")
                             (setq r fmt-e-format))
                            ((= len #xFFFFFFFFFFFFFFFF)
                             (say 0 "ctr: a bundle entry's size is not one the archive takes (at " (hex at 1) ")")
                             (setq r fmt-e-format))
                            ((> entries +tar-entries+)
                             (say 0 "ctr: the bundle holds more than " (udec +tar-entries+) " entries, which a game's"
                                  " does not")
                             (setq r fmt-e-format))
                            ((> len (- size data))
                             (say 0 "ctr: a bundle entry's data is not whole in the archive (at " (hex at 1) ")")
                             (setq r fmt-e-format))
                            ;; a regular file with a name; a directory, a link or pax metadata is passed by
                            ((and (or (= (rd8 (+ h 156)) 48) (= (rd8 (+ h 156)) 0)) (/= (rd8 h) 0))
                             (let ((n 0) (p 0) (name (+ *tar-names* (* names +tar-name+))))
                               (declare (type u32 n p name))
                               (loop while (and (< n 100) (/= (rd8 (+ h n)) 0)) do (setq n (+ n 1)))
                               (loop while (and (< p 155) (/= (rd8 (+ h 345 p)) 0)) do (setq p (+ p 1)))
                               (if (and (= n 100) (/= (rd8 (+ h 100)) 0))
                                   (progn (say 0 "ctr: a bundle entry's name has no end in its field")
                                          (setq r fmt-e-format))
                                   (let ((k 0))
                                     (declare (type u32 k))
                                     ;; the name: its prefix, a slash, the name
                                     (dotimes (i p) (wr8 (+ name i) (rd8 (+ h 345 i))))
                                     (setq k p)
                                     (when (> p 0) (wr8 (+ name k) 47) (setq k (+ k 1)))
                                     (dotimes (i n) (wr8 (+ name k i) (rd8 (+ h i))))
                                     (setq k (+ k n))
                                     (dotimes (j names)
                                       (let ((o (+ *tar-names* (* j +tar-name+))) (same 1))
                                         (declare (type u32 o same))
                                         (dotimes (i (+ k 1)) (unless (= (rd8 (+ o i)) (if (= i k) 0 (rd8 (+ name i))))
                                                                (setq same 0)))
                                         (when (= same 1)
                                           (say 0 "ctr: the bundle holds two entries named " (text name k))
                                           (setq r fmt-e-format))))
                                     (wr8 (+ name k) 0)
                                     (setq names (+ names 1))
                                     (when (and (= game 0) (tar-suffix-p name k))
                                       (setq game 1 game-at data game-size len)
                                       (say 1 "ctr: the bundle's game is " (text name k) ", " (udec len) " bytes at "
                                            (hex data 1)))))))
                            (t nil))
                      (setq at (+ data (* 512 (ceiling len 512)))))))))
        (cond ((/= r fmt-ok) nil)
              ((= game 0)
               (say 0 "ctr: the bundle holds no game (a .cia, .cci, .3ds, .cxi, .app or .hbb)")
               (setq r fmt-e-unsupported))
              (t (setq *ld-base* game-at *ld-size* game-size)))))
    r))
