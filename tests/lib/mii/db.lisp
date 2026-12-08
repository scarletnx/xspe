;;;; db.lisp - the Mii (src/lib/mii/db.lisp): the database's first Mii in the 3DS's form, field by field.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluated (lib_mii) and lowered to C (lower_lib_mii); both print the same. After ScarletNX's
;;;; tests/3ds_mii_selector.c [SCARLETNX]: Baguette as the 3DS's Mii selector gives her, held to 3dbrew's "Mii"
;;;; table read here on its own (each field's word, its first bit, its bits), not to the form's own table: version
;;;; 3, made on a 3DS, a Mii ID not special, not temporary, not a DSi's, her name, her fields with the Switch's
;;;; colours taken down to the 3DS's (crimson hair red, red eyes brown), and the CRC-16 computed bit by bit. Then
;;;; the last Mii of the database, in the 3DS's colours already, keeps its fields as they are and is no favourite.
(in-package :lib.mii)

(declaim (type u32 *mt-fails*))
(defparameter *mt-fails* 0)

(defun mt-word (at size)
  "the little-endian word of SIZE bytes at AT of *MII-CTR*"
  (declare (type u32 at size))
  (let ((w 0))
    (declare (type u32 w))
    (dotimes (i size) (setq w (logior w (ash (aref *mii-ctr* (+ at i)) (* 8 i)))))
    w))

(defun mt-field (at size first bits want)
  "the field of BITS bits from bit FIRST of the word at AT (SIZE bytes) is WANT, else said"
  (declare (type u32 at size first bits want))
  (let ((got (logand (ash (mt-word at size) (- first)) (- (ash 1 bits) 1))))
    (declare (type u32 got))
    (unless (= got want)
      (setq *mt-fails* (+ *mt-fails* 1))
      (host-write-string "the field at ") (host-write-hex at 2) (host-write-string " bit ") (host-write-udec first)
      (host-write-string " is ") (host-write-udec got) (host-write-string ", not ") (host-write-udec want)
      (host-newline))
    nil))

(defun mt-check (what ok)
  (declare (type u32 ok))
  (host-write-string what)
  (if (= ok 1)
      (host-write-string ": ok")
      (progn (setq *mt-fails* (+ *mt-fails* 1)) (host-write-string ": WRONG")))
  (host-newline))

(defun mt-crc-bits (n)
  "CRC-16/XMODEM of the first N bytes of *MII-CTR*, a bit at a time from each byte's top"
  (declare (type u32 n))
  (let ((crc 0))
    (declare (type u32 crc))
    (dotimes (i (* 8 n))
      (let ((bit (logand (ash (aref *mii-ctr* (ash i -3)) (- (- 7 (logand i 7)))) 1)) (top (logand (ash crc -15) 1)))
        (declare (type u32 bit top))
        (setq crc (logxor (logand (ash crc 1) #xFFFF) (if (/= (logxor top bit) 0) #x1021 0)))))
    crc))

(defmacro mt-name (var text)
  "VAR 0 unless the name's ten UTF-16 units at 1Ah are TEXT's ASCII, then zeros"
  `(progn
     ,@(loop for i below 20
             collect `(unless (= (aref *mii-ctr* ,(+ #x1A i))
                                 ,(if (and (evenp i) (< (ash i -1) (length text))) (char-code (char text (ash i -1))) 0))
                        (setq ,var 0)))))

;; 3dbrew's table: each field's word (its offset and bytes), its first bit and bits, Baguette's value
(defmacro mt-baguette ()
  `(progn
     ,@(mapcar (lambda (w) `(mt-field ,@w))
               '((#x18 2 0 1 1) (#x18 2 1 4 0) (#x18 2 5 5 0) (#x18 2 10 4 0) (#x18 2 14 1 1)
                 (#x2e 1 0 8 50) (#x2f 1 0 8 64) (#x30 1 0 1 0) (#x30 1 1 4 0) (#x30 1 5 3 0)
                 (#x31 1 0 4 0) (#x31 1 4 4 0) (#x32 1 0 8 112) (#x33 1 0 3 2) (#x33 1 3 1 0)
                 (#x34 4 0 6 28) (#x34 4 6 3 2) (#x34 4 9 4 4) (#x34 4 13 3 3) (#x34 4 16 5 4)
                 (#x34 4 21 4 2) (#x34 4 25 5 12) (#x38 4 0 5 1) (#x38 4 5 3 2) (#x38 4 8 4 4)
                 (#x38 4 12 3 3) (#x38 4 16 5 6) (#x38 4 21 4 2) (#x38 4 25 5 10) (#x3c 2 0 5 1)
                 (#x3c 2 5 4 4) (#x3c 2 9 5 9) (#x3e 2 0 6 22) (#x3e 2 6 3 2) (#x3e 2 9 4 4)
                 (#x3e 2 13 3 3) (#x40 2 0 5 13) (#x40 2 5 3 0) (#x42 2 0 3 0) (#x42 2 3 3 2)
                 (#x42 2 6 4 4) (#x42 2 10 5 10) (#x44 2 0 4 0) (#x44 2 4 3 0) (#x44 2 7 4 4)
                 (#x44 2 11 5 10) (#x46 2 0 1 0) (#x46 2 1 4 4) (#x46 2 5 5 2) (#x46 2 10 5 20)))))

(define-entry main "main" ()
  (mii-ctr-build 0)
  (let ((id (logior (ash (aref *mii-ctr* 12) 24) (ash (aref *mii-ctr* 13) 16) (ash (aref *mii-ctr* 14) 8)
                    (aref *mii-ctr* 15)))
        (name 1))
    (declare (type u32 id name))
    (mt-check "Baguette: version 3, made on a 3DS"
              (if (and (= (aref *mii-ctr* 0) 3) (= (logand (ash (aref *mii-ctr* 3) -4) 7) 3)) 1 0))
    (mt-check "her Mii ID: not special, not temporary, not a DSi's"
              (if (and (logbitp 31 id) (logbitp 28 id) (= (logand (ash id -29) 3) 0)) 1 0))
    (mt-name name "Baguette")
    (mt-check "her name, in UTF-16" name))
  (mt-baguette)
  (mt-check "her CRC-16, bit by bit" (if (= (mii-ctr-crc) (mt-crc-bits (+ mii-ctr-size 2))) 1 0))
  (host-write-string "her CRC-16: ") (host-write-hex (mii-ctr-crc) 4) (host-newline)
  (mii-ctr-build 10)
  ;; Riley: hair colour 5 and flipped (33h), eye style 50 and colour 2 (34h), no favourite, Mii ID ten after
  ;; Baguette's
  (mt-field #x33 1 0 3 5)
  (mt-field #x33 1 3 1 1)
  (mt-field #x34 4 0 6 50)
  (mt-field #x34 4 6 3 2)
  (mt-field #x18 2 14 1 0)
  (mt-check "Riley: her Mii ID ten after Baguette's" (if (= (aref *mii-ctr* 15) #x8A) 1 0))
  (if (= *mt-fails* 0)
      (host-write-string "all ok")
      (progn (host-write-udec *mt-fails*) (host-write-string " WRONG")))
  (host-newline))
