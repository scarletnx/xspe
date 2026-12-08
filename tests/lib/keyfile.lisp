;;;; keyfile.lisp - lib's keys-file reader (src/lib/keyfile.lisp): a key found by its name in a keys file's text.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluated (lib_keyfile) and lowered to C (lower_lib_keyfile); both print the same. The text is made up, in
;;;; the forms the Switch's prod.keys and the 3DS's aes_keys.txt take: a comment and a section, names with spaces,
;;;; a tab, or none around =, a CR at a line's end, a name in other case, a name given twice, a name that starts
;;;; another, a value one digit short, a 32-byte key. Each line: what was asked, the result (1 found, 0 none, -1
;;;; not that many hex digits), the key's first and last bytes, then ok or WRONG. A name given again with another
;;;; value is said before its line, once (common0, asked twice), with its lines and never a value; the same
;;;; value again, in other case, says nothing (slot0x25KeyX). Staging a file (KEYFILE-STAGE, and its path in that
;;;; line) is held by its callers' tests: ctr_load_nokeys, ctr_load_emptykeys, ctr_load_twicekeys and
;;;; ctr_load_samekeys, horizon_dump, nx_soc.
(in-package :lib)

(declaim (type u32 *kf-fails*))
(defparameter *kf-fails* 0)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun kf-text ()
    "the keys file's text, its lines joined with LF (one with a CR before it)"
    (let ((nl (string (code-char 10))) (cr (string (code-char 13))) (tab (string (code-char 9))))
      (concatenate 'string
                   "# made up for the test" nl
                   ":AES" nl
                   "generatorConstant=00112233445566778899AABBCCDDEEFF" nl
                   "  header_key = 000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f" nl
                   "slot0x2CKeyX" tab "=" tab "F0E0D0C0B0A090807060504030201000" cr nl
                   "common0=11111111111111111111111111111111" nl
                   "common0=22222222222222222222222222222222" nl
                   "short=0102030405060708090a0b0c0d0e0f1" nl
                   "secureInfoExp=010001" nl
                   "slot0x25KeyX=aabbccddeeff00112233445566778899" nl
                   "SLOT0X25KEYX = AABBCCDDEEFF00112233445566778899" nl
                   "slot0x18KeyX=33333333333333333333333333333333" nl
                   "slot0x18KeyX=44444444444444444444444444444444" nl
                   "slot0x18KeyX=33333333333333333333333333333333" nl
                   "slot0x18KeyX=55555555555555555555555555555555" nl
                   "slot0x1BKeyX=66666666666666666666666666666666" nl
                   "slot0x1BKeyX=77777777777777777777777777777777" nl
                   "slot0x1BKeyX=88888888888888888888888888888888" nl
                   "slot0x1BKeyX=99999999999999999999999999999999" nl))))

(defmacro kf-put-text (ea) `(put-literal ,ea ,(kf-text)))
(defmacro kf-text-len () (length (kf-text)))

(defun kf-check (what r out n first last want-r want-first want-last)
  (declare (type u32 out n first last want-first want-last) (type (signed-byte 32) r want-r))
  (host-write-string what) (host-write-string ": ") (host-write-dec r)
  (when (= r 1)
    (host-write-string " ") (host-write-hex (mem-read 8 out) 2)
    (host-write-string " .. ") (host-write-hex (mem-read 8 (+ out (- n 1))) 2))
  (if (and (= r want-r) (or (/= r 1) (and (= first want-first) (= last want-last))))
      (host-write-string " ok")
      (progn (setq *kf-fails* (+ *kf-fails* 1)) (host-write-string " WRONG")))
  (host-newline))

(defmacro kf-find (what name n want-r want-first want-last)
  `(let ((r (keyfile-find-name text len ,name out ,n)))
     (declare (type (signed-byte 32) r))
     (kf-check ,what r out ,n (mem-read 8 out) (mem-read 8 (+ out ,(- n 1))) ,want-r ,want-first ,want-last)
     (dotimes (i 32) (mem-write 8 (+ out i) 0))))

(define-entry main "main" ()
  (stage-reset)
  (let* ((len (kf-text-len)) (text (stage-alloc len)) (out (stage-alloc 32)))
    (declare (type u32 len text out))
    (kf-put-text text)
    (kf-find "generatorConstant" "generatorConstant" 16 1 #x00 #xFF)
    (kf-find "generator, which only starts generatorConstant's name" "generator" 16 0 0 0)
    (kf-find "HEADER_KEY, spaces around, in other case" "HEADER_KEY" 32 1 #x00 #x1F)
    (kf-find "slot0x2cKeyX, tabs around and a CR after" "slot0x2cKeyX" 16 1 #xF0 #x00)
    (kf-find "common0, given twice: the first" "common0" 16 1 #x11 #x11)
    (kf-find "common0 asked again: the first, said once" "common0" 16 1 #x11 #x11)
    (kf-find "slot0x25KeyX, twice with one value in other case: nothing said" "slot0x25KeyX" 16 1 #xAA #x99)
    (kf-find "slot0x18KeyX, another value on 2 of 3 later lines" "slot0x18KeyX" 16 1 #x33 #x33)
    (kf-find "slot0x1BKeyX, another value on its 3 later lines" "slot0x1BKeyX" 16 1 #x66 #x66)
    (kf-find "short, a digit short" "short" 16 -1 0 0)
    (kf-find "secureInfoExp, not 16 bytes" "secureInfoExp" 16 -1 0 0)
    (kf-find "common1, not in the file" "common1" 16 0 0 0)
    (if (= *kf-fails* 0)
        (host-write-string "all ok")
        (progn (host-write-udec *kf-fails*) (host-write-string " WRONG")))
    (host-newline)))
