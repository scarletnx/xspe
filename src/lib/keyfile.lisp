;;;; keyfile.lisp - a keys file, lines "name = hex digits": staged whole from the host, a key found by its name.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The keys a user dumps from a console come as text, one rule for every
;;;; machine that reads them: the Switch's prod.keys and title.keys
;;;; (Lockpick_RCM's: src/sys/horizon/loader/keys.lisp), a Switch keys file at
;;;; the SoC's boot (src/sys/nx/soc/boot.lisp), the 3DS's aes_keys.txt
;;;; (Azahar's: src/sys/ctr/loader/crypt.lisp). A line is a name, then =,
;;;; spaces and tabs around both, then the key's hex digits to the line's end
;;;; (spaces and a CR after them taken); any other line (a comment, a
;;;; section, a value that is no key) is passed by. A name is compared
;;;; without case. The first line of a name is its value: a file that holds
;;;; a retail console's block, then a dev console's, keeps the retail keys.
;;;;
;;;; (keyfile-stage path len max): the host file the LEN bytes at PATH name,
;;;; read whole into the staging area -> its address, 0 when it is not read
;;;; (*KEYFILE-STATE* says why); its length in *KEYFILE-LEN*. The caller
;;;; zeroes the bytes when it no longer needs them (guest-zero).
;;;; (keyfile-find text len name name-len out nbytes): NAME's key in the
;;;; staged TEXT, its NBYTES bytes to OUT -> 1; 0 when no line names it; -1
;;;; when its line's value is not NBYTES * 2 hex digits.

(in-package :lib)

(declaim (type u32 *keyfile-len*) (type (signed-byte 64) *keyfile-size*) (type (signed-byte 32) *keyfile-state*))
(defparameter *keyfile-len* 0)
(defparameter *keyfile-size* 0)          ; the file's size, when it is not one KEYFILE-STAGE takes
;; 1 read; -2 it cannot be opened, -3 its size (*KEYFILE-SIZE*) is not from 1 to the most asked, -4 it could not be
;; read whole
(defparameter *keyfile-state* 0)

(defun keyfile-stage (path len max)
  "the host file named by the LEN bytes at PATH, staged whole -> its address (its length in *KEYFILE-LEN*), or 0
   with *KEYFILE-STATE* below 0: -2 cannot be opened, -3 not 1 to MAX bytes (its size in *KEYFILE-SIZE*), -4 not
   read whole"
  (declare (type u32 path len max))
  (let ((h (host-file-open path len)) (text 0))
    (declare (type (signed-byte 32) h) (type u32 text))
    (setq *keyfile-state* -2 *keyfile-len* 0)
    (when (>= h 0)
      (let ((size (host-file-size (wrap 32 h))))
        (declare (type (signed-byte 64) size))
        (setq *keyfile-size* size)
        (if (or (<= size 0) (> size max))
            (setq *keyfile-state* -3)
            (let ((ea (stage-alloc (wrap 32 size))))
              (declare (type u32 ea))
              (if (and (/= ea 0) (= (host-file-read (wrap 32 h) 0 ea (wrap 32 size)) size))
                  (setq text ea *keyfile-len* (wrap 32 size) *keyfile-state* 1)
                  (setq *keyfile-state* -4))))
        (host-file-close (wrap 32 h))))
    text))

(defun keyfile-hex (c)
  "the value of the hex digit C, 16 when it is none"
  (declare (type u32 c))
  (cond ((and (>= c 48) (<= c 57)) (- c 48))
        ((and (>= c 97) (<= c 102)) (- c 87))
        ((and (>= c 65) (<= c 70)) (- c 55))
        (t 16)))

(defmacro keyfile-blank-p (c) `(let ((b ,c)) (or (= b 32) (= b 9))))

(defun keyfile-find (text len name name-len out nbytes)
  "the key NAME (NAME-LEN bytes at NAME) in the staged TEXT (LEN bytes), its NBYTES bytes to OUT -> 1; 0 when no
   line names it; -1 when its line's value is not NBYTES * 2 hex digits"
  (declare (type u32 text len name name-len out nbytes))
  (let ((at 0) (r 0))
    (declare (type u32 at) (type (signed-byte 32) r))
    (loop while (and (< at len) (= r 0)) do
      (let ((e at) (i at))
        (declare (type u32 e i))
        (loop while (and (< e len) (/= (mem-read 8 (+ text e)) 10)) do (setq e (+ e 1)))
        (loop while (and (< i e) (keyfile-blank-p (mem-read 8 (+ text i)))) do (setq i (+ i 1)))
        (when (<= (+ i name-len) e)
          (let ((same 1))
            (declare (type u32 same))
            (dotimes (k name-len)
              (when (/= (upcase8 (mem-read 8 (+ text i k))) (upcase8 (mem-read 8 (+ name k)))) (setq same 0)))
            (when (= same 1)
              (let ((j (+ i name-len)))
                (declare (type u32 j))
                (loop while (and (< j e) (keyfile-blank-p (mem-read 8 (+ text j)))) do (setq j (+ j 1)))
                ;; = ends the name: a longer name that starts with this one is another key
                (when (and (< j e) (= (mem-read 8 (+ text j)) 61))
                  (setq j (+ j 1))
                  (loop while (and (< j e) (keyfile-blank-p (mem-read 8 (+ text j)))) do (setq j (+ j 1)))
                  (let ((d 0) (end e))
                    (declare (type u32 d end))
                    (loop while (and (> end j) (<= (mem-read 8 (+ text (- end 1))) 32)) do (setq end (- end 1)))
                    (loop while (and (< (+ j d) end) (< (keyfile-hex (mem-read 8 (+ text j d))) 16))
                          do (setq d (+ d 1)))
                    (if (or (/= d (* 2 nbytes)) (/= (+ j d) end))
                        (setq r -1)
                        (progn
                          (dotimes (k nbytes)
                            (mem-write 8 (+ out k) (logior (ash (keyfile-hex (mem-read 8 (+ text j (* 2 k)))) 4)
                                                           (keyfile-hex (mem-read 8 (+ text j (* 2 k) 1))))))
                          (setq r 1)))))))))
        (setq at (+ e 1))))
    r))

(defmacro keyfile-find-name (text len literal out nbytes)
  "KEYFILE-FIND of the name LITERAL (a string known when compiled), staged for the call"
  (let ((top (gensym "TOP")) (n (gensym "N")) (r (gensym "R")))
    `(let* ((,top *stage-top*) (,n (stage-alloc ,(max 1 (length literal)))) (,r 0))
       (declare (type u32 ,top ,n) (type (signed-byte 32) ,r))
       (put-literal ,n ,literal)
       (setq ,r (keyfile-find ,text ,len ,n ,(length literal) ,out ,nbytes))
       (setq *stage-top* ,top)
       ,r)))
