;;;; kputchar.lisp - tests of the EE debug console (src/sys/ps2/io.lisp): long lines and full buffers keep every character.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Writes to the EE's SIO debug register (1000F180h) feed KPUTCHAR:
;;;;   * a short line with CR+LF prints once;
;;;;   * a 300-character line (past the old 255-character limit) stays whole on
;;;;     one tty: line, with no character dropped at position 256;
;;;;   * a line of exactly +KPUTCHAR-MAX+ characters followed by CR+LF prints
;;;;     whole once, with no extra empty line;
;;;;   * a line past +KPUTCHAR-MAX+ flushes the full buffer and keeps the
;;;;     character that triggered the flush (and those after it) on the next
;;;;     tty: line, losing none.

(in-package :sys.ps2)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun put-sio (c)
  (io-write32 #x1000F180 c))

(defun put-sio-str (s)
  (dotimes (i (length s))
    (put-sio (char-code (char s i)))))

(defun kputchar-main ()
  (stage-reset)
  (setq *kputchar-buf* 0 *kputchar-n* 0 *fmt-verbose* 1)
  ;; short line with CR+LF
  (put-sio-str "hello")
  (put-sio 13)
  (put-sio 10)
  (check "short line cleared buffer" *kputchar-n* 0)
  ;; empty line
  (put-sio 10)
  (check "empty line cleared buffer" *kputchar-n* 0)
  ;; 300-character line (past the old 255-character boundary): kept whole, char 256 ('X') not dropped
  (dotimes (i 255) (put-sio (+ 97 (mod i 26))))
  (put-sio (char-code #\X))
  (dotimes (i 44) (put-sio (+ 65 (mod i 26))))
  (check "300-character line stays buffered before newline" *kputchar-n* 300)
  (check "character 256 is X in the buffer" (mem-read 8 (+ *kputchar-buf* 255)) (char-code #\X))
  (put-sio 10)
  (check "300-character line flushed on newline" *kputchar-n* 0)
  ;; exact +kputchar-max+ line + CR+LF: flushes once on LF, no spurious flush on CR
  (dotimes (i +kputchar-max+) (put-sio (if (= i (- +kputchar-max+ 1)) (char-code #\Z) (char-code #\.))))
  (put-sio 13)
  (check "full buffer stays intact across CR" *kputchar-n* +kputchar-max+)
  (check "last byte of full buffer is Z" (mem-read 8 (+ *kputchar-buf* (- +kputchar-max+ 1))) (char-code #\Z))
  (put-sio 10)
  (check "full buffer flushed on LF" *kputchar-n* 0)
  ;; past +kputchar-max+: char 4097 ('A') triggers flush and is kept, followed by 'B'..'E'
  (dotimes (i +kputchar-max+) (put-sio (if (= i (- +kputchar-max+ 1)) (char-code #\9) (char-code #\-))))
  (put-sio-str "ABCDE")
  (check "overflow keeps the triggering character and those after it" *kputchar-n* 5)
  (check "triggering character is A at index 0"
         (loop for i below 5 collect (code-char (mem-read 8 (+ *kputchar-buf* i))))
         '(#\A #\B #\C #\D #\E))
  (put-sio 10)
  (check "tail flushed on LF" *kputchar-n* 0)
  nil)

(kputchar-main)
