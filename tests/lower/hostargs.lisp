;;;; hostargs.lisp - calls of the host with 8 to 16 arguments, each with a value of its own
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Where an argument past the eighth goes is a rule of the one that calls and of the one that translates the call, and a
;; host may have more registers for them than the bitcode has (x86-64's translator took up to twelve from registers that
;; ctil --emit-cbc does not use, and a call of 9 to 12 passed what was there). So each count is called twice, with
;; arguments of 8, 32 and 64 bits and negative ones: with values that are at hand, and with a call in the third and in
;; the tenth, which those before it wait for. The host's side (lower/hostargs.c) says what it got.
(in-package :core)
(declaim (type (unsigned-byte 32) *ha-n*))
(defvar *ha-n* 0)

(defun ha-next ()
  "a call, which an argument waits for: how many there were"
  (setq *ha-n* (wrap 32 (+ *ha-n* 1)))
  *ha-n*)

(defmacro ha-calls (least most)
  "the host's functions of LEAST to MOST arguments, and HA-ALL, which calls each of them twice"
  (flet ((name (n) (intern (format nil "HOST-HA~d" n)))
         (type (i) (nth (mod i 4) '((unsigned-byte 32) (unsigned-byte 64) (unsigned-byte 8) (signed-byte 32))))
         (value (i with)
           (ecase (mod i 4)
             (0 `(wrap 32 (+ ,(+ #xA0000000 i) ,with)))
             (1 `(wrap 64 (+ ,(+ #xB123456700000000 i) ,with)))
             (2 `(wrap 8 (+ ,(+ #xC0 i) ,with)))
             (3 `(- ,(- -100 i) (the (unsigned-byte 8) (wrap 8 ,with)))))))
    `(progn
       ,@(loop for n from least to most
               collect `(defhost ,(name n) ,(loop for i below n collect `(,(intern (format nil "A~d" i)) ,(type i)))
                            (unsigned-byte 64) 0))
       (defun ha-all (x)
         (declare (type (unsigned-byte 32) x))
         ,@(loop for n from least to most
                 collect `(let ((at-hand (,(name n) ,@(loop for i below n collect (value i 'x))))
                                (waited (,(name n) ,@(loop for i below n
                                                           collect (value i (if (member i '(2 9)) '(ha-next) 'x))))))
                            (declare (type (unsigned-byte 64) at-hand waited))
                            (host-write-hex at-hand 16)
                            (host-write-string " ")
                            (host-write-hex waited 16)
                            (host-newline)))
         nil))))

(ha-calls 8 16)

(define-entry main "main" ()
  (ha-all (wrap 32 (+ *ha-n* 5))))
