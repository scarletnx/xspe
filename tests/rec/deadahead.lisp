;;;; deadahead.lisp - the look-ahead for fields that a later instruction of the block sets unread (src/rec/deadahead.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the PPU's instructions do with the fields of FPSCR that describe one result, from their descriptions; then the
;;;; form that looks ahead, on made-up blocks: each instruction of each block has the bits dead after it that the
;;;; definition says, taken bit by bit, and the block's reach is the farthest instruction that one of them needs.

(in-package :rec)

;; no block of these leaves before its end (block.lisp)
(defun rec-prefix-exit-p () nil)

(let ((isa 'isa.ppc::ppu))
  (multiple-value-bind (reads sets) (fields-use-cases isa 'isel::fpscr #x7F000)
    (flet ((names (case) (sort (loop for i in (isa-insn-list isa) when (member (insn-index i) (first case)) collect (string-downcase (symbol-name (insn-name i)))) #'string<)))
      (dolist (c sets) (format t "sets ~5,'0X:~{ ~A~}~%" (second c) (names c)))
      (dolist (c reads) (format t "reads ~5,'0X:~{ ~A~}~%" (second c) (names c)))
      ;; none that sets some of them is a reader of them too
      (dolist (s sets) (dolist (r reads) (when (intersection (first s) (first r)) (error "both: ~S" (intersection (first s) (first r)))))))))

;; a made-up guest: a word's low three bits are what it sets, the next three what it reads, then hook and end
(defun toy-fields-set (w) (ldb (byte 3 0) w))
(defun toy-fields-read (w) (ldb (byte 3 3) w))
(defun toy-hook-p (w) (logbitp 6 w))
(defun toy-ends-p (w) (logbitp 7 w))
(defparameter *toy-words* nil)
(defparameter *toy-stop* 0)
(defun toy-word (pc) (nth (ash pc -2) *toy-words*))

(defmacro toy-look (insn pc n)
  (dead-ahead-form 'toy insn pc n (lambda (p) `(+ ,p 4)) (lambda (p) `(toy-word ,p)) 'toy-hook-p 'toy-ends-p (lambda (p) `(= ,p *toy-stop*))))

(defun toy-extent ()
  "the block's instructions: up to one that ends it, a hook or the stop"
  (loop for w in *toy-words* for i from 0
        do (when (or (toy-hook-p w) (= (* 4 i) *toy-stop*)) (return i))
           (when (toy-ends-p w) (return (+ i 1)))
        finally (return i)))

(let ((state 1) (blocks 0) (found 0))
  (flet ((next (n) (setq state (logand #x7FFFFFFF (+ (* state 1103515245) 12345))) (mod (ash state -12) n)))
    (dotimes (k 2000)
      (setq *toy-words* (append (loop repeat 9 collect (let ((sets (if (= 0 (next 2)) (next 8) 0)))
                                                         (logior sets (ash (if (= 0 (next 4)) (logandc2 (next 8) sets) 0) 3)
                                                                 (if (= 0 (next 12)) 64 0) (if (= 0 (next 9)) 128 0))))
                                (list 128))
            *toy-stop* (* 4 (+ 1 (next 14))))
      (setf (first *toy-words*) (logandc2 (first *toy-words*) 64))
      (let ((n (toy-extent)) (reach 0))
        (rec-dead-begin 0 7)
        (dotimes (i n)
          (let ((dead 0))
            (dotimes (b 3)
              (when (logbitp b (toy-fields-set (nth i *toy-words*)))
                (loop for j from (+ i 1) below n
                      for w = (nth j *toy-words*)
                      do (when (logbitp b (toy-fields-read w)) (return))
                         (when (logbitp b (toy-fields-set w)) (setq dead (logior dead (ash 1 b)) reach (max reach (+ j 1))) (return)))))
            (toy-look (nth i *toy-words*) (* 4 i) i)
            (unless (= dead (aref *rec-dead-ahead* i) *rec-dead-fields*)
              (error "~S, stop ~D: after ~D dead ~3,'0B, not ~3,'0B" *toy-words* (ash *toy-stop* -2) i (aref *rec-dead-ahead* i) dead))
            (when (/= dead 0) (setq found (+ found 1)))))
        (unless (= reach *rec-dead-reach*) (error "~S, stop ~D: reach ~D, not ~D" *toy-words* (ash *toy-stop* -2) *rec-dead-reach* reach))
        (setq blocks (+ blocks 1))))
    ;; told not to look on, it finds none
    (setq *rec-dead-look* 0 *toy-words* '(7 7 128) *toy-stop* 400)
    (rec-dead-begin 0 7)
    (toy-look 7 0 0)
    (unless (= 0 *rec-dead-fields* *rec-dead-reach*) (error "it looked on"))
    (setq *rec-dead-look* 1)
    (toy-look 7 0 0)
    (unless (and (= 7 *rec-dead-fields*) (= 2 *rec-dead-reach*)) (error "it did not look on"))
    (format t "~D blocks, ~D instructions with a dead field~%" blocks found)))
