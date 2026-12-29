;;;; deadahead.lisp - the look-ahead for fields that a later instruction of the block sets unread (src/rec/deadahead.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the PPU's instructions do with the fields of FPSCR that describe one result and with its two summaries, from their
;;;; descriptions, and that every writer of it leaves the summaries of what it wrote; then the form that looks ahead, on
;;;; made-up blocks: each instruction of each block has the bits dead after it that the definition says, taken bit by bit,
;;;; and the block's reach is the farthest instruction that one of them needs.

(in-package :rec)

;; no block of these leaves before its end (block.lisp)
(defun rec-prefix-exit-p () nil)

(let ((isa 'isa.ppc::ppu))
  (multiple-value-bind (reads sets) (fields-use-cases isa 'isel::fpscr #x6007F000)
    (flet ((names (case) (sort (loop for i in (isa-insn-list isa) when (member (insn-index i) (first case)) collect (string-downcase (symbol-name (insn-name i)))) #'string<)))
      (dolist (c sets) (format t "sets ~8,'0X:~{ ~A~}~%" (second c) (names c)))
      (dolist (c reads) (format t "reads ~8,'0X:~{ ~A~}~%" (second c) (names c))))))

;; the summaries, bits 29 (VX: one of the invalid operations' flags is set) and 30 (FEX: an exception's flag and its enable
;; are): each writer of FPSCR puts them last, worked out from the value beneath them and from neither. So they are right
;; wherever none of the bits that they are worked out from has changed since. (mtfsf's effects are not followed: it reads
;; the register whole, above)
(let* ((isa 'isa.ppc::ppu) (isel::*trap-guests* (adjoin isa isel::*trap-guests*)) (all nil))
  (flet ((field (v pos width)           ; what is put into V beside the field is not looked at
           (loop while (and (consp v) (eq (car v) 'dpb)
                            (destructuring-bind (w p) (cdr (third v)) (and (integerp p) (or (<= (+ p w) pos) (<= (+ pos width) p)))))
                 do (setq v (fourth v)))
           (list 'bit-field v pos width)))
    (dolist (insn (isa-insn-list isa))
      (let* ((e (isel::guest-effects isa insn (isel::guest-assumptions insn)))
             (w (and (listp e) (find-if (lambda (w) (core::slot-write-p w 'isel::fpscr)) e)))
             (value (and w (fourth (fourth (cdr w))))))
        (when w
          (let ((vx `(b2i (/= (logand ,value #x1F80700) 0))))
            (unless (equal (cdr w) `(dpb ,vx (byte 1 29)
                                         (dpb (b2i (/= (logand ,(field value 3 5) (logior (ash ,vx 4) ,(field value 25 4))) 0)) (byte 1 30) ,value)))
              (error "~A leaves FPSCR without the summaries of its other bits" (insn-name insn))))
          (push (string-downcase (symbol-name (insn-name insn))) all)))))
  (format t "both summaries of what they write:~{ ~A~}~%" (sort all #'string<)))

;; a made-up guest: a word's low three bits are what it sets, the next three what it reads before that (one may do both, as
;; mcrfs does), then hook and end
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
                                                         (logior sets (ash (if (= 0 (next 4)) (next 8) 0) 3)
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
