;;;; The A64 emitter's composite forms (src/rec/emita64.lisp), word by word: a linked exit and epilogue, a byte-swapped halfword store (REV16 into
;;;; X17, STRH) and the shifts by a 7-bit amount (LSLV or LSRV into X17, UBFX X16 of the amount's bit 6, SUB 1, AND).
;;;; The words were read back with llvm-mc -disassemble -triple=aarch64 when this golden was made.
(in-package :rec)
(defun a64emit-words (from)
  (loop for p from from below *rec-pos* by 4
        do (format t "~8,'0X~%" (logior (aref *rec-code* p) (ash (aref *rec-code* (+ p 1)) 8)
                                        (ash (aref *rec-code* (+ p 2)) 16) (ash (aref *rec-code* (+ p 3)) 24)))))
(rec-begin-insn)
(let ((p *rec-pos*))
  (format t "sth: REV16 W17, W9; STRH W17, [X20, W10, UXTW]~%")
  (rec-a64-rev16 17 9)
  (rec-a64-mem 0 16 17 10)
  (a64emit-words p))
(let ((p *rec-pos*))
  (format t "sld X11 = X9 << X10's low 7 bits~%")
  (rec-a64-shift7 1 11 9 10)
  (a64emit-words p))
(let ((p *rec-pos*))
  (format t "srd X9 = X9 >> X10's low 7 bits (the result over its source)~%")
  (rec-a64-shift7 0 9 9 10)
  (a64emit-words p))
(setq *rec-pc-bytes* 8 *rec-pc-at* 512 *rec-npc-at* 520 *rec-chain* 1 *rec-cell-now* 0 *rec-native-before* 3
      *rec-chain-guard* -1 *rec-cell-per-inst* 0 *rec-exit* 0)
(let ((p *rec-pos*))
  (format t "a linked block's exit, 5 instructions, 3 native: the record's sums, the cell, its tests, the jump on~%")
  (rec-emit-link 5 5)
  (a64emit-words p))
(let ((p *rec-pos*))
  (format t "the linked epilogue: W0 += the record's total~%")
  (rec-emit-epilogue)
  (a64emit-words p))

;; Expected words checked with llvm-mc -triple=aarch64 -show-encoding (23.1.6).
;; Check the actual generator path too. Give the two leaves known aliases, so only CMP and CSET remain.
(defmacro a64emit-compare (name width)
  (let* ((tile (a64-comparison name width))
         (plan `(:op ,(getf tile :op) :i64 (:i64 :i64) (:leaf (:reg 0)) (:leaf (:reg 1)))))
    (multiple-value-bind (forms result vars) (gen-plan plan :i64 11)
      (declare (ignore result))
      `(let ,(loop for binding in vars collect (list (car binding) 0))
         ,@forms))))

(defun a64emit-check (from expected)
  (unless (= *rec-pos* (+ from (* 4 (length expected)))) (error "wrong A64 word count"))
  (loop for p from from by 4 for word in expected
        do (dotimes (j 4)
             (unless (= (aref *rec-code* (+ p j)) (ldb (byte 8 (* 8 j)) word))
               (error "expected A64 word ~X at ~D" word p)))))

(let ((p *rec-pos*))
  (rec-mov 4 4)
  (rec-mov 4 3)
  (rec-mov-imm 4 0)
  (rec-mov-imm 4 #xffffffffffffffff)
  (rec-mov-imm 4 #xffff1234fffffffe)
  (a64emit-check p '(#xaa0303e4 #xd2e00004 #x92e00004 #x92800024 #xf2c24684)))

;; X16 holds the value. Neither a far nor an unaligned store can also use X16 for the offset.
(let ((p *rec-pos*))
  (rec-a64-ctx 8 0 16 65536)
  (rec-state-out 3 9 9)
  (a64emit-check p '(#xd2a00031 #xf8316a70 #xd3402130 #xd2800071 #x78316a70)))

(setf (aref *rec-alias* 0) 9 (aref *rec-alias* 1) 10)
(let ((p *rec-pos*))
  (a64emit-compare :lt 32)
  (a64emit-compare :ltu 64)
  (a64emit-compare :eq 64)
  (a64emit-check p '(#x6b0a013f #x9a9fa7eb #xeb0a013f #x9a9f27eb #xeb0a013f #x9a9f17eb)))
