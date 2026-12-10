;;;; The A64 emitter's composite forms (src/rec/emita64.lisp), word by word: a byte-swapped halfword store (REV16 into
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
