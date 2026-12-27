;;;; waitsrec.lisp - a PS-X EXE that polls I_STAT across VBlanks for recompiler wait-turn parity.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mips)

(defun waitsrec-program ()
  '(;; Count 4 VBlanks by polling I_STAT (1F801070h) bit 0, writing the running counter
    ;; to RAM (80020000h) on each VBlank, then spin.
    (lui 8 #x1F80)
    (lui 11 #x8002)
    (sw 0 0 11)
    (ori 12 0 4)
    (ori 13 0 0)
    (ori 14 0 #xFFFE)
    frame
    (sw 14 #x1070 8)
    poll
    (lw 10 #x1070 8)
    (sll 0 0 0)
    (andi 10 10 1)
    (beq 10 0 poll)
    (sll 0 0 0)
    (addiu 13 13 1)
    (sw 13 0 11)
    (bne 13 12 frame)
    (sll 0 0 0)
    (lui 15 #x1234)
    (ori 15 15 #x5678)
    (sw 15 0 11)
    done
    (beq 0 0 done)
    (sll 0 0 0)))

(let* ((entry #x80010000)
       (words (mips-assemble :r3000a (waitsrec-program) entry))
       (body (make-array #x800 :element-type '(unsigned-byte 8) :initial-element 0)))
  (loop for w in words for i from 0 by 4 do
    (dotimes (b 4) (setf (aref body (+ i b)) (ldb (byte 8 (* 8 b)) w))))
  (with-open-file (s "waitsrec.exe" :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (loop for c across "PS-X EXE" do (write-byte (char-code c) s))
    (loop for i from 8 below #x800 by 4
          for w = (case i ((#x10 #x18) entry) (#x1C #x800) (t 0))
          do (dotimes (b 4) (write-byte (ldb (byte 8 (* 8 b)) w) s)))
    (dotimes (i #x800) (write-byte (aref body i) s))))
