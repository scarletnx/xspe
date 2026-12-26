;;;; draw.lisp - a world's window drawn by its instructions, for one eye.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vbvip)

(defun vip-word (stage register)
  "an instruction's word"
  (declare (type u64 stage) (type u32 register))
  (logior (ash stage 32) register))

(declaim (notinline vip-draw-line))  ; a machine whose build wrote the loops draws it in lines of pixels (line.lisp)
(defun vip-draw-line (vip register x0 x1)
  "the columns X0 to X1 of a line, a pixel at a time"
  (declare (type vip vip) (type u32 register) (type s32 x0 x1))
  (loop for px from x0 to x1 do
    (setf (vip-px vip) px)
    (dotimes (k 5)
      (vbpx-step vip (vip-word k register))))
  nil)

(defun vip-draw-window (vip register)
  "the window of the world, or the cell of the object, that ATT holds, for the eye and the mode that REGISTER says: the world's
   first word, bit 16 the eye, bit 17 an object"
  (declare (type vip vip) (type u32 register))
  (vbset-step vip (vip-word 0 register))
  (let ((x0 (sext 32 (vip-x0 vip))) (x1 (sext 32 (vip-x1 vip))) (y0 (sext 32 (vip-y0 vip))) (y1 (sext 32 (vip-y1 vip))))
    (declare (type s32 x0 x1 y0 y1))
    (when (and (<= x0 x1) (<= y0 y1))
      (loop for py from y0 to y1 do
        (setf (vip-py vip) py)
        (vbrow-step vip (vip-word 0 register))
        (vip-draw-line vip register x0 x1))))
  nil)

(defun vip-draw-objects (vip pair lon ron start end)
  "the objects from START down to the one before END, round the table's 1024, into the frame buffers of PAIR"
  (declare (type vip vip) (type u32 pair lon ron start end))
  (let ((pair (logand pair 1)) (oam (logand start 1023)) (end (logand end 1023)))
    (declare (type u32 pair oam end))
    (loop
      (dotimes (k 4)
        (setf (aref (vip-att vip) k) (mem-read 16 (+ +dram-at+ #x1E000 (* oam 8) (* k 2)) :le)))
      (dotimes (eye 2)
        (when (and (= (if (= eye 0) lon ron) 1) (logbitp (- 15 eye) (aref (vip-att vip) 1)))
          (setf (vip-buffer vip) (+ (* 2 pair) eye))
          (vip-draw-window vip (logior #x3000 (ash eye 16) #x20000))))
      (setq oam (logand (+ oam 1023) 1023))
      (when (= oam end) (return))))
  nil)
