;;;; y2rpx.lisp - a pixel of the Y2R engine's conversion as instructions: the matrix and its rounding, the output's format,
;;;; where a rotation takes it from and where the 8x8 layout puts it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The arithmetic is Azahar's core/hw/y2r.cpp (Copyright 2015-2024 Citra Emulator Project / Azahar Emulator Project,
;;;; GPL-2.0-or-later) [AZAHAR] through ScarletNX's src/3ds/gpu/y2r.c ([SCARLETNX]). The engine's registers, its strips
;;;; and its streams are the machine's (src/sys/ctr/y2r.lisp). An instruction's word is its stage (8 bits), and its field
;;;; in the low 4 bits of the word.

(in-package :isa.pica)

(defstruct (y2px (:conc-name y2px-))
  (coef (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8)))
  (yy 0 :type u32) (u 0 :type u32) (v 0 :type u32) (rgb 0 :type u32) (alpha 0 :type u32) (value 0 :type u32)
  (j 0 :type u32) (rows 0 :type u32) (from 0 :type u32) (to 0 :type u32))

(defregs y2px
  (coef :count 8 :width 16 :slot y2px-coef)                ; 0-4 unsigned 2.8 entries of the matrix, 5-7 signed 11.5 offsets
  (yy :width 8 :slot y2px-yy) (u :width 8 :slot y2px-u) (v :width 8 :slot y2px-v)
  (rgb :width 32 :slot y2px-rgb)                           ; R G B in bits 24-31, 16-23, 8-15
  (alpha :width 8 :slot y2px-alpha) (value :width 32 :slot y2px-value) ; the pixel as the output's format has it
  (j :width 8 :slot y2px-j) (rows :width 8 :slot y2px-rows) ; a tile's pixel J of 8 x ROWS
  (from :width 32 :slot y2px-from) (to :width 8 :slot y2px-to))

(defisa y2rpx :width 40 :state y2px :doc "a pixel of the Y2R conversion")

(defmacro defy2r (name stage field &body body)
  `(definsn y2rpx ,name ,(format nil "~8,'0B ---------------------------- ~4,'0B" stage field) ,@body))

(defmacro y2-clamp (x) `(let ((c (sext 32 ,x))) (if (< c 0) 0 (if (> c 255) 255 c))))
(defmacro y2-channel (sum offset) "the sum of 8 fraction bits, with its offset, as a channel"
  `(y2-clamp (wrap 32 (ash (+ (ash ,sum -3) (sext 16 (reg coef ,offset)) #x18) -5))))

(defy2r convert 0 0
  (:doc "the matrix on one sample")
  (let* ((yy (reg yy)) (u (reg u)) (v (reg v)) (cy (* (sext 16 (reg coef 0)) yy))
         (r (y2-channel (+ cy (* (sext 16 (reg coef 1)) v)) 5))
         (g (y2-channel (- cy (* (sext 16 (reg coef 2)) v) (* (sext 16 (reg coef 3)) u)) 6))
         (b (y2-channel (+ cy (* (sext 16 (reg coef 4)) u)) 7)))
    (set-reg rgb (logior (ash r 24) (ash g 16) (ash b 8)))))

(defmacro y2-r () '(bit-field (reg rgb) 24 8))
(defmacro y2-g () '(bit-field (reg rgb) 16 8))
(defmacro y2-b () '(bit-field (reg rgb) 8 8))
(defmacro y2-c8to5 (x) (pica-c8to5-form x))
(defmacro y2-c8to1 (x) (pica-c8to1-form x))

;; the colour buffer formats of the PICA that the engine writes (format.lisp's PICA-PIXEL-ENCODE)
(defy2r encode-rgba8 1 0 (set-reg value (logior (ash (y2-r) 24) (ash (y2-g) 16) (ash (y2-b) 8) (reg alpha))))
(defy2r encode-rgb8 1 1 (set-reg value (logior (ash (y2-r) 16) (ash (y2-g) 8) (y2-b))))
(defy2r encode-rgb565 1 2 (set-reg value (logior (ash (ash (y2-r) -3) 11) (ash (ash (y2-g) -2) 5) (ash (y2-b) -3))))
(defy2r encode-rgb5a1 1 3
  (set-reg value (logior (ash (y2-c8to5 (y2-r)) 11) (ash (y2-c8to5 (y2-g)) 6) (ash (y2-c8to5 (y2-b)) 1) (y2-c8to1 (reg alpha)))))

;; which pixel of the converted tile pixel J of the laid out one is, by the rotation
(defy2r turn-0 2 0 (set-reg from (reg j)))
(defy2r turn-90 2 1 (let ((j (reg j)) (rows (reg rows))) (set-reg from (wrap 32 (+ (* (- rows 1 (mod j rows)) 8) (floor j rows))))))
(defy2r turn-180 2 2 (set-reg from (wrap 32 (- (* (reg rows) 8) 1 (reg j)))))
(defy2r turn-270 2 3 (let ((j (reg j)) (rows (reg rows))) (set-reg from (wrap 32 (+ (* (mod j rows) 8) (- 7 (floor j rows)))))))

;; where it goes: along its line, or by the Z order of the 8x8 tile (X in bits 0 2 4, Y in 1 3 5)
(defy2r put-linear 3 0 (set-reg to (reg j)))
(defy2r put-tiled 3 1
  (let ((j (reg j)))
    (set-reg to (logior (bit-field j 0 1) (ash (bit-field j 1 1) 2) (ash (bit-field j 2 1) 4)
                        (ash (bit-field j 3 1) 1) (ash (bit-field j 4 1) 3) (ash (bit-field j 5 1) 5)))))

(defun y2r-illegal (cpu insn)
  (declare (type y2px cpu) (type (unsigned-byte 40) insn) (ignore cpu))
  (host-write-string "y2r: no instruction has the word ") (host-write-hex insn 10) (host-newline)
  nil)
(define-executor y2rpx-step y2rpx :illegal y2r-illegal)
