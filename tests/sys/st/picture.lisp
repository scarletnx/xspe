;;;; picture.lisp - random states of the Atari ST's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; given: *ram-size* FFFFFF: a power of two from 512 KiB to 4 MiB, and nothing else is read of it
;; given: (< (+ a 1) *ram-size*): a word's address is even, the RAM's size too
;; given: *vid-mode* FC: two bits are kept
;; given: *vid-base* F800FF: the registers of the base hold its bits 8 to 21
;; given: *vid-palette* F888: a colour is nine bits
;; equal: #xFFFF as 65534 in (logand (ash (reg memory (logand ,address #x3FFF)) (logand ,dot 15)) #xFFFF): bit 15 of the shifted word is taken

(in-package :sys.st)

(defun picture-word (at) (declare (type u32 at)) (st-write16 (logand at (- *ram-size* 2)) (logand (random-bits) #xFFFF)) nil)
(defun picture-byte (at) (declare (type u32 at)) (st-write8 (logand at (- *ram-size* 1)) (logand (random-bits) 255)) nil)
(defun picture-colour (i) (declare (type u32 i)) (st-write16 (+ #xFF8240 (* 2 i)) (logand (random-bits) #xFFFF)) nil)
(defun picture-base ()
  "anywhere in RAM, near its end too: what is past it reads 0"
  (let* ((top (ash *ram-size* -8))
         (b (random-of (random-below top) (- top (random-below 128)) (random-below 16))))
    (declare (type u32 top b))
    (st-write8 #xFF8201 (ash b -8))
    (st-write8 #xFF8203 (logand b 255)))
  nil)
(defun picture-mode () (st-write8 #xFF8260 (random-below 4)) nil)
(defun picture-line-byte (row)
  "a byte that line ROW reads"
  (declare (type u32 row))
  (if (< *vid-mode* 2)
      (+ *vid-base* (* (ash row -1) 160) (random-below 160))
      (+ *vid-base* (* row 80) (random-below 80))))

(define-picture-states st-picture-state
  :size (640 400) :states 12
  :state ((k)
          (setq *ram-size* (random-of #x80000 #x100000 #x200000 #x400000) *rom-size* 0)
          (shifter-power-on)
          (picture-base)
          (picture-mode)
          (dotimes (i 16) (picture-colour i))
          (dotimes (i 16000) (picture-word (+ *vid-base* (* 2 i))))
          ;; RAM's start and its end too: a read that wraps the wrong way must show
          (dotimes (i 2048) (picture-word (* 2 i)))
          (dotimes (i 2048) (picture-word (- *ram-size* 4096 (* -2 i)))))
  :line ((y)
         (when (= y 0) (shifter-render-line (- +first-active-line+ 1)))       ; no line of the picture
         (when (= (logand y 1) 0)
           (case (random-below 16)
             (0 (dotimes (i 4) (picture-colour (random-below 16))))
             (1 (picture-mode))
             (2 (dotimes (i 16) (picture-byte (picture-line-byte y))))
             (3 (dotimes (i 8) (picture-word (picture-line-byte (+ y 1)))))
             (4 (picture-base))
             (5 (picture-colour 0))
             (6 (st-write8 #xFF8240 (logand (random-bits) 255)))
             (t nil))
           ;; a word that a line above may have read
           (when (= (random-below 4) 0) (picture-word (+ *vid-base* (* 2 (random-below 16000)))))
           (shifter-render-line (+ +first-active-line+ (ash y -1)))
           (when (= y 398) (shifter-render-line (+ +first-active-line+ +active-lines+)))))
  :pixel ((x y) (screen-pixel x y)))
