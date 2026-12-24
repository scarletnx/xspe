;;;; shifter.lisp - Atari ST Shifter video registers and planar scanline renderer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shifter register map ($FF8200-$FF8263):
;;;;   $FF8201  video base high  (bits 23..16)
;;;;   $FF8203  video base mid   (bits 15..8)
;;;;   $FF8205  video counter high (read-only on ST)
;;;;   $FF8207  video counter mid
;;;;   $FF8209  video counter low
;;;;   $FF820A  sync mode (bit 1: 1 = 50 Hz PAL, 0 = 60 Hz NTSC)
;;;;   $FF8240-$FF825F  16 x 9-bit colour palette (0RRR 0GGG 0BBB)
;;;;   $FF8260  shift mode (0 = 320x200x16, 1 = 640x200x4, 2 = 640x400 mono)

(in-package :sys.st)

(declaim (type u32 *vid-base* *st-first* *st-words*)
         (type u8 *vid-mode* *vid-sync*)
         (type (simple-array u16 (16)) *vid-palette*)
         (type (simple-array u8 (64)) *vram-marks*)
         (type (simple-array u8 (1)) *palette-marks*))

(defparameter *vid-base* #x000F8000)
(defparameter *vid-mode* 0)
(defparameter *vid-sync* #x02)
(defparameter *vid-palette* (make-array 16 :element-type 'u16 :initial-element 0))
(defvar *vram-marks* (make-array 64 :element-type 'u8 :initial-element 0) "a page of the frame was written")
(defvar *palette-marks* (make-array 1 :element-type 'u8 :initial-element 0) "a colour was written")
(defparameter *st-first* 0 "the first word of the frame that the line that begins reads")
(defparameter *st-words* 0 "and how many")
(define-run-variables *vram-marks* *palette-marks* *st-first* *st-words*)

(defun st-marks-frame ()
  "the video base moved: every page of the frame holds other words"
  (dotimes (p 64) (setf (aref *vram-marks* p) 1))
  nil)

(defun st-written (addr)
  "the byte at ADDR of RAM was written: its page, when the frame holds it"
  (declare (type u32 addr))
  (let ((at (logand (wrap 32 (- addr *vid-base*)) #x3FFFFE)))
    (declare (type u32 at))
    (when (< at (* 2 isa.stshift:+window-words+))
      (mark-picture-page *vram-marks* 256 (ash at -1))))
  nil)

(defun st-expand3 (c)
  "expand a 3-bit ST colour component (0..7) to 8 bits (0..255)"
  (declare (type u8 c))
  (let ((v (logand c 7)))
    (declare (type u8 v))
    (logior (ash v 5) (ash v 2) (ash v -1))))

(defun shifter-rgb (entry)
  "convert a 9-bit ST Shifter palette word (0RRR0GGG0BBB) to #x00RRGGBB"
  (declare (type u16 entry))
  (let ((r (st-expand3 (logand (ash entry -8) 7)))
        (g (st-expand3 (logand (ash entry -4) 7)))
        (b (st-expand3 (logand entry 7))))
    (declare (type u8 r g b))
    (logior (ash r 16) (ash g 8) b)))

(declaim (type (simple-array u32 (256000)) *st-rows-picture*))
(defun shifter-power-on ()
  "reset ST Shifter to power-on state"
  (setq *vid-base* (if (>= *ram-size* #x00080000) (- *ram-size* #x8000) #x00018000)
        *vid-mode* 0
        *vid-sync* #x02)
  (dotimes (i 16) (setf (aref *vid-palette* i) 0))
  ;; Default white on index 0, black on index 15 (matches ST mono/TOS defaults)
  (setf (aref *vid-palette* 0) #x0777)
  (dotimes (i (* +screen-w+ +screen-h+))
    (setf (aref *st-rows-picture* i) 0))
  nil)

(defun shifter-counter ()
  "approximate 24-bit Shifter video address counter for the current scanline"
  (if (and (>= *scanline* +first-active-line+)
           (< *scanline* (+ +first-active-line+ +active-lines+)))
      (let* ((y (- *scanline* +first-active-line+))
             (stride (if (= *vid-mode* 2) 160 160)))
        (declare (type u32 y stride))
        (logand (+ *vid-base* (* y stride)) #xFFFFFF))
      *vid-base*))

(defun shifter-read8 (off)
  "read a byte from Shifter offset OFF (0..#x63)"
  (declare (type u8 off))
  (cond
    ((= off #x01) (logand (ash *vid-base* -16) #xFF))
    ((= off #x03) (logand (ash *vid-base* -8) #xFF))
    ((= off #x05) (logand (ash (shifter-counter) -16) #xFF))
    ((= off #x07) (logand (ash (shifter-counter) -8) #xFF))
    ((= off #x09) (logand (shifter-counter) #xFF))
    ((= off #x0A) *vid-sync*)
    ((and (>= off #x40) (< off #x60))
     (let* ((idx (ash (- off #x40) -1))
            (w (aref *vid-palette* idx)))
       (declare (type u8 idx) (type u16 w))
       (if (= (logand off 1) 0) (logand (ash w -8) #xFF) (logand w #xFF))))
    ((= off #x60) *vid-mode*)
    (t 0)))

(defun shifter-write8 (off v)
  "write a byte to Shifter offset OFF (0..#x63)"
  (declare (type u8 off v))
  (cond
    ((= off #x01)
     (setq *vid-base* (logior (logand *vid-base* #x00FF00) (ash (logand v #x3F) 16)))
     (st-marks-frame))
    ((= off #x03)
     (setq *vid-base* (logior (logand *vid-base* #xFF0000) (ash v 8)))
     (st-marks-frame))
    ((= off #x0A)
     (setq *vid-sync* (logand v #x03)))
    ((and (>= off #x40) (< off #x60))
     (let* ((idx (ash (- off #x40) -1))
            (w (aref *vid-palette* idx)))
       (declare (type u8 idx) (type u16 w))
       (setf (aref *vid-palette* idx)
             (if (= (logand off 1) 0)
                 (logior (logand w #x0077) (ash (logand v #x07) 8))
                 (logior (logand w #x0700) (logand v #x77))))
       (mark-picture-page *palette-marks* 16 idx)))
    ((= off #x60)
     (setq *vid-mode* (logand v #x03))))
  nil)

(defun shifter-read16 (off)
  (declare (type u8 off))
  (if (and (>= off #x40) (< off #x60))
      (aref *vid-palette* (ash (- off #x40) -1))
      (logior (ash (shifter-read8 off) 8) (shifter-read8 (wrap 8 (+ off 1))))))

(defun shifter-write16 (off v)
  (declare (type u8 off) (type u16 v))
  (if (and (>= off #x40) (< off #x60))
      (progn (setf (aref *vid-palette* (ash (- off #x40) -1)) (logand v #x0777))
             (mark-picture-page *palette-marks* 16 (ash (- off #x40) -1)))
      (progn
        (shifter-write8 off (logand (ash v -8) #xFF))
        (shifter-write8 (wrap 8 (+ off 1)) (logand v #xFF))))
  nil)

(defun shifter-ram16 (addr)
  "read a big-endian 16-bit word from ST RAM for Shifter DMA (0 if out of RAM)"
  (declare (type u32 addr))
  (let ((a (logand addr #x3FFFFE)))
    (declare (type u32 a))
    (if (< (+ a 1) *ram-size*)
        (logior (ash (mem-read 8 (+ +ram+ a)) 8)
                (mem-read 8 (+ +ram+ a 1)))
        0)))

;; The picture is 640 x 400, a scanline gives two of its lines. What a line reads of the frame is the words that SEEN
;; names; ST-WRITTEN marks the pages that the program writes (LIB:DEFINE-PICTURE-ROWS).
(define-picture-rows st-rows
  :isa isa.stshift:screen :step isa.stshift:screen-step :state (isa.stshift:make-screen)
  :size (640 400) :x isa.stshift::x :y isa.stshift::y :colour isa.stshift::rgb
  :program (5 k (isa.stshift:screen-insn k *vid-mode*))
  :values ((isa.stshift::inverse (logand (aref *vid-palette* 0) 1)))
  :memories ((isa.stshift::memory 16384 i (shifter-ram16 (wrap 32 (+ *vid-base* (* 2 i))))
                                  :page 256 :marks *vram-marks* :copies 512
                                  :seen (p (and (< (* p 256) (+ *st-first* *st-words*)) (> (* (+ p 1) 256) *st-first*))))
             (isa.stshift::palette 16 i (aref *vid-palette* i) :page 16 :marks *palette-marks*
                                   :copies 400)))        ; a program may change colours on every line

(defun st-picture-line (row)
  "line ROW of the picture begins: line 0 first, then in their order"
  (declare (type u32 row))
  (setq *st-first* (isa.stshift:screen-first row *vid-mode*)
        *st-words* (isa.stshift:screen-words *vid-mode*))
  (st-rows-line row)
  nil)

(defun shifter-render-line (line)
  "active scanline LINE (63..262) begins: two lines of the 640x400 picture"
  (declare (type u16 line))
  (when (and (>= line +first-active-line+)
             (< line (+ +first-active-line+ +active-lines+)))
    (let ((row (* 2 (- line +first-active-line+))))
      (declare (type u32 row))
      (st-picture-line row)
      (st-picture-line (+ row 1))))
  nil)
