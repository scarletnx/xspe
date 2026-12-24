;;;; antic.lisp - Atari 800 ANTIC Display List DMA and GTIA 128-colour 320x192 renderer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.atari800)

;; GTIA registers (D000h..D01Fh)
(declaim (type (simple-array u8 (4)) *gtia-colpm* *gtia-colpf*)
         (type u8 *gtia-colbk* *gtia-prior* *gtia-gractl* *gtia-consol*)
         ;; ANTIC registers (D400h..D40Fh)
         (type u8 *antic-dmactl* *antic-chactl* *antic-hscrol* *antic-vscrol*
                  *antic-pmbase* *antic-chbase* *antic-nmien* *antic-nmist*)
         (type u16 *antic-dlist*))

(defparameter *gtia-colpm* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *gtia-colpf* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *gtia-colbk* 0)
(defparameter *gtia-prior* 0)
(defparameter *gtia-gractl* 0)
(defparameter *gtia-consol* #x07)

(defparameter *antic-dmactl* #x22)
(defparameter *antic-chactl* 0)
(defparameter *antic-dlist* 0)
(defparameter *antic-hscrol* 0)
(defparameter *antic-vscrol* 0)
(defparameter *antic-pmbase* 0)
(defparameter *antic-chbase* #xE0)
(defparameter *antic-nmien* 0)
(defparameter *antic-nmist* 0)

(defun gtia-color-rgb (col)
  "GTIA colour COL (HHHH LLL0) as #x00RRGGBB, by src/isa/antic"
  (declare (type u8 col))
  (let ((s (isa.antic:make-screen)))
    (dotimes (i 48) (setf (aref (isa.antic:screen-hues s) i) (aref isa.antic:*hue-weights* i)))
    (setf (aref (isa.antic:screen-colours s) 0) col)
    (isa.antic:screen-step s (isa.antic:screen-insn 2 isa.antic:+blank+))
    (isa.antic:screen-step s (isa.antic:screen-insn 3 isa.antic:+blank+))
    (isa.antic:screen-rgb s)))

;; The picture is 320 x 192, made when a frame ends: ANTIC-RENDER-FRAME walks the display list and says of each line what
;; its kind, its bytes' address and its glyphs' scan line are, and the line is made (LIB:DEFINE-PICTURE-ROWS).

(declaim (type u32 *line-kind* *line-scan* *line-row*))
(defparameter *line-kind* 0)
(defparameter *line-scan* 0)
(defparameter *line-row* 0)

(define-picture-rows a8-rows
  :isa isa.antic:screen :step isa.antic:screen-step :state (isa.antic:make-screen)
  :size (320 192) :x isa.antic::x :y isa.antic::y :colour isa.antic::rgb
  :program (4 k (isa.antic:screen-insn k *line-kind*))
  :values ((isa.antic::kind *line-kind*) (isa.antic::scan *line-scan*) (isa.antic::row *line-row*)
           (isa.antic::glyphs (ash (logand *antic-chbase* #xFC) 8)))
  :memories ((isa.antic::memory 65536 i (mem-read 8 (+ +ram+ i)))
             (isa.antic::hues 48 i (aref isa.antic:*hue-weights* i))
             (isa.antic::colours 4 i (if (= i 0) *gtia-colbk* (aref *gtia-colpf* (- i 1))))))

(defun a8-line (y kind scan row)
  (declare (type u32 y kind scan row))
  (when (< y +screen-h+)
    (setq *line-kind* kind *line-scan* scan *line-row* row)
    (a8-rows-line y))
  nil)

(defun antic-reset ()
  (dotimes (i 4)
    (setf (aref *gtia-colpm* i) 0
          (aref *gtia-colpf* i) 0))
  (setq *gtia-colbk* 0 *gtia-prior* 0 *gtia-gractl* 0 *gtia-consol* #x07
        *antic-dmactl* #x22 *antic-chactl* 0 *antic-dlist* 0
        *antic-hscrol* 0 *antic-vscrol* 0 *antic-pmbase* 0
        *antic-chbase* #xE0 *antic-nmien* 0 *antic-nmist* 0)
  (dotimes (i (* +screen-w+ +screen-h+))
    (setf (aref *a8-rows-picture* i) 0))
  nil)

(defun antic-ram-byte (addr)
  (declare (type u16 addr))
  (mem-read 8 (+ +ram+ addr)))

(defun antic-render-frame ()
  "execute ANTIC's display list from *antic-dlist*, making the picture's 192 lines"
  (let ((dl *antic-dlist*)
        (msc 0)
        (y 0)
        (steps 0))
    (declare (type u16 dl msc) (type u32 y steps))
    (when (/= (logand *antic-dmactl* #x20) 0)
      (loop while (and (< y +screen-h+) (< steps 256)) do
        (setq steps (+ steps 1))
        (let* ((ir (antic-ram-byte dl))
               (mode (logand ir #x0F)))
          (declare (type u8 ir mode))
          (setq dl (wrap 16 (+ dl 1)))
          (cond
            ((= mode 0) ; Blank 1..8 lines
             (dotimes (k (+ (logand (ash ir -4) 7) 1))
               (a8-line y isa.antic:+blank+ 0 0)
               (setq y (+ y 1))))
            ((= mode 1) ; JMP (01h) or JVB (41h)
             (let ((lo (antic-ram-byte dl))
                   (hi (antic-ram-byte (wrap 16 (+ dl 1)))))
               (declare (type u8 lo hi))
               (setq dl (logior lo (ash hi 8)))
               (when (logbitp 6 ir) (return)))) ; JVB ends frame
            (t
             ;; LMS (bit 6): load 16-bit memory scan counter
             (when (logbitp 6 ir)
               (let ((lo (antic-ram-byte dl))
                     (hi (antic-ram-byte (wrap 16 (+ dl 1)))))
                 (declare (type u8 lo hi))
                 (setq msc (logior lo (ash hi 8))
                       dl (wrap 16 (+ dl 2)))))
             (case mode
               (2 (dotimes (row 8) (a8-line (+ y row) isa.antic:+text+ msc row))
                  (setq msc (wrap 16 (+ msc 40)) y (+ y 8)))
               (#xD (a8-line y isa.antic:+four+ msc 0)
                    (a8-line (+ y 1) isa.antic:+four+ msc 0)
                    (setq msc (wrap 16 (+ msc 40)) y (+ y 2)))
               (#xE (a8-line y isa.antic:+four+ msc 0)
                    (setq msc (wrap 16 (+ msc 40)) y (+ y 1)))
               (#xF (a8-line y isa.antic:+two+ msc 0)
                    (setq msc (wrap 16 (+ msc 40)) y (+ y 1)))
               (t (a8-line y isa.antic:+blank+ 0 0)
                  (setq y (+ y 1)))))))))
    ;; the lines that are left, and all of them while DMA is off: the background
    (loop while (< y +screen-h+) do
      (a8-line y isa.antic:+blank+ 0 0)
      (setq y (+ y 1))))
  nil)
