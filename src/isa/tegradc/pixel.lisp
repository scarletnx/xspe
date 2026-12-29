;;;; pixel.lisp - a pixel of a Tegra display controller's windows as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The controller puts up to four windows over a background, the farthest first. A window's pixel takes six steps at most:
;;;; the place in the window and in its source (PLACE), the byte's column and the row in its surface (TURN), the byte in memory
;;;; (PITCH or BLOCK), its bits as a colour (ARGB8888, ABGR8888, RGB565), and that colour over what is there (OPAQUE, OVER,
;;;; PREMULTIPLIED, or FACTORS and MIX). BACK begins with the background and SHOW ends with the panel's colour. The rules are
;;;; those of src/dev/soc/tegra/dc.lisp (TDC-WIN-SAMPLE, FB-RGBA, TDC-BLEND-SLOT), whose sources are named there;
;;;; tests/isa/tegradc judges these against those.
;;;;
;;;; The picture is the panel turned a quarter clockwise, as the console holds it: pixel (X, Y) is the panel's
;;;; (Y, HIGH - 1 - X). The memory is the windows' surfaces, each 4 MiB of 32-bit words from the page that its first byte
;;;; lies in, in the order of the windows from the back.
;;;;
;;;; What a window's registers choose for the whole picture (directions, layout, format, blend) is in the words, so that a
;;;; picture's program has only what it needs; what is a number stays a register. An instruction that reads a window's numbers
;;;; is there four times, since a graph has registers by their number and not at a place that it computes. From the same
;;;; bodies come the processor's code (DCP-STEP) and a graphics chip's graph (DEFINE-PIXEL-NODES).

(in-package :isa.tegradc)

(defconstant +dcp-window-steps+ 6 "the instructions of a window at most")
(defconstant +dcp-steps+ 26 "those of a picture: the background, four windows, the colour")
(defconstant +dcp-window-words+ 1048576 "the words of memory that a window's surface may take")

(defstruct (dcp (:conc-name dcp-))
  (memory (make-array 4194304 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4194304)))
  (px0 (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (py0 (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (px1 (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (py1 (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (srcw (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (srch (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (hinit (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (vinit (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (hinc (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (vinc (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (hoff (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (voff (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (stride (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (base (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (k1 (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (k2 (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (x 0 :type u32) (y 0 :type u32) (high 0 :type u32) (bg 0 :type u32)
  (hit 0 :type u32) (across 0 :type u32) (down 0 :type u32) (u 0 :type u32) (v 0 :type u32)
  (column 0 :type u32) (row 0 :type u32)
  (fsc 0 :type u32) (fdc 0 :type u32) (fsa 0 :type u32) (fda 0 :type u32) (off 0 :type u32) (src 0 :type u32) (acc 0 :type u32) (rgb 0 :type u32))

(defregs dcp
  (memory :count 4194304 :width 32 :doc "the windows' surfaces, 1048576 words each")
  (x :width 13 :storage 32) (y :width 13 :storage 32)
  (high :width 13 :storage 32 :doc "the panel's lines, the picture's pixels a line")
  (bg :width 32 :doc "the background, #xAABBGGRR")
  (px0 :count 4 :width 13 :storage 32 :doc "a window's first column on the panel") (py0 :count 4 :width 13 :storage 32)
  (px1 :count 4 :width 14 :storage 32 :doc "and the one past its last") (py1 :count 4 :width 14 :storage 32)
  (srcw :count 4 :width 15 :storage 32 :doc "the source's last pixel in a line") (srch :count 4 :width 13 :storage 32)
  (hinit :count 4 :width 17 :storage 32 :doc "4.12 fixed point, with the half that rounds") (vinit :count 4 :width 17 :storage 32)
  (hinc :count 4 :width 16 :storage 32) (vinc :count 4 :width 16 :storage 32)
  (hoff :count 4 :width 16 :storage 32 :doc "bytes") (voff :count 4 :width 13 :storage 32 :doc "lines")
  (stride :count 4 :width 16 :storage 32) (base :count 4 :width 12 :storage 32 :doc "where the surface begins in its first page")
  (k1 :count 4 :width 8 :storage 32 :doc "the window's two alphas") (k2 :count 4 :width 8 :storage 32)
  (across :width 13 :storage 32 :doc "the panel's column") (down :width 13 :storage 32 :doc "and its line")
  (hit :width 1 :storage 32 :doc "1: the window has the pixel")
  (u :width 15 :storage 32 :doc "the source's pixel, along the panel's columns") (v :width 15 :storage 32 :doc "and along its lines")
  (column :width 18 :storage 32 :doc "in the surface, bytes") (row :width 16 :storage 32 :doc "in the surface, lines")
  (off :width 22 :storage 32 :doc "the pixel's byte in its window's memory")
  (src :width 32 :doc "the window's pixel, #xAABBGGRR") (acc :width 32 :doc "the windows so far, #xAABBGGRR")
  (fsc :width 8 :storage 32 :doc "what the blend takes of the window's colour") (fdc :width 8 :storage 32 :doc "of the colour so far")
  (fsa :width 8 :storage 32 :doc "of the window's alpha") (fda :width 8 :storage 32 :doc "of the alpha so far")
  (rgb :width 24 :storage 32))

(defisa dcp :width 32 :word 32 :endian :big :state dcp
  :doc "a pixel of a display controller's windows: a step's number, a window's, then what its registers choose")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +dcp-opaque+ 0 "a window's blend: its colour alone")
  (defconstant +dcp-over+ 1 "over what is there by its alpha")
  (defconstant +dcp-premultiplied+ 2 "the same, its colour multiplied by its alpha already")
  (defconstant +dcp-factors+ 3 "by the four factors that its registers choose")
  (defconstant +dcp-back+ 0)
  (defconstant +dcp-show+ #xF0000000)
  (defconstant +dcp-idle+ #xFFFFFFFF "no instruction: the program is over"))

(defmacro for-each-window (name step bits doc &body body)
  "the instruction of STEP (4 bits) for each window, N its number in BODY"
  `(progn ,@(loop for k below 4
                  collect `(definsn dcp ,(intern (format nil "~A-~D" name k)) ,(format nil "~A ~2,'0B ~A" step k bits)
                             (:doc ,(format nil "window ~D: ~A" k doc))
                             ,@(subst k 'n body)))))

(definsn dcp back "0000 00-- ---- ---- ---- ---- ---- ----" (:doc "the panel's pixel, and the background alone")
  (set-reg across (reg y))
  (set-reg down (logand (- (reg high) (+ (reg x) 1)) 8191))
  (set-reg acc (reg bg)))

;;; ---- where the pixel lies ---------------------------------------------------------------------------

(defmacro scaled (d init inc last) "the source's pixel for the window's pixel D: the nearest by a 4.12 step"
  `(min ,last (ash (+ ,init (* ,d ,inc)) -12)))
(for-each-window place "0001" "-- ---- ---- ---- ---- ---- ----"
    "whether it has the pixel, and the source's pixel by the scaling"
  (let* ((px (reg across)) (py (reg down)) (dx (logand (- px (reg px0 n)) 8191)) (dy (logand (- py (reg py0 n)) 8191)))
    (set-reg hit (if (and (>= px (reg px0 n)) (< px (reg px1 n)) (>= py (reg py0 n)) (< py (reg py1 n))) 1 0))
    (set-reg u (scaled dx (reg hinit n) (reg hinc n) (reg srcw n)))
    (set-reg v (scaled dy (reg vinit n) (reg vinc n) (reg srch n)))))
(for-each-window place-unscaled "0010" "-- ---- ---- ---- ---- ---- ----"
    "whether it has the pixel, and the source's, which is the window's own"
  (let* ((px (reg across)) (py (reg down)))
    (set-reg hit (if (and (>= px (reg px0 n)) (< px (reg px1 n)) (>= py (reg py0 n)) (< py (reg py1 n))) 1 0))
    (set-reg u (logand (- px (reg px0 n)) 8191))
    (set-reg v (logand (- py (reg py0 n)) 8191))))

(for-each-window turn "0011" "-- ---- ---- ---- ---- ---- half:1 turned:1 up:1 left:1"
    "the byte's column and the row in its surface: columns for lines where TURNED, and either backwards"
  (let* ((h (if (= turned 1) (reg v) (reg u))) (w (if (= turned 1) (reg u) (reg v)))
         (step (if (= half 1) (ash h 1) (ash h 2))) (hoff (reg hoff n)) (voff (reg voff n)))
    (set-reg column (if (= left 1) (logand (- (max hoff step) step) #xFFFF) (+ hoff step)))
    (set-reg row (if (= up 1) (logand (- (max voff w) w) #x1FFF) (+ voff w)))))

(for-each-window pitch "0100" "-- ---- ---- ---- ---- ---- ----"
    "the byte in memory, its lines one after the other"
  (set-reg off (logand (+ (reg base n) (reg column) (* (logand (reg row) #xFFFF) (reg stride n))) #x3FFFFF)))
(for-each-window block "0101" "-- ---- ---- ---- ---- ---- - tall:3"
    "the byte in memory, in blocks of 2^TALL groups of 64 bytes by 8 lines, a group's bytes in the T210's order"
  (let* ((c (reg column)) (r (reg row)) (gob-row (ash r -3)) (k (min tall 5))
         (blocks (+ (* (ash gob-row (- k)) (ash (+ (reg stride n) 63) -6)) (ash c -6)))
         (gob (+ (ash (logand blocks 8191) k) (logand gob-row (- (ash 1 k) 1)))))
    (set-reg off (logand (+ (reg base n)
                            (ash (logand gob 8191) 9)
                            (logior (ash (logand c 32) 3) (ash (logand r 6) 5) (ash (logand c 16) 1) (ash (logand r 1) 4) (logand c 15)))
                         #x3FFFFF))))

;;; ---- its colour -------------------------------------------------------------------------------------

(defmacro surface-word () "the word of WINDOW's surface that has the pixel" `(reg memory (+ (ash window 20) (ash (reg off) -2))))
(definsn dcp abgr8888 "0110 window:2 -- ---- ---- ---- ---- ---- --01" (:doc "8 bits a channel, red the lowest")
  (set-reg src (surface-word)))
(definsn dcp argb8888 "0110 window:2 -- ---- ---- ---- ---- ---- --10" (:doc "8 bits a channel, blue the lowest")
  (let* ((w (surface-word))) (set-reg src (logior (logand w #xFF00FF00) (logand (ash w -16) #xFF) (ash (logand w #xFF) 16)))))
(definsn dcp rgb565 "0110 window:2 -- ---- ---- ---- ---- ---- --11" (:doc "5, 6 and 5 bits, blue the lowest; opaque")
  (let* ((h (logand (ash (surface-word) (- (* 8 (logand (reg off) 2)))) #xFFFF))
         (r (bit-field h 11 5)) (g (bit-field h 5 6)) (b (bit-field h 0 5)))
    (set-reg src (logior (ash r 3) (ash r -2) (ash (logior (ash g 2) (ash g -4)) 8) (ash (logior (ash b 3) (ash b -2)) 16) #xFF000000))))

;;; ---- over what is there -----------------------------------------------------------------------------

(defmacro mul255 (a b) "A * B / 255, rounded" `(let ((p (+ (* ,a ,b) 128))) (ash (+ p (ash p -8)) -8)))
(defmacro each-colour (form) "FORM, of the channels S of the window and D so far, for red, green and blue, each 255 at most"
  `(logior ,@(loop for at in '(0 8 16)
                   collect `(let ((s (bit-field (reg src) ,at 8)) (d (bit-field (reg acc) ,at 8))) (ash (min 255 ,form) ,at)))))
(defmacro shown (colour) "the windows so far are COLOUR, where this one has the pixel" `(set-reg acc (if (= (reg hit) 1) ,colour (reg acc))))

(definsn dcp opaque "0111 ---- ---- ---- ---- ---- ---- --00" (:doc "the window's colour alone") (shown (reg src)))
(definsn dcp over "0111 ---- ---- ---- ---- ---- ---- --01" (:doc "by the window's alpha")
  (let* ((sa (bit-field (reg src) 24 8)))
    (shown (logior (each-colour (+ (mul255 s sa) (mul255 d (- 255 sa)))) (ash sa 24)))))
(definsn dcp premultiplied "0111 ---- ---- ---- ---- ---- ---- --10" (:doc "by the window's alpha, which its colour has already")
  (let* ((sa (bit-field (reg src) 24 8)))
    (shown (logior (each-colour (+ s (mul255 d (- 255 sa)))) (ash sa 24)))))

(for-each-window factors "1000" "-- ---- ---- da:4 sa:4 dc:4 sc:4"
    "what the blend takes of each, by the registers' four choices"
  (let* ((k1 (reg k1 n)) (k2 (reg k2 n))
         (by-dst (mul255 k1 (bit-field (reg acc) 24 8))) (by-src (mul255 k1 (bit-field (reg src) 24 8))))
    (set-reg fsc (case sc (0 0) (1 255) (2 k1) (3 by-dst) (4 (- 255 by-dst)) (5 by-src) (t 255)))
    (set-reg fdc (case dc (0 0) (1 255) (2 k1) (3 k2) (4 by-dst) (5 (- 255 by-dst)) (6 (- 255 by-src)) (7 (- 255 k1)) (t 0)))
    (set-reg fsa (case sa (0 0) (1 k1) (2 k2) (3 (- 255 by-dst)) (t 255)))
    (set-reg fda (case da (0 0) (1 255) (2 (- 255 by-src)) (3 k2) (t 0)))))
(definsn dcp mix "0111 ---- ---- ---- ---- ---- ---- --11" (:doc "by the four factors")
  (shown (logior (each-colour (+ (mul255 s (reg fsc)) (mul255 d (reg fdc))))
                 (ash (min 255 (+ (mul255 (bit-field (reg src) 24 8) (reg fsa)) (mul255 (bit-field (reg acc) 24 8) (reg fda)))) 24))))

(definsn dcp show "1111 0000 ---- ---- ---- ---- ---- ----" (:doc "the panel's colour")
  (let* ((c (reg acc))) (set-reg rgb (logior (ash (logand c #xFF) 16) (logand c #xFF00) (logand (ash c -16) #xFF)))))

;;; ---- a picture's program ----------------------------------------------------------------------------

(defun dcp-window-insn (k window flags tall format blend choices)
  "instruction K of WINDOW's, +DCP-IDLE+ where it has none. FLAGS: 1 to the left, 2 upwards, 4 columns for lines, 8 in
   blocks (2^TALL groups each), 16 unscaled; FORMAT 1 ARGB8888, 2 ABGR8888, 3 RGB565 (src/dev/video/fb's numbers); BLEND
   +DCP-OPAQUE+ to +DCP-FACTORS+, whose CHOICES are DC_WIN_BLEND_NOMATCH_SELECT's"
  (declare (type u32 k window flags tall format blend choices))
  (let ((at (ash window 26)))
    (declare (type u32 at))
    (case k
      (0 (logior (if (= (logand flags 16) 0) #x10000000 #x20000000) at))
      (1 (logior #x30000000 at (if (= format 3) 8 0) (logand flags 7)))
      (2 (if (= (logand flags 8) 0) (logior #x40000000 at) (logior #x50000000 at (logand tall 7))))
      (3 (logior #x60000000 at (case format (1 2) (2 1) (t 3))))
      (4 (if (= blend +dcp-factors+) (logior #x80000000 at (logand choices #xFFFF)) (logior #x70000000 blend)))
      (5 (if (= blend +dcp-factors+) #x70000003 +dcp-idle+))
      (t +dcp-idle+))))

(defun dcp-illegal (cpu insn)
  (declare (type dcp cpu) (type u32 insn) (ignore cpu))
  (host-write-string "tegradc: no instruction of a pixel has the word ") (host-write-hex insn 8) (host-newline)
  nil)
(define-executor dcp-step dcp :illegal dcp-illegal)
