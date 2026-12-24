;;;; walk.lisp - a primitive's edges walked a quarter row at a time, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ISA RDP-WALK has what is worked out once for a primitive and what is worked out for each quarter row: the edges'
;;;; places in eighths of a pixel, clamped to the scissor with the chip's bit tests, the span of a row and the attributes
;;;; at the major edge (raster.lisp's head). WALK-EDGES counts the quarter rows and says which instruction comes; a word
;;;; is a stage's number above what rules it. A number with a sign is held in two's complement in 32 bits. COVER is
;;;; once a pixel of the span.

(in-package :isa.rdp)

(defmacro walk-words (n) `(make-array ,n :element-type '(unsigned-byte 32) :initial-element 0))

(defstruct (rdpw (:conc-name rdpw-))
  ;; the primitive's edges and attributes, and the scissor
  (flip 0 :type u32) (clip-xh 0 :type u32) (clip-xl 0 :type u32) (prim-dz 0 :type u32)
  (xl 0 :type u32) (xh 0 :type u32) (xm 0 :type u32) (dxldy 0 :type u32) (dxhdy 0 :type u32) (dxmdy 0 :type u32) (dxneg 0 :type u32)
  (ev (walk-words 8) :type (simple-array (unsigned-byte 32) (8))) (edx (walk-words 8) :type (simple-array (unsigned-byte 32) (8)))
  (ede (walk-words 8) :type (simple-array (unsigned-byte 32) (8))) (edy (walk-words 8) :type (simple-array (unsigned-byte 32) (8)))
  ;; what the set-up leaves
  (ddx (walk-words 8) :type (simple-array (unsigned-byte 32) (8))) (cdx (walk-words 5) :type (simple-array (unsigned-byte 32) (5)))
  (cdy (walk-words 5) :type (simple-array (unsigned-byte 32) (5))) (dzpix 0 :type u32) (dzenc 0 :type u32)
  (wv (walk-words 8) :type (simple-array (unsigned-byte 32) (8))) (wdiff (walk-words 8) :type (simple-array (unsigned-byte 32) (8)))
  (wdxh (walk-words 8) :type (simple-array (unsigned-byte 32) (8)))
  ;; the walk
  (xleft 0 :type u32) (xright 0 :type u32) (xleft-inc 0 :type u32) (xright-inc 0 :type u32)
  (major 0 :type u32) (minor 0 :type u32) (under 0 :type u32) (over 0 :type u32)
  (allover 0 :type u32) (allunder 0 :type u32) (allinval 0 :type u32) (far-minor 0 :type u32) (near-major 0 :type u32)
  ;; a row's, for its span
  (sp-major (walk-words 4) :type (simple-array (unsigned-byte 32) (4))) (sp-minor (walk-words 4) :type (simple-array (unsigned-byte 32) (4)))
  (sp-invalid (walk-words 4) :type (simple-array (unsigned-byte 32) (4))) (sp-v (walk-words 2) :type (simple-array (unsigned-byte 32) (2)))
  (unscrx 0 :type u32) (xfrac 0 :type u32) (lx 0 :type u32) (rx 0 :type u32)
  ;; a pixel's
  (x 0 :type u32) (mask 0 :type u32))

(defregs rdpw
  (flip :width 1 :storage 32 :doc "1: the major edge is on the left")
  (clip-xh :width 32 :doc "the scissor's left and right, in quarters of a pixel") (clip-xl :width 32)
  (prim-dz :width 32 :doc "the depth range of a primitive whose Z is the register's")
  (xl :width 32 :doc "the edges' places and slopes, s.16") (xh :width 32) (xm :width 32)
  (dxldy :width 32) (dxhdy :width 32) (dxmdy :width 32) (dxneg :width 1 :storage 32)
  (ev :count 8 :width 32 :doc "R G B A S T W Z at the major edge, and their steps") (edx :count 8 :width 32)
  (ede :count 8 :width 32) (edy :count 8 :width 32)
  (ddx :count 8 :width 32 :doc "the steps a pixel right that the pixels take") (cdx :count 5 :width 32 :doc "R G B A Z, coarse, for the coverage's offset")
  (cdy :count 5 :width 32)
  (dzpix :width 32 :doc "the depth's range over a pixel") (dzenc :width 32 :doc "and its log2")
  (wv :count 8 :width 32 :doc "the attributes at the row, and what brings them to where the span is latched")
  (wdiff :count 8 :width 32) (wdxh :count 8 :width 32)
  (xleft :width 32 :doc "the minor and the major edge at the quarter row, and their step a quarter row") (xright :width 32)
  (xleft-inc :width 32) (xright-inc :width 32)
  (major :width 13 :storage 32 :doc "the edges' places on the quarter row, clamped, in eighths of a pixel") (minor :width 13 :storage 32)
  (under :width 1 :storage 32 :doc "an edge was clamped at the left, at the right") (over :width 1 :storage 32)
  (allover :width 1 :storage 32 :doc "1: every quarter row of this row so far") (allunder :width 1 :storage 32)
  (allinval :width 1 :storage 32)
  (far-minor :width 32 :doc "the row's span, in pixels, so far") (near-major :width 32)
  (sp-major :count 4 :width 32 :doc "each quarter row's edges") (sp-minor :count 4 :width 32)
  (sp-invalid :count 4 :width 8 :storage 32)
  (sp-v :count 2 :width 32 :doc "copy mode: S and T where the span is latched")
  (unscrx :width 32 :doc "the major edge's pixel before the scissor, and its fraction in 1/256") (xfrac :width 32)
  (lx :width 32 :doc "the row's span") (rx :width 32)
  (x :width 32 :doc "a pixel of the span") (mask :width 8 :storage 32 :doc "the samples that it covers"))

(defisa rdp-walk :width 32 :state rdpw :doc "a primitive's edges, walked")

;;; ---- once a primitive -----------------------------------------------------------------------

(definsn rdp-walk gradient "00000000 --------------------- lane:3"
  (:doc "what the pixel pipeline needs of a step: a pixel right (the low bits dropped but for Z), and a row down")
  (let* ((d (if (= lane 7) (reg edx lane) (logand (reg edx lane) #xFFFFFFE0))))
    (set-reg ddx lane d)
    (when (< lane 4)
      (set-reg cdx lane (wrap 32 (sext 13 (ash d -14))))
      (set-reg cdy lane (wrap 32 (sext 13 (ash (reg edy lane) -14)))))
    (when (= lane 4)
      (set-reg cdx lane (wrap 32 (sext 22 (ash (reg edx 7) -10))))
      (set-reg cdy lane (wrap 32 (sext 22 (ash (reg edy 7) -10)))))))

(definsn rdp-walk depth-range "00000001 ----------------------- prim:1"
  (:doc "the depth's range over a pixel: the register's, or (PRIM 0) from Z's steps")
  (let* ((dy (ash (reg edy 7) -16)) (dx (ash (reg edx 7) -16))
         (sum (+ (if (logbitp 15 dy) (logand (lognot dy) #x7FFF) dy) (if (logbitp 15 dx) (logand (lognot dx) #x7FFF) dx)))
         (dz (if (= prim 1) (reg prim-dz) (normalize-dz (logand sum #xFFFF)))))
    (set-reg dzpix dz)
    (set-reg dzenc (log2-16 (logand dz #xFFFF)))))

(definsn rdp-walk attribute "00000010 ------------------- offset:1 - lane:3"
  (:doc "an attribute at the walk's start. It is given at the top of the first row but wanted at the quarter row where the span
         is latched: where that is the last one (OFFSET), three quarters of a row down the edge")
  (let* ((deh (logand (reg ede lane) #xFFFFFE00)) (dyh (logand (reg edy lane) #xFFFFFE00))
         (deh4 (wrap 32 (ash (sext 32 deh) -2))) (dyh4 (wrap 32 (ash (sext 32 dyh) -2))))
    (set-reg wdiff lane (if (= offset 1) (wrap 32 (+ (- deh deh4 dyh) dyh4)) 0))
    (set-reg wdxh lane (logand (wrap 32 (ash (sext 32 (reg edx lane)) -8)) #xFFFFFFFE))
    (set-reg wv lane (reg ev lane))))

(definsn rdp-walk begin "00000011 ------------------------" (:doc "the walk begins on the major and the upper minor edge")
  (set-reg xright (logand (reg xh) #xFFFFFFFE))
  (set-reg xleft (logand (reg xm) #xFFFFFFFE))
  (set-reg xright-inc (logand (wrap 32 (ash (sext 32 (reg dxhdy)) -2)) #xFFFFFFFE))
  (set-reg xleft-inc (logand (wrap 32 (ash (sext 32 (reg dxmdy)) -2)) #xFFFFFFFE)))

;;; ---- a quarter row --------------------------------------------------------------------------

(definsn rdp-walk lower "00000100 ------------------------" (:doc "at YM the minor edge becomes the lower one")
  (set-reg xleft (logand (reg xl) #xFFFFFFFE))
  (set-reg xleft-inc (logand (wrap 32 (ash (sext 32 (reg dxldy)) -2)) #xFFFFFFFE)))

(definsn rdp-walk row "00000101 ------------------------" (:doc "a row of four quarter rows begins")
  (set-reg far-minor (if (= (reg flip) 1) 0 #x7FFFFFFF))
  (set-reg near-major (if (= (reg flip) 1) #x7FFFFFFF 0))
  (set-reg allover 1) (set-reg allunder 1) (set-reg allinval 1))

(definsn rdp-walk edge "00000110 ----------------------- side:1"
  (:doc "an edge's place (SIDE 0 the major, 1 the minor) in eighths of a pixel (quarters, the lowest bit 'and a bit more'),
         clamped to the scissor. The place is s11.16; the comparisons look at its bits as the chip does")
  (let* ((v (if (= side 0) (reg xright) (reg xleft)))
         (sticky (if (/= (logand (ash v -1) #x1FFF) 0) 1 0))
         (near (logior (logand (ash v -13) #x1FFE) sticky))
         (lo (wrap 32 (ash (reg clip-xh) 1))) (hi (wrap 32 (ash (reg clip-xl) 1)))
         (under (if (or (logbitp 27 v) (and (< near lo) (not (logbitp 26 v)))) 1 0))
         (inside (if (= under 1) lo (logior (logand (ash v -13) #x3FFE) sticky)))
         (over (if (or (logbitp 13 inside) (>= (logand inside #x1FFF) hi)) 1 0))
         (at (logand (if (= over 1) hi inside) #x1FFF)))
    (if (= side 0) (set-reg major at) (set-reg minor at))
    (set-reg under under) (set-reg over over)
    (set-reg allover (logand (reg allover) over))
    (set-reg allunder (logand (reg allunder) under))))

(definsn rdp-walk quarter "00000111 --------------------- outside:1 spix:2"
  (:doc "the quarter row SPIX: its edges, and nothing on it where it is outside YH and YL or they have crossed")
  (let* ((flip (reg flip)) (ql (sext 14 (bit-field (reg xleft) 14 14))) (qr (sext 14 (bit-field (reg xright) 14 14)))
         (invalid (if (or (= outside 1) (if (= flip 1) (< ql qr) (< qr ql))) 1 0))
         (mi (ash (reg minor) -3)) (ma (ash (reg major) -3)))
    (set-reg sp-major spix (reg major))
    (set-reg sp-minor spix (reg minor))
    (set-reg sp-invalid spix invalid)
    (set-reg allinval (logand (reg allinval) invalid))
    (when (= invalid 0)
      (set-reg far-minor (if (= flip 1) (if (> mi (reg far-minor)) mi (reg far-minor)) (if (< mi (reg far-minor)) mi (reg far-minor))))
      (set-reg near-major (if (= flip 1) (if (< ma (reg near-major)) ma (reg near-major)) (if (> ma (reg near-major)) ma (reg near-major)))))))

(definsn rdp-walk latch "00001000 ------------------------" (:doc "the span is latched: the major edge's pixel and fraction")
  (set-reg unscrx (wrap 32 (sext 12 (ash (reg xright) -16))))
  (set-reg xfrac (logand (ash (reg xright) -8) #xFF)))

(definsn rdp-walk latch-texture "00001001 ----------------------- which:1"
  (:doc "copy mode takes S (WHICH 0) or T there; the others' start is the span's to find")
  (let* ((a (+ 4 which))
         (sum (+ (logand (reg wv a) #xFFFFFE00) (reg wdiff a) (- 0 (wrap 32 (* (reg xfrac) (reg wdxh a)))))))
    (set-reg sp-v which (logand (wrap 32 sum) #xFFFFFC00))))

(definsn rdp-walk row-end "00001010 ------------------------" (:doc "the row's span")
  (set-reg lx (reg far-minor))
  (set-reg rx (reg near-major)))

(definsn rdp-walk advance "00001011 ------------------------" (:doc "the attributes a row down the major edge")
  (dotimes (a 8) (set-reg wv a (wrap 32 (+ (reg wv a) (reg ede a))))))

(definsn rdp-walk step "00001100 ------------------------" (:doc "the edges a quarter row down")
  (set-reg xleft (wrap 32 (+ (reg xleft) (reg xleft-inc))))
  (set-reg xright (wrap 32 (+ (reg xright) (reg xright-inc)))))

;;; ---- a pixel --------------------------------------------------------------------------------

(defmacro left-cvg (x fmask) `(logand (ash #xF (- (ash (+ (logand ,x 7) 1) -1))) ,fmask))
(defmacro right-cvg (x fmask) `(logand (ash #xF0 (- (ash (+ (logand ,x 7) 1) -1))) ,fmask))

(definsn rdp-walk cover "00001101 ------------------------"
  (:doc "the pixel's samples, two each quarter row: none outside the edges, and in an edge's own pixel those on its inner
         side")
  (let ((x (sext 32 (reg x))) (flip (= (reg flip) 1)) (mask #xFF))
    (declare (type s32 x) (type u32 mask))
    (dotimes (i 4)
      (let* ((fmask (if (logbitp 0 i) 5 #xA)) (shift (if (< i 2) 4 0))
             (clear (logand (lognot (ash fmask shift)) #xFF)))
        (if (= (reg sp-invalid i) 1)
            (setq mask (logand mask clear))
            (let* ((left (sext 32 (if flip (reg sp-major i) (reg sp-minor i))))
                   (right (sext 32 (if flip (reg sp-minor i) (reg sp-major i))))
                   (li (ash left -3)) (ri (ash right -3)))
              (when (or (<= x li) (>= x ri)) (setq mask (logand mask clear)))
              (cond ((> ri li)
                     (when (= x li) (setq mask (logior mask (ash (left-cvg left fmask) shift))))
                     (when (= x ri) (setq mask (logior mask (ash (right-cvg right fmask) shift)))))
                    ((and (= ri li) (= x li))
                     (setq mask (logior mask (ash (logand (left-cvg left fmask) (right-cvg right fmask)) shift))))))))) 
    (set-reg mask mask)))

(define-executor rdp-walk-step rdp-walk)

;;; ---- the hand-over to the primitive's context -------------------------------------------------

(defun rdp-walk-begin (rdp s)
  "the primitive's edges into the walk's registers, the set-up, and what it leaves into the context"
  (declare (type rdp rdp) (type rdpw s))
  (let ((px (rdp-px rdp)))
    (setf (rdpw-flip s) (px-flip px) (rdpw-clip-xh s) (wrap 32 (px-clip-xh px)) (rdpw-clip-xl s) (wrap 32 (px-clip-xl px))
          (rdpw-prim-dz s) (wrap 32 (rdp-prim-dz rdp))
          (rdpw-xl s) (wrap 32 (px-e-xl px)) (rdpw-xh s) (wrap 32 (px-e-xh px)) (rdpw-xm s) (wrap 32 (px-e-xm px))
          (rdpw-dxldy s) (wrap 32 (px-e-dxldy px)) (rdpw-dxhdy s) (wrap 32 (px-e-dxhdy px)) (rdpw-dxmdy s) (wrap 32 (px-e-dxmdy px))
          (rdpw-dxneg s) (px-e-dxneg px))
    (dotimes (k 8)
      (setf (aref (rdpw-ev s) k) (wrap 32 (aref (px-e-v px) k)) (aref (rdpw-edx s) k) (wrap 32 (aref (px-e-dx px) k))
            (aref (rdpw-ede s) k) (wrap 32 (aref (px-e-de px) k)) (aref (rdpw-edy s) k) (wrap 32 (aref (px-e-dy px) k))))
    (dotimes (k 8) (rdp-walk-step s k))
    (rdp-walk-step s (logior #x01000000 (if (on (px-z-prim px)) 1 0)))
    (let ((offset (if (= (logxor (px-e-dxneg px) (px-flip px)) 0) #x10 0)))
      (dotimes (k 8) (rdp-walk-step s (logior #x02000000 offset k))))
    (rdp-walk-step s #x03000000)
    (dotimes (k 8)
      (setf (aref (px-d-dx px) k) (sext 32 (aref (rdpw-ddx s) k)) (aref (px-wdiff px) k) (sext 32 (aref (rdpw-wdiff s) k))
            (aref (px-wdxh px) k) (sext 32 (aref (rdpw-wdxh s) k)) (aref (px-wv px) k) (aref (rdpw-wv s) k)))
    (dotimes (k 5)
      (setf (aref (px-c-dx px) k) (sext 32 (aref (rdpw-cdx s) k)) (aref (px-c-dy px) k) (sext 32 (aref (rdpw-cdy s) k))))
    (setf (px-dzpix px) (sext 32 (rdpw-dzpix s)) (px-dzenc px) (rdpw-dzenc s)))
  nil)

(defun rdp-walk-row (rdp s)
  "a finished row's span into the context, for what draws it"
  (declare (type rdp rdp) (type rdpw s))
  (let ((px (rdp-px rdp)))
    (dotimes (i 4)
      (setf (aref (px-sp-major px) i) (sext 32 (aref (rdpw-sp-major s) i)) (aref (px-sp-minor px) i) (sext 32 (aref (rdpw-sp-minor s) i))
            (aref (px-sp-invalid px) i) (aref (rdpw-sp-invalid s) i)))
    (dotimes (i 2) (setf (aref (px-sp-v px) (+ 4 i)) (sext 32 (aref (rdpw-sp-v s) i))))
    (dotimes (k 8) (setf (aref (px-wv px) k) (aref (rdpw-wv s) k)))
    (setf (px-sp-lx px) (sext 32 (rdpw-lx s)) (px-sp-rx px) (sext 32 (rdpw-rx s))
          (px-sp-unscrx px) (sext 32 (rdpw-unscrx s)) (px-sp-xfrac px) (rdpw-xfrac s)))
  nil)

(defun rdp-cover (rdp s lo hi)
  "the coverage masks of pixels LO..HI of the span into PX-CVGBUF"
  (declare (type rdp rdp) (type rdpw s) (type s32 lo hi))
  (let* ((px (rdp-px rdp)) (buf (px-cvgbuf px)))
    (setf (rdpw-flip s) (px-flip px))
    (dotimes (i 4)
      (setf (aref (rdpw-sp-major s) i) (wrap 32 (aref (px-sp-major px) i)) (aref (rdpw-sp-minor s) i) (wrap 32 (aref (px-sp-minor px) i))
            (aref (rdpw-sp-invalid s) i) (aref (px-sp-invalid px) i)))
    (loop for k from lo to hi do
      (setf (rdpw-x s) (wrap 32 k))
      (rdp-walk-step s #x0D000000)
      (setf (aref buf (- k lo)) (rdpw-mask s))))
  nil)
