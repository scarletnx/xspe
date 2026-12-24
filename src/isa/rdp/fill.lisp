;;;; fill.lisp - the pixels of fill and copy mode, and a fill-mode triangle's span and its queue of lines as the chip writes
;;;; them, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ISA RDP-FILL works out what is written; raster.lisp writes it, since a write of RDRAM also sets the hidden bits,
;;;; tells a card's side and meets a gap past the end. A word is a stage's number above what rules it.

(in-package :isa.rdp)

(defstruct (rdpf (:conc-name rdpf-))
  ;; copy mode: a texel
  (r 0 :type u32) (g 0 :type u32) (b 0 :type u32) (a 0 :type u32) (alpha-cmp 0 :type u32)
  ;; fill: the register, and a byte's lane
  (fill 0 :type u32) (value 0 :type u32) (bit 0 :type u32) (which 0 :type u32) (keep 0 :type u32)
  ;; a fill-mode triangle's span
  (lx 0 :type u32) (rx 0 :type u32) (unscrx 0 :type u32)
  (from 0 :type u32) (to 0 :type u32) (masks 0 :type u32) (lines 0 :type u32) (slots 0 :type u32)
  (count 0 :type u32) (first 0 :type u32) (last 0 :type u32) (mask 0 :type u32)
  ;; the lines of masks that wait to be written, the oldest first, and how many
  (queue (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (queued 0 :type u32))

(defregs rdpf
  (r :width 32 :doc "copy mode's texel; of a YUV tile U and V are signed") (g :width 32) (b :width 32) (a :width 32)
  (alpha-cmp :width 1 :storage 32)
  (fill :width 32 :doc "the fill register") (value :width 16 :storage 32 :doc "what a pixel or a byte is written as")
  (bit :width 1 :storage 32 :doc "the hidden bits' value of a byte's lane") (which :width 2 :storage 32 :doc "and which of the two bits")
  (keep :width 1 :storage 32 :doc "1: the pixel is written")
  (lx :width 32 :doc "a span's ends and the major edge's pixel before the scissor") (rx :width 32) (unscrx :width 32)
  (from :width 32 :doc "the span's first and last byte, counted as if it ran the other way") (to :width 32)
  (masks :width 32 :doc "its 64-bit words, and the lines and slots of eight") (lines :width 32) (slots :width 32)
  (count :width 8 :storage 32 :doc "a line of masks: its words, and the first and last byte") (first :width 3 :storage 32)
  (last :width 3 :storage 32)
  (mask :width 8 :storage 32 :doc "the byte mask of a word, bit 7 the first byte")
  (queue :count 4 :width 14 :storage 32 :doc "the lines of masks that wait, the oldest first: count, first << 8, last << 11")
  (queued :width 3 :storage 32))

(defisa rdp-fill :width 32 :state rdpf :doc "what fill and copy mode write")

(definsn rdp-fill copy-16 "00000000 ------------------------"
  (:doc "a texel into a 16-bit image, 5 5 5 1, its last bit as both hidden bits. A YUV
         tile's V below 0 sets every bit of red, as our text has it (unverified); with alpha compare one of alpha 0 is not
         written")
  (let ((v (wrap 16 (logior (ash (ash (sext 32 (reg r)) -3) 11) (ash (ash (sext 32 (reg g)) -3) 6) (ash (ash (sext 32 (reg b)) -3) 1)
                             (if (>= (reg a) 128) 1 0)))))
    (set-reg value v)
    (set-reg which (if (logbitp 0 v) 3 0))
    (set-reg keep (if (and (= (reg alpha-cmp) 1) (= (reg a) 0)) 0 1))))

(definsn rdp-fill copy-8 "00000001 ------------------------" (:doc "into an 8-bit image: the texel's R")
  (set-reg value (logand (reg r) #xFF))
  (set-reg keep (if (and (= (reg alpha-cmp) 1) (= (reg a) 0)) 0 1)))

(definsn rdp-fill byte "00000010 --------------------- odd:1 b:2"
  (:doc "byte B of a word of the fill register, and what its lane of 16 bits says for the ninth bit, at an ODD address the
         second byte's")
  (set-reg value (logand (ash (reg fill) (- (- 24 (* 8 b)))) #xFF))
  (set-reg bit (ldb (byte 1 (if (logbitp 1 b) 0 16)) (reg fill)))
  (set-reg which (if (= odd 1) 1 2)))

;;; ---- a fill-mode triangle's span --------------------------------------------------------------

(definsn rdp-fill span "00000011 ------------------------"
  (:doc "from the right end leftwards in slots of eight words, the bytes of each from a line of masks; the masks run as if the
         span went the other way ([AETHER64] fill_span_queued, measured against snapper64's captures). Cut by the scissor on
         the right the walk runs a word on for every two pixels beyond, and one burst less is written")
  (let* ((lx (sext 32 (reg lx))) (rx (sext 32 (reg rx))) (unscrx (sext 32 (reg unscrx)))
         (from (+ (* 4 rx) 3)) (to (* 4 (- (* 2 rx) lx)))
         (slots (+ (truncate (+ (- (ash rx -1) (ash lx -1)) 1) 8) 1))
         (beyond (- unscrx rx)))
    (declare (type s32 lx rx unscrx from to slots beyond))
    (when (> beyond 0)
      (setq to (+ to (* 8 (truncate (+ beyond 1) 2))) slots (- slots 1)))
    (let* ((masks (+ (- (ash to -3) (ash from -3)) 1)))
      (declare (type s32 masks))
      (set-reg from (wrap 32 from)) (set-reg to (wrap 32 to)) (set-reg slots (wrap 32 slots))
      (set-reg masks (wrap 32 masks)) (set-reg lines (wrap 32 (+ (truncate masks 8) 1))))))

(definsn rdp-fill line "00000100 ---------------- j:8" (:doc "line J of the span's masks")
  (let ((left (- (sext 32 (reg masks)) (* 8 j))))
    (declare (type s32 left))
    (set-reg count (wrap 8 (if (< left 8) left 8)))
    (set-reg first (if (= j 0) (logand (reg from) 7) 0))
    (set-reg last (if (<= left 8) (logand (reg to) 7) 7))))

(definsn rdp-fill word-mask "00000101 ---------------- i:8"
  (:doc "word I of the line in a slot: the first and the last word of the line are cut at their ends")
  (let ((m #xFF))
    (declare (type u32 m))
    (when (= i 0) (setq m (logand m (ash #xFF (- (reg first))))))
    (when (= i (- (reg count) 1)) (setq m (logand m (wrap 32 (ash #xFF (- 7 (reg last)))))))
    (set-reg mask (logand m #xFF))))

;;; ---- the queue of lines ------------------------------------------------------------------------

(defmacro drop-oldest ()
  '(progn (set-reg queue 0 (reg queue 1)) (set-reg queue 1 (reg queue 2)) (set-reg queue 2 (reg queue 3))))

(definsn rdp-fill push "00000110 ----------------------- reader:1"
  (:doc "the line in COUNT, FIRST and LAST into the queue: a fourth pushes the oldest out, unless that one has masks and this
         step also writes memory (READER; then it is written first)")
  (let ((n (reg queued)))
    (declare (type u32 n))
    (when (and (= n 3) (not (and (= reader 1) (/= (logand (reg queue 0) #xFF) 0))))
      (drop-oldest)
      (setq n 2))
    (set-reg queue n (logior (reg count) (ash (reg first) 8) (ash (reg last) 11)))
    (set-reg queued (+ n 1))))

(definsn rdp-fill pop "00000111 ------------------------"
  (:doc "the oldest line off the queue into COUNT, FIRST and LAST; a count of 0 where none waits")
  (if (= (reg queued) 0)
      (set-reg count 0)
      (let ((v (reg queue 0)))
        (set-reg count (logand v #xFF)) (set-reg first (logand (ash v -8) 7)) (set-reg last (logand (ash v -11) 7))
        (drop-oldest)
        (set-reg queued (- (reg queued) 1)))))

(define-executor rdp-fill-step rdp-fill)
