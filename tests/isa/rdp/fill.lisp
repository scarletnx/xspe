;;;; fill.lisp - fill and copy mode's pixels as instructions (src/isa/rdp/fill.lisp) against how they were written by hand,
;;;; on random spans and texels: what they leave in RDRAM and its hidden bits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rdp)

;;; ---- the old text ---------------------------------------------------------------------------------------

(defun old-fill-word (rdp row wd m)
  "one 64-bit word WD of a row at ROW of fill colour under byte mask M (bit 7 the first byte);
   a byte's ninth bit follows bit 0 of the 16-bit lane written"
  (declare (type rdp rdp) (type u32 row) (type s32 wd) (type u8 m))
  (let* ((px (rdp-px rdp)) (fill (rdp-fill-color rdp)))
    (dotimes (b 8)
      (when (and (logbitp (- 7 b) m) (< (+ (* wd 2) (ash b -2)) (px-fb-width px)))
        (let ((a (logand (+ row (* wd 8) b) #xFFFFFF)))
          (if (< a (rdp-rdram-size rdp))
              (progn
                (mem-write 8 a (ldb (byte 8 (- 24 (* 8 (logand b 3)))) fill))
                (with-pair rdp (pair-written a))
                (let ((lane (ldb (byte 1 (if (logbitp 1 b) 0 16)) fill))
                      (which (if (logbitp 0 a) 1 2)) (i (ash a -1)))
                  (set-hid i (if (= lane 1) (logior (hid i) which) (logand (hid i) (logxor #xFF which))))))
              (rdp-gap rdp +gap-beyond+)))))
    nil))

;; the queue the old text kept in the RDP
(defstruct (oldq (:conc-name oldq-))
  (count (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (first (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (last (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (len 0 :type u8))

(defvar *oldq* (make-oldq))
(declaim (type oldq *oldq*))

(defun old-fill-q-push (count first last reader-waiting)
  "a line of masks into the queue: a fourth pushes the oldest out, unless that one has masks and
   this step also writes memory (then it is written first)"
  (declare (type u8 count first last reader-waiting))
  (let* ((q *oldq*) (c (oldq-count q)) (f (oldq-first q)) (l (oldq-last q)))
    (when (and (= (oldq-len q) 3) (not (and (on reader-waiting) (/= (aref c 0) 0))))
      (dotimes (i 2)
        (setf (aref c i) (aref c (+ i 1)) (aref f i) (aref f (+ i 1)) (aref l i) (aref l (+ i 1))))
      (setf (oldq-len q) 2))
    (let ((n (oldq-len q)))
      (setf (aref c n) count (aref f n) first (aref l n) last (oldq-len q) (+ n 1)))
    nil))

(defun old-fill-line-out (rdp y lx rx j)
  "the oldest queued line into slot J of the span (Y, LX..RX), and off the queue; nothing if
   none is queued"
  (declare (type rdp rdp) (type s32 y lx rx j))
  (let* ((px (rdp-px rdp)) (q *oldq*) (c (oldq-count q)) (f (oldq-first q)) (l (oldq-last q)))
    (when (> (oldq-len q) 0)
      (let ((count (aref c 0)) (first (aref f 0)) (last (aref l 0))
            (top (ash rx -1)) (first-word (ash lx -1))
            (row (wrap 32 (+ (px-fb-addr px) (* y (px-fb-width px) 4)))))
        (dotimes (i (- (oldq-len q) 1))
          (setf (aref c i) (aref c (+ i 1)) (aref f i) (aref f (+ i 1)) (aref l i) (aref l (+ i 1))))
        (setf (oldq-len q) (- (oldq-len q) 1))
        (block words
          (dotimes (i count)
            (let ((wd (- top (* 8 j) i)) (m #xFF))
              (declare (type u8 m))
              (when (< wd first-word) (return-from words))
              (when (= i 0) (setq m (logand m (ash #xFF (- first)))))
              (when (= i (- count 1)) (setq m (logand m (ash #xFF (- 7 last)))))
              (old-fill-word rdp row wd m))))))
    nil))

(defun old-fill-span-queued (rdp y lx rx unscrx)
  "a span of a fill-mode triangle written the way the RDP writes it"
  (declare (type rdp rdp) (type s32 y lx rx unscrx))
  (let ((px (rdp-px rdp)))
    ;; a span of one pixel has no masks of its own: it writes the last byte of its word when
    ;; the span before was two words long (seen on the console)
    (when (= lx rx)
      (when (>= (px-fill-prev-words px) 2)
        (old-fill-word rdp (wrap 32 (+ (px-fb-addr px) (* y (px-fb-width px) 4))) (ash rx -1) 1))
      (setf (px-fill-prev-words px) 1)
      (return-from old-fill-span-queued nil))
    (let* ((s (+ (* 4 rx) 3)) (e (* 4 (- (* 2 rx) lx)))
           (slots (+ (truncate (+ (- (ash rx -1) (ash lx -1)) 1) 8) 1))
           (beyond (- unscrx rx)))
      (declare (type s32 e slots))
      ;; cut by the scissor on the right: the walk runs on a word for every two pixels the edge
      ;; lies beyond, and memory is written in one burst fewer
      (when (> beyond 0)
        (setq e (+ e (* 8 (truncate (+ beyond 1) 2))) slots (- slots 1)))
      (let* ((masks (+ (- (ash e -3) (ash s -3)) 1)) (lines (+ (truncate masks 8) 1)))
        (loop for j from 0 while (or (< j lines) (< j slots)) do
          (when (< j lines)
            (let ((left (- masks (* 8 j))))
              (old-fill-q-push (min left 8) (if (= j 0) (logand s 7) 0) (if (<= left 8) (logand e 7) 7)
                           (bool (< j slots)))))
          (when (< j slots)
            (old-fill-line-out rdp y lx rx j))))
      (setf (px-fill-prev-words px) (+ (- (ash rx -1) (ash lx -1)) 1)
            (px-fl-y px) y (px-fl-lx px) lx (px-fl-rx px) rx (px-fl-drawn px) 1))
    nil))


(defun old-copy-pixel (rdp x y s tt k)
  "copy mode: texel K of the step at (S, TT) to (X, Y) untouched; with alpha compare a texel of
   alpha 0 is not written"
  (declare (type rdp rdp) (type s32 x y s tt) (type u8 k))
  (let* ((px (rdp-px rdp)) (tp (px-tp px)) (index (+ (* y (px-fb-width px)) x)))
    (tex-copy rdp (px-tile px) (sext 16 s) (sext 16 tt) k 0)
    (unless (and (on (px-alpha-cmp px)) (= (aref tp 3) 0))
      (let ((r (aref tp 0)) (g (aref tp 1)) (b (aref tp 2)) (a (aref tp 3)))
        (cond ((= (px-fb-size px) +siz-16+)
               (let ((v (wrap 16 (logior (ash (ash r -3) 11) (ash (ash g -3) 6) (ash (ash b -3) 1) (if (>= a 128) 1 0)))))
                 (store16 rdp (wrap 32 (+ (px-fb-addr px) (* index 2))) v (if (logbitp 0 v) 3 0))))
              ((= (px-fb-size px) +siz-8+)
               (store8 rdp (wrap 32 (+ (px-fb-addr px) index)) (wrap 8 r)))))
      (setf (rdp-pixels rdp) (wrap 64 (+ (rdp-pixels rdp) 1))))
    nil))
;;; ---- the random spans and texels ---------------------------------------------------------------------------

(defconstant +at+ #x10000 "where the colour image of the test lies")
(defconstant +window+ 4096 "the bytes of it that are looked at")

(defvar *seed* #x853C49E6748FEA9B)
(declaim (type u64 *seed*))
(defun any64 ()
  (setq *seed* (logxor *seed* (wrap 64 (ash *seed* 13))))
  (setq *seed* (logxor *seed* (ash *seed* -7)))
  (setq *seed* (logxor *seed* (wrap 64 (ash *seed* 17)))))
(defun below (n)
  (declare (type u32 n))
  (wrap 32 (mod (ash (any64) -20) n)))

(defun clear-window ()
  (dotimes (i +window+) (mem-write 8 (+ +at+ i) 0))
  (dotimes (i (ash +window+ -1)) (set-hid (+ (ash +at+ -1) i) 0))
  nil)

(defun window-hash (rdp)
  "all of the window, its hidden bits, the pixels counted and the gaps met past the end"
  (declare (type rdp rdp))
  (let ((h (rdp-pixels rdp)))
    (declare (type u64 h))
    (macrolet ((mix (v) `(setq h (wrap 64 (+ (wrap 64 (* h #x100000001B3)) (wrap 64 ,v))))))
      (dotimes (i +window+) (mix (mem-read 8 (+ +at+ i))))
      (dotimes (i (ash +window+ -1)) (mix (hid (+ (ash +at+ -1) i))))
      (mix (aref (rdp-gaps rdp) +gap-beyond+)))
    h))

(defun random-texture (rdp)
  (dotimes (i 4096) (setf (aref (rdp-tmem rdp) i) (wrap 8 (any64))))
  (dotimes (k 8)
    (setf (aref (rdp-t-format rdp) k) (below 5) (aref (rdp-t-size rdp) k) (below 4) (aref (rdp-t-line rdp) k) (below 64)
          (aref (rdp-t-tmem rdp) k) (below 512) (aref (rdp-t-palette rdp) k) (below 16)))
  (setf (rdp-other-modes rdp) (logand (any64) #x00FFC00000000000))
  nil)

(defvar *a* (make-rdp))
(declaim (type rdp *a*))

(defun one (rdp what)
  "one random span or pixel by the old text or by instructions, on the window -> what it left"
  (declare (type rdp rdp) (type u32 what))
  (let* ((px (rdp-px rdp)) (seed *seed*) (old (< what 3)) (kind (mod what 3)))
    (declare (type u64 seed))
    (clear-window)
    (setf (rdp-pixels rdp) 0 (aref (rdp-gaps rdp) +gap-beyond+) 0 (oldq-len *oldq*) 0 (rdpf-queued *fill*) 0 (px-fill-prev-words px) (below 4)
          (px-fb-addr px) +at+ (px-fb-width px) (+ 1 (below 64)) (px-fb-size px) (if (= (below 4) 0) (below 4) (+ 1 (below 2)))
          (rdp-fill-color rdp) (logand (any64) #xFFFFFFFF)
          (rdp-rdram-size rdp) (if (= (below 4) 0) (+ +at+ (below 2048)) #x800000))
    (cond
      ((= kind 0)
       (dotimes (n 6)
         (let* ((y (below 8)) (lx (below 40)) (rx (if (= (below 5) 0) lx (+ lx (below 70))))
                (unscrx (if (= (below 3) 0) (+ rx (below 20)) (- rx (below 3)))))
           (declare (type s32 y lx rx unscrx))
           (if old (old-fill-span-queued rdp y lx rx unscrx) (fill-span-queued rdp y lx rx unscrx)))))
      ((= kind 1)
       (dotimes (n 40)
         (let ((wd (below 40)) (m (below 256)) (row (+ +at+ (below 512))))
           (if old (old-fill-word rdp row wd m) (fill-word rdp row wd m)))))
      (t
       ;; a texture of its own each time, so that every format is met with and without the palette
       (random-texture rdp)
       (setf (px-tile px) (below 8) (px-alpha-cmp px) (below 2))
       (dotimes (n 60)
         (let ((x (below 64)) (y (below 16)) (s (below 2048)) (tt (below 2048)) (k (below 4)))
           (if old (old-copy-pixel rdp x y s tt k) (copy-pixel rdp x y s tt k))))))
    (window-hash rdp)))

(define-entry main "main" ()
  (let ((rdp *a*) (bad 0) (sum 0))
    (declare (type u32 bad) (type u64 sum))
    (random-texture rdp)
    (dotimes (n 90)
      (let ((seed *seed*) (a 0) (b 0))
        (declare (type u64 seed a b))
        (setq a (one rdp (mod n 3)))
        (setq *seed* seed)
        (setq b (one rdp (+ 3 (mod n 3))))
        (unless (= a b) (setq bad (+ bad 1)))
        (setq sum (logxor sum (wrap 64 (+ a n))))))
    (host-write-string "rdp fill: 90 cases, sum ") (host-write-hex sum 16)
    (host-write-string ", differ ") (host-write-udec bad) (host-newline)
    bad))
