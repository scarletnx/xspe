;;;; letters.lisp - the menu's words: a font of the machine's own, its glyphs drawn once a size and kept.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The font files are read from the machine (OPEN-FACE: lib's TrueType reader), regular and bold. A glyph is drawn
;;;; when it is first shown and kept with its size and face; when the room or the table is full, all are forgotten and
;;;; drawn again as they come. With no font the letters are the C menu's 5 by 8 ones (font.h), ASCII alone, each of
;;;; their dots as large as fits the size. The text is UTF-8. A line that is too wide ends in three points (TEXT-FIT),
;;;; as the C menu has it (tools/gui/ftlay.c).
(in-package :gui.xmb)

(defconstant face-regular 0)
(defconstant face-bold 1)
(defconstant glyph-slots 2048 "the glyphs kept, a power of two; at most three quarters are in use")
(defconstant glyph-room #x100000 "the bytes for their pictures")

(defparameter *regular* (make-ttf))
(defparameter *bold* (make-ttf))
(declaim (type u32 *faces* *glyph-at* *glyph-end* *glyph-used* *glyphs-dropped*)
         (type (simple-array u32 (2048)) *gl-key* *gl-at*)
         (type (simple-array u16 (2048)) *gl-w* *gl-h* *gl-adv*) (type (simple-array s16 (2048)) *gl-left* *gl-top*))
(defparameter *faces* 0)                ; bit F: the face F is there
(defparameter *glyph-at* 0)             ; where the next picture goes, and the room's end
(defparameter *glyph-end* 0)
(defparameter *glyph-used* 0)
(defparameter *glyphs-dropped* 0)       ; the times that all were forgotten
(defparameter *gl-key* (make-array 2048 :element-type 'u32 :initial-element 0)) ; GLYPH-KEY, 0: a free slot
(defparameter *gl-at* (make-array 2048 :element-type 'u32 :initial-element 0))
(defparameter *gl-w* (make-array 2048 :element-type 'u16 :initial-element 0))
(defparameter *gl-h* (make-array 2048 :element-type 'u16 :initial-element 0))
(defparameter *gl-adv* (make-array 2048 :element-type 'u16 :initial-element 0))
(defparameter *gl-left* (make-array 2048 :element-type 's16 :initial-element 0))
(defparameter *gl-top* (make-array 2048 :element-type 's16 :initial-element 0))

(defun letters-room (at)
  "the glyphs' pictures are kept at AT, GLYPH-ROOM bytes"
  (declare (type u32 at))
  (setq *glyph-at* at *glyph-end* (+ at glyph-room) *glyph-used* 0)
  (dotimes (i glyph-slots) (setf (aref *gl-key* i) 0))
  (atlas-reset)
  nil)

(defun open-face (face ea n)
  "the font file at EA is FACE from now on -> 0, or lib's error with its line"
  (declare (type u32 face ea n))
  (let ((r (if (= face face-bold) (ttf-open *bold* ea n) (ttf-open *regular* ea n))))
    (declare (type s32 r))
    (when (= r 0) (setq *faces* (logior *faces* (ash 1 face))))
    r))

(defmacro with-face ((f face) &body body)
  "BODY with F the font of FACE: the regular one where there is no bold one"
  `(let ((,f (if (and (= ,face face-bold) (logbitp face-bold *faces*)) *bold* *regular*)))
     (declare (type ttf ,f))
     ,@body))

(defmacro glyph-key (code face px)
  "a glyph's name, never 0: 21 bits of the character, 10 of the size, 1 of the face"
  `(logior (ash ,code 11) (ash (logand ,px 1023) 1) ,face))

(defun glyph-slot (code face px)
  "the slot of the character CODE at PX pixels, its picture drawn"
  (declare (type u32 code face px))
  (let* ((key (glyph-key code face px)) (i (logand (ash (wrap 32 (* key 2654435761)) -21) (- glyph-slots 1))))
    (declare (type u32 key i))
    (loop
      (let ((k (aref *gl-key* i)))
        (when (= k key) (return-from glyph-slot i))
        (when (= k 0) (return))
        (setq i (logand (+ i 1) (- glyph-slots 1)))))
    (when (or (>= *glyph-used* 1536) (< (- *glyph-end* *glyph-at*) (* 16 px px)))
      (letters-room (- *glyph-end* glyph-room))
      (setq *glyphs-dropped* (wrap 32 (+ *glyphs-dropped* 1)))
      (setq i (logand (ash (wrap 32 (* key 2654435761)) -21) (- glyph-slots 1))))
    (when (= *faces* 0)
      (let ((k (max 1 (floor px 9))) (c (* 8 (- (if (and (>= code 32) (<= code 126)) code 63) 32))))
        (declare (type u32 k c))
        (dotimes (y (* 8 k))
          (dotimes (x (* 5 k))
            (mem-write 8 (+ *glyph-at* (* y 5 k) x)
                       (if (logbitp (- 7 (floor x k)) (aref *font* (+ c (floor y k)))) 255 0) :le)))
        (setf (aref *gl-key* i) key (aref *gl-at* i) *glyph-at* (aref *gl-w* i) (* 5 k) (aref *gl-h* i) (* 8 k)
              (aref *gl-left* i) 0 (aref *gl-top* i) (- (* 7 k)) (aref *gl-adv* i) (* 6 k)
              *glyph-at* (+ *glyph-at* (* 40 k k)) *glyph-used* (+ *glyph-used* 1))
        (return-from glyph-slot i)))
    (with-face (f face)
      (let ((g (ttf-glyph f code)))
        (declare (type u32 g))
        ;; what the bold face lacks, the regular one may have
        (when (and (= g 0) (= face face-bold)) (setq g (ttf-glyph *regular* code)) (when (/= g 0) (setq f *regular*)))
        (ttf-draw f g px *glyph-at* (- *glyph-end* *glyph-at*))
        (setf (aref *gl-key* i) key (aref *gl-at* i) *glyph-at*
              (aref *gl-w* i) *ttf-w* (aref *gl-h* i) *ttf-h* (aref *gl-left* i) *ttf-left* (aref *gl-top* i) *ttf-top*
              (aref *gl-adv* i) (wrap 16 (ttf-advance f g px))
              *glyph-at* (+ *glyph-at* (* *ttf-w* *ttf-h*)) *glyph-used* (+ *glyph-used* 1))))
    i))

(defun line-height (face px)
  "from one line's top to the next one's"
  (declare (type u32 face px))
  (if (= *faces* 0)
      (* 10 (max 1 (floor px 9)))
      (with-face (f face) (ttf-pixels f (+ (- (ttf-ascent f) (ttf-descent f)) (ttf-gap f)) px))))

(defun base-line (face px)
  "from a line's top to its letters' foot, a part of a pixel counted as one"
  (declare (type u32 face px))
  (if (= *faces* 0)
      (* 8 (max 1 (floor px 9)))
      (with-face (f face) (ceiling (* (ttf-ascent f) px) (ttf-upem f)))))

(declaim (type u32 *char-bytes*))
(defparameter *char-bytes* 1)           ; the bytes of the character that NEXT-CHAR gave

(defun next-char (s n)
  "the character at S, N bytes from the end: U+FFFD for a byte that is no UTF-8"
  (declare (type u32 s n))
  (let* ((c (mem-read 8 s)) (k (cond ((< c #x80) 1) ((= (logand c #xE0) #xC0) 2) ((= (logand c #xF0) #xE0) 3)
                                     ((= (logand c #xF8) #xF0) 4) (t 0)))
         (v (if (= k 1) c (logand c (ash #xFF (- (+ k 1)))))))
    (declare (type u32 c k v))
    (setq *char-bytes* 1)
    (when (or (= k 0) (> k n)) (return-from next-char #xFFFD))
    (loop for i from 1 below k do
      (let ((b (mem-read 8 (+ s i))))
        (when (/= (logand b #xC0) #x80) (return-from next-char #xFFFD))
        (setq v (logior (ash (logand v #x3FFFFFF) 6) (logand b #x3F)))))
    (setq *char-bytes* k)
    v))

(defmacro do-chars ((slot s n face px &optional (at (gensym))) &body body)
  "BODY for each character of the N bytes at S, SLOT its glyph's and AT its first byte's place"
  (let ((code (gensym)) (step (gensym)))
    `(let ((,at 0))
       (declare (type u32 ,at))
       (loop while (< ,at ,n) do
         (let* ((,code (next-char (+ ,s ,at) (- ,n ,at))) (,step *char-bytes*) (,slot (glyph-slot ,code ,face ,px)))
           (declare (type u32 ,code ,step ,slot))
           ,@body
           (setq ,at (+ ,at ,step)))))))

(defun text-width (s n face px)
  (declare (type u32 s n face px))
  (let ((w 0))
    (declare (type s32 w))
    (part part-letters (do-chars (g s n face px) (setq w (+ w (aref *gl-adv* g)))))
    w))

(defun text (x y s n face px col a)
  "the N bytes at S from X on, the line's top at Y -> the width"
  (declare (type s32 x y a) (type u32 s n face px col))
  (let ((at-x x) (foot (+ y (base-line face px)))
        (ca (min 255 (max 0 a)))
        (crb (logand col #xFF00FF))
        (cg (logand col #xFF00)))
    (declare (type s32 at-x foot ca) (type u32 crb cg))
    (part part-letters (do-chars (g s n face px)
        (let* ((w (aref *gl-w* g)) (h (aref *gl-h* g)) (at (aref *gl-at* g))
               (left (+ at-x (aref *gl-left* g))) (top (+ foot (aref *gl-top* g))))
          (declare (type s32 left top) (type u32 w h at))
          (when (and (> ca 0) (> w 0) (> h 0))
            (if (= *dl-active* 1)
                (when (and (< left *clip-x1*) (> (+ left (the s32 w)) *clip-x0*)
                           (< top *clip-y1*) (> (+ top (the s32 h)) *clip-y0*)
                           (= (atlas-pack-glyph g at w h) 1))
                  (let* ((ax (aref *gl-ax* g)) (ay (aref *gl-ay* g))
                         (inv-aw (/ 1.0 (float *atlas-w* 1.0)))
                         (inv-ah (/ 1.0 (float *atlas-h* 1.0)))
                         (u0 (* (float ax 1.0) inv-aw))
                         (v0 (* (float ay 1.0) inv-ah))
                         (u1 (* (float (+ ax w) 1.0) inv-aw))
                         (v1 (* (float (+ ay h) 1.0) inv-ah)))
                    (declare (type u32 ax ay) (type single-float inv-aw inv-ah u0 v0 u1 v1))
                    (dl-emit-tex-quad *atlas-at* *atlas-w* *atlas-h* *atlas-gen* 0
                                      (float left 1.0) (float top 1.0)
                                      (float (+ left (the s32 w)) 1.0) (float (+ top (the s32 h)) 1.0)
                                      u0 v0 u1 v1 col ca 0.0 0.0)))
                (let ((r0 (max top *clip-y0*)) (r1 (min (+ top (the s32 h)) *clip-y1*))
                      (c0 (max left *clip-x0*)) (c1 (min (+ left (the s32 w)) *clip-x1*)))
                  (declare (type s32 r0 r1 c0 c1))
                  (when (and (< r0 r1) (< c0 c1))
                    (let ((span (- c1 c0)) (dx (- c0 left)))
                      (declare (type s32 span dx))
                      (loop for row from r0 below r1 do
                        (let ((srow (+ at (* (- row top) (the s32 w)) dx))
                              (drow (dot-at c0 row)))
                          (declare (type u32 srow drow))
                          (dotimes (i span)
                            (let ((cov (mem-read 8 (+ srow i))))
                              (declare (type u32 cov))
                              (when (/= cov 0)
                                ;; ucas-proved exact floor((cov * ca) / 255) for all u8 cov, ca
                                (let ((v (if (= ca 255)
                                             cov
                                             (let ((p (* cov (the u32 ca))))
                                               (declare (type u32 p))
                                               (ash (+ p 1 (ash p -8)) -8)))))
                                  (declare (type u32 v))
                                  (when (/= v 0)
                                    (let ((d (+ drow (* 4 i))))
                                      (declare (type u32 d))
                                      (if (= v 255)
                                          (mem-write 32 d col :le)
                                          (let ((u (mem-read 32 d :le)) (nv (- 255 v)))
                                            (declare (type u32 u nv))
                                            (mem-write 32 d
                                                       (logior #xFF000000
                                                               (logand #xFF00FF (ash (+ (* (logand u #xFF00FF) nv) (* crb v)) -8))
                                                               (logand #xFF00 (ash (+ (* (logand u #xFF00) nv) (* cg v)) -8)))
                                                       :le))))))))))))))))
          (setq at-x (+ at-x (aref *gl-adv* g))))))
    (- at-x x)))

(defmacro points (face px &optional x y col a)
  "three points: their width, or drawn at (X, Y)"
  (if x
      `(let ((x ,x)) (declare (type s32 x)) (dotimes (i 3) (setq x (+ x (text x ,y (point) 1 ,face ,px ,col ,a)))))
      `(* 3 (aref *gl-adv* (glyph-slot 46 ,face ,px)))))

(declaim (type u32 *point*))
(defparameter *point* 0)                ; one full stop in guest memory
(defun point ()
  (when (= *point* 0) (setq *point* (stage-alloc 4)) (mem-write 8 *point* 46 :le))
  *point*)

(defun text-fit (x y w s n face px col a)
  "a line in the width W: all of it, or the most that fits and three points -> the width"
  (declare (type s32 x y w a) (type u32 s n face px col))
  (when (<= w 0) (return-from text-fit 0))
  (when (<= (text-width s n face px) w) (return-from text-fit (text x y s n face px col a)))
  (let ((room (- w (points face px))) (used 0) (k 0))
    (declare (type s32 room used) (type u32 k))
    (when (< room 0) (return-from text-fit 0))
    (do-chars (g s n face px at)
      (when (> (+ used (aref *gl-adv* g)) room) (return))
      (setq used (+ used (aref *gl-adv* g)) k (+ at *char-bytes*)))
    (setq used (text x y s k face px col a))
    (points face px (+ x used) y col a)
    (+ used (* 3 (aref *gl-adv* (glyph-slot 46 face px))))))

;;; ---- shared UTF-8 line wrapping and scrollable wrapped-lines viewport --------------------

(declaim (type u32 *wrap-off* *wrap-len* *wrap-next* *wv-sub*) (type s32 *wrap-indent* *wrap-width*))
(defparameter *wrap-off* 0)
(defparameter *wrap-len* 0)
(defparameter *wrap-next* 0)
(defparameter *wrap-indent* 0)
(defparameter *wrap-width* 0)
(defparameter *wv-sub* 0)

(defun wrap-hanging-indent (face px)
  "hanging indent for wrapped continuation rows: two spaces"
  (declare (type u32 face px))
  (* 2 (the s32 (aref *gl-adv* (glyph-slot 32 face px)))))

(defun wrap-step (s n pos w indent face px row-idx)
  "next visual row of the N-byte logical line at S starting at byte offset POS for visual row index ROW-IDX ->
   1 with *WRAP-OFF*, *WRAP-LEN*, *WRAP-INDENT*, *WRAP-WIDTH*, *WRAP-NEXT* set, or 0 when no rows remain"
  (declare (type u32 s n pos face px row-idx) (type s32 w indent))
  (when (<= w 0) (return-from wrap-step 0))
  (when (= n 0)
    (when (= row-idx 0)
      (setq *wrap-off* 0 *wrap-len* 0 *wrap-indent* 0 *wrap-width* 0 *wrap-next* 0)
      (return-from wrap-step 1))
    (return-from wrap-step 0))
  (when (>= pos n) (return-from wrap-step 0))
  (let* ((eff-indent (if (and (> row-idx 0) (> indent 0) (> w (* 2 indent))) indent 0))
         (rw (- w eff-indent))
         (i pos) (used 0) (last-sp 0) (has-sp 0) (last-sp-w 0)
         (cut pos) (cut-w 0) (overflow 0) (seen-nonspace 0))
    (declare (type s32 eff-indent rw used last-sp-w cut-w)
             (type u32 i last-sp has-sp cut overflow seen-nonspace))
    (loop while (< i n) do
      (let* ((code (next-char (+ s i) (- n i))) (step *char-bytes*)
             (g (glyph-slot code face px)) (gw (the s32 (aref *gl-adv* g)))
             (ch (mem-read 8 (+ s i))))
        (declare (type u32 code step g ch) (type s32 gw))
        (when (and (= ch 32) (= seen-nonspace 1) (<= used rw))
          (setq last-sp i has-sp 1 last-sp-w used))
        (when (> (+ used gw) rw)
          (setq overflow 1)
          (return))
        (when (/= ch 32) (setq seen-nonspace 1))
        (setq used (+ used gw) i (+ i step) cut i cut-w used)))
    (cond
      ((= overflow 0)
       (setq *wrap-off* pos *wrap-len* (- n pos) *wrap-width* used *wrap-next* n))
      ((and (= has-sp 1) (> last-sp pos))
       (let ((nxt last-sp))
         (declare (type u32 nxt))
         (loop while (and (< nxt n) (= 32 (mem-read 8 (+ s nxt)))) do (setq nxt (+ nxt 1)))
         (setq *wrap-off* pos *wrap-len* (- last-sp pos) *wrap-width* last-sp-w *wrap-next* nxt)))
      ((> cut pos)
       (setq *wrap-off* pos *wrap-len* (- cut pos) *wrap-width* cut-w *wrap-next* cut))
      (t
       (let* ((code (next-char (+ s pos) (- n pos))) (step *char-bytes*)
              (g (glyph-slot code face px)))
         (declare (type u32 code step g))
         (setq *wrap-off* pos *wrap-len* step *wrap-width* (the s32 (aref *gl-adv* g)) *wrap-next* (+ pos step)))))
    (setq *wrap-indent* eff-indent))
  1)

(defun wrap-count (s n w indent face px)
  "number of visual rows (>= 1) that the N-byte logical line at S wraps into"
  (declare (type u32 s n face px) (type s32 w indent))
  (when (or (<= w 0) (= n 0)) (return-from wrap-count 1))
  (let ((pos 0) (rows 0))
    (declare (type u32 pos rows))
    (loop while (= 1 (wrap-step s n pos w indent face px rows)) do
      (setq rows (+ rows 1))
      (when (>= *wrap-next* n) (return))
      (setq pos *wrap-next*))
    (max 1 rows)))

(defun wrap-byte-row (s n byte-off w indent face px)
  "0-based visual sub-row within S[0..N) containing BYTE-OFF"
  (declare (type u32 s n byte-off face px) (type s32 w indent))
  (when (or (= byte-off 0) (<= w 0) (= n 0)) (return-from wrap-byte-row 0))
  (let ((pos 0) (ridx 0))
    (declare (type u32 pos ridx))
    (loop
      (when (= 0 (wrap-step s n pos w indent face px ridx))
        (return (if (> ridx 0) (- ridx 1) 0)))
      (when (or (< byte-off *wrap-next*) (>= *wrap-next* n)) (return ridx))
      (setq pos *wrap-next* ridx (+ ridx 1)))))

(defun wrap-row-at (s n target-sub w indent face px)
  "1 with *WRAP-OFF*/*WRAP-LEN*/*WRAP-INDENT*/*WRAP-WIDTH*/*WRAP-NEXT* set for TARGET-SUB, or 0"
  (declare (type u32 s n target-sub face px) (type s32 w indent))
  (when (<= w 0) (return-from wrap-row-at 0))
  (let ((pos 0) (ridx 0))
    (declare (type u32 pos ridx))
    (loop
      (when (= 0 (wrap-step s n pos w indent face px ridx)) (return 0))
      (when (= ridx target-sub) (return 1))
      (when (or (= n 0) (>= *wrap-next* n)) (return 0))
      (setq pos *wrap-next* ridx (+ ridx 1)))))

(defconstant wview-max 512 "max logical lines cached in one wrapped viewport")

(defstruct (wview (:conc-name wv-))
  (prefix (make-array 513 :element-type 'u32 :initial-element 0) :type (simple-array u32 (513)))
  (cached-n 0 :type u32)
  (w 0 :type s32) (indent 0 :type s32) (face 0 :type u32) (px 0 :type u32)
  (start 0 :type u32) (gen 0 :type u32)
  (follow 1 :type u32) (top 0 :type u32)
  (anchor-line 0 :type u32) (anchor-byte 0 :type u32)
  (view-rows 1 :type u32) (total-rows 0 :type u32)
  (wrap-ops 0 :type u32))

(defun wview-reset (v)
  (declare (type wview v))
  (setf (wv-follow v) 1 (wv-top v) 0 (wv-anchor-line v) 0 (wv-anchor-byte v) 0)
  nil)

(defun wview-find (v n vrow)
  "logical line index owning visual row VROW (0..total-rows-1); sets *WV-SUB* to its 0-based sub-row"
  (declare (type wview v) (type u32 n vrow))
  (let ((cnt (min n (wv-cached-n v))))
    (declare (type u32 cnt))
    (when (or (= cnt 0) (= vrow 0))
      (setq *wv-sub* 0)
      (return-from wview-find 0))
    (let ((pfx (wv-prefix v)))
      (when (>= vrow (aref pfx cnt))
        (let* ((last (- cnt 1)) (span (- (aref pfx cnt) (aref pfx last))))
          (declare (type u32 last span))
          (setq *wv-sub* (if (> span 0) (- span 1) 0))
          (return-from wview-find last)))
      (let ((lo 0) (hi (- cnt 1)))
        (declare (type u32 lo hi))
        (loop while (< lo hi) do
          (let ((mid (+ lo (ash (- hi lo) -1))))
            (declare (type u32 mid))
            (if (<= (aref pfx (+ mid 1)) vrow)
                (setq lo (+ mid 1))
                (setq hi mid))))
        (setq *wv-sub* (- vrow (aref pfx lo)))
        lo))))

(defun wview-at-end (v)
  (declare (type wview v))
  (let ((max-top (if (> (wv-total-rows v) (wv-view-rows v)) (- (wv-total-rows v) (wv-view-rows v)) 0)))
    (declare (type u32 max-top))
    (if (or (= 1 (wv-follow v)) (>= (wv-top v) max-top)) 1 0)))

(defun wview-prepare (v n start gen w indent face px view-rows)
  "update incremental cache metadata for N lines starting at absolute index START -> first index needing WVIEW-PUSH"
  (declare (type wview v) (type u32 n start gen face px view-rows) (type s32 w indent))
  (let ((lim (min n wview-max)))
    (declare (type u32 lim))
    (cond
      ((/= gen (wv-gen v))
       (setf (wv-cached-n v) 0 (wv-start v) start (wv-gen v) gen
             (wv-follow v) 1 (wv-top v) 0 (wv-anchor-line v) start (wv-anchor-byte v) 0))
      ((> start (wv-start v))
       (let ((d (- start (wv-start v))) (pfx (wv-prefix v)))
         (declare (type u32 d))
         (if (>= d (wv-cached-n v))
             (setf (wv-cached-n v) 0)
             (let ((remain (- (wv-cached-n v) d)) (base (aref pfx d)))
               (declare (type u32 remain base))
               (dotimes (i (+ remain 1))
                 (setf (aref pfx i) (- (aref pfx (+ i d)) base)))
               (setf (wv-cached-n v) remain)))
         (when (and (= 0 (wv-follow v)) (< (wv-anchor-line v) start))
           (setf (wv-anchor-line v) start (wv-anchor-byte v) 0))
         (setf (wv-start v) start))))
    (when (or (/= w (wv-w v)) (/= indent (wv-indent v)) (/= face (wv-face v)) (/= px (wv-px v)))
      (setf (wv-w v) w (wv-indent v) indent (wv-face v) face (wv-px v) px (wv-cached-n v) 0))
    (when (> (wv-cached-n v) lim) (setf (wv-cached-n v) lim))
    (setf (aref (wv-prefix v) 0) 0 (wv-view-rows v) (max 1 view-rows))
    (wv-cached-n v)))

(defun wview-push (v i s len)
  "cache wrapped visual row count for logical line I (N bytes at S)"
  (declare (type wview v) (type u32 i s len))
  (when (< i wview-max)
    (let* ((pfx (wv-prefix v))
           (cnt (wrap-count s len (wv-w v) (wv-indent v) (wv-face v) (wv-px v))))
      (declare (type u32 cnt))
      (setf (aref pfx (+ i 1)) (+ (aref pfx i) cnt)
            (wv-cached-n v) (+ i 1)
            (wv-wrap-ops v) (+ (wv-wrap-ops v) 1))))
  nil)

(defun wview-anchor-rel (v n)
  "0-based relative index of anchor line clamped into [0, N-1]"
  (declare (type wview v) (type u32 n))
  (if (= n 0)
      0
      (let ((rel (if (>= (wv-anchor-line v) (wv-start v)) (- (wv-anchor-line v) (wv-start v)) 0)))
        (declare (type u32 rel))
        (min rel (- n 1)))))

(defun wview-finish (v n anchor-s anchor-len)
  "finalize total rows and top visual row from FOLLOW or (ANCHOR-LINE, ANCHOR-BYTE)"
  (declare (type wview v) (type u32 n anchor-s anchor-len))
  (let* ((lim (min n wview-max)) (pfx (wv-prefix v))
         (total (if (> lim 0) (aref pfx lim) 0))
         (max-top (if (> total (wv-view-rows v)) (- total (wv-view-rows v)) 0)))
    (declare (type u32 lim total max-top))
    (setf (wv-total-rows v) total)
    (if (or (= 1 (wv-follow v)) (= lim 0))
        (setf (wv-top v) max-top)
        (let* ((rel (wview-anchor-rel v lim))
               (sub (wrap-byte-row anchor-s anchor-len (wv-anchor-byte v) (wv-w v) (wv-indent v) (wv-face v) (wv-px v)))
               (target (+ (aref pfx rel) sub)))
          (declare (type u32 rel sub target))
          (setf (wv-top v) (min max-top target)))))
  nil)

(defun wview-scroll-step (v delta)
  "adjust TOP by signed visual-row DELTA; returns 1 when scrolled up so caller should anchor (ANCHOR-LINE, ANCHOR-BYTE)"
  (declare (type wview v) (type s32 delta))
  (let* ((max-top (if (> (wv-total-rows v) (wv-view-rows v)) (- (wv-total-rows v) (wv-view-rows v)) 0))
         (nt (+ (the s32 (sext 32 (wv-top v))) delta))
         (clamped (wrap 32 (max 0 (min (the s32 (sext 32 max-top)) nt)))))
    (declare (type u32 max-top clamped) (type s32 nt))
    (setf (wv-top v) clamped)
    (if (>= clamped max-top)
        (progn (setf (wv-follow v) 1) 0)
        (progn (setf (wv-follow v) 0) 1))))

(defun wview-home (v)
  (declare (type wview v))
  (let ((max-top (if (> (wv-total-rows v) (wv-view-rows v)) (- (wv-total-rows v) (wv-view-rows v)) 0)))
    (declare (type u32 max-top))
    (setf (wv-top v) 0 (wv-anchor-line v) (wv-start v) (wv-anchor-byte v) 0
          (wv-follow v) (if (= max-top 0) 1 0)))
  nil)

(defun wview-end (v)
  (declare (type wview v))
  (let ((max-top (if (> (wv-total-rows v) (wv-view-rows v)) (- (wv-total-rows v) (wv-view-rows v)) 0)))
    (declare (type u32 max-top))
    (setf (wv-top v) max-top (wv-follow v) 1))
  nil)
