;;;; raster.lisp - the reference SGX's rasterizer as instructions: once a triangle, once a row, once a pixel.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Three ISAs on one state, the registers below: GXSET takes a triangle's corners, in 1/16 pixel, and gives its winding,
;;;; whether it is culled, and the box it is looked for in; GXROW the three edge functions at the row's first pixel;
;;;; GXPIX a pixel's coverage and its place in the surface, and after the fragment program's run the stored pixel taken
;;;; apart, the blend over it, the pixel put together and written through the colour mask. An instruction's word is its
;;;; stage (8 bits) above the colour format's code (0 where it needs none). What the program computes is the
;;;; interpreter's (ref.lisp), and so are the reads and writes of device memory.
;;;;
;;;; The edge function of A -> B at P is positive on its right in y-down coordinates; a pixel on an edge is drawn when
;;;; the triangle lies to its right or below (the top-left rule *(unverified)*).

(in-package :isa.gxm)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ref-pack-fields (code)
    "((channel shift bits) ...) of the colour format CODE when it is one word of unorm fields, else nil"
    (let ((f (find code *texfmts* :key #'tf-code)))
      (when (and f (= (length (tf-words f)) 1) (not (tf-codec f))
                 (every (lambda (fl) (string= (symbol-name (third fl)) "UNORM")) (rest (first (tf-words f)))))
        (let ((hi (first (first (tf-words f)))) (out nil))
          (dolist (fl (rest (first (tf-words f))) (nreverse out))
            (setq hi (- hi (second fl)))
            (push (list (symbol-name (first fl)) hi (second fl)) out)))))))

(defmacro ras-file () '(make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defstruct (ras (:conc-name ras-))
  (ax 0 :type u64) (ay 0 :type u64) (bx 0 :type u64) (by 0 :type u64) (cx 0 :type u64) (cy 0 :type u64)
  (cull 0 :type u32) (front 0 :type u32) (skip 0 :type u32) (swapped 0 :type u32) (area 0 :type u64)
  (sx 0 :type u32) (sy 0 :type u32) (sw 0 :type u32) (sh 0 :type u32) (cw 0 :type u32) (ch 0 :type u32)
  (x0 0 :type u64) (y0 0 :type u64) (x1 0 :type u64) (y1 0 :type u64) (x 0 :type u64) (y 0 :type u64)
  (r0 0 :type u64) (r1 0 :type u64) (r2 0 :type u64) (e0 0 :type u64) (e1 0 :type u64) (e2 0 :type u64)
  (inside 0 :type u32)
  (base 0 :type u32) (stride 0 :type u32) (bytes 0 :type u32) (at 0 :type u32) (old 0 :type u32) (v 0 :type u32)
  (blend 0 :type u32) (op 0 :type u32) (sf 0 :type u32) (df 0 :type u32) (aop 0 :type u32) (asf 0 :type u32) (adf 0 :type u32)
  (mask 0 :type u32) (keep 0 :type u32)
  (src (ras-file) :type (simple-array u32 (4))) (dst (ras-file) :type (simple-array u32 (4)))
  (col (ras-file) :type (simple-array u32 (4))))

(defregs ras
  (ax :width 64 :slot ras-ax) (ay :width 64 :slot ras-ay) (bx :width 64 :slot ras-bx) (by :width 64 :slot ras-by)
  (cx :width 64 :slot ras-cx) (cy :width 64 :slot ras-cy)                     ; the corners in 1/16 pixel, signed
  (cull :width 8 :slot ras-cull) (front :width 8 :slot ras-front)              ; the raster state's codes
  (skip :width 1 :slot ras-skip) (swapped :width 1 :slot ras-swapped)          ; culled; B and C changed places
  (area :width 64 :slot ras-area)
  (sx :width 32 :slot ras-sx) (sy :width 32 :slot ras-sy) (sw :width 32 :slot ras-sw) (sh :width 32 :slot ras-sh) ; the scissor
  (cw :width 32 :slot ras-cw) (ch :width 32 :slot ras-ch)                      ; the colour surface's extent
  (x0 :width 64 :slot ras-x0) (y0 :width 64 :slot ras-y0) (x1 :width 64 :slot ras-x1) (y1 :width 64 :slot ras-y1)
  (x :width 64 :slot ras-x) (y :width 64 :slot ras-y)
  (r0 :width 64 :slot ras-r0) (r1 :width 64 :slot ras-r1) (r2 :width 64 :slot ras-r2)  ; the edges at the row's X0
  (e0 :width 64 :slot ras-e0) (e1 :width 64 :slot ras-e1) (e2 :width 64 :slot ras-e2)  ; and at the pixel
  (inside :width 1 :slot ras-inside)
  (base :width 32 :slot ras-base) (stride :width 32 :slot ras-stride) (bytes :width 8 :slot ras-bytes)
  (at :width 32 :slot ras-at) (old :width 32 :slot ras-old) (v :width 32 :slot ras-v)
  (blend :width 8 :slot ras-blend) (op :width 8 :slot ras-op) (sf :width 8 :slot ras-sf) (df :width 8 :slot ras-df)
  (aop :width 8 :slot ras-aop) (asf :width 8 :slot ras-asf) (adf :width 8 :slot ras-adf)
  (mask :width 4 :slot ras-mask) (keep :width 32 :slot ras-keep)
  (src :count 4 :width 32 :slot ras-src) (dst :count 4 :width 32 :slot ras-dst) (col :count 4 :width 32 :slot ras-col)) ; R G B A, F32

(defisa gxset :width 40 :state ras :doc "a triangle's set-up")
(defisa gxrow :width 40 :state ras :doc "a row of a triangle")
(defisa gxpix :width 40 :state ras :doc "a pixel of a triangle")

(defmacro defras (isa name stage code &body body)
  "the instruction NAME of ISA at STAGE for the colour format CODE"
  `(definsn ,isa ,name ,(format nil "~8,'0B ~32,'0B" stage code) ,@body))

(defmacro s64- (x) "a register of 64 bits, signed" `(sext 64 (reg ,x)))
(defmacro w64 (x) `(wrap 64 ,x))

;;; ---- once a triangle ------------------------------------------------------------------------------------------------

(defras gxset wind 0 0
  (:doc "the winding: a triangle of no area or of the culled side is skipped; one winding, B and C changing places for the other")
  (let* ((ax (s64- ax)) (ay (s64- ay)) (bx (s64- bx)) (by (s64- by)) (cx (s64- cx)) (cy (s64- cy))
         (area (sext 64 (wrap 64 (- (* (- bx ax) (- cy ay)) (* (- by ay) (- cx ax))))))
         ;; SceGxm's clockwise is a positive area here (y down) *(unverified)*
         (skip (or (= area 0)
                   (and (= (reg cull) (gfx-code cull-mode back))
                        (if (= (reg front) (gfx-code front-face clockwise)) (< area 0) (> area 0)))))
         (turn (< area 0)) (nbx (if turn cx bx)) (nby (if turn cy by)) (ncx (if turn bx cx)) (ncy (if turn by cy)))
    (set-reg skip (if skip 1 0))
    (set-reg swapped (if turn 1 0))
    (set-reg bx (w64 nbx)) (set-reg by (w64 nby)) (set-reg cx (w64 ncx)) (set-reg cy (w64 ncy))
    (set-reg area (w64 (if turn (- area) area)))))

(defras gxset box 1 0
  (:doc "the pixels it is looked for among: the corners' box, a pixel more to the right and below, within the scissor and the surface")
  (let* ((ax (s64- ax)) (ay (s64- ay)) (bx (s64- bx)) (by (s64- by)) (cx (s64- cx)) (cy (s64- cy))
         (sx (reg sx)) (sy (reg sy)))
    (set-reg x0 (w64 (max sx 0 (ash (min ax bx cx) -4))))
    (set-reg y0 (w64 (max sy 0 (ash (min ay by cy) -4))))
    (set-reg x1 (w64 (min (+ sx (reg sw) -1) (+ (ash (max ax bx cx) -4) 1) (- (reg cw) 1))))
    (set-reg y1 (w64 (min (+ sy (reg sh) -1) (+ (ash (max ay by cy) -4) 1) (- (reg ch) 1))))))

;;; ---- once a row -----------------------------------------------------------------------------------------------------

(defmacro ras-edge (ax ay bx by px py) `(w64 (- (* (- ,bx ,ax) (- ,py ,ay)) (* (- ,by ,ay) (- ,px ,ax)))))

(defras gxrow edges 0 0
  (:doc "the three edge functions at the centre of the row's first pixel")
  (let* ((ax (s64- ax)) (ay (s64- ay)) (bx (s64- bx)) (by (s64- by)) (cx (s64- cx)) (cy (s64- cy))
         (px (+ (* 16 (s64- x0)) 8)) (py (+ (* 16 (s64- y)) 8)))
    (set-reg r0 (ras-edge bx by cx cy px py))
    (set-reg r1 (ras-edge cx cy ax ay px py))
    (set-reg r2 (ras-edge ax ay bx by px py))))

;;; ---- once a pixel ---------------------------------------------------------------------------------------------------

(defmacro ras-in (e ax ay bx by)
  "the edge A -> B holds the pixel whose function is E"
  `(or (> ,e 0) (and (= ,e 0) (if (= ,by ,ay) (> ,bx ,ax) (< ,by ,ay)))))

(defras gxpix cover 0 0
  (:doc "the edge functions here, and whether the pixel is the triangle's; its place in the surface")
  (let* ((ax (s64- ax)) (ay (s64- ay)) (bx (s64- bx)) (by (s64- by)) (cx (s64- cx)) (cy (s64- cy))
         (k (* 16 (- (s64- x) (s64- x0))))
         (e0 (sext 64 (w64 (- (s64- r0) (* k (- cy by))))))
         (e1 (sext 64 (w64 (- (s64- r1) (* k (- ay cy))))))
         (e2 (sext 64 (w64 (- (s64- r2) (* k (- by ay)))))))
    (set-reg e0 (w64 e0)) (set-reg e1 (w64 e1)) (set-reg e2 (w64 e2))
    (set-reg inside (if (and (ras-in e0 bx by cx cy) (ras-in e1 cx cy ax ay) (ras-in e2 ax ay bx by)) 1 0))
    (set-reg at (wrap 32 (+ (reg base) (* (reg bytes) (+ (s64- x) (* (s64- y) (reg stride)))))))))

(defmacro define-ras-formats ()
  "for each colour format of unorm fields in one word: UNPACK, the stored pixel's channels as F32 (a channel it has not: 0,
   and 1.0 for alpha *(unverified)*); PACK, a pixel of the channels; KEEP, the fields the colour mask leaves"
  (let ((codes (loop for f in *texfmts*
                     when (and (<= #x15400 (tf-code f) #x154FF) (ref-pack-fields (tf-code f))) collect (tf-code f))))
    (flet ((named (what c) (intern (format nil "~A-~X" what c) :isa.gxm)))
      `(progn
         ,@(loop for c in codes
                 for fields = (ref-pack-fields c)
                 for channels = (loop for name in '("R" "G" "B" "A") collect (find name fields :key #'first :test #'string=))
                 collect
                 `(defras gxpix ,(named "UNPACK" c) 1 ,c
                    ,@(loop for fl in channels for k from 0
                            collect `(set-reg dst ,k ,(if fl
                                                          (sgx-unorm-f32-form `(ldb (byte ,(third fl) ,(second fl)) (reg old)) (third fl))
                                                          (if (= k 3) #x3F800000 0)))))
                 collect
                 `(defras gxpix ,(named "PACK" c) 3 ,c
                    (set-reg v (wrap 32 (logior ,@(loop for fl in channels for k from 0
                                                        when fl collect `(ash (texfmt-f32-unorm (reg col ,k) ,(third fl)) ,(second fl)))))))
                 collect
                 `(defras gxpix ,(named "KEEP" c) 4 ,c
                    (set-reg keep (wrap 32 (logior ,@(loop for fl in channels for k from 0
                                                           when fl
                                                           collect `(if (logbitp ,(aref #(1 2 3 0) k) (reg mask))
                                                                        0
                                                                        (ash (texfmt-f32-unorm #x3F800000 ,(third fl)) ,(second fl))))))))))))))
(define-ras-formats)

;; blended over the stored pixel (blend.lisp, the one description the planners match)
(defmacro defras-blend (name k)
  `(defras gxpix ,name ,(+ 8 k) 0
     (let ((op (reg op)) (sf (reg sf)) (df (reg df)) (s (reg src ,k)) (d (reg dst ,k)) (sa (reg src 3)) (da (reg dst 3)))
       (set-reg col ,k (if (= (reg blend) 1) ,(sgx-blend-form 'op 'sf 'df 's 'd 'sa 'da) s)))))
(defras-blend blend-r 0)
(defras-blend blend-g 1)
(defras-blend blend-b 2)
(defmacro defras-blend-alpha ()
  `(defras gxpix blend-a 11 0
     (let ((op (reg aop)) (sf (reg asf)) (df (reg adf)) (s (reg src 3)) (d (reg dst 3)))
       (set-reg col 3 (if (= (reg blend) 1) ,(sgx-blend-form 'op 'sf 'df 's 'd 's 'd t) s)))))
(defras-blend-alpha)

(defras gxpix masked 5 0
  (:doc "the pixel as it is stored: the new fields, the old ones where the colour mask keeps them")
  (set-reg v (logior (logand (reg v) (wrap 32 (lognot (reg keep)))) (logand (reg keep) (reg old)))))

(defun ras-illegal (cpu insn)
  (declare (type ras cpu) (type (unsigned-byte 40) insn) (ignore cpu))
  (host-write-string "sgx reference: no rasterizer instruction has the word ") (host-write-hex insn 10) (host-newline)
  nil)
(define-executor ras-set-step gxset :illegal ras-illegal)
(define-executor ras-row-step gxrow :illegal ras-illegal)
(define-executor ras-pix-step gxpix :illegal ras-illegal)
