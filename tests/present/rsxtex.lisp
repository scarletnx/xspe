;;;; rsxtex.lisp - GPU-free test of what the RSX presenter sends of a texture, and when
;;;; (src/present/rsxraster.lisp, RSXR-UPLOAD-TEXTURES; #4676).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After each step VRAM has to hold what PRESENT-SW-SAMPLE reads of guest memory now, and the bytes sent are those of
;;;; the part that changed: a part that the machine names, or the bands of rows whose sums differ.

(in-package :present)

(defconstant +argb+ (texfmt-code isa.rsx::rsx-surf-a8r8g8b8))
(defconstant +z24s8+ (texfmt-code isa.rsx::rsx-surf-z24s8))
(defconstant +tex-argb+ (texfmt-code isa.rsx::rsx-tex-a8r8g8b8))
(defconstant +colour-at+ #x10000)
(defconstant +depth-at+ #x20000)
(defconstant +turned-at+ #x28000)
(defconstant +texture-at+ #x30000)
(defconstant +other-at+ #x80000)

(defvar *g* (make-gfx))
(defparameter *bad* 0)
(defparameter *plain* 1 "what the machine says of its texels: PRESENT-SW-TEXELS-PLAIN-P")

(defun present-sw-texels-plain-p (u) (declare (ignore u)) *plain*)

(defun check (what ok)
  (unless ok
    (incf *bad*)
    (format t "FAIL ~A~%" what)))

;;; ---- the units ----------------------------------------------------------------------------------------

(defun set-texture (u address w h &key (format +tex-argb+) (pitch (* 4 w)) (swizzle '(r g b a)) (key 0))
  (let ((gfx *g*))
    (macrolet ((code (k) `(ecase (nth ,k swizzle)
                            (r (gfx-code component-swizzle r)) (g (gfx-code component-swizzle g))
                            (b (gfx-code component-swizzle b)) (a (gfx-code component-swizzle a))
                            (zero (gfx-code component-swizzle zero)) (one (gfx-code component-swizzle one)))))
      (setf (gs texture u enable) 1 (gs texture u kind) (gfx-code texture-kind d2)
            (gs texture u format) format (gs texture u address) address
            (gs texture u layout) (gfx-code texture-layout linear) (gs texture u pitch) pitch
            (gs texture u width) w (gs texture u height) h (gs texture u levels) 1
            (gs texture u swizzle-r) (code 0) (gs texture u swizzle-g) (code 1)
            (gs texture u swizzle-b) (code 2) (gs texture u swizzle-a) (code 3)
            (gs sampler u min-filter) (gfx-code filter nearest) (gs sampler u mag-filter) (gfx-code filter nearest)
            (gs sampler u address-u) (gfx-code address-mode clamp-to-edge)
            (gs sampler u address-v) (gfx-code address-mode clamp-to-edge)))
    (sw-texture-take gfx u)
    (setf (aref *sw-tx-hash* u) key (aref *sw-tx-part-from* u) 0)))

(defun no-texture (u)
  (let ((gfx *g*))
    (setf (gs texture u enable) 0)
    (sw-texture-take gfx u)))

(defun want (u x y)
  "the A8R8G8B8 word of unit U's texel X Y, by the reference's way"
  (let ((v (sw-texel u 0 (aref *sw-tx-width* u) (aref *sw-tx-height* u) x y)))
    (flet ((part (at) (sw-unorm-int (bits-f32 (ldb (byte 32 at) v)) 8)))
      (logior (ash (part 0) 24) (ash (part 96) 16) (ash (part 64) 8) (part 32)))))

(defun got (u x y)
  ;; the texels come by a copy in the list
  (rsxr-sw-flush)
  (rsxr-idle)
  (rsxr-vram-read32 (+ (- (aref isa.rsx::*rsx-hd-tex-u-off* u) *rsxr-vram-base*)
                       (* 4 (+ (* y (aref *sw-tx-width* u)) x)))))

(defun wrong-texels (u)
  (let ((n 0))
    (dotimes (y (aref *sw-tx-height* u) n)
      (dotimes (x (aref *sw-tx-width* u))
        (unless (= (got u x y) (want u x y)) (incf n))))))

(defun fill-words (address n seed)
  (dotimes (i n)
    (mem-write 32 (+ address (* 4 i)) (ldb (byte 32 7) (* (+ seed i 1) #x9E3779B97F4A7C15)))))

(defmacro counting ((sent uploads updates hits) form &body body)
  "FORM's bytes sent, whole textures, changed ones and unchanged ones, for BODY"
  `(let ((b0 *rsxr-tex-bytes*) (u0 *rsxr-tex-uploads*) (p0 *rsxr-tex-updates*) (h0 *rsxr-tex-hits*))
     (check "the textures are taken" (= ,form 1))
     (let ((,sent (- *rsxr-tex-bytes* b0)) (,uploads (- *rsxr-tex-uploads* u0)) (,updates (- *rsxr-tex-updates* p0))
           (,hits (- *rsxr-tex-hits* h0)))
       (declare (ignorable ,sent ,uploads ,updates ,hits))
       ,@body)))

(defun empty-cache ()
  (rsxr-sw-flush)
  (setq *rsxr-ntex* 0 *rsxr-tex-next* *rsxr-tex-base*))

(defun fresh ()
  "an empty cache and no textures"
  (empty-cache)
  (dotimes (u 2) (no-texture u)))

;;; ---- the machine's programs: a quad that samples unit 0 ------------------------------------------------

(defparameter *quad* nil)
(defun present-sw-program-begin (gfx)
  (declare (ignore gfx))
  (setq *sw-varying-mask* 1 *sw-fs-kills* 0 *sw-fs-writes-depth* 0)
  (setf (aref *sw-varying-interp* 0) (gfx-code shade-interp smooth))
  1)
(defun present-sw-vertex (gfx w v)
  (declare (ignore gfx))
  (destructuring-bind (x0 x1) *quad*
    (let ((right (aref #(0 1 0 0 1 1) v)) (low (aref #(0 0 1 1 0 1) v)))
      (setf (sw-vs-out w 0 0) (- (/ (if (= right 1) x1 x0) 4.0) 1.0) (sw-vs-out w 0 1) (- (* 2.0 low) 1.0)
            (sw-vs-out w 0 2) 0.5 (sw-vs-out w 0 3) 1.0
            (sw-vs-out w 1 0) (float right 1.0) (sw-vs-out w 1 1) (float low 1.0)
            (sw-vs-out w 1 2) 0.0 (sw-vs-out w 1 3) 1.0)))
  nil)
(defun present-sw-fragment (w)
  (let ((texel (present-sw-sample 0 (sw-fs-in w 0 0) (sw-fs-in w 0 1) (gfx-code shade-lod explicit) 0
                                  0.0 0.0 0.0 0.0)))
    (dotimes (c 4) (setf (sw-fs-out w 0 c) (bits-f32 (vec4-ref texel c)))))
  1)
(defun present-grv-fp-hash () #x5555555500000005)
(defun present-grv-fp-input (input back) (declare (ignore back)) (if (= input 0) 0 255))
(defun present-grv-fp-writes-depth () 0)
(defun present-grv-fp-constants (banks) (declare (ignore banks)) nil)
(defun present-grv-fp-graph ()
  (grv-reset)
  (let ((st (grv "state0" :imm 0)) (c0 (grv "const" :imm 0)))
    (grv-stage 0 (grv "input" :imm 0))
    (grv-stage 1 (grv "input" :imm 1))
    (grv-stage 2 c0)
    (grv-stage 3 c0)
    (let ((smp (grv-sample 0 (gfx-code shade-dim dim-2d) (gfx-code shade-lod implicit) 0 4)))
      (dotimes (c 4) (setq st (grv "output" st (grv-out smp c +grv-u32+) :imm c))))
    (grv-root st))
  1)

(defun begin-picture ()
  (let ((gfx *g*))
    (setf (gs pass x) 0 (gs pass y) 0 (gs pass width) 8 (gs pass height) 8 (gs color-target count) 1
          (gs color-target 0 format) +argb+ (gs attachment 0 address) +colour-at+ (gs attachment 0 pitch) 32
          (gs depth-target format) +z24s8+ (gs depth-attachment address) +depth-at+ (gs depth-attachment pitch) 32
          (gs blend 0 write-enable) 1 (gs blend 0 write-mask) 15 (gs blend 0 enable) 0
          (gs depth test) 0 (gs depth write) 0 (gs stencil test) 0 (gs alpha-test enable) 0 (gs logic-op enable) 0
          (gs viewport 0 x) 0.0 (gs viewport 0 y) 0.0 (gs viewport 0 width) 8.0 (gs viewport 0 height) 8.0
          (gs viewport 0 min-depth) 0.0 (gs viewport 0 max-depth) 1.0
          (gs scissor count) 1 (gs scissor 0 x) 0 (gs scissor 0 y) 0 (gs scissor 0 width) 8 (gs scissor 0 height) 8
          (gs primitive topology) (gfx-code topology triangle-list) (gs draw kind) (gfx-code draw-kind direct)
          (gs draw first) 0 (gs draw count) 6 (gs draw instances) 1)
    (gfx-clear gfx 3 0 0.0 0.0 0.0 1.0 1.0 0 0 0 8 8)
    (present-sw-clear gfx)))

(defun draw-quad (x0 x1)
  (let ((*quad* (list x0 x1)))
    (check "the draw is taken" (= (present-sw-draw *g*) 1))))

;;; ---- the steps -----------------------------------------------------------------------------------------

(defun every-word-format ()
  "the way by words gives each texel that the way by values gives, for each format that has one"
  (let ((formats 0) (little 0))
    (dolist (f *texfmts*)
      (let* ((plan (rsxr-tex-word-plan (tf-code f))) (bytes (ldb (byte 3 13) plan)))
        (unless (= plan 0)
          (incf formats)
          (dolist (swizzle '((r g b a) (a b g r) (g one zero r) (one r r g)))
            (fresh)
            (fill-words +texture-at+ 24 formats)
            (set-texture 0 +texture-at+ 5 3 :format (tf-code f) :pitch 24 :swizzle swizzle)
            (check "taken" (= (rsxr-upload-textures) 1))
            ;; TEXFMT-TEXEL reads a guest's format high byte first, whatever its props say: turn the words for it
            (when (and (not (tf-host f)) (eq (getf (tf-props f) :endian) :little))
              (incf little)
              (loop for i from 0 below 96 by bytes do
                (dotimes (k bytes)
                  (mem-write 8 (+ +turned-at+ i k) (mem-read 8 (+ +texture-at+ i (- bytes k 1))))))
              (setf (aref *sw-tx-address* 0) +turned-at+))
            (let ((n (wrong-texels 0)))
              (unless (= n 0)
                (check (format nil "~A ~A: ~D texels" (tf-name f) swizzle n) nil)))))))
    (check "some formats are words" (> formats 8))
    (check "one of them is the menu's" (and (> little 0) (/= (rsxr-tex-word-plan (texfmt-code cl-user::gui-rgba8-unorm)) 0)))
    (format t "ok   texels by words as by values, 4 swizzles each~%")))

(defun named-part ()
  "a part that the machine names goes alone, and the next key finds the texture"
  (fresh)
  (fill-words +texture-at+ (* 64 128) 1)
  (set-texture 0 +texture-at+ 64 128 :key 10)
  (counting (sent uploads updates hits) (rsxr-upload-textures)
    (check "the first time it goes whole" (and (= uploads 1) (= sent (* 4 64 128)))))
  (loop for y from 33 below 42 do (fill-words (+ +texture-at+ (* 4 (+ (* 64 y) 20))) 7 (* 100 y)))
  (sw-texture-part 0 11 10 20 33 7 9)
  (counting (sent uploads updates hits) (rsxr-upload-textures)
    (check "only the part goes" (and (= uploads 0) (= updates 1) (= sent (* 4 7 9)))))
  (check "the named part is there" (= (wrong-texels 0) 0))
  (counting (sent uploads updates hits) (rsxr-upload-textures)
    (check "the same key sends nothing" (and (= hits 1) (= sent 0))))
  ;; the sums followed the part: with no key nothing is found changed
  (setf (aref *sw-tx-hash* 0) 0)
  (counting (sent uploads updates hits) (rsxr-upload-textures)
    (check "the sums know the part" (and (= hits 1) (= sent 0))))
  ;; a part since contents that are not here: the sums find what changed, two rows a band
  (setf (aref *sw-tx-hash* 0) 12)
  (rsxr-upload-textures)
  (mem-write 32 (+ +texture-at+ (* 4 (+ (* 64 101) 3))) #x12345678)
  (sw-texture-part 0 20 19 0 0 1 1)
  (counting (sent uploads updates hits) (rsxr-upload-textures)
    (check "a part since other contents is not believed" (and (= updates 1) (= sent (* 4 64 2)))))
  (check "and the texel is there" (= (wrong-texels 0) 0))
  ;; a part over the edge ends at it
  (fill-words (+ +texture-at+ (* 4 (+ (* 64 127) 60))) 4 9)
  (sw-texture-part 0 21 20 60 127 50 50)
  (counting (sent uploads updates hits) (rsxr-upload-textures)
    (check "a part ends at the texture's edge" (and (= updates 1) (= sent (* 4 4)))))
  (check "the corner is there" (= (wrong-texels 0) 0))
  (format t "ok   a named part goes alone~%"))

(defun without-a-key ()
  "a texture that nobody gave a key is sent again when its bytes change"
  (fresh)
  (fill-words +texture-at+ (* 32 32) 5)
  (set-texture 0 +texture-at+ 32 32)
  (rsxr-upload-textures)
  (counting (sent uploads updates hits) (rsxr-upload-textures)
    (check "unchanged bytes send nothing" (and (= hits 1) (= sent 0))))
  (mem-write 32 (+ +texture-at+ (* 4 (+ (* 32 17) 31))) #xCAFEF00D)
  (counting (sent uploads updates hits) (rsxr-upload-textures)
    (check "one changed texel sends its row" (and (= updates 1) (= uploads 0) (= sent (* 4 32)))))
  (check "no old texel is left" (= (wrong-texels 0) 0))
  (format t "ok   a texture without a key follows its bytes~%"))

(defun another-reading ()
  "the same bytes with another swizzle, format or pitch are another texture"
  (fresh)
  (fill-words +texture-at+ (* 16 20) 6)
  (let ((readings `((:swizzle (r g b a)) (:swizzle (b g r a)) (:format ,(texfmt-code a8b8g8r8)) (:pitch 80))))
    (dolist (reading readings)
      (apply #'set-texture 0 +texture-at+ 16 16 :key 7 reading)
      (check "taken" (= (rsxr-upload-textures) 1))
      (check (format nil "~A reads its own texels" reading) (= (wrong-texels 0) 0)))
    (check "each has its place" (= *rsxr-ntex* (length readings)))
    (counting (sent uploads updates hits)
        (progn (apply #'set-texture 0 +texture-at+ 16 16 :key 7 (first readings)) (rsxr-upload-textures))
      (check "the first is still there" (and (= hits 1) (= sent 0)))))
  (format t "ok   swizzle, format and pitch tell textures apart~%"))

(defun kept-in-another-way ()
  "where the texels are not in guest memory as the state says, nothing is summed"
  (fresh)
  (let ((*plain* 0))
    (fill-words +texture-at+ 64 8)
    (set-texture 0 +texture-at+ 8 8)
    (rsxr-upload-textures)
    (mem-write 32 +texture-at+ #x01020304)
    (counting (sent uploads updates hits) (rsxr-upload-textures)
      (check "without a key each draw sends it" (and (= uploads 1) (= sent 256))))
    (check "its texels are today's" (= (wrong-texels 0) 0))
    (setf (aref *sw-tx-hash* 0) 3)
    (rsxr-upload-textures)
    (counting (sent uploads updates hits) (rsxr-upload-textures)
      (check "with its key it is found" (and (= hits 1) (= sent 0)))))
  (format t "ok   a machine with texels of its own~%"))

(defun emptied-in-a-draw ()
  "the cache has no room for a draw's second texture: both are right after it"
  (fresh)
  (fill-words +texture-at+ 1024 11)
  (fill-words +other-at+ 1024 12)
  (let ((limit *rsxr-tex-limit*))
    (setq *rsxr-tex-limit* (+ *rsxr-tex-base* (* 2 4096)))
    (set-texture 0 +texture-at+ 32 16)
    (rsxr-upload-textures)
    (set-texture 0 +texture-at+ 32 32)
    (set-texture 1 +other-at+ 32 32)
    (check "taken" (= (rsxr-upload-textures) 1))
    (check "two places" (/= (aref isa.rsx::*rsx-hd-tex-u-off* 0) (aref isa.rsx::*rsx-hd-tex-u-off* 1)))
    (check "the first unit's" (= (wrong-texels 0) 0))
    (check "the second unit's" (= (wrong-texels 1) 0))
    ;; two that never fit together are refused, not drawn wrong
    (empty-cache)
    (setq *rsxr-tex-limit* (+ *rsxr-tex-base* 6144))
    (check "no room for both" (= (rsxr-upload-textures) 0))
    (setq *rsxr-tex-limit* limit))
  (format t "ok   the cache emptied between two units~%"))

(defun changed-between-draws ()
  "a draw that waits in the buffer keeps the texels that it was given"
  (fresh)
  (setf (aref *sw-tx-hash* 0) 0)
  (mem-write 32 +texture-at+ #xFFFF0000)
  (begin-picture)
  (set-texture 0 +texture-at+ 1 1)
  (draw-quad 0 4)
  (check "the first draw waits" (> *rsxr-sw-fifo-pos* 0))
  (mem-write 32 +texture-at+ #xFF0000FF)
  (draw-quad 4 8)
  (check "red, as it was" (= (present-sw-surface-pixel +colour-at+ 1 4) #xFF0000FF))
  (check "blue, as it is" (= (present-sw-surface-pixel +colour-at+ 6 4) #xFFFF0000))
  (check "by the RSX" (= (aref *rsxr-refuse-n* +rsxr-r-tex+) 0))
  (format t "ok   a texture changed between two draws of one batch~%"))

(defun rsxtex-run ()
  (check "the reference RSX opens" (= (rsxr-ensure-ready) 1))
  (every-word-format)
  (named-part)
  (without-a-key)
  (another-reading)
  (kept-in-another-way)
  (emptied-in-a-draw)
  (changed-between-draws)
  (when (/= *bad* 0) (error "present_rsxtex failed: ~D check(s)" *bad*))
  (format t "present_rsxtex: all checks passed~%"))

(rsxtex-run)
