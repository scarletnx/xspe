;;;; prim.lisp - an RDP primitive as instructions: set-up, row edges, 8-sample coverage and pixel attributes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Which pixels an RDP primitive covers and the attribute values they receive are described here as
;;;; DEFINSN instructions on one state (RDPP, which includes RDPX from rules.lisp), mirroring
;;;; src/isa/psxgpu/prim.lisp and src/isa/gs/prim.lisp:
;;;;
;;;;   RDP-ROW    once a pixel (x, y): the four quarter-rows' clamped edges (SUBROW-0..3), the row's
;;;;              span and unclipped major X (ROW-SPAN), the 8-sample subpixel coverage mask and step
;;;;              index (PIXEL-COVER), and the pixel's RGBA, S/T, W and Z attributes (PIXEL-SHADE,
;;;;              PIXEL-ST, PIXEL-W, PIXEL-Z).
;;;;   RDP-PIXEL  once a pixel (rules.lisp): the colour, texture, combiner, depth, alpha and blender
;;;;              rules reading what RDP-ROW wrote into RDPX.
;;;;
;;;; RDP-PRIM-SETUP prepares RDPP's edge and attribute slopes once per primitive from the command buffer
;;;; (triangle, texture rectangle or fill rectangle), finds the exact tight bounding box [BOX-X0..BOX-X1)
;;;; x [BOX-Y0..BOX-Y1) by running SUBROW-0..3 and ROW-SPAN over its rows, and records whether any row
;;;; runs past the colour image's width. Because RDP-ROW uses pure 32-bit integer arithmetic with zero
;;;; memory accesses, DEFINE-PIXEL-NODES compiles it directly to core:grv nodes alongside RDP-PIXEL so
;;;; both the processor and every compute-capable GPU draw bit-for-bit identical 18-bit halfwords.

(in-package :isa.rdp)

;;; ---- primitive state (RDPP includes RDPX) ------------------------------------------------------------

(defstruct (rdpp (:include rdpx) (:conc-name rdpp-))
  ;; primitive setup registers (written once per primitive on CPU, read by RDP-ROW)
  (flip 0 :type u32) (ldflag 0 :type u32) (cycle 0 :type u32)
  (yh 0 :type u32) (ym 0 :type u32) (yl 0 :type u32)
  (ystart 0 :type u32) (yhlimit 0 :type u32) (yllimit 0 :type u32)
  (clip-xh 0 :type u32) (clip-xl 0 :type u32)
  (xh 0 :type u32) (xm 0 :type u32) (xl 0 :type u32)
  (xh-inc 0 :type u32) (xm-inc 0 :type u32) (xl-inc 0 :type u32)
  (ev (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8)))
  (eddx (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8)))
  (eede (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8)))
  (ewdiff (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8)))
  (ewdxh (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8)))
  ;; bounding box & overlap flags computed during setup
  (box-x0 0 :type u32) (box-y0 0 :type u32) (box-x1 0 :type u32) (box-y1 0 :type u32)
  (past-w 0 :type u32)
  ;; row & pixel-cover intermediates (written by RDP-ROW)
  (sp-maj (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4)))
  (sp-min (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4)))
  (sp-inv (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4)))
  (sp-over (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4)))
  (sp-under (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4)))
  (rx 0 :type u32) (lx 0 :type u32) (row-ok 0 :type u32)
  (unscrx 0 :type u32) (xfrac 0 :type u32) (jstep 0 :type u32)
  ;; row program words
  (row-words (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (16)))
  (row-steps 0 :type u32))

(defisa rdp-row :width 64 :endian :big :state rdpp
  :doc "the RDP's row edge walker, 8-sample subpixel coverage mask, and per-pixel attribute interpolation")

(defregs rdpp
  ;; primitive setup inputs
  (flip :width 1 :storage 32 :doc "1 left-major, 0 right-major")
  (ldflag :width 2 :storage 32 :doc "quarter-row on which unscrx/xfrac are latched: 0 or 3")
  (cycle :width 2 :storage 32 :doc "cycle type: 0 1-cycle, 1 2-cycle, 2 copy, 3 fill")
  (yh :width 14 :storage 32 :doc "top Y in s11.2") (ym :width 14 :storage 32) (yl :width 14 :storage 32)
  (ystart :width 14 :storage 32 :doc "yh aligned to whole row (yh & ~3)")
  (yhlimit :width 14 :storage 32 :doc "max(yh, clip-yh)") (yllimit :width 14 :storage 32 :doc "min(yl, clip-yl)")
  (clip-xh :width 12 :storage 32 :doc "scissor left in u10.2") (clip-xl :width 12 :storage 32 :doc "scissor right in u10.2")
  (xh :width 32 :doc "major edge start aligned to even") (xm :width 32) (xl :width 32)
  (xh-inc :width 32 :doc "major edge quarter-row step") (xm-inc :width 32) (xl-inc :width 32)
  (ev :count 8 :width 32 :doc "attribute initial value at ystart")
  (eddx :count 8 :width 32 :doc "attribute per-pixel step, sign-adjusted for flip")
  (eede :count 8 :width 32 :doc "attribute per-row edge step")
  (ewdiff :count 8 :width 32 :doc "attribute ldflag=3 sub-row adjustment")
  (ewdxh :count 8 :width 32 :doc "attribute fractional-X correction slope")
  ;; row & cover intermediates
  (sp-maj :count 4 :width 13 :storage 32) (sp-min :count 4 :width 13 :storage 32)
  (sp-inv :count 4 :width 1 :storage 32) (sp-over :count 4 :width 1 :storage 32) (sp-under :count 4 :width 1 :storage 32)
  (rx :width 11 :storage 32) (lx :width 11 :storage 32) (row-ok :width 1 :storage 32)
  (unscrx :width 12 :storage 32) (xfrac :width 8 :storage 32) (jstep :width 32)
  ;; shared RDPX pixel registers (same slots as rules.lisp so RDP-ROW feeds RDP-PIXEL directly)
  (x :width 10 :storage 32 :slot rdpx-x) (y :width 10 :storage 32 :slot rdpx-y)
  (mask :width 8 :storage 32 :slot rdpx-mask) (step :width 2 :storage 32 :slot rdpx-step)
  (keep :width 1 :storage 32 :slot rdpx-keep)
  (attr :count 4 :width 18 :storage 32 :slot rdpx-attr)
  (st :count 2 :width 16 :storage 32 :slot rdpx-st)
  (w :width 16 :storage 32 :slot rdpx-w) (zin :width 22 :storage 32 :slot rdpx-zin))

;;; ---- RDP-ROW instructions (stages 0..9) --------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *rdp-row-stages*
    '(subrow-0 subrow-1 subrow-2 subrow-3 row-span pixel-cover pixel-shade pixel-st pixel-w pixel-z)
    "RDP-ROW stages in execution order; stage index sits in bits 63..56 of the 64-bit word")
  (defun rdp-row-stage (name)
    (or (position name *rdp-row-stages*)
        (error "no stage ~S in RDP-ROW" name))))

(defmacro defrdprow (name stage doc &body body)
  "define instruction NAME of RDP-ROW at STAGE (opcode in bits 63..56, low 56 bits zero)"
  `(definsn rdp-row ,name ,(format nil "~8,'0B --------------------------------------------------------" (rdp-row-stage stage))
     (:doc ,doc)
     ,@body))

(defmacro define-rdp-subrows ()
  `(progn
     ,@(loop for s below 4
             for name = (intern (format nil "SUBROW-~D" s) :isa.rdp)
             collect `(defrdprow ,name ,name
                          ,(format nil "quarter-row ~D of row Y: evaluate major/minor edges, clamp to scissor, test crossing" s)
                        (let* ((k (+ (* 4 (reg y)) ,s))
                               (ys (sext 14 (reg ystart)))
                               (ym (sext 14 (reg ym)))
                               (yhlim (sext 14 (reg yhlimit)))
                               (yllim (sext 14 (reg yllimit)))
                               (dr (wrap 32 (- k ys)))
                               (xr (wrap 32 (+ (reg xh) (* dr (reg xh-inc)))))
                               (use-xl (if (and (>= ym ys) (>= k ym)) 1 0))
                               (dl (wrap 32 (if (= use-xl 1) (- k ym) (- k ys))))
                               (xl (wrap 32 (if (= use-xl 1)
                                                (+ (reg xl) (* dl (reg xl-inc)))
                                                (+ (reg xm) (* dl (reg xm-inc))))))
                               (ql (sext 14 (ldb (byte 14 14) xl)))
                               (qr (sext 14 (ldb (byte 14 14) xr)))
                               (crossed (if (= (reg flip) 1) (if (< ql qr) 1 0) (if (< qr ql) 1 0)))
                               (inv (if (or (< k yhlim) (>= k yllim) (= crossed 1)) 1 0))
                               ;; EDGE-X on xr (major) and xl (minor)
                               (s-r (if (/= (logand (ash xr -1) #x1FFF) 0) 1 0))
                               (n0-r (logior (logand (ash xr -13) #x1FFE) s-r))
                               (lo (ash (reg clip-xh) 1))
                               (hi (ash (reg clip-xl) 1))
                               (u-r (if (or (logbitp 27 xr) (and (< n0-r lo) (not (logbitp 26 xr)))) 1 0))
                               (n1-r (if (= u-r 1) lo (logior (logand (ash xr -13) #x3FFE) s-r)))
                               (o-r (if (or (logbitp 13 n1-r) (>= (logand n1-r #x1FFF) hi)) 1 0))
                               (maj (logand (if (= o-r 1) hi n1-r) #x1FFF))
                               (s-l (if (/= (logand (ash xl -1) #x1FFF) 0) 1 0))
                               (n0-l (logior (logand (ash xl -13) #x1FFE) s-l))
                               (u-l (if (or (logbitp 27 xl) (and (< n0-l lo) (not (logbitp 26 xl)))) 1 0))
                               (n1-l (if (= u-l 1) lo (logior (logand (ash xl -13) #x3FFE) s-l)))
                               (o-l (if (or (logbitp 13 n1-l) (>= (logand n1-l #x1FFF) hi)) 1 0))
                               (mn (logand (if (= o-l 1) hi n1-l) #x1FFF)))
                          (set-regs ((sp-maj ,s) maj) ((sp-min ,s) mn)
                                    ((sp-inv ,s) inv)
                                    ((sp-over ,s) (logand o-r o-l))
                                    ((sp-under ,s) (logand u-r u-l))))))))
(define-rdp-subrows)

(defrdprow row-span row-span
    "combine the four quarter-rows into the row's span endpoints (RX, LX), validity (ROW-OK), and latched UNSCRX/XFRAC"
  (let* ((flip (reg flip))
         (allinv (logand (reg sp-inv 0) (reg sp-inv 1) (reg sp-inv 2) (reg sp-inv 3)))
         (allover (logand (reg sp-over 0) (reg sp-over 1) (reg sp-over 2) (reg sp-over 3)))
         (allunder (logand (reg sp-under 0) (reg sp-under 1) (reg sp-under 2) (reg sp-under 3)))
         ;; Major and minor whole-pixel endpoints across the four quarter-rows
         (ma0 (ash (reg sp-maj 0) -3)) (mi0 (ash (reg sp-min 0) -3))
         (ma1 (ash (reg sp-maj 1) -3)) (mi1 (ash (reg sp-min 1) -3))
         (ma2 (ash (reg sp-maj 2) -3)) (mi2 (ash (reg sp-min 2) -3))
         (ma3 (ash (reg sp-maj 3) -3)) (mi3 (ash (reg sp-min 3) -3))
         ;; Valid quarter-rows tighten near-major and widen far-minor (matching walk-edges)
         (rx-min (min (if (= (reg sp-inv 0) 0) ma0 2047)
                      (min (if (= (reg sp-inv 1) 0) ma1 2047)
                           (min (if (= (reg sp-inv 2) 0) ma2 2047)
                                (if (= (reg sp-inv 3) 0) ma3 2047)))))
         (rx-max (max (if (= (reg sp-inv 0) 0) ma0 0)
                      (max (if (= (reg sp-inv 1) 0) ma1 0)
                           (max (if (= (reg sp-inv 2) 0) ma2 0)
                                (if (= (reg sp-inv 3) 0) ma3 0)))))
         (lx-max (max (if (= (reg sp-inv 0) 0) mi0 0)
                      (max (if (= (reg sp-inv 1) 0) mi1 0)
                           (max (if (= (reg sp-inv 2) 0) mi2 0)
                                (if (= (reg sp-inv 3) 0) mi3 0)))))
         (lx-min (min (if (= (reg sp-inv 0) 0) mi0 2047)
                      (min (if (= (reg sp-inv 1) 0) mi1 2047)
                           (min (if (= (reg sp-inv 2) 0) mi2 2047)
                                (if (= (reg sp-inv 3) 0) mi3 2047)))))
         (rx (if (= flip 1) rx-min rx-max))
         (lx (if (= flip 1) lx-max lx-min))
         (len-ok (if (= flip 1) (if (>= lx rx) 1 0) (if (>= rx lx) 1 0)))
         (ok (if (and (= allinv 0) (= allover 0) (= allunder 0) (= len-ok 1)) 1 0))
         ;; Unclipped major X and fractional X at quarter-row ldflag
         (kld (+ (* 4 (reg y)) (reg ldflag)))
         (dr (wrap 32 (- kld (sext 14 (reg ystart)))))
         (xr-ld (wrap 32 (+ (reg xh) (* dr (reg xh-inc))))))
    (set-regs (rx rx) (lx lx) (row-ok ok)
              (unscrx (ldb (byte 12 16) xr-ld))
              (xfrac (ldb (byte 8 8) xr-ld)))))

(defmacro subrow-cvg-bits (s fmask)
  "2-bit coverage contribution of quarter-row S at pixel X (matching raster.lisp SPAN-COVERAGE)"
  `(let* ((left (if (= flip 1) (reg sp-maj ,s) (reg sp-min ,s)))
          (right (if (= flip 1) (reg sp-min ,s) (reg sp-maj ,s)))
          (li (ash left -3)) (ri (ash right -3))
          (lcvg (logand (ash #xF (- (ash (+ (logand left 7) 1) -1))) ,fmask))
          (rcvg (logand (ash #xF0 (- (ash (+ (logand right 7) 1) -1))) ,fmask)))
     (cond ((or (= (reg sp-inv ,s) 1) (< x li) (> x ri)) 0)
           ((and (= x li) (= x ri)) (logand lcvg rcvg))
           ((= x li) lcvg)
           ((= x ri) rcvg)
           (t ,fmask))))

(defrdprow pixel-cover pixel-cover
    "pixel (X, Y)'s 8-sample subpixel coverage MASK, KEEP flag, copy STEP (0..3), and attribute step count JSTEP"
  (let* ((x (reg x)) (flip (reg flip)) (rx (reg rx)) (lx (reg lx)) (cycle (reg cycle))
         (lo (if (= flip 1) rx lx)) (hi (if (= flip 1) lx rx))
         (in (if (and (= (reg row-ok) 1) (>= x lo) (<= x hi)) 1 0))
         (m0 (subrow-cvg-bits 0 #xA))
         (m1 (subrow-cvg-bits 1 #x5))
         (m2 (subrow-cvg-bits 2 #xA))
         (m3 (subrow-cvg-bits 3 #x5))
         (m (logior (ash (logior m0 m1) 4) (logior m2 m3)))
         (keep (if (>= cycle 2) in (if (and (= in 1) (/= m 0)) 1 0)))
         (unscr (sext 12 (reg unscrx)))
         (scdiff (logand (if (= flip 1) (- rx unscr) (- unscr rx)) #xFFF))
         (dx-span (if (= flip 1) (- x rx) (- rx x)))
         (native (wrap 32 (if (= flip 1) (- x unscr) (- unscr x))))
         (step (if (= cycle 2) (logand native 3) 0))
         (jstep (if (= cycle 2) (ash native -2) (wrap 32 (+ scdiff dx-span)))))
    (set-regs (mask m) (keep keep) (step step) (jstep jstep))))

(defmacro rdp-attr-at (a)
  "attribute A (0..7) evaluated at pixel (X, Y) from row-index, XFRAC and JSTEP (matching raster.lisp WALK-PIXELS)"
  `(let* ((row-idx (wrap 32 (- (reg y) (ash (sext 14 (reg ystart)) -2))))
          (wv (wrap 32 (+ (reg ev ,a) (* row-idx (reg eede ,a)))))
          (base (logand (wrap 32 (+ (logand wv #xFFFFFE00) (reg ewdiff ,a) (- (* (reg xfrac) (reg ewdxh ,a))))) #xFFFFFC00)))
     (wrap 32 (+ base (* (reg eddx ,a) (reg jstep))))))

(defrdprow pixel-shade pixel-shade
    "shade R G B A attributes (18-bit) at pixel (X, Y)"
  (set-regs ((attr 0) (ldb (byte 18 14) (rdp-attr-at 0)))
            ((attr 1) (ldb (byte 18 14) (rdp-attr-at 1)))
            ((attr 2) (ldb (byte 18 14) (rdp-attr-at 2)))
            ((attr 3) (ldb (byte 18 14) (rdp-attr-at 3)))))

(defrdprow pixel-st pixel-st
    "texture S and T attributes (16-bit) at pixel (X, Y)"
  (set-regs ((st 0) (ldb (byte 16 16) (rdp-attr-at 4)))
            ((st 1) (ldb (byte 16 16) (rdp-attr-at 5)))))

(defrdprow pixel-w pixel-w
    "perspective W attribute (16-bit) at pixel (X, Y)"
  (set-regs (w (ldb (byte 16 16) (rdp-attr-at 6)))))

(defrdprow pixel-z pixel-z
    "depth Z attribute (22-bit) at pixel (X, Y)"
  (set-regs (zin (ldb (byte 22 10) (rdp-attr-at 7)))))

(defun rdp-row-unassigned (p word)
  (declare (type rdpp p) (type u64 word) (ignore p))
  (host-write-string "rdp: row stage ") (host-write-udec (wrap 32 (ash word -56)))
  (host-write-string " has no rule") (host-newline)
  nil)

(define-executor rdp-row-step rdp-row :illegal rdp-row-unassigned)

;;; ---- primitive set-up & row program assembly ---------------------------------------------------------

(defun rdp-row-word (stage)
  "64-bit RDP-ROW instruction word for STAGE index (0..9)"
  (declare (type u32 stage))
  (ash (wrap 64 stage) 56))

(defun rdp-row-program (p)
  "assemble RDP-ROW's instruction words for P's current cycle/perspective/Z-source state -> step count"
  (declare (type rdpp p))
  (let ((w (rdpp-row-words p))
        (cyc (rdpp-cycle p))
        (om (rdp-other-modes p))
        (n 0))
    (declare (type (simple-array u64 (16)) w) (type u32 cyc n) (type u64 om))
    (macrolet ((emit-row (stage)
                 `(setf (aref w n) (ash ,(rdp-row-stage stage) 56) n (+ n 1))))
      (emit-row subrow-0) (emit-row subrow-1) (emit-row subrow-2) (emit-row subrow-3)
      (emit-row row-span) (emit-row pixel-cover)
      (cond
        ((= cyc +cycle-fill+) nil)
        ((= cyc +cycle-copy+) (emit-row pixel-st))
        (t
         (emit-row pixel-shade)
         (emit-row pixel-st)
         (when (logbitp 51 om) (emit-row pixel-w))
         (unless (logbitp 2 om) (emit-row pixel-z)))))
    (setf (rdpp-row-steps p) n)
    n))

(declaim (type rdpp *rdp-prim*))
(defvar *rdp-prim* (make-rdpp) "scratch primitive state for RDP-ROW / RDP-PIXEL card dispatch")

(defun rdp-prim-copy-state (r p)
  "copy R's RDP render state into P (when R and P differ) so RDP-PIXEL-PROGRAM runs on P"
  (declare (type rdp r) (type rdpp p))
  (setf (rdp-rdram-size p) (rdp-rdram-size r)
        (rdp-other-modes p) (rdp-other-modes r)
        (rdp-combine p) (rdp-combine r)
        (rdp-ci-addr p) (rdp-ci-addr r) (rdp-ci-width p) (rdp-ci-width r)
        (rdp-ci-size p) (rdp-ci-size r) (rdp-ci-format p) (rdp-ci-format r)
        (rdp-z-image p) (rdp-z-image r)
        (rdp-prim p) (rdp-prim r) (rdp-env p) (rdp-env r)
        (rdp-blend p) (rdp-blend r) (rdp-fog p) (rdp-fog r)
        (rdp-fill-color p) (rdp-fill-color r)
        (rdp-prim-lod-frac p) (rdp-prim-lod-frac r)
        (rdp-prim-z p) (rdp-prim-z r) (rdp-prim-dz p) (rdp-prim-dz r))
  (dotimes (i 3)
    (setf (aref (rdp-key-width p) i) (aref (rdp-key-width r) i)
          (aref (rdp-key-center p) i) (aref (rdp-key-center r) i)
          (aref (rdp-key-scale p) i) (aref (rdp-key-scale r) i)))
  (dotimes (i 6) (setf (aref (rdp-convert p) i) (aref (rdp-convert r) i)))
  (dotimes (k 8)
    (setf (aref (rdp-t-format p) k) (aref (rdp-t-format r) k)
          (aref (rdp-t-size p) k) (aref (rdp-t-size r) k)
          (aref (rdp-t-line p) k) (aref (rdp-t-line r) k)
          (aref (rdp-t-tmem p) k) (aref (rdp-t-tmem r) k)
          (aref (rdp-t-palette p) k) (aref (rdp-t-palette r) k)
          (aref (rdp-t-clamp-t p) k) (aref (rdp-t-clamp-t r) k)
          (aref (rdp-t-mirror-t p) k) (aref (rdp-t-mirror-t r) k)
          (aref (rdp-t-mask-t p) k) (aref (rdp-t-mask-t r) k)
          (aref (rdp-t-shift-t p) k) (aref (rdp-t-shift-t r) k)
          (aref (rdp-t-clamp-s p) k) (aref (rdp-t-clamp-s r) k)
          (aref (rdp-t-mirror-s p) k) (aref (rdp-t-mirror-s r) k)
          (aref (rdp-t-mask-s p) k) (aref (rdp-t-mask-s r) k)
          (aref (rdp-t-shift-s p) k) (aref (rdp-t-shift-s r) k)
          (aref (rdp-t-sl p) k) (aref (rdp-t-sl r) k)
          (aref (rdp-t-tl p) k) (aref (rdp-t-tl r) k)
          (aref (rdp-t-sh p) k) (aref (rdp-t-sh r) k)
          (aref (rdp-t-th p) k) (aref (rdp-t-th r) k)))
  nil)

(defun rdp-prim-setup (r p kind arg)
  "populate P (RDPP) from R's RDP command KIND (0 fill/rect, 1 triangle, 2 tex-rect) with ARG,
   prepare RDPX coarse gradients, compute exact tight bounding box [BOX-X0..BOX-X1) x [BOX-Y0..BOX-Y1),
   and set PAST-W if any covered pixel lies at or beyond CI-WIDTH -> 1 if box is non-empty, 0 if empty"
  (declare (type rdp r) (type rdpp p) (type u8 kind) (type u64 arg))
  (let* ((px (rdp-px r))
         (ppx (rdp-px p))
         (cycle (px-cycle px)))
    (declare (type u8 cycle))
    (case kind
      (1 (triangle-setup r (wrap 8 arg)))
      (2 (tex-rect-setup r (wrap 8 arg)))
      (t (rect-edges r arg)))
    (rdp-prim-copy-state r p)
    ;; Compute coarse gradients and dzpix/dzenc (matching walk-edges)
    (let* ((edx (px-e-dx px)) (ede (px-e-de px)) (edy (px-e-dy px))
           (ddx (px-d-dx ppx)) (cdx (px-c-dx ppx)) (cdy (px-c-dy ppx))
           (flip (px-flip px))
           (offset (if (= (logxor (px-e-dxneg px) flip) 0) 1 0))
           (ldflag (if (= offset 1) 3 0)))
      (declare (type u8 flip offset ldflag))
      (dotimes (k 8)
        (let* ((dd (if (= k 7) (aref edx k) (logand (aref edx k) (lognot #x1F))))
               (deh (logand (aref ede k) (lognot #x1FF)))
               (dyh (logand (aref edy k) (lognot #x1FF)))
               (wd (if (= offset 1) (sext 32 (+ (- deh (ash deh -2) dyh) (ash dyh -2))) 0))
               (wx (logand (ash (aref edx k) -8) (lognot 1))))
          (declare (type s32 dd deh dyh wd wx))
          (setf (aref ddx k) dd
                (aref (rdpp-ev p) k) (wrap 32 (aref (px-e-v px) k))
                (aref (rdpp-eddx p) k) (if (= flip 1) (wrap 32 dd) (wrap 32 (- 0 dd)))
                (aref (rdpp-eede p) k) (wrap 32 (aref ede k))
                (aref (rdpp-ewdiff p) k) (wrap 32 wd)
                (aref (rdpp-ewdxh p) k) (wrap 32 wx))))
      (dotimes (k 4)
        (setf (aref cdx k) (sext 13 (ash (aref ddx k) -14))
              (aref cdy k) (sext 13 (ash (aref edy k) -14))))
      (setf (aref cdx 4) (sext 22 (ash (aref edx 7) -10))
            (aref cdy 4) (sext 22 (ash (aref edy 7) -10)))
      (if (on (px-z-prim px))
          (setf (px-dzpix ppx) (rdp-prim-dz r))
          (macrolet ((abs15 (v) `(let ((x (ldb (byte 16 16) ,v))) (if (logbitp 15 x) (logand (lognot x) #x7FFF) x))))
            (setf (px-dzpix ppx) (normalize-dz (logand (+ (abs15 (aref edy 7)) (abs15 (aref edx 7))) #xFFFF)))))
      (setf (px-dzenc ppx) (log2-16 (logand (px-dzpix ppx) #xFFFF))
            (px-cycle ppx) cycle
            (px-fb-size ppx) (rdp-ci-size r)
            (px-flip ppx) flip
            (px-seq ppx) (px-seq px)
            (px-tile ppx) (px-tile px)
            (px-z-cmp ppx) (px-z-cmp px)
            (px-z-upd ppx) (px-z-upd px))
      ;; Edge & scissor registers into RDPP
      (let* ((yh (px-e-yh px)) (ym (px-e-ym px)) (yl (px-e-yl px))
             (yhlim (max yh (px-clip-yh px)))
             (yllim (min yl (px-clip-yl px)))
             (y0 (max 0 (ash yhlim -2)))
             (y1 (min 1024 (ash (+ yllim 3) -2))))
        (declare (type s32 yh ym yl yhlim yllim y0 y1))
        (setf (rdpp-flip p) flip
              (rdpp-ldflag p) ldflag
              (rdpp-cycle p) cycle
              (rdpp-yh p) (wrap 14 yh) (rdpp-ym p) (wrap 14 ym) (rdpp-yl p) (wrap 14 yl)
              (rdpp-ystart p) (wrap 14 (px-e-ystart px))
              (rdpp-yhlimit p) (wrap 14 yhlim) (rdpp-yllimit p) (wrap 14 yllim)
              (rdpp-clip-xh p) (logand (px-clip-xh px) #xFFF)
              (rdpp-clip-xl p) (logand (px-clip-xl px) #xFFF)
              (rdpp-xh p) (wrap 32 (rdp-edge-align (px-e-xh px)))
              (rdpp-xm p) (wrap 32 (rdp-edge-align (px-e-xm px)))
              (rdpp-xl p) (wrap 32 (rdp-edge-align (px-e-xl px)))
              (rdpp-xh-inc p) (wrap 32 (rdp-edge-step (px-e-dxhdy px)))
              (rdpp-xm-inc p) (wrap 32 (rdp-edge-step (px-e-dxmdy px)))
              (rdpp-xl-inc p) (wrap 32 (rdp-edge-step (px-e-dxldy px)))
              (rdpp-past-w p) 0)
        ;; Find exact tight bounding box across [y0, y1) using RDP-ROW's own SUBROW-0..3 + ROW-SPAN rules
        (let ((bx0 1024) (by0 1024) (bx1 0) (by1 0) (ciw (rdp-ci-width r)))
          (declare (type u32 bx0 by0 bx1 by1 ciw))
          (when (< y0 y1)
            (loop for row from y0 below y1 do
              (setf (rdpx-y p) (wrap 10 row))
              (rdp-row-step p (ash (rdp-row-stage 'subrow-0) 56))
              (rdp-row-step p (ash (rdp-row-stage 'subrow-1) 56))
              (rdp-row-step p (ash (rdp-row-stage 'subrow-2) 56))
              (rdp-row-step p (ash (rdp-row-stage 'subrow-3) 56))
              (rdp-row-step p (ash (rdp-row-stage 'row-span) 56))
              (when (= (rdpp-row-ok p) 1)
                (let* ((lo (min 1023 (if (= flip 1) (rdpp-rx p) (rdpp-lx p))))
                       (hi (min 1023 (if (= flip 1) (rdpp-lx p) (rdpp-rx p)))))
                  (declare (type u32 lo hi))
                  (when (<= lo hi)
                    (setq bx0 (min bx0 lo)
                          bx1 (max bx1 (+ hi 1))
                          by0 (min by0 (wrap 32 row))
                          by1 (max by1 (+ (wrap 32 row) 1)))
                    (when (>= hi ciw)
                      (setf (rdpp-past-w p) 1)))))))
          (setf (rdpp-box-x0 p) bx0 (rdpp-box-y0 p) by0 (rdpp-box-x1 p) bx1 (rdpp-box-y1 p) by1)
          (rdp-pixel-begin p (px-tile px))
          (rdp-row-program p)
          (if (and (< bx0 bx1) (< by0 by1)) 1 0))))))

(defun rdp-prim-apart-p (p)
  "non-nil when pixels of P cannot safely run in parallel (matching line.lisp LINE-APART-P):
   any pixel lies past CI-WIDTH, or colour and Z images overlap in RDRAM when Z is read/written,
   or 4/8-bit colour image, copy-32, or LLE queued fill-mode triangle"
  (declare (type rdpp p))
  (let ((px (rdp-px p)))
    (or (= (rdpp-past-w p) 1)
        (<= (rdp-ci-size p) +siz-8+)
        (and (= (rdpp-cycle p) +cycle-copy+) (= (rdp-ci-size p) +siz-32+))
        (fill-queued-p px)
        (and (<= (rdpp-cycle p) +cycle-2+)
             (or (on (px-z-cmp px)) (on (px-z-upd px)))
             (let* ((bytes (* 2 (rdp-ci-width p) (rdpp-box-y1 p)))
                    (c (rdp-ci-addr p)) (z (rdp-z-image p)))
               (declare (type u64 bytes) (type u32 c z))
               (if (< c z)
                   (< (- z c) (if (= (rdp-ci-size p) +siz-32+) (* 2 bytes) bytes))
                   (< (- c z) bytes)))))))

(defun rdp-prim-run-cpu (p)
  "execute RDP-ROW + RDP-PIXEL across P's bounding box on the CPU (reference check for card shaders)"
  (declare (type rdpp p))
  (let ((rsteps (rdpp-row-steps p))
        (psteps (rdpx-steps p))
        (rw (rdpp-row-words p))
        (pw (rdpx-words p))
        (drawn 0))
    (declare (type u32 rsteps psteps drawn))
    (loop for row from (rdpp-box-y0 p) below (rdpp-box-y1 p) do
      (setf (rdpx-y p) (wrap 10 row))
      ;; Run quarter-row edge setup + row-span once per row (stages 0..4)
      (dotimes (k 5) (rdp-row-step p (aref rw k)))
      (when (= (rdpp-row-ok p) 1)
        (let* ((flip (rdpp-flip p))
               (lo (if (= flip 1) (rdpp-rx p) (rdpp-lx p)))
               (hi (if (= flip 1) (rdpp-lx p) (rdpp-rx p))))
          (declare (type u32 flip lo hi))
          (loop for col from lo to (min 1023 hi) do
            (setf (rdpx-x p) (wrap 10 col))
            (rdp-row-step p (aref rw 5)) ; pixel-cover
            (when (= (rdpx-keep p) 1)
              (loop for k from 6 below rsteps do (rdp-row-step p (aref rw k)))
              (dotimes (k psteps) (rdp-pixel-step p (aref pw k)))
              (when (or (>= (rdpp-cycle p) +cycle-copy+) (= (rdpx-keep p) 1))
                (setq drawn (+ drawn 1))))))))
    drawn))
