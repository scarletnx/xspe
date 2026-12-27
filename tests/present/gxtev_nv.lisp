;;;; gxtev_nv.lisp - verify core:gx-tev-fp-graph lowering to NVIDIA SM89 SASS via gxgrv.lisp + grvnv.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *g* (isa.gx:make-flipper))
(defvar *sass-buf* (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ok* 0)

(defun check (cond msg)
  (unless cond (error "present_gxtev_nv FAIL: ~A" msg))
  (setq *ok* (+ *ok* 1)))

(defun bp-set (reg val)
  (isa.gx:gx-fifo-push *g* 1 #x61)
  (isa.gx:gx-fifo-push *g* 4 (logior (ash reg 24) (logand val #xFFFFFF))))

(defun reset-gx ()
  (isa.gx:gx-reset *g*)
  (bp-set #x00 0)
  (bp-set #x28 0)
  (bp-set #xF3 (logior (ash 7 16) (ash 7 19)))
  (bp-set #xF6 (logior 0 (ash 1 2)))
  (bp-set #xF7 (logior 2 (ash 3 2))))

(defun set-stage-color (s a b c d &key (bias 0) (sub 0) (clamp 1) (scale 0) (dest 0))
  (bp-set (+ #xC0 (* 2 s))
          (logior (logand d 15) (ash (logand c 15) 4) (ash (logand b 15) 8) (ash (logand a 15) 12)
                  (ash (logand bias 3) 16) (ash (logand sub 1) 18) (ash (logand clamp 1) 19)
                  (ash (logand scale 3) 20) (ash (logand dest 3) 22))))

(defun set-stage-alpha (s a b c d &key (bias 0) (sub 0) (clamp 1) (scale 0) (dest 0))
  (bp-set (+ #xC1 (* 2 s))
          (logior (ash (logand d 7) 4) (ash (logand c 7) 7) (ash (logand b 7) 10) (ash (logand a 7) 13)
                  (ash (logand bias 3) 16) (ash (logand sub 1) 18) (ash (logand clamp 1) 19)
                  (ash (logand scale 3) 20) (ash (logand dest 3) 22))))

(defun run-test ()
  (let ((gfx (isa.gx:fl-gfx *g*)))
    ;; 1. Simple ras passthrough -> compute grv -> SM89 SASS
    (reset-gx)
    (set-stage-color 0 15 15 15 10)
    (set-stage-alpha 0 7 7 7 5)
    (isa.gx:gx-derive *g* gfx)
    (check (= (present-gx-grv-to-compute gfx 1) 1) "ras-pass to-compute ok")
    (let ((n1 (isel::grvsm89-compile-bytes *sass-buf* 0)))
      (check (and (> n1 0) (= (logand n1 15) 0)) "nv SM89 compiles gx-tev ras-pass to 16B-aligned SASS"))
    ;; 2. Combine + bias + scale + alpha-test -> compute grv -> SM89 SASS
    (reset-gx)
    (bp-set #xF3 (logior #x40 (ash #xC0 8) (ash 4 16) (ash 1 19) (ash 0 22)))
    (set-stage-color 0 2 10 13 2 :bias 1 :sub 0 :scale 1 :clamp 1)
    (set-stage-alpha 0 1 5 7 1 :bias 0 :sub 1 :scale 0 :clamp 1)
    (isa.gx:gx-derive *g* gfx)
    (check (= (present-gx-grv-to-compute gfx 1) 1) "combine+alpha to-compute ok")
    (let ((n2 (isel::grvsm89-compile-bytes *sass-buf* 0)))
      (check (and (> n2 0) (= (logand n2 15) 0)) "nv SM89 compiles gx-tev combine+alpha to 16B-aligned SASS"))
    ;; Force a live chain spanning more than 192 SM89 instructions.
    (bp-set #x00 (ash 1 10))
    (set-stage-color 1 15 15 15 0)
    (set-stage-alpha 1 7 7 7 0)
    (isa.gx:gx-derive *g* gfx)
    (check (and (= (gfx-ref gfx tev-stage count) 2) (= (present-gx-grv-to-compute gfx 1) 1)
                (> (isel::grvsm89-compile-static) (* 192 4))) "oversized TEV fixture")
    (fill *nv-grv-code* #xa5)
    (check (and (= (present-nv-compile-gx-tev gfx) 0) (= (present-nv-grv-why) 1))
           "oversized TEV refused before upload")
    (check (every (lambda (byte) (= byte #xa5)) *nv-grv-code*) "staging buffer untouched")
    ;; 3. Verify present-nv-compile-gx-tev bridge is bound on NVRM presenter
    (check (fboundp 'present-nv-compile-gx-tev) "present-nv-compile-gx-tev exported and bound"))
  (format t "present_gxtev_nv: all checks passed (~D checks)~%" *ok*))

(run-test)
