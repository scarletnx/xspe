;;;; gxtev_rsx.lisp - verify core:gx-tev-*-graph wiring into the RSX host presenter (rsxraster.lisp + gxgrv.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *g* (isa.gx:make-flipper))
(defparameter *ok* 0)

(defun check (cond msg)
  (unless cond (error "present_gxtev_rsx FAIL: ~A" msg))
  (setq *ok* (+ *ok* 1)))

(defun bp-set (reg val)
  (isa.gx:gx-fifo-push *g* 1 #x61)
  (isa.gx:gx-fifo-push *g* 4 (logior (ash reg 24) (logand val #xFFFFFF))))

(defun run-test ()
  (let ((gfx (isa.gx:fl-gfx *g*)))
    (isa.gx:gx-reset *g*)
    (bp-set #x00 0)
    (bp-set #x28 0)
    (bp-set #xF3 (logior (ash 7 16) (ash 7 19)))
    (bp-set #xF6 (logior 0 (ash 1 2)))
    (bp-set #xF7 (logior 2 (ash 3 2)))
    (bp-set #xC0 (logior 10 (ash 15 4) (ash 15 8) (ash 15 12) (ash 1 19)))
    (bp-set #xC1 (logior (ash 5 4) (ash 7 7) (ash 7 10) (ash 7 13) (ash 1 19)))
    (isa.gx:gx-derive *g* gfx)
    (present-gx-grv-set gfx)
    (check (/= (present-gx-grv-fp-hash) 0) "gx-grv fp hash non-zero")
    (check (= (present-gx-grv-fp-graph) 1) "gx-grv fp graph builds")
    (let ((nvp (present-rsxr-gx-tev-vp)))
      (check (> nvp 0) "rsxraster compiles gx-tev-vs-graph to RSX VP instructions"))
    ;; Also invoke present-rsxr-gx-tev-fp cleanly (returns slot count or 0 refusal if int ops unsupported on NV47 FP)
    (let ((nfp (present-rsxr-gx-tev-fp gfx)))
      (check (>= nfp 0) "rsxraster present-rsxr-gx-tev-fp executes cleanly")))
  (format t "present_gxtev_rsx: all checks passed (~D checks)~%" *ok*))

(run-test)
