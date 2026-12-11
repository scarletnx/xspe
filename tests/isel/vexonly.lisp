;; SPDX-License-Identifier: GPL-3.0-or-later
;; the x86-64 cost model's preference for EVEX (X86-VEC-ENCODING-PENALTY) is a choice between encodings of one
;; operation: a VEX form is priced one unit above its EVEX twin (VPAND under VPANDQ, VPSLLVQ's two encodings),
;; and not where it has none to take. VPSLLQ xmm, xmm, imm8 has no EVEX form whose meaning is read, so it was
;; priced above VPSLLVQ's EVEX form and a shift by a constant was a shift by a vector of it, a constant pool
;; read in the recompiled code each time; legacy SSE stays dearer than VEX
(in-package :isel)
(with-isel-host ((isel-host :x86))
  (dolist (n '(isa.x86::vpsllq.xmm.xmm.imm8 isa.x86::vpsrlq.xmm.xmm.imm8 isa.x86::vpsllvq.xmm.xmm.xmm/m128
               isa.x86::vpsllvq.xmm.xmm.xmm/m128~2 isa.x86::vpand.xmm.xmm.xmm/m128 isa.x86::vpandq.xmm.xmm.xmm/m128
               isa.x86::vpor.xmm.xmm.xmm/m128 isa.x86::por.xmm.xmm/m128))
    (format t "~(~A~): penalty ~D~%" n (x86-vec-encoding-penalty n))))
(defun vo-cover (name e)
  (with-isel-host ((isel-host :x86))
    (let ((*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :reg) 128)))
          (*print-pretty* nil) (*print-right-margin* 200))
      (multiple-value-bind (c p) (cover (simp e) :v128 '((:reg a)) (make-hash-table :test 'equal))
        (let ((ssa (first (writes-ssa (list (cons '(:v128) p)) (lambda (x) (declare (ignore x)) :v128)))))
          (format t "~A: cost ~D~%" name c)
          (dolist (o ssa) (format t "  ~S~%" o)))))))
(vo-cover "a lane shifted left by 29" '(vmap 64 (lambda (a) (wrap 64 (ash a 29))) (:reg a)))
(vo-cover "a lane shifted right by 52" '(vmap 64 (lambda (a) (ash a -52)) (:reg a)))
(vo-cover "a lane's field moved" '(vmap 64 (lambda (a) (logior (ash (bit-field a 0 23) 29) (bit-at a 40))) (:reg a)))
