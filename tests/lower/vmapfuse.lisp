;;;; vmapfuse.lisp - lane maps over the same operands, lowered lane by lane once
;; A vector operation's value and its flags are written as two lane maps over the same operands, each
;; testing one result of each lane (a vector guest's FMAC: the single and its flags of one exact
;; double). VMAP's expansion computes that result in each map; ctil lowers consecutive maps of one LET*
;; lane by lane, the subform their bodies share bound once in each lane (tools/ctil/src/passvmap.lisp,
;; VMAP-REWRITE). The values as the maps' (lower_vmapfuse); in the C the shared result's binding
;; (lower_vmapfuse_c). tests/CMakeLists.txt.
(in-package :core)

(defun vf-mix (a b)
  "a lane's result: effect-free, its own function"
  (declare (type (unsigned-byte 32) a b))
  (let ((s 0))
    (declare (type (unsigned-byte 32) s))
    (dotimes (i 3)
      (setq s (wrap 32 (+ (* s 31) a (ash b (- i))))))
    s))

(defun vf-wide (lo hi)
  (declare (type (unsigned-byte 64) lo hi))
  (logior lo (ash hi 64)))

(defun vf-line (name v)
  (declare (type (unsigned-byte 128) v))
  (host-write-string name)
  (host-write-string " ")
  (host-write-hex (ldb (byte 64 64) v) 16)
  (host-write-hex (ldb (byte 64 0) v) 16)
  (host-newline))

(define-entry main "main" ()
  (mem-write 64 #x1000 #x0000000100000002)
  (mem-write 64 #x1008 #xFFFFFFFF80000000)
  (mem-write 64 #x1010 #x0000000700000009)
  (mem-write 64 #x1018 #x123456789ABCDEF0)
  (let* ((x (vf-wide (mem-read 64 #x1000) (mem-read 64 #x1008)))
         (y (vf-wide (mem-read 64 #x1010) (mem-read 64 #x1018)))
         ;; the value and a flag of each lane, both of VF-MIX's result: fused, VF-MIX once a lane
         (v (vmap 32 (lambda (a b) (logxor (vf-mix a b) a)) x y))
         (f (vmap 32 (lambda (p q) (b2i (> (vf-mix p q) 1000))) x y))
         ;; nothing shared with the map before: VMAP's own lowering
         (g (vmap 32 (lambda (a) (wrap 32 (+ a 1))) x)))
    (vf-line "v" v)
    (vf-line "f" f)
    (vf-line "g" g))
  0)
