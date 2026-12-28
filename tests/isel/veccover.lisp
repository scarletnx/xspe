;;;; veccover.lisp - host-neutral DEFINSN + SAT vector tile discovery and vector covers (core/veccover.lisp, isel/veccover.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 1. Cross-host DEFINSN-derived SAT-verified discovery on x86-64 (full features and AVX2-only) and A64 NEON:
;;;;    splat tiles (all 4 lane widths on both hosts), special tiles (word-shl-imm, bitgather, mask-to-GPR,
;;;;    bitexpand), and 16-byte lookup tiles with derived OOB semantics (:bit7 on x86, :oob16 on A64).
;;;; 2. Effort-neutrality: populating discovery caches leaves *EFFORT-USED* unchanged.
;;;; 3. Negative SAT refutation: mutated splat, bitgather, word-shl-imm, bitexpand, and byte-lookup tiles are rejected.
;;;; 4. End-to-end host-neutral vector covers on x86-64 (splat, bitgather, bitexpand, nibble/LUT, widened, ternary):
;;;;    every produced plan is proved equal to the guest expression by SAT (PROVE-SAME).

(in-package :isel)
(setq *print-pretty* nil)

(defparameter *vc-bad* 0)
(defparameter *vc-proved* 0)

(defun vc-check (ok what &rest vals)
  (unless ok
    (incf *vc-bad*)
    (format t "FAIL ~A~{ ~S~}~%" what vals)))

(defun vc-proved-p (guest plan host &optional (rw 128))
  (let* ((h (catch 'unprovable (host-plan-expr plan host)))
         (ok (and (not (and (consp h) (eq (car h) :unsupported)))
                  (eq (car (prove-same (simp guest) `(wrap ,rw ,h) :reg-width 128)) :proved))))
    (when ok (incf *vc-proved*))
    ok))

(defparameter *vc-x86-host* (isel-host :x86))
(defparameter *vc-has-avx512bw* (and (isa.x86:x86-form-host-p 'isa.x86::vpmovb2m.k.xmm) t))
(defparameter *vc-has-avx512vl* (and (isa.x86:x86-form-host-p 'isa.x86::vpternlogd.xmm.xmm.xmm/m128.imm8) t))

;; 1. Cross-host DEFINSN + SAT tile discovery + effort neutrality
(with-isel-host (*vc-x86-host*)
  (setq *isel-vec-splat-cache* nil *isel-vec-special-cache* nil)
  (let* ((ts (x86-tiles))
         (e0 *effort-used*)
         (splats (isel-vec-splat-tiles ts))
         (sp (isel-vec-special-tiles ts :prefer-p #'x86-nondestructive-tile-p))
         (e1 *effort-used*))
    (vc-check (= e0 e1) "effort-neutral discovery" e0 e1)
    (dolist (w '(8 16 32 64))
      (vc-check (find w splats :key #'second) "x86 splat width" w))
    (vc-check (getf sp :shl16) "x86 :shl16")
    (vc-check (getf sp :mskb) "x86 :mskb")
    (vc-check (getf sp :byte-lookup) "x86 :byte-lookup")
    (vc-check (eq (getf sp :byte-lookup-oob) :bit7) "x86 :byte-lookup-oob" (getf sp :byte-lookup-oob))
    (vc-check (eq (getf (x86-byte-lookup-tile) :op) (getf (getf sp :byte-lookup) :op))
              "x86-byte-lookup-tile matches special-tiles")
    (vc-check (eq (and (getf sp :b2m) t) *vc-has-avx512bw*) "x86 :b2m feature match" (getf sp :b2m))
    (vc-check (eq (and (getf sp :m2b) t) *vc-has-avx512bw*) "x86 :m2b feature match" (getf sp :m2b))
    (vc-check (eq (and (getf sp :k2r) t) *vc-has-avx512bw*) "x86 :k2r feature match" (getf sp :k2r))
    (format t "x86: ~D splats, shl16=~(~A~) mskb=~(~A~) look=~(~A~)(~(~A~))~%"
            (length splats)
            (getf (getf sp :shl16) :op)
            (getf (getf sp :mskb) :op)
            (getf (getf sp :byte-lookup) :op)
            (getf sp :byte-lookup-oob))))

(let* ((ats (a64-neon-tiles))
       (asplats (isel-vec-splat-tiles ats))
       (asp (isel-vec-special-tiles ats :cost-fn (lambda (op k) (declare (ignore op k)) 1))))
  (dolist (w '(8 16 32 64))
    (vc-check (find w asplats :key #'second) "a64 splat width" w))
  (vc-check (getf asp :byte-lookup) "a64 :byte-lookup")
  (vc-check (eq (getf asp :byte-lookup-oob) :oob16) "a64 :byte-lookup-oob" (getf asp :byte-lookup-oob))
  (format t "a64: ~D splats, look=~A(~(~A~))~%"
          (length asplats)
          (and (getf asp :byte-lookup) (getf (getf asp :byte-lookup) :op))
          (getf asp :byte-lookup-oob)))

;; 2. Negative SAT refutation of mutated tiles
(let ((bad-splat (list :op 'bad-splat :rkind :v128 :okinds '(:v128) :params '(s0) :lanes nil
                       :body '(dpb (bit-field s0 8 8) (byte 8 8) (vsplat 8 (wrap 8 s0)))))
      (bad-bg (list :op 'bad-bg :rkind :i64 :okinds '(:v128) :params '(s0)
                    :body `(logior ,@(loop for k below 15 collect `(ash (bit-at s0 ,(+ 7 (* 8 k))) ,k)))))
      (bad-shl (list :op 'bad-shl :rkind :v128 :okinds '(:v128 (:imm 8 :zext)) :params '(s0 imm)
                     :lanes '((16 (s0 imm) (wrap 16 (ash s0 (logand imm 15))) (:lane16 (:imm 8 :zext))))))
      (bad-be (list :op 'bad-be :rkind :v128 :okinds '(:k64) :params '(k0)
                    :body `(logior ,@(loop for k below 15 collect `(ash (if (logbitp ,k k0) 255 0) ,(* 8 k))))))
      (bad-bl (list :op 'bad-bl :rkind :v128 :okinds '(:v128 :v128) :params '(s0 s1)
                    :body '(vmap 8 (lambda (s1) (if (< s1 16) (lane-le 8 s0 (logxor (logand s1 15) 1)) 0)) s1)
                    :lanes '((8 (s0 s1) (if (< s1 16) (lane-le 8 s0 (logxor (logand s1 15) 1)) 0) (:v128 :lane8))))))
  (vc-check (null (vec-splat-tiles (list bad-splat) #'perm-tile-bytes *lane-widths* #'isel-vec-prove))
            "mutant splat rejected")
  (vc-check (null (vec-bitgather-tile-p bad-bg #'isel-vec-prove)) "mutant bitgather rejected")
  (vc-check (null (vec-word-shl-imm-tile-p bad-shl #'isel-vec-prove)) "mutant word-shl-imm rejected")
  (vc-check (null (vec-bitexpand-tile-p bad-be #'isel-vec-prove)) "mutant bitexpand rejected")
  (vc-check (null (vec-byte-lookup-tile-p bad-bl #'isel-vec-prove)) "mutant byte-lookup rejected"))

;; 3. End-to-end host-neutral covers on x86-64, every plan SAT-proved
(defun vc-cover (name guest kind leaves &optional (rw (if (eq kind :v128) 128 64)) (lw 128))
  (with-isel-host (*vc-x86-host*)
    (let ((*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :reg) lw))))
      (multiple-value-bind (c plan) (cover (simp guest) kind leaves (make-hash-table :test 'equal))
        (vc-check (and c plan) (format nil "cover ~A" name))
        (when plan
          (vc-check (vc-proved-p guest plan *vc-x86-host* rw) (format nil "prove ~A" name) plan))
        (values c plan)))))

;; 3a. Dynamic splats across all 4 lane widths
(dolist (w '(8 16 32 64))
  (vc-cover (format nil "splat-~D" w) `(vsplat ,w (wrap ,w (:reg a))) :v128 '((:reg a))))

;; 3b. Bit-gather (MSB bit 7 and non-MSB bit 3, to :i64 and to :k64 when AVX-512BW present)
(let ((bg7 `(logior ,@(loop for k below 16 collect `(ash (bit-at (:reg a) ,(+ 7 (* 8 k))) ,k))))
      (bg3 `(logior ,@(loop for k below 16 collect `(ash (bit-at (:reg a) ,(+ 3 (* 8 k))) ,k)))))
  (vc-cover "bitgather-bit7-i64" bg7 :i64 '((:reg a)) 64)
  (vc-cover "bitgather-bit3-i64" bg3 :i64 '((:reg a)) 64)
  (when *vc-has-avx512bw*
    (vc-cover "bitgather-bit7-k64" bg7 :k64 '((:reg a)) 16)
    (vc-cover "bitgather-bit3-k64" bg3 :k64 '((:reg a)) 16)))

;; 3c. Bit-expand (16-bit mask -> 16 bytes of 0xFF/0) when AVX-512BW present
(when *vc-has-avx512bw*
  (let* ((iota (loop for k below 16 sum (ash k (* 8 k))))
         (be `(vmap 8 (lambda (i) (if (logbitp i (wrap 16 (:reg m))) 255 0)) ,iota)))
    (with-isel-host (*vc-x86-host*)
      (let ((*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :reg) 64))))
        (multiple-value-bind (c plan) (cover (simp be) :v128 '((:reg m)) (make-hash-table :test 'equal))
          (vc-check (and c plan) "cover bitexpand")
          (when plan
            (vc-check (vc-proved-p be plan *vc-x86-host* 128) "prove bitexpand" plan)))))))

;; 3d. Nibble-split byte functions (popcnt, bitrev, clz, cls) and chunked constant-table AREF
(vc-cover "nibble-popcnt8" '(vmap 8 (lambda (x) (wrap 8 (popcnt 8 x))) (:reg a)) :v128 '((:reg a)))
(vc-cover "nibble-bitrev8" '(vmap 8 (lambda (x) (wrap 8 (bitrev 8 x))) (:reg a)) :v128 '((:reg a)))
(vc-cover "nibble-clz8"    '(vmap 8 (lambda (x) (wrap 8 (clz 8 x))) (:reg a)) :v128 '((:reg a)))
(vc-cover "nibble-cls8"    '(vmap 8 (lambda (x) (wrap 8 (cls 8 x))) (:reg a)) :v128 '((:reg a)))
(defparameter *vc-lut-tab* (coerce (loop for i below 256 collect (logand (+ (* i 3) 7) 255)) 'vector))
(vc-cover "chunk-lut-aref" '(vmap 8 (lambda (x) (aref *vc-lut-tab* x)) (:reg a)) :v128 '((:reg a)))

;; 3e. Widened lane cover (32->64 bit average and 8->16 bit widened product)
(vc-cover "widen-32-mean" '(vmap 32 (lambda (a b) (wrap 32 (ash (+ a b) -1))) (:reg a) (:reg b))
          :v128 '((:reg a) (:reg b)))
(vc-cover "widen-8-mul"   '(vmap 8 (lambda (a b) (wrap 8 (* a b))) (:reg a) (:reg b))
          :v128 '((:reg a) (:reg b)))

;; 3f. Ternary 3-lane bitwise parity (core/truthtable.lisp -> VPTERNLOGD when AVX-512VL present)
(let ((blend '(vmap 32 (lambda (a b c) (logior (logand a b) (logand (wrap 32 (lognot a)) c)))
                    (:reg a) (:reg b) (:reg c)))
      (xor-or '(vmap 16 (lambda (a b c) (logxor a (logior b c))) (:reg a) (:reg b) (:reg c))))
  (multiple-value-bind (c1 p1) (vc-cover "tern-blend-32" blend :v128 '((:reg a) (:reg b) (:reg c)))
    (declare (ignore c1))
    (when *vc-has-avx512vl*
      (vc-check (intersection (plan-ops p1) (mapcar (lambda (tl) (getf tl :op)) (x86-tern-tiles)))
                "tern-blend uses tern tile" p1)))
  (vc-cover "tern-xor-or-16" xor-or :v128 '((:reg a) (:reg b) (:reg c))))

(format t "veccover: ~:[~D FAIL~;PASS~*~], ~D plans proved~%" (= *vc-bad* 0) *vc-bad* *vc-proved*)
