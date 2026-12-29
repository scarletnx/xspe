;;;; veccover.lisp - host-neutral DEFINSN + SAT vector tile discovery and vector covers (core/veccover.lisp, isel/veccover.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 1. Cross-host DEFINSN-derived SAT-verified discovery on x86-64 (full features and AVX2-only) and A64 NEON:
;;;;    splat tiles (all 4 lane widths on both hosts), special tiles (word-shl-imm, bitgather, mask-to-GPR,
;;;;    bitexpand), and 16-byte lookup tiles with derived OOB semantics (:bit7 on x86, :oob16 on A64).
;;;; 2. Effort-neutrality: populating discovery caches leaves *EFFORT-USED* unchanged.
;;;; 3. Negative SAT refutation: 7 mutated tiles (splat, bitgather, word-shl-imm, bitexpand, mask-to-GPR,
;;;;    byte-lookup, and byte-lookup OOB) pass pre-filter and are refuted by SAT, plus structural guards.
;;;; 4. End-to-end host-neutral vector covers on x86-64 (splat, bitgather, bitexpand, nibble/LUT, widened, ternary)
;;;;    and A64 NEON (DUP splat, static/static-count/dynamic-count byte gathers + rotr + lvlx, :oob16 TBL
;;;;    nibble-split & chunked LUT, widened, static VMAP leaf): every plan proved equal by SAT (PROVE-SAME).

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
(defparameter *vc-has-avx512f* (and (isa.x86:x86-form-host-p 'isa.x86::kmovw.r32.k) t))
(defparameter *vc-has-avx512bw* (and (isa.x86:x86-form-host-p 'isa.x86::vpmovb2m.k.xmm) t))
(defparameter *vc-has-avx512vl* (and (isa.x86:x86-form-host-p 'isa.x86::vpternlogd.xmm.xmm.xmm/m128.imm8) t))

;; 1. Cross-host DEFINSN + SAT tile discovery + effort neutrality
(with-isel-host (*vc-x86-host*)
  (setq *isel-vec-splat-cache* nil *isel-vec-special-cache* nil)
  (let* ((ts (x86-tiles))
         (e0 *effort-used*)
         (splats (isel-vec-splat-tiles ts))
         (sp (isel-vec-special-tiles ts :prefer-p #'x86-nondestructive-tile-p :cost-fn #'x86-special-tile-cost))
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
    (vc-check (eq (and (getf sp :k2r) t) *vc-has-avx512f*) "x86 :k2r feature match" (getf sp :k2r))
    ;; SSE2-only subset discovery: finds legacy PMOVMSKB / PSLLW, no :byte-lookup or AVX-512 mask tiles
    (let* ((sse2-ts (remove-if-not (lambda (tl)
                                     (let ((f (and (symbolp (getf tl :op)) (isa.x86:find-x86-form (getf tl :op)))))
                                       (and f (null (set-difference (isa.x86:x86f-cpuid f) '(:sse :sse2))))))
                                   ts))
           (sp-sse2 (vec-special-tiles sse2-ts #'x86-cost :prefer-p #'x86-nondestructive-tile-p :prove-fn #'isel-vec-prove)))
      (vc-check (getf sp-sse2 :shl16) "sse2 :shl16")
      (vc-check (getf sp-sse2 :mskb) "sse2 :mskb")
      (vc-check (null (getf sp-sse2 :byte-lookup)) "sse2 no :byte-lookup")
      (vc-check (null (getf sp-sse2 :b2m)) "sse2 no :b2m"))
    (format t "x86: ~D splats, shl16=~(~A~) mskb=~(~A~) look=~(~A~)(~(~A~))~%"
            (length splats)
            (getf (getf sp :shl16) :op)
            (getf (getf sp :mskb) :op)
            (getf (getf sp :byte-lookup) :op)
            (getf sp :byte-lookup-oob))))

(let* ((ats (a64-neon-tiles))
       (asplats (isel-vec-splat-tiles ats))
       (asp (isel-vec-special-tiles ats :cost-fn (lambda (op k) (declare (ignore op k)) 1)))
       ;; Also verify vec-word-shl-imm-tile-p accepts narrow unsigned immediates (W >= 3, e.g. imm4)
       (imm4-shl (list :op 'shl-8h-imm4 :rkind :v128 :okinds '(:v128 (:imm 4 :zext)) :params '(s0 imm)
                       :lanes '((16 (s0 imm) (wrap 16 (ash s0 imm)) (:lane16 (:imm 4 :zext))))))
       (sp-imm4 (vec-special-tiles (list imm4-shl) (lambda (op k) (declare (ignore op k)) 1)
                                   :prove-fn #'isel-vec-prove)))
  (dolist (w '(8 16 32 64))
    (vc-check (find w asplats :key #'second) "a64 splat width" w))
  (vc-check (eq (getf (getf sp-imm4 :shl16) :op) 'shl-8h-imm4) "narrow imm4 :shl16 accepted")
  (vc-check (getf asp :byte-lookup) "a64 :byte-lookup")
  (vc-check (eq (getf asp :byte-lookup-oob) :oob16) "a64 :byte-lookup-oob" (getf asp :byte-lookup-oob))
  (format t "a64: ~D splats, look=~A(~(~A~))~%"
          (length asplats)
          (and (getf asp :byte-lookup) (getf (getf asp :byte-lookup) :op))
          (getf asp :byte-lookup-oob)))

;; 2. Negative SAT refutation of mutated tiles: each mutant PASSES syntactic/eval pre-filters
;;    (accepted when prove-fn=nil) and is REFUTED only by SAT (rejected when prove-fn=#'isel-vec-prove),
;;    plus structural safety guards (:lanes/:params order, :clobbers/:traps, oob-kind=nil).
(let* ((bg-spec (vec-bitgather-spec 's0))
       (be-spec (vec-bitexpand-spec 'k0))
       (bad-splat (list :op 'bad-splat :rkind :v128 :okinds '(:v128) :params '(s0) :lanes nil
                        :body '(dpb 0 (byte 8 8) (vsplat 8 (wrap 8 s0)))))
       (fake-splat-bytes (lambda (tl) (declare (ignore tl))
                           (loop repeat 16 collect '(bit-field s0 0 8))))
       (bad-bg (list :op 'bad-bg :rkind :i64 :okinds '(:v128) :params '(s0)
                     :body `(if (and (= (bit-at s0 7) 1) (= (bit-at s0 15) 1)) 0 ,bg-spec)))
       (bad-shl (list :op 'bad-shl :rkind :v128 :okinds '(:v128 (:imm 8 :zext)) :params '(s0 imm)
                      :lanes '((16 (s0 imm) (if (and (= s0 1) (= imm 2)) 0 (wrap 16 (ash s0 imm)))
                                   (:lane16 (:imm 8 :zext))))))
       (bad-be (list :op 'bad-be :rkind :v128 :okinds '(:k64) :params '(k0)
                     :body `(if (= k0 3) 0 ,be-spec)))
       (bad-k2r (list :op 'bad-k2r :rkind :i64 :okinds '(:k64) :params '(k0)
                      :body '(if (= k0 2) #x10002 (wrap 16 k0))))
       (bad-bl (list :op 'bad-bl :rkind :v128 :okinds '(:v128 :v128) :params '(s0 s1)
                     :body '(vmap 8 (lambda (s1) (if (and (= s0 0) (= s1 0)) 1 (if (< s1 16) (lane-le 8 s0 (bit-field s1 0 4)) 0))) s1)
                     :lanes '((8 (s0 s1) (if (and (= s0 0) (= s1 0)) 1 (if (< s1 16) (lane-le 8 s0 (bit-field s1 0 4)) 0))
                                 (:v128 :lane8)))))
       (bad-oob (list :op 'bad-oob :rkind :v128 :okinds '(:v128 :v128) :params '(s0 s1)
                      :body '(vmap 8 (lambda (s1) (if (= s1 #x20) 1 (if (>= s1 16) 0 (lane-le 8 s0 (bit-field s1 0 4))))) s1)
                      :lanes '((8 (s0 s1) (if (= s1 #x20) 1 (if (>= s1 16) 0 (lane-le 8 s0 (bit-field s1 0 4))))
                                  (:v128 :lane8)))))
       (swapped-bl (list :op 'swapped-bl :rkind :v128 :okinds '(:v128 :v128) :params '(s0 s1)
                         :lanes '((8 (s1 s0) (if (< s0 16) (lane-le 8 s1 (bit-field s0 0 4)) 0)
                                     (:v128 :lane8)))))
       (clobber-shl (list :op 'clobber-shl :rkind :v128 :okinds '(:v128 (:imm 4 :zext)) :params '(s0 imm)
                          :clobbers '(:fpsr-qc)
                          :lanes '((16 (s0 imm) (wrap 16 (ash s0 imm)) (:lane16 (:imm 4 :zext))))))
       (bad-shl-kind (list :op 'bad-shl-kind :rkind :v128 :okinds '(:v128 (:imm 4 :zext)) :params '(s0 imm)
                           :lanes '((16 (s0 imm) (wrap 16 (ash (lane-le 16 s0 0) imm)) (:v128 (:imm 4 :zext))))))
       (nil-op-shl (list :op nil :rkind :v128 :okinds '(:v128 (:imm 4 :zext)) :params '(s0 imm)
                         :lanes '((16 (s0 imm) (wrap 16 (ash s0 imm)) (:lane16 (:imm 4 :zext)))))))
  ;; Pre-filter accepts, SAT refutes:
  (vc-check (vec-splat-tiles (list bad-splat) fake-splat-bytes *lane-widths* nil) "mutant splat passes pre-filter")
  (vc-check (null (vec-splat-tiles (list bad-splat) fake-splat-bytes *lane-widths* #'isel-vec-prove)) "mutant splat SAT-refuted")
  (vc-check (vec-bitgather-tile-p bad-bg nil) "mutant bitgather passes pre-filter")
  (vc-check (null (vec-bitgather-tile-p bad-bg #'isel-vec-prove)) "mutant bitgather SAT-refuted")
  (vc-check (vec-word-shl-imm-tile-p bad-shl nil) "mutant word-shl-imm passes pre-filter")
  (vc-check (null (vec-word-shl-imm-tile-p bad-shl #'isel-vec-prove)) "mutant word-shl-imm SAT-refuted")
  (vc-check (vec-bitexpand-tile-p bad-be nil) "mutant bitexpand passes pre-filter")
  (vc-check (null (vec-bitexpand-tile-p bad-be #'isel-vec-prove)) "mutant bitexpand SAT-refuted")
  (vc-check (vec-mask-to-gpr-tile-p bad-k2r nil) "mutant mask-to-gpr passes pre-filter")
  (vc-check (null (vec-mask-to-gpr-tile-p bad-k2r #'isel-vec-prove)) "mutant mask-to-gpr SAT-refuted")
  (vc-check (vec-byte-lookup-tile-p bad-bl nil) "mutant byte-lookup passes pre-filter")
  (vc-check (null (vec-byte-lookup-tile-p bad-bl #'isel-vec-prove)) "mutant byte-lookup SAT-refuted")
  (vc-check (eq (vec-byte-lookup-oob-kind bad-oob nil) :oob16) "mutant oob passes pre-filter")
  (vc-check (null (vec-byte-lookup-oob-kind bad-oob #'isel-vec-prove)) "mutant oob SAT-refuted")
  ;; Structural safety guards:
  (vc-check (null (vec-byte-lookup-tile-p swapped-bl #'isel-vec-prove)) "swapped :lanes/:params order rejected")
  (vc-check (null (vec-word-shl-imm-tile-p clobber-shl #'isel-vec-prove)) ":clobbers tile rejected")
  (vc-check (null (vec-word-shl-imm-tile-p bad-shl-kind #'isel-vec-prove)) "non-:lane16 shl16 rejected")
  (vc-check (null (vec-word-shl-imm-tile-p nil-op-shl #'isel-vec-prove)) "nil :op rejected")
  (vc-check (null (core::vec-body-closed-p '(let 1 2) '(s0))) "malformed let rejected")
  (vc-check (null (core::vec-body-closed-p '(t 1) '(s0))) "non-op t rejected"))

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
(defparameter *vc-lut-tab* (coerce (loop for i below 256 collect (logand (+ (* i i) (* i 3) 7) 255)) 'vector))
(vc-cover "chunk-lut-aref" '(vmap 8 (lambda (x) (aref *vc-lut-tab* x)) (:reg a)) :v128 '((:reg a)))
;; Verify vec-nibble-cover handles :oob16 (direct index, no +112 bias) and refuses nil oob-kind cleanly
(with-isel-host (*vc-x86-host*)
  (let* ((*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :reg) 128)))
         (ops (isel-vec-cover-ops))
         (look (x86-byte-lookup-tile))
         (parts (vmap-parts '(vmap 8 (lambda (x) (aref *vc-lut-tab* x)) (:reg a))))
         (leaves '((:reg a))))
    (multiple-value-bind (c-nil p-nil)
        (vec-nibble-cover ops look nil parts leaves (make-hash-table :test 'equal))
      (vc-check (and (null c-nil) (null p-nil)) "chunk-lut refuses oob-kind=nil" c-nil p-nil))
    (multiple-value-bind (c-oob p-oob)
        (vec-nibble-cover ops look :oob16 parts leaves (make-hash-table :test 'equal))
      (vc-check (and c-oob p-oob) "chunk-lut covers oob-kind=:oob16")
      (vc-check (not (some (lambda (op) (and (symbolp op) (search "PADDUSB" (symbol-name op)))) (plan-ops p-oob)))
                "chunk-lut :oob16 avoids :bit7 +112 saturating bias"))))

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

;; 4. End-to-end host-neutral covers on A64 NEON (a64vec.lisp -> veccover.lisp + permute.lisp), every plan SAT-proved
(defparameter *vc-a64-host* (isel-host :a64))

(defun vc-a64-cover (name guest leaves &key fields)
  (with-isel-host (*vc-a64-host*)
    (let ((*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :reg) 128)))
          (*field-widths* fields))
      (multiple-value-bind (c plan) (cover (simp guest) :v128 leaves (make-hash-table :test 'equal))
        (vc-check (and c plan) (format nil "a64 cover ~A" name))
        (when plan
          (let* ((h (catch 'unprovable (host-plan-expr plan *vc-a64-host*)))
                 (ok (and (not (and (consp h) (eq (car h) :unsupported)))
                          (eq (car (prove-same (simp guest) `(wrap 128 ,h)
                                               :fields fields :reg-width 128))
                              :proved))))
            (when ok (incf *vc-proved*))
            (vc-check ok (format nil "a64 prove ~A" name) plan)))
        (values c plan)))))

;; 4a. A64 dynamic splats via SAT-verified DUP tiles across all 4 lane widths
(dolist (w '(8 16 32 64))
  (vc-a64-cover (format nil "splat-~D" w) `(vsplat ,w (wrap ,w (:reg a))) '((:reg a))))

;; 4b. A64 static byte gathers (byte swap, constant byte shift, constant rotr via indexed EXT) via permute.lisp
(vc-a64-cover "bswap-128" '(bswap 128 (:reg a)) '((:reg a)))
(vc-a64-cover "shr-3bytes" '(ash (wrap 128 (:reg a)) -24) '((:reg a)))
(vc-a64-cover "shl-5bytes" '(wrap 128 (ash (:reg a) 40)) '((:reg a)))
(multiple-value-bind (c p) (vc-a64-cover "const-rotr-3bytes" '(rotr 128 (:reg a) 24) '((:reg a)))
  (declare (ignore c))
  (vc-check (some (lambda (op) (and (stringp op) (eql 0 (search "ext-advsimd/" op)))) (plan-ops p))
            "a64 const-rotr-3bytes uses EXT" p))

;; 4c. A64 static-count byte gathers via perm-static-plan (e.g. SPU shlqbyi and static rotr)
(vc-a64-cover "static-shl-bytes"  '(wrap 128 (ash (:reg a) (* 8 (wrap 5 n)))) '((:reg a)) :fields '((n . 5)))
(vc-a64-cover "static-rotr-bytes" '(rotr 128 (:reg a) (* 8 (wrap 4 n))) '((:reg a)) :fields '((n . 4)))

;; 4d. A64 dynamic-count byte rotates, left/right shifts, and reversed :oob16 shift-left (lvlx) via perm-dynamic-plan
(vc-a64-cover "dyn-rotl-bytes" '(rotl 128 (:reg a) (* 8 (bit-field (:reg b) 0 4))) '((:reg a) (:reg b)))
(vc-a64-cover "dyn-rotr-bytes" '(rotr 128 (:reg a) (* 8 (bit-field (:reg b) 0 4))) '((:reg a) (:reg b)))
(vc-a64-cover "dyn-shl-bytes"  '(wrap 128 (ash (:reg a) (* 8 (bit-field (:reg b) 0 5)))) '((:reg a) (:reg b)))
(vc-a64-cover "dyn-shr-bytes"  '(ash (wrap 128 (:reg a)) (- (* 8 (bit-field (:reg b) 0 5)))) '((:reg a) (:reg b)))
(vc-a64-cover "dyn-lvlx-bytes" '(wrap 128 (ash (bswap 128 (:reg a)) (* 8 (bit-field (:reg b) 0 5))))
              '((:reg a) (:reg b)))

;; 4e. A64 nibble-split byte functions (ctz8 has no native NEON tile -> forces TBL) and :oob16 chunked LUT AREF
(vc-a64-cover "nibble-bitrev8" '(vmap 8 (lambda (x) (wrap 8 (bitrev 8 x))) (:reg a)) '((:reg a)))
(vc-a64-cover "nibble-clz8"    '(vmap 8 (lambda (x) (wrap 8 (clz 8 x))) (:reg a)) '((:reg a)))
(vc-a64-cover "nibble-cls8"    '(vmap 8 (lambda (x) (wrap 8 (cls 8 x))) (:reg a)) '((:reg a)))
(multiple-value-bind (c p) (vc-a64-cover "nibble-ctz8" '(vmap 8 (lambda (x) (wrap 8 (ctz 8 x))) (:reg a)) '((:reg a)))
  (declare (ignore c))
  (vc-check (member "tbl-advsimd/q1-len0" (plan-ops p) :test #'equal) "a64 nibble-ctz8 uses TBL" p))
(multiple-value-bind (c p) (vc-a64-cover "chunk-lut-aref" '(vmap 8 (lambda (x) (aref *vc-lut-tab* x)) (:reg a)) '((:reg a)))
  (declare (ignore c))
  (vc-check (member "tbl-advsimd/q1-len0" (plan-ops p) :test #'equal) "a64 chunk-lut-aref uses TBL" p))

;; 4f. A64 widened 32->64 lane cover and static VMAP leaf
(vc-a64-cover "widen-32-mean" '(vmap 32 (lambda (a b) (wrap 32 (ash (+ a b) -1))) (:reg a) (:reg b)) '((:reg a) (:reg b)))
(let ((iota (loop for k below 16 sum (ash k (* 8 k)))))
  (vc-a64-cover "static-vmap-leaf" `(vmap 8 (lambda (i) (if (logbitp (- 15 i) m) 255 0)) ,iota)
                nil :fields '((m . 16))))

(format t "veccover: ~:[~D FAIL~;PASS~*~], ~D plans proved~%" (= *vc-bad* 0) *vc-bad* *vc-proved*)
