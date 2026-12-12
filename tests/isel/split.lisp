;;;; split.lisp - host-neutral generic wide-value split: geometry, SAT proofs (64->2x32, 128->4x32, 32->2x16),
;;;;              and cross-ISA covering with no pair file (VR4300 -> CDC 6600 and VR4300 -> R3000A).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun check-limb-spec (gw hw)
    (multiple-value-bind (l n) (wide-limb-spec gw hw)
      (format t "spec ~D on ~D -> ~Dx~D~%" gw hw n l)))

  (defun check-split-group (title limb-width limbs cases &key fields)
    (let ((ok 0) (fail 0) (*field-widths* fields))
      (dolist (c cases)
        (destructuring-bind (name expr regs) c
          (let ((parts (wide-split expr :limb-width limb-width :limbs limbs)))
            (if (or (null parts) (wide-split-none-p parts))
                (progn (incf fail) (format t "  ~A ~A: not split~%" title name))
                (let ((r (wide-prove-split expr parts :limb-width limb-width
                                           :reg-fields regs :fields fields)))
                  (if (eq (car r) :proved)
                      (incf ok)
                      (progn (incf fail) (format t "  ~A ~A: ~S~%" title name r))))))))
      (format t "~A: ~D/~D proved, ~D failed~%" title ok (length cases) fail)))

  (defun check-wide-pair (title guest host host-isa)
    (let* ((rows (wide-pair-tilings guest host :host-isa host-isa))
           (cov (remove-if-not #'third rows))
           (proofs (prove-wide-pair guest host rows :host-isa host-isa))
           (proved (count :proved proofs :key (lambda (p) (car (second p)))))
           (*print-pretty* nil))
      (format t "~A: ~D one-result instructions, ~D covered~%" title (length rows) (length cov))
      (dolist (r cov)
        (format t "  ~(~A~) cost ~D (~D limbs)~%" (first r) (second r) (length (third r))))
      (dolist (p proofs)
        (unless (eq (car (second p)) :proved)
          (format t "  ~(~A~) ~S~%" (first p) (second p))))
      (format t "~A: ~D of ~D plans proved~%" title proved (length proofs))))

  ;; 1. Limb geometry derived from guest and host register widths
  (check-limb-spec 32 64)
  (check-limb-spec 64 64)
  (check-limb-spec 64 32)
  (check-limb-spec 64 60)
  (check-limb-spec 128 32)
  (check-limb-spec 128 64)
  (check-limb-spec 32 16)
  (check-limb-spec 64 16)

  ;; 2. 64 -> 2x32 exact identities proved by SAT
  (check-split-group
   "64->2x32" 32 2
   `((add64 (+ (:reg a) (:reg b)) (a b))
     (add64-3 (+ (:reg a) (:reg b) 1) (a b))
     (sub64 (- (:reg a) (:reg b)) (a b))
     (neg64 (- (:reg a)) (a))
     (and64 (logand (:reg a) (:reg b)) (a b))
     (or64 (logior (:reg a) (:reg b)) (a b))
     (xor64 (logxor (:reg a) (:reg b)) (a b))
     (not64 (lognot (:reg a)) (a))
     (sext32 (sext 32 (:reg a)) (a))
     (sext16 (sext 16 (:reg a)) (a))
     (wrap32 (wrap 32 (:reg a)) (a))
     (shl-13 (ash (:reg a) 13) (a))
     (shl-41 (ash (:reg a) 41) (a))
     (shr-u-13 (ash (wrap 64 (:reg a)) -13) (a))
     (shr-u-41 (ash (wrap 64 (:reg a)) -41) (a))
     (shr-s-13 (ash (sext 64 (:reg a)) -13) (a))
     (shr-s-41 (ash (sext 64 (:reg a)) -41) (a))
     (srawi (ash (sext 32 (:reg a)) -7) (a))
     (eq64 (b2i (= (:reg a) (:reg b))) (a b))
     (ne64 (b2i (/= (:reg a) (:reg b))) (a b))
     (ltu64 (b2i (< (:reg a) (:reg b))) (a b))
     (lts64 (b2i (< (sext 64 (:reg a)) (sext 64 (:reg b)))) (a b))
     (leu64 (b2i (<= (:reg a) (:reg b))) (a b))
     (ges64 (b2i (>= (sext 64 (:reg a)) (sext 64 (:reg b)))) (a b))
     (carry64 (carry-out 64 (:reg a) (:reg b) 0) (a b))
     (carry32-cin (carry-out 32 (:reg a) (:reg b) (bit-at (:reg c) 0)) (a b c))
     (ovf64 (add-overflow 64 (:reg a) (:reg b) 0) (a b))
     (bit-at-lo (bit-at (:reg a) 5) (a))
     (bit-at-hi (bit-at (:reg a) 47) (a))
     (bit-field-lo (bit-field (:reg a) 4 12) (a))
     (bit-field-hi (bit-field (:reg a) 36 12) (a))
     (dpb-hi (dpb (:reg b) (byte 8 40) (:reg a)) (a b))
     (mul-u32 (* (wrap 32 (:reg a)) (wrap 32 (:reg b))) (a b))
     (mul-s32 (* (sext 32 (:reg a)) (sext 32 (:reg b))) (a b))
     (bswap64 (bswap 64 (:reg a)) (a))
     (le-mem64 (le-mem 64 (:reg a)) (a))))

  ;; 3. WIDE-SEXT-P sign-extension predicate
  (format t "sext-p sext32: ~A, add64: ~A, sext32-128: ~A~%"
          (wide-sext-p '(sext 32 (+ (:reg a) (:reg b))) :limb-width 32 :limbs 2)
          (wide-sext-p '(wrap 64 (+ (:reg a) (:reg b))) :limb-width 32 :limbs 2)
          (wide-sext-p '(sext 32 (:reg a)) :limb-width 32 :limbs 4))

  ;; 4. 128 -> 4x32 multi-limb exact identities proved by SAT
  (check-split-group
   "128->4x32" 32 4
   `((add128 (+ (:reg a) (:reg b)) (a b))
     (sub128 (- (:reg a) (:reg b)) (a b))
     (and128 (logand (:reg a) (:reg b)) (a b))
     (or128 (logior (:reg a) (:reg b)) (a b))
     (xor128 (logxor (:reg a) (:reg b)) (a b))
     (not128 (lognot (:reg a)) (a))
     (sext32-128 (sext 32 (:reg a)) (a))
     (sext64-128 (sext 64 (:reg a)) (a))
     (wrap64-128 (wrap 64 (:reg a)) (a))
     (eq128 (b2i (= (:reg a) (:reg b))) (a b))
     (ne128 (b2i (/= (:reg a) (:reg b))) (a b))
     (ltu128 (b2i (< (:reg a) (:reg b))) (a b))
     (lts128 (b2i (< (sext 128 (:reg a)) (sext 128 (:reg b)))) (a b))
     (shl128-37 (ash (:reg a) 37) (a))
     (shr128-u-70 (ash (wrap 128 (:reg a)) -70) (a))
     (shr128-s-70 (ash (sext 128 (:reg a)) -70) (a))
     (bit-at-100 (bit-at (:reg a) 100) (a))
     (dpb-72 (dpb (:reg b) (byte 8 72) (:reg a)) (a b))
     (bswap128 (bswap 128 (:reg a)) (a))))

  ;; 5. 32 -> 2x16 non-32-bit limb width proved by SAT
  (check-split-group
   "32->2x16" 16 2
   `((add32-16 (+ (:reg a) (:reg b)) (a b))
     (sub32-16 (- (:reg a) (:reg b)) (a b))
     (lts32-16 (b2i (< (sext 32 (:reg a)) (sext 32 (:reg b)))) (a b))
     (bswap32-16 (bswap 32 (:reg a)) (a))))

  ;; 6. Host-neutral cross-ISA covering and SAT proof with no pair file:
  ;;    64-bit VR4300 on 60-bit CDC 6600 (2x32 in X registers) and on 32-bit R3000A (2x32)
  (check-wide-pair "vr4300 -> cdc6600" 'isa.mips::vr4300 (c60-host 'isa.cdc60::cdc6600) 'isa.cdc60::cdc6600)
  (check-wide-pair "vr4300 -> r3000a" 'isa.mips::vr4300 (mips-host 'isa.mips::r3000a) 'isa.mips::r3000a))
