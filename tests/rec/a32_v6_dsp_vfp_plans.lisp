;;;; a32_v6_dsp_vfp_plans.lisp - rec_a32_v6_dsp_vfp's plans on ARM11 (CTR VFP + DSP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; 16 proved ARM11 CTR plans (b-a1 + 4 DSP + 11 VFP), plus minimal T32/T16 entries so
  ;; src/rec/a32.lisp's multi-set tilings resolve.
  ;; Deferred for follow-up: ssat/usat/ssat16/usat16 (variable-width shift saturation bounds)
  ;; and vcvt-ds-a1 (undecoded bit 8 '.' in gen/enc.lisp).
  (let* ((a32-names '(isa.a32::b-a1
                      isa.a32::qdadd-a1 isa.a32::qdsub-a1 isa.a32::usad8-a1 isa.a32::usada8-a1
                      isa.a32::vadd-f-a2 isa.a32::vsub-f-a2 isa.a32::vmul-f-a2 isa.a32::vdiv-a1
                      isa.a32::vmla-f-a2 isa.a32::vnmla-a1 isa.a32::vnmla-a2 isa.a32::vsqrt-a1
                      isa.a32::vcmp-a1 isa.a32::vcmp-a2 isa.a32::vcvt-iv-a1))
         (a32-got (car (auto-pair-plans "a32 (arm11) -> x86-64, CTR VFP + DSP"
                                        'isa.a32::a32 (isel-host :x86) :names a32-names
                                        :seeds (guest-seeds 'isa.a32::a32) :strategy :best)))
         (t32-got (car (auto-pair-plans "t32 (arm11) -> x86-64, minimal"
                                        'isa.a32::t32 (isel-host :x86) :names '(isa.a32::b-t3)
                                        :seeds (guest-seeds 'isa.a32::t32) :strategy :best)))
         (t16-got (car (auto-pair-plans "t16 (arm11) -> x86-64, minimal"
                                        'isa.a32::t16 (isel-host :x86) :names '(isa.a32::b-t1)
                                        :strategy :best))))
    (dolist (n a32-names)
      (unless (assoc n a32-got)
        (error "a32_v6_dsp_vfp_plans: ~S failed to produce a proved plan" n)))
    (setq *a32x86-auto*
          (cons (append (mapcar (lambda (p) (list* (first p) 'isa.a32::a32 (cdr p))) a32-got)
                        (mapcar (lambda (p) (list* (first p) 'isa.a32::t32 (cdr p))) t32-got)
                        (mapcar (lambda (p) (list* (first p) 'isa.a32::t16 (cdr p))) t16-got))
                nil))))
