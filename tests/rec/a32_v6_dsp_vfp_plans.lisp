;;;; a32_v6_dsp_vfp_plans.lisp - rec_a32_v6_dsp_vfp's plans on ARM11 (CTR VFP + DSP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let* ((names '(isa.a32::b-a1
                  isa.a32::ssat-a1 isa.a32::usat-a1 isa.a32::ssat16-a1 isa.a32::usat16-a1
                  isa.a32::qdadd-a1 isa.a32::qdsub-a1 isa.a32::usad8-a1 isa.a32::usada8-a1
                  isa.a32::vadd-f-a2 isa.a32::vsub-f-a2 isa.a32::vmul-f-a2 isa.a32::vdiv-a1
                  isa.a32::vmla-f-a2 isa.a32::vnmla-a1 isa.a32::vnmla-a2 isa.a32::vsqrt-a1
                  isa.a32::vcmp-a1 isa.a32::vcmp-a2 isa.a32::vcvt-ds-a1 isa.a32::vcvt-iv-a1))
         (got (car (auto-pair-plans "a32 (arm11) -> x86-64, CTR VFP + DSP"
                                    'isa.a32::a32 (isel-host :x86) :names names
                                    :seeds (guest-seeds 'isa.a32::a32) :strategy :best))))
    (dolist (n names)
      (unless (assoc n got)
        (error "a32_v6_dsp_vfp_plans: ~S failed to produce a proved plan" n)))
    (setq *a32x86-auto*
          (cons (mapcar (lambda (p) (list* (first p) 'isa.a32::a32 (cdr p))) got) nil))))
