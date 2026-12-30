;;;; espressops.lisp - Espresso (Wii U 32-bit OEA + paired singles) derived seeds and x86-64 plans.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that src/sys/wiiu/start.lisp (MSR=#x0000B000, HID2=#xE0000000) derives
;;;; the three mode seeds (FPSCR[RN]=0, HID2[PSE]=1, MSR[FP]=1) on :espresso and proves
;;;; all 32 scalar FP / paired-single instructions plus MTFSF on x86-64.

(in-package :isel)

(let ((seeds (guest-seeds 'isa.ppc::ppu))
      (fails 0))
  (format t "seeds: ~S~%" seeds)
  (dolist (want '(("FPSCR" 0 2 0) ("HID2" 29 1 1) ("MSR" 13 1 1)))
    (unless (find-if (lambda (s)
                       (and (string= (symbol-name (first s)) (first want))
                            (eql (second s) (second want))
                            (eql (third s) (third want))
                            (eql (fourth s) (fourth want))))
                     seeds)
      (format t "FAIL missing seed ~S in ~S~%" want seeds)
      (incf fails)))
  (let ((fixed '(isa.ppc::fadd isa.ppc::fadds isa.ppc::fsub isa.ppc::fsubs
                 isa.ppc::fmul isa.ppc::fmuls isa.ppc::fdiv isa.ppc::fdivs
                 isa.ppc::fmadd isa.ppc::fmadds isa.ppc::fmsub isa.ppc::fmsubs
                 isa.ppc::fnmadd isa.ppc::fnmadds isa.ppc::fnmsub isa.ppc::fnmsubs
                 isa.ppc::frsp isa.ppc::fctiw isa.ppc::mtfsf
                 isa.ppc::ps_add isa.ppc::ps_sub isa.ppc::ps_mul
                 isa.ppc::ps_muls0 isa.ppc::ps_muls1 isa.ppc::ps_div
                 isa.ppc::ps_madd isa.ppc::ps_msub isa.ppc::ps_nmadd isa.ppc::ps_nmsub
                 isa.ppc::ps_madds0 isa.ppc::ps_madds1
                 isa.ppc::ps_sum0 isa.ppc::ps_sum1))
        (kept  '(isa.ppc::fmr isa.ppc::fabs isa.ppc::fneg isa.ppc::fnabs isa.ppc::fsel
                 isa.ppc::fctiwz isa.ppc::fcmpu isa.ppc::fcmpo
                 isa.ppc::mffs isa.ppc::mtfsfi isa.ppc::mtfsb0 isa.ppc::mtfsb1 isa.ppc::mcrfs
                 isa.ppc::ps_mr isa.ppc::ps_neg isa.ppc::ps_abs isa.ppc::ps_nabs
                 isa.ppc::ps_merge00 isa.ppc::ps_merge01 isa.ppc::ps_merge10 isa.ppc::ps_merge11
                 isa.ppc::ps_sel isa.ppc::ps_cmpu0 isa.ppc::ps_cmpo0 isa.ppc::ps_cmpu1 isa.ppc::ps_cmpo1)))
    (let ((all (append fixed kept)))
      (multiple-value-bind (plans refusals)
          (guest-plans 'isa.ppc::ppu (isel-host :x86) :names all :strategy :best :narrow-scalar t)
        (format t "proved: ~D / ~D~%" (length plans) (length all))
        (dolist (n all)
          (let ((p (assoc n plans)))
            (unless (and p (cdr p))
              (format t "FAIL no plan for ~(~A~) (refusal: ~S)~%" n (assoc n refusals))
              (incf fails)))))))
  (if (= fails 0)
      (format t "isel_espresso_ps: PASS~%")
      (error "isel_espresso_ps: FAIL (~D failures)" fails)))
