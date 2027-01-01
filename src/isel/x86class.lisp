;;;; x86class.lisp - the build CPU's vector class for grv's x86 back end: lane width and forms from the host's features and costs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One back end (grvx64.lisp, x86lanes.lisp) for every x86-64 level (docs/build-models.md: x86-64-v1 to v4,
;;;; native). Its plans and its run-time code are written with the VEX.256 forms' names; this file maps each
;;;; name to the form of the build's class, or to none:
;;;;   :ymm      the VEX.256 form itself (AVX2), eight lanes a register
;;;;   :xmm-vex  its VEX.128 twin (AVX without AVX2), four lanes
;;;;   :xmm-sse  the legacy SSE form of the same SDM page (SSE2 to SSE4.2), four lanes: the VEX.128 name
;;;;             less its V and its VVVV operand (the legacy form's destination is also its first source)
;;;; A form maps only where the build CPU runs it (X86-FORM-HOST-P: XSPE_X86_FEATURES), it has a price in the
;;;; build's cost model (XSPE_COST_CPU), and it has no fixed register operand (BLENDVPS's XMM0). The class is
;;;; the one whose run-time forms (GRVX64-CLASS-FORMS) all map, at the lowest price a lane. A plan whose
;;;; forms do not all map is not taken (grvx64.lisp takes the cheapest of a kind's plans that map, or calls
;;;; the kind out); the integer kinds' plans are grvrules.lisp's on the class's own forms (x86lanes.lisp).
;;;; The frame stays eight lanes a word (grvrun.lisp): a four-lane class runs it as two groups.
;;;; AVX-512 (x86-64-v4): its VEX.256 forms are the :ymm class's; its EVEX forms (the "~2" twins) are not
;;;; read yet, nor its 16 lanes and mask registers.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(grvx64-class grvx64-class-lanes grvx64-form grvx64-form-cost))

  (defun grvx64-subst (s pairs)
    "S with each (from . to) of PAIRS put in place"
    (dolist (x pairs s)
      (loop for at = (search (car x) s)
            while at
            do (setq s (concatenate 'string (subseq s 0 at) (cdr x) (subseq s (+ at (length (car x)))))))))

  (defun grvx64-usable-p (sym)
    "SYM names a form the build CPU runs, priced, with no fixed register"
    (let ((f (and sym (isa.x86::x86-form-named sym))))
      (and f (null (search "~" (symbol-name sym)))
           (isa.x86:x86-form-host-p f) (isa.x86::x86-form-cost-units sym)
           (notany (lambda (o) (eq (second o) :fixed)) (isa.x86:x86f-operands f)))))

  (defun grvx64-xmm-twin (ysym)
    "the VEX.128 form of the VEX.256 form YSYM (the same page), or nil"
    (let* ((fy (isa.x86::x86-form-named ysym))
           (x (find-symbol (grvx64-subst (symbol-name ysym) '(("YMM" . "XMM") ("M256" . "M128"))) :isa.x86))
           (fx (and x (isa.x86::x86-form-named x))))
      (and fx fy (eql (isa.x86:x86f-vlen fx) 128) (equal (isa.x86::x86f-page fx) (isa.x86::x86f-page fy)) x)))

  (defun grvx64-sse-twin (xsym)
    "the legacy SSE form of the VEX.128 form XSYM (the same page, the name less V and the VVVV operand), or nil"
    (let* ((fx (isa.x86::x86-form-named xsym)) (s (symbol-name xsym)))
      (when (and fx (char= (char s 0) #\V))
        (let* ((parts (loop with start = 0
                            for dot = (position #\. s :start start)
                            collect (subseq s start dot)
                            while dot do (setq start (1+ dot))))
               (vi (position :vvvv (isa.x86:x86f-operands fx) :key #'second))
               (keep (cons (subseq (first parts) 1)
                           (loop for p in (rest parts) for i from 0 unless (eql i vi) collect p)))
               (name (format nil "~{~A~^.~}" keep))
               (l (find-symbol name :isa.x86))
               (fl (and l (isa.x86::x86-form-named l))))
          (and fl (not (member :avx (isa.x86::x86f-cpuid fl))) (equal (isa.x86::x86f-page fl) (isa.x86::x86f-page fx))
               l)))))

  (defun grvx64-form-in (class ysym)
    "the form of CLASS for the VEX.256 form (or VEX.128, or scalar) YSYM, or nil"
    (let ((f (isa.x86::x86-form-named ysym)))
      (cond ((null f) nil)
            ;; a form of the class already (a plan of grvrules.lisp's on its tiles)
            ((and (eq class :xmm-sse) (eql (isa.x86:x86f-vlen f) 128) (char/= (char (symbol-name ysym) 0) #\V))
             (and (grvx64-usable-p ysym) ysym))
            ;; a scalar form (MOV, CMP, a jump) or one already of the class's width
            ;; (a VEX one, VLDMXCSR, is its legacy twin in the SSE class; VZEROUPPER none)
            ((member (isa.x86:x86f-vlen f) '(0 nil))
             (if (and (eq class :xmm-sse) (member :avx (isa.x86::x86f-cpuid f)))
                 (let ((l (grvx64-sse-twin ysym))) (and (grvx64-usable-p l) l))
                 (and (grvx64-usable-p ysym) ysym)))
            ((eq class :ymm) (and (grvx64-usable-p ysym) ysym))
            (t (let* ((x (if (eql (isa.x86:x86f-vlen f) 128) ysym (grvx64-xmm-twin ysym)))
                      (c (if (and x (eq class :xmm-sse)) (grvx64-sse-twin x) x)))
                 (and (grvx64-usable-p c) c))))))

  ;; the forms every kernel runs (grvx64.lisp's run time): loads and stores of the frame, a copy, the mask
  ;; operations, a compare, the lanes' sign bits
  (defparameter *grvx64-class-forms*
    '(isa.x86::vmovdqu.ymm.ymm/m256 isa.x86::vmovdqu.ymm/m256.ymm isa.x86::vmovaps.ymm.ymm/m256
      isa.x86::vpand.ymm.ymm.ymm/m256 isa.x86::vpandn.ymm.ymm.ymm/m256 isa.x86::vpor.ymm.ymm.ymm/m256
      isa.x86::vpxor.ymm.ymm.ymm/m256 isa.x86::vcmpps.ymm.ymm.ymm/m256.imm8 isa.x86::vmovmskps.reg.ymm
      isa.x86::vaddps.ymm.ymm.ymm/m256 isa.x86::vpaddd.ymm.ymm.ymm/m256))

  (defun grvx64-class-price (class)
    "CLASS's price over its run-time forms for eight lanes, or nil where one does not map"
    (let ((sum 0))
      (dolist (y *grvx64-class-forms* (floor (* 8 sum) (if (eq class :ymm) 8 4)))
        (let ((f (grvx64-form-in class y)))
          (unless f (return nil))
          (incf sum (isa.x86::x86-form-cost-units f))))))

  (defvar *grvx64-class* nil)

  (defun grvx64-class ()
    "the build's class: of those whose forms all map, the lowest price a lane"
    (or *grvx64-class*
        (setq *grvx64-class*
              (let ((best nil) (price nil))
                (dolist (c '(:ymm :xmm-vex :xmm-sse))
                  (let ((p (grvx64-class-price c)))
                    (when (and p (or (null price) (< p price))) (setq best c price p))))
                (or best (error "grvx64: the build CPU has no SSE2 lanes (XSPE_X86_FEATURES)"))))))

  (defun grvx64-class-lanes () (if (eq (grvx64-class) :ymm) 8 4))

  (defun grvx64-form (ysym)
    "the build class's form for YSYM, or nil"
    (grvx64-form-in (grvx64-class) ysym))

  (defun grvx64-form-cost (sym) (or (isa.x86::x86-form-cost-units sym) 1000)))
