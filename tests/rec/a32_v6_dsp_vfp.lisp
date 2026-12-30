;;;; a32_v6_dsp_vfp.lisp - differential test of ARM11 CTR VFP + DSP recompiler vs interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defconstant +org+ #x10000)
(defvar *ref* (make-arm))
(defvar *jit* (make-arm))
(defparameter *fails* 0)

(defmacro enc32 (name &rest given)
  (let* ((sym (intern (symbol-name name) :isa.a32))
         (insn (or (find sym (isa-insns (find-isa 'isa.a32::a32)) :key #'insn-name)
                   (error "a32_v6_dsp_vfp: no instruction ~S" name))))
    (apply #'isa-encode 'isa.a32::a32 sym
           (loop for (f nil nil) in (insn-fields insn)
                 for k = (intern (symbol-name f) :keyword)
                 append (list k (or (getf given k) (if (string= (symbol-name f) "COND") 14 0)))))))

(defun setup-one (cpu cpsr fpscr r0 r1 r2 r3 d0 d1 d2)
  (declare (type arm cpu) (type u32 cpsr fpscr r0 r1 r2 r3) (type u64 d0 d1 d2))
  (dotimes (i 16) (setf (aref (arm-r cpu) i) 0))
  (dotimes (i 16) (setf (aref (arm-d cpu) i) 0))
  (setf (arm-cpsr cpu) cpsr (arm-fpscr cpu) fpscr (arm-pc cpu) +org+ (arm-exc cpu) 0
        (aref (arm-r cpu) 0) r0 (aref (arm-r cpu) 1) r1
        (aref (arm-r cpu) 2) r2 (aref (arm-r cpu) 3) r3
        (aref (arm-d cpu) 0) d0 (aref (arm-d cpu) 1) d1 (aref (arm-d cpu) 2) d2)
  nil)

(defun setup-cpus (cpsr fpscr r0 r1 r2 r3 d0 d1 d2)
  (declare (type u32 cpsr fpscr r0 r1 r2 r3) (type u64 d0 d1 d2))
  (setup-one *ref* cpsr fpscr r0 r1 r2 r3 d0 d1 d2)
  (setup-one *jit* cpsr fpscr r0 r1 r2 r3 d0 d1 d2)
  nil)

(defun check-diff (label nwords)
  (declare (type string label) (type u32 nwords))
  (rec-reset)
  (let ((n (rec-run-one *jit* (+ nwords 4))))
    (declare (type u32 n))
    (dotimes (i n) (arm-step *ref*))
    (let ((ok (and (= (arm-pc *ref*) (arm-pc *jit*))
                   (= (arm-cpsr *ref*) (arm-cpsr *jit*))
                   (= (arm-fpscr *ref*) (arm-fpscr *jit*))
                   (= (arm-exc *ref*) (arm-exc *jit*)))))
      (dotimes (i 15)
        (unless (= (aref (arm-r *ref*) i) (aref (arm-r *jit*) i)) (setq ok nil)))
      (dotimes (i 16)
        (unless (= (aref (arm-d *ref*) i) (aref (arm-d *jit*) i)) (setq ok nil)))
      (unless ok
        (host-write-string "FAIL ") (host-write-string label) (host-newline)
        (setq *fails* (+ *fails* 1)))))
  nil)

(defmacro put-prog (&rest words)
  `(progn
     ,@(loop for w in words for off from 0 by 4
             collect `(mem-write 32 (+ +org+ ,off) ,w :le))
     (mem-write 32 (+ +org+ ,(* 4 (length words))) (enc32 b-a1 :imm24 #xFFFFFE) :le)
     nil))

(define-entry main "main" ()
  ;; 1. DSP + sticky Q-flag: non-saturating (Q=0), saturating (Q=1), non-saturating keeps Q=1
  (put-prog (enc32 ssat-a1 :rd 4 :rn 0 :sat-imm 7 :imm5 0 :sh 0)
            (enc32 ssat-a1 :rd 5 :rn 1 :sat-imm 7 :imm5 0 :sh 0)
            (enc32 usat-a1 :rd 6 :rn 2 :sat-imm 8 :imm5 0 :sh 0)
            (enc32 ssat16-a1 :rd 7 :rn 3 :sat-imm 7)
            (enc32 usat16-a1 :rd 8 :rn 3 :sat-imm 8))
  (setup-cpus #x10 0 100 300 #xFFFFFFFB #xFF00012C 0 0 0)
  (check-diff "dsp-sat-q" 5)

  ;; Sticky Q preserved across non-saturating SSAT + QDADD/QDSUB/USAD8/USADA8
  (put-prog (enc32 ssat-a1 :rd 4 :rn 0 :sat-imm 7 :imm5 0 :sh 0)
            (enc32 qdadd-a1 :rd 5 :rm 1 :rn 2)
            (enc32 qdsub-a1 :rd 6 :rm 1 :rn 2)
            (enc32 usad8-a1 :rd 7 :rn 0 :rm 3)
            (enc32 usada8-a1 :rd 8 :rn 0 :rm 3 :ra 1))
  (setup-cpus #x08000010 0 50 #x80000000 #x50000000 #x01FF1020 0 0 0)
  (check-diff "dsp-qd-usad" 5)

  ;; 2. VFP arithmetic + NaN/Inf/+-0 + VCVT + VCMP
  (put-prog (enc32 vadd-f-a2 :size 2 :vd 0 :d 0 :vn 0 :n 1 :vm 1 :m 0)
            (enc32 vsub-f-a2 :size 2 :vd 1 :d 1 :vn 0 :n 1 :vm 1 :m 0)
            (enc32 vmul-f-a2 :size 2 :vd 2 :d 0 :vn 0 :n 1 :vm 1 :m 0)
            (enc32 vdiv-a1 :size 2 :vd 2 :d 1 :vn 1 :n 0 :vm 0 :m 1)
            (enc32 vmla-f-a2 :size 2 :op 0 :vd 3 :d 0 :vn 0 :n 1 :vm 1 :m 0)
            (enc32 vnmla-a1 :size 2 :op 1 :vd 3 :d 1 :vn 0 :n 1 :vm 1 :m 0)
            (enc32 vnmla-a2 :size 2 :op 1 :vd 4 :d 0 :vn 0 :n 1 :vm 1 :m 0)
            (enc32 vsqrt-a1 :size 2 :vd 4 :d 1 :vm 0 :m 1)
            (enc32 vcmp-a1 :size 2 :e 0 :vd 0 :d 0 :vm 0 :m 1)
            (enc32 vcmp-a2 :size 2 :e 0 :vd 0 :d 1)
            (enc32 vcvt-ds-a1 :vd 5 :d 0 :vm 0 :m 1)
            (enc32 vcvt-iv-a1 :size 2 :opc2 0 :op 1 :vd 6 :d 0 :vm 0 :m 1))
  (setup-cpus #x10 0 #xFFFFFFFB 0 0 0 #x3F8000003FC00000 #x4010000040800000 #x3F800000BF800000)
  (check-diff "vfp-normal" 12)

  ;; Edge values: Inf, -0, NaN
  (setup-cpus #x10 0 0 0 0 0 #x800000007F800000 #x7FC0000100000000 #xFF8000003F800000)
  (check-diff "vfp-edges" 12)

  (unless (> *rec-native* 0)
    (host-write-string "FAIL expected native instructions > 0") (host-newline)
    (setq *fails* (+ *fails* 1)))

  (host-write-string "native ") (host-write-udec *rec-native*)
  (host-write-string " fallback ") (host-write-udec *rec-fallback*) (host-newline)
  (if (= *fails* 0) 0 1))

#-ctil (main)
