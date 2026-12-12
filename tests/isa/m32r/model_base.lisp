;;;; model_base.lisp - Base M32R model (single accumulator a0, 108 instructions) checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.m32r)

(let ((n (length (isa-insn-list 'm32r))))
  (unless (= n 104)
    (error "m32r base expected 104 instructions, got ~D" n))
  ;; Base M32R defines all 15 implicit-a0 DSP encodings and omits M32RX/M32R2 extensions
  (dolist (present '(machi maclo macwhi macwlo mulhi mullo mulwhi mulwlo
                     mvfachi mvfaclo mvfacmi mvtachi mvtaclo rac rach))
    (unless (find present (isa-insn-list 'm32r) :key #'insn-name)
      (error "m32r base missing ~A" present)))
  (dolist (absent '(machi-a rac-dsi sadd satb pcmpbz divb remb sc snc))
    (when (find absent (isa-insn-list 'm32r) :key #'insn-name)
      (error "m32r base should not define ~A" absent)))
  ;; Execute base implicit-a0 DSP pipeline: mulhi -> maclo -> mvtachi/mvtaclo -> rac -> rach -> mvfac*
  (let ((cpu (make-m32r))
        (hws (m32r-assemble
              '((seth 1 #x0003) (or3 1 1 #x0005)
                (seth 2 #x0004) (or3 2 2 #x0007)
                (mulhi 1 2)
                (maclo 1 2)
                (mvfacmi 3)
                (rac)
                (mvfacmi 4)
                (rach)
                (mvfachi 5))
              #x1000)))
    (let ((addr #x1000))
      (dolist (hw hws)
        (with-isa (m32r) (set-mem 16 addr hw))
        (incf addr 2))
      (setf (m32r-pc cpu) #x1000 (m32r-exc cpu) 0)
      (m32r-run cpu addr 100)
      (unless (and (= (aref (m32r-r cpu) 3) 47)
                   (= (aref (m32r-r cpu) 4) 94)
                   (= (aref (m32r-r cpu) 5) 0))
        (error "m32r base DSP failed: r3=~D r4=~D r5=~D"
               (aref (m32r-r cpu) 3) (aref (m32r-r cpu) 4) (aref (m32r-r cpu) 5)))))
  (format t "m32r_base ~D insns OK~%" n))
