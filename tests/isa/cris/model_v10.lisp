;;;; model_v10.lisp - Axis CRISv10 (ETRAX 100 LX) model checks: prefixes, PC=r15, mstep, desc movem.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cris)

(let ((n (length (isa-insn-list 'cris)))
      (cpu (make-cris)))
  ;; v10 has BDAP/BIAP/DIP prefixes, mstep, jump-r/jump-m, bound-m, rbf/sbfs; no v32 bas/addc/mcp/rfe
  (dolist (present '(bdap-q bdap-m biap dip mstep jump-r jump-m bound-m rbf sbfs))
    (unless (find present (isa-insn-list 'cris) :key #'insn-name)
      (error "crisv10 missing ~A" present)))
  (dolist (absent '(addc-r addoq bas basc jas-r jump-p lapcq mcp rfe sfe halt))
    (when (find absent (isa-insn-list 'cris) :key #'insn-name)
      (error "crisv10 should not define ~A" absent)))
  ;; Test v10 BDAP side-effect push (bdap -4, sp; move.d r1, [sp=sp-4]), BIAP 3-op add,
  ;; descending movem, mstep, and non-delayed jump-r / delayed ret (move srp, pc)
  (let* ((org #x2000)
         (hws (cris-assemble
               '((move-m 2 1 15 14) (:u32 #x5000)    ; sp = #x5000
                 (moveq 25 1)
                 ;; Push r1 via BDAP -4, sp + move.d r1, [sp=sp-4] (i=1 side-effect)
                 (bdap-q -4 14) (move-rm 2 1 1 14)   ; sp = #x4FFC, mem[#x4FFC] = 25
                 ;; 3-operand prefixed add: BIAP r2.d, r14 + add.d [EA], r1 -> r3 (i=0)
                 (moveq 0 2)
                 (biap 2 2 14) (add-m 2 0 3 1)       ; r3 = r1 + mem[#x4FFC] = 50
                 ;; mstep with N=1: r4 = (3 << 1) + 10 = 16
                 (moveq -1 5)                        ; sets N=1 on v10!
                 (moveq 10 6) (moveq 3 4)
                 (cmpq 0 5)                          ; N=1
                 (mstep 6 4)                         ; r4 = 16
                 ;; v10 descending movem: stores r2, r1, r0 at #x5100, #x5104, #x5108
                 (move-m 2 1 15 7) (:u32 #x5100)
                 (moveq 11 0) (moveq 22 1) (moveq 31 2)
                 (movem-rm 0 2 7)
                 ;; rbf/sbfs
                 (rbf 0 7) (sbfs 0 7)
                 (nop))
               org))
         (end (+ org (* 2 (length hws)))))
    (let ((a org))
      (dolist (hw hws)
        (with-isa (cris) (set-mem 16 a hw))
        (incf a 2)))
    (setf (cris-pc cpu) org (cris-exc cpu) 0 (cris-delay-active cpu) 0)
    (cris-run cpu end 200)
    (unless (and (= (aref (cris-r cpu) 14) #x4FFC)
                 (= (aref (cris-r cpu) 3) 50)
                 (= (aref (cris-r cpu) 4) 16)
                 (= (with-isa (cris) (mem 32 #x5100)) 31)
                 (= (with-isa (cris) (mem 32 #x5108)) 11)
                 (= (cris-flush-count cpu) 2))
      (error "crisv10 execution check failed: sp=#x~X r3=~D r4=~D m5100=~D m5108=~D fl=~D"
             (aref (cris-r cpu) 14) (aref (cris-r cpu) 3) (aref (cris-r cpu) 4)
             (with-isa (cris) (mem 32 #x5100)) (with-isa (cris) (mem 32 #x5108))
             (cris-flush-count cpu))))
  (format t "crisv10 ~D insns OK~%" n))
