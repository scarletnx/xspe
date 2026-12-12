;;;; flow.lisp - Adapteva Epiphany branches, conditional moves, jumps, calls and system control.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.epiphany)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ep-b-bl (e)
    `((set-gpr 14 (wrap 32 (+ (ep-pc cpu) ,(epe-len e))))
      (setf (ep-npc cpu) (wrap 32 (+ (ep-pc cpu) ,(ep-br-disp-expr e))))))

  (defun ep-b-jr (e)
    `((setf (ep-npc cpu) (gpr ,(ep-rn-expr e)))))

  (defun ep-b-jalr (e)
    `((let ((tgt (gpr ,(ep-rn-expr e))))
        (declare (type u32 tgt))
        (set-gpr 14 (wrap 32 (+ (ep-pc cpu) ,(epe-len e))))
        (setf (ep-npc cpu) tgt))))

  (defun ep-b-nop (e) (declare (ignore e)) `((progn 0)))
  (defun ep-b-unimpl (e) (declare (ignore e)) `((raise :unimpl)))
  (defun ep-b-idle (e) (declare (ignore e)) `((setf (ep-stop cpu) 1) (raise :idle)))
  (defun ep-b-bkpt (e) (declare (ignore e)) `((setf (ep-stop cpu) 1) (raise :bkpt)))
  (defun ep-b-mbkpt (e) (declare (ignore e)) `((setf (ep-stop cpu) 1) (raise :mbkpt)))

  (defun ep-b-rti (e)
    (declare (ignore e))
    `((let* ((ipend (aref (ep-cr cpu) 13))
             (imask (aref (ep-cr cpu) 9))
             (act (logand ipend (wrap 32 (lognot imask)))))
        (declare (type u32 ipend imask act))
        ;; clear lowest pending unmasked interrupt bit in ipend
        (when (/= act 0)
          (let ((low (logand act (wrap 32 (- 0 act)))))
            (declare (type u32 low))
            (setf (aref (ep-cr cpu) 13) (logxor ipend low))))
        (setf (ep-status cpu) (logand (ep-status cpu) #xFFFFFFF9)
              (ep-npc cpu) (aref (ep-cr cpu) 8)))))

  (defun ep-b-wand (e)
    (declare (ignore e))
    `((setf (ep-status cpu) (logior (ep-status cpu) #x8))))

  (defun ep-b-gien (e)
    (declare (ignore e))
    `((setf (ep-status cpu) (logand (ep-status cpu) #xFFFFFFFD))))

  (defun ep-b-gidis (e)
    (declare (ignore e))
    `((setf (ep-status cpu) (logior (ep-status cpu) #x2))))

  (defun ep-b-swi (e)
    (declare (ignore e))
    `((setf (ep-trap-num cpu) (ldb (byte 6 10) insn))
      (raise :swi)))

  (defun ep-b-trap (e)
    (declare (ignore e))
    `((setf (ep-trap-num cpu) (ldb (byte 6 10) insn))
      (raise :trap))))

(defep (bl16 bl) ep-b-bl)
(defep (jr16 jr) ep-b-jr)
(defep (jalr16 jalr) ep-b-jalr)
(defep (nop snop sync) ep-b-nop)
(defep (unimpl) ep-b-unimpl)
(defep (idle) ep-b-idle)
(defep (bkpt) ep-b-bkpt)
(defep (mbkpt) ep-b-mbkpt)
(defep (rti) ep-b-rti)
(defep (wand) ep-b-wand)
(defep (gien) ep-b-gien)
(defep (gidis) ep-b-gidis)
(defep (swi_num) ep-b-swi)
(defep (trap16) ep-b-trap)

(defmacro define-ep-cond-insns ()
  (let ((bpairs '((beq16 beq 0) (bne16 bne 1) (bgtu16 bgtu 2) (bgteu16 bgteu 3)
                  (blteu16 blteu 4) (bltu16 bltu 5) (bgt16 bgt 6) (bgte16 bgte 7)
                  (blt16 blt 8) (blte16 blte 9) (bbeq16 bbeq 10) (bbne16 bbne 11)
                  (bblt16 bblt 12) (bblte16 bblte 13) (b16 b 14)))
        (cpairs '((cmov16eq cmoveq 0) (cmov16ne cmovne 1) (cmov16gtu cmovgtu 2) (cmov16gteu cmovgteu 3)
                  (cmov16lteu cmovlteu 4) (cmov16ltu cmovltu 5) (cmov16gt cmovgt 6) (cmov16gte cmovgte 7)
                  (cmov16lt cmovlt 8) (cmov16lte cmovlte 9) (cmov16beq cmovbeq 10) (cmov16bne cmovbne 11)
                  (cmov16blt cmovblt 12) (cmov16blte cmovblte 13) (cmov16b cmovb 14))))
    `(progn
       ,@(loop for m in (ep-models)
               for isa = (ep-model-isa m)
               append
               (append
                (loop for (s16 s32 cc) in bpairs
                      append
                      (loop for nm in (list s16 s32)
                            for e = (ep-find-enc nm)
                            collect
                            `(definsn ,isa ,(epe-name e) ,(epe-pattern e)
                               (block ep-sem
                                 (setf (ep-npc cpu) (wrap 32 (+ (ep-pc cpu) ,(epe-len e))))
                                 (when (ep-cond-p cpu ,cc)
                                   (setf (ep-npc cpu) (wrap 32 (+ (ep-pc cpu) ,(ep-br-disp-expr e)))))
                                 0))))
                (loop for (s16 s32 cc) in cpairs
                      append
                      (loop for nm in (list s16 s32)
                            for e = (ep-find-enc nm)
                            collect
                            `(definsn ,isa ,(epe-name e) ,(epe-pattern e)
                               (block ep-sem
                                 (setf (ep-npc cpu) (wrap 32 (+ (ep-pc cpu) ,(epe-len e))))
                                 (when (ep-cond-p cpu ,cc)
                                   (set-gpr ,(ep-rd-expr e) (gpr ,(ep-rn-expr e))))
                                 0)))))))))

(define-ep-cond-insns)
