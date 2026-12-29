;;;; exc.lisp - C-SKY exception delivery, reset and test start.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exception delivery (both ABIv1 and ABIv2):
;;;;   EPSR <- PSR
;;;;   EPC  <- PC (for synchronous faults) or NPC (for traps)
;;;;   PSR  <- supervisor mode (S=1), EE=0, IE=0, VEC=vector
;;;;   PC   <- mem32[VBR + 4 * vector]
;;;; The bits of SCE still to come are kept for RTE, RFI and NIR (the manual keeps them in EPSR or FPSR; where in it
;;;; is not public, so they are a register of their own here).

(in-package :isa.csky)

(defun csky-exc-vector (code)
  "Architectural exception vector number for exception CODE."
  (declare (type (unsigned-byte 32) code))
  (cond
    ((= code +exc-reset+)      0)
    ((= code +exc-misaligned+) 1)
    ((= code +exc-access+)     2)
    ((= code +exc-div-zero+)   3)
    ((= code +exc-illegal+)    4)
    ((= code +exc-priv+)       5)
    ((= code +exc-bkpt+)       7)
    ((= code +exc-float+)     30)
    ((= code +exc-trap0+)     16)
    ((= code +exc-trap1+)     17)
    ((= code +exc-trap2+)     18)
    ((= code +exc-trap3+)     19)
    (t                        32)))

(defcskyfn take-exception (code)
  (let* ((vec (if (= code +exc-irq+) (csky-ivec cpu) (csky-exc-vector code)))
         (psr (reg cr +cr-psr+))
         (is-trap (and (>= code +exc-trap0+) (<= code +exc-trap3+)))
         (ret-pc (if is-trap (csky-npc cpu) (csky-pc cpu)))
         (vbr (reg cr +cr-vbr+))
         (handler (csky-mem-r32 cpu (wrap 32 (+ vbr (ash vec 2))))))
    (set-reg cr +cr-epsr+ psr)
    (set-reg cr +cr-epc+ ret-pc)
    (setf (csky-sce-bk cpu) (csky-sce cpu) (csky-sce cpu) 1)
    ;; Enter supervisor mode (S=bit 31), clear EE (bit 8) and IE (bit 6), write VEC (bits 23..16)
    (set-reg cr +cr-psr+ (logior #x80000000
                                 (ash (logand vec #xff) 16)
                                 (logand psr #x7F00FEBF)))
    (setf (csky-pc cpu) handler
          (csky-npc cpu) handler)
    0))

(defcskyfn reset ()
  (dotimes (i 32) (set-reg r i 0))
  (dotimes (i 64) (set-reg cr i 0))
  (dotimes (i 32) (set-reg fr i 0))
  (set-reg cr +cr-psr+ #x80000000)
  (let ((entry (csky-mem-r32 cpu 0)))
    (setf (csky-hi cpu) 0 (csky-lo cpu) 0
          (csky-hi-guard cpu) 0 (csky-lo-guard cpu) 0 (csky-v cpu) 0
          (csky-sce cpu) 1 (csky-sce-bk cpu) 1
          (csky-pc cpu) entry (csky-npc cpu) entry
          (csky-exc cpu) 0 (csky-stop cpu) 0 (csky-refused cpu) 0
          (csky-ex-valid cpu) 0 (csky-irq cpu) 0))
  0)

(defcskyfn start (pc sp)
  (dotimes (i 32) (set-reg r i 0))
  (dotimes (i 64) (set-reg cr i 0))
  (dotimes (i 32) (set-reg fr i 0))
  (set-reg cr +cr-psr+ #x80000100) ; S=1, EE=1
  (set-reg r (sp-idx) sp)
  (setf (csky-hi cpu) 0 (csky-lo cpu) 0
        (csky-hi-guard cpu) 0 (csky-lo-guard cpu) 0 (csky-v cpu) 0
        (csky-sce cpu) 1 (csky-sce-bk cpu) 1
        (csky-pc cpu) pc (csky-npc cpu) pc
        (csky-exc cpu) 0 (csky-stop cpu) 0 (csky-refused cpu) 0
        (csky-ex-valid cpu) 0 (csky-irq cpu) 0)
  0)
