;;;; flow.lisp - MN10300 / AM33 branches, zero-overhead loops, calls, returns, traps and system control.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mn10300)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mn-build-setlb (e)
    (declare (ignore e))
    `((let ((addr (wrap 32 (+ (mn10300-pc cpu) 1))))
        (declare (type u32 addr))
        (setf (mn10300-lar cpu) addr
              (mn10300-lir cpu) (mn-rd32 addr)))))

  (defun mn-build-jmp (e)
    (let ((op0 (first (mne-ops e))))
      (if (mn-mem-op-p op0)
          ;; jmp (an) -> target is value of register an
          `((setf (mn10300-npc cpu) (wrap 32 ,(mn-eval-atom (second op0)))))
          ;; jmp pcrel16/32
          `((setf (mn10300-npc cpu)
                  (wrap 32 (+ (mn10300-pc cpu) (wrap 32 ,(mn-eval-atom op0)))))))))

  (defun mn-build-call (e)
    ;; call disp, [regs], imm8
    (let* ((ops (mne-ops e))
           (disp (first ops))
           (regs (second ops))
           (imm8 (third ops))
           (len (mne-len e)))
      `((let ((ret-addr (wrap 32 (+ (mn10300-pc cpu) ,len)))
              (target (wrap 32 (+ (mn10300-pc cpu) (wrap 32 ,(mn-eval-atom disp)))))
              (rmask (wrap 8 ,(mn-eval-atom regs)))
              (frame (wrap 32 ,(mn-eval-atom imm8))))
          (declare (type u32 ret-addr target frame) (type u8 rmask))
          (mn-push32 (mn10300-sp cpu) ret-addr)
          (mn-movm-push (mn10300-sp cpu) rmask)
          (setf (mn10300-sp cpu) (wrap 32 (- (mn10300-sp cpu) frame))
                (mn10300-mdr cpu) ret-addr
                (mn10300-npc cpu) target)))))

  (defun mn-build-calls (e)
    (let ((op0 (first (mne-ops e)))
          (len (mne-len e)))
      `((let ((ret-addr (wrap 32 (+ (mn10300-pc cpu) ,len)))
              (target ,(if (mn-mem-op-p op0)
                           `(wrap 32 ,(mn-eval-atom (second op0)))
                           `(wrap 32 (+ (mn10300-pc cpu) (wrap 32 ,(mn-eval-atom op0)))))))
          (declare (type u32 ret-addr target))
          (mn-push32 (mn10300-sp cpu) ret-addr)
          (setf (mn10300-npc cpu) target)))))

  (defun mn-build-ret (e)
    ;; ret [regs], imm8 -> pop frame, regs, return address from stack
    (let* ((ops (mne-ops e))
           (regs (first ops))
           (imm8 (second ops)))
      `((let ((rmask (wrap 8 ,(mn-eval-atom regs)))
              (frame (wrap 32 ,(mn-eval-atom imm8))))
          (declare (type u8 rmask) (type u32 frame))
          (setf (mn10300-sp cpu) (wrap 32 (+ (mn10300-sp cpu) frame)))
          (mn-movm-pop (mn10300-sp cpu) rmask)
          (setf (mn10300-npc cpu) (mn-pop32 (mn10300-sp cpu)))))))

  (defun mn-build-retf (e)
    ;; retf [regs], imm8 -> fast return using MDR, discarding stacked return slot
    (let* ((ops (mne-ops e))
           (regs (first ops))
           (imm8 (second ops)))
      `((let ((rmask (wrap 8 ,(mn-eval-atom regs)))
              (frame (wrap 32 ,(mn-eval-atom imm8))))
          (declare (type u8 rmask) (type u32 frame))
          (setf (mn10300-sp cpu) (wrap 32 (+ (mn10300-sp cpu) frame)))
          (mn-movm-pop (mn10300-sp cpu) rmask)
          (setf (mn10300-sp cpu) (wrap 32 (+ (mn10300-sp cpu) 4))
                (mn10300-npc cpu) (mn10300-mdr cpu))))))

  (defun mn-build-rets (e)
    (declare (ignore e))
    `((setf (mn10300-npc cpu) (mn-pop32 (mn10300-sp cpu)))))

  (defun mn-build-rti (e)
    (declare (ignore e))
    `((let* ((saved-epsw (mn-pop32 (mn10300-sp cpu)))
             (saved-pc (mn-pop32 (mn10300-sp cpu))))
        (declare (type u32 saved-epsw saved-pc))
        (setf (mn10300-epsw cpu) saved-epsw
              (mn10300-npc cpu) saved-pc))))

  (defun mn-build-rtm (e)
    (declare (ignore e))
    `((let* ((saved-epsw (mn-pop32 (mn10300-msp cpu)))
             (saved-pc (mn-pop32 (mn10300-msp cpu))))
        (declare (type u32 saved-epsw saved-pc))
        (setf (mn10300-epsw cpu) saved-epsw
              (mn10300-npc cpu) saved-pc))))

  (defun mn-build-trap (e)
    (declare (ignore e))
    `((setf (mn10300-trap-vec cpu) 0)
      (raise :trap)))

  (defun mn-build-syscall (e)
    (let ((ops (mne-ops e)))
      (if ops
          `((setf (mn10300-trap-vec cpu) (wrap 16 ,(mn-eval-atom (first ops))))
            (raise :syscall))
          `((setf (mn10300-trap-vec cpu) 0)
            (raise :syscall)))))

  (defun mn-build-break (e)
    (declare (ignore e))
    `((setf (mn10300-stop cpu) 1)
      (raise :break)))

  (defun mn-build-nop (e)
    (declare (ignore e))
    `((progn 0))))

(defmn-family setlb mn-build-setlb)
(defmn-family jmp mn-build-jmp)
(defmn-family call mn-build-call)
(defmn-family calls mn-build-calls)
(defmn-family ret mn-build-ret)
(defmn-family retf mn-build-retf)
(defmn-family rets mn-build-rets)
(defmn-family rti mn-build-rti)
(defmn-family rtm mn-build-rtm)
(defmn-family trap mn-build-trap)
(defmn-family syscall mn-build-syscall)
(defmn-family break mn-build-break)
(defmn-family nop mn-build-nop)

(defmacro define-mn-int-branches ()
  (let ((bpairs '((blt 0) (bgt 1) (bge 2) (ble 3) (bcs 4) (bhi 5)
                  (bcc 6) (bls 7) (beq 8) (bne 9) (bra 10)
                  (bvc 11) (bvs 12) (bnc 13) (bns 14)))
        (lpairs '((llt 0) (lgt 1) (lge 2) (lle 3) (lcs 4) (lhi 5)
                  (lcc 6) (lls 7) (leq 8) (lne 9) (lra 10))))
    `(progn
       ,@(loop for (op cc) in bpairs
               for kw = (intern (symbol-name op) :keyword)
               append
               (loop for m in (mn-models)
                     for isa = (mn-model-isa m)
                     append
                     (loop for e in (mn-encodings-for-op kw)
                           when (mn-mach-enabled-p m (mne-mach e))
                           collect
                           `(definsn ,isa ,(mne-name e) ,(mne-pattern e)
                              (block mn-sem
                                (setf (mn10300-npc cpu) (wrap 32 (+ (mn10300-pc cpu) ,(mne-len e))))
                                (when (mn-cond-p cpu ,cc)
                                  (setf (mn10300-npc cpu)
                                        (wrap 32 (+ (mn10300-pc cpu)
                                                    (wrap 32 ,(mn-eval-atom (first (mne-ops e))))))))
                                0)))))
       ,@(loop for (op cc) in lpairs
               for kw = (intern (symbol-name op) :keyword)
               append
               (loop for m in (mn-models)
                     for isa = (mn-model-isa m)
                     append
                     (loop for e in (mn-encodings-for-op kw)
                           when (mn-mach-enabled-p m (mne-mach e))
                           collect
                           `(definsn ,isa ,(mne-name e) ,(mne-pattern e)
                              (block mn-sem
                                (setf (mn10300-npc cpu) (wrap 32 (+ (mn10300-pc cpu) ,(mne-len e))))
                                (when (mn-cond-p cpu ,cc)
                                  (setf (mn10300-npc cpu) (mn10300-lar cpu)))
                                0))))))))

(define-mn-int-branches)
