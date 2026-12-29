;;;; unitreg.lisp - host-neutral DEFDEVREG -> DEVREG-STATE-WRITES -> PLAN-DEVREG-WRITES -> SAT-proved GEN-VARIANT
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Proves that a second unit (AUX, independent of the N64 RSP) and a second host (:x86, independent of :spu)
;;;; go through the exact same core/devreg + core/unit + rec/gen state-writes pipeline with zero arch-specific lines.

(in-package :rec)

(defparameter *aux-log* nil)
(core:defdevice aux-dev :size #x20)
(core:defdevreg aux-dev plain #x00 :keep #xFF0)
(core:defdevreg aux-dev ro-noop #x04 :access :ro)
(core:defdevreg aux-dev sem #x08 :slot t :read-acts t
  :read (let ((was (core:devreg aux-dev sem))) (setf (core:devreg aux-dev sem) 1) was)
  :write ((setf (core:devreg aux-dev sem) 0)))
(core:defdevreg aux-dev status #x0C :fields ((busy 0 1 :ro) (halt 1 1 :ro)))
(core:defdevreg aux-dev addr #x10 :access :ro :slot t
  :write ((when (= 0 (core:devfield aux-dev status busy)) (setf (core:devreg aux-dev addr) (logand v #xFFFFFC)))
          (core:set-devfield aux-dev status busy 1)))
(core:defdevreg aux-dev ctrl #x14
  :fields ((halt 0 1 :clear-set 0 :keep) (mode 1 1 :clear-set 2 :keep) (irq 4 1 :act ((push :irq *aux-log*)))))
(core:define-device-access aux-dev)

(defun aux-step (cpu) (declare (ignore cpu)) nil)
(defparameter *aux-cpu* nil)
(defparameter *aux-ran* 0)
(defparameter *aux-lost* 0)
(core:defunit aux
  :isa isa.cbc::cbc :cpu *aux-cpu* :step aux-step
  :code (#x1000 #x100 :read)
  :memory ((#x2000 #x200 :read :write))
  :registers ((aux-dev-read aux-dev-write) (0 aux-dev))
  :ran *aux-ran*
  :pages (#x10000 #x80000)
  :lost (setq *aux-lost* 1)
  :clock 1000000 :window 64 :span 64
  :idle (/= (logand (core:devreg aux-dev ctrl) 1) 0))

(defun form-heads (forms head)
  (let ((out nil))
    (labels ((walk (f) (when (consp f) (if (eq (car f) head) (push (second f) out) (mapc #'walk f)))))
      (walk forms))
    (nreverse out)))

(let* ((*print-pretty* nil)
       (isel::*prove-isa* 'isa.cbc::cbc)
       (*rec-gen-step* '(rec-step-address insn))
       (rw (core:unit-register-writes 'aux)))
  (format t "aux slots: ~D~%" (length (getf rw :slots)))
  (dolist (dir (list (cons :read (getf rw :reads)) (cons :write (getf rw :writes))))
    (let ((read-p (eq (car dir) :read)))
      (dolist (ent (cdr dir))
        (let* ((n (car ent)) (ws (cdr ent))
               (v (plan-devreg-writes ws :x86 :width 32 :reg-var 'isa.cbc::ra
                                      :val-target (and read-p 'isa.cbc::rd) :prove t))
               (fits (and v (variant-fits-p v))))
          (unless fits (error "unitreg: aux ~A reg ~D failed cover/SAT/fit on :x86" (car dir) n))
          (multiple-value-bind (emit count vars) (gen-variant (third v) nil nil t)
            (declare (ignore count vars))
            (format t "x86 ~A ~D: proved fits, writes ~D, traps ~D, forms ~D~%"
                    (car dir) n (length (third v))
                    (length (form-heads emit 'rec-trap-begin))
                    (length (append (form-heads emit 'rec-form-exact) (form-heads emit 'x86-form-index))))))))))
