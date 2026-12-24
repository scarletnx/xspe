;; mutual recursion through a device's register read: READ-REG catches up
;; (SYNC), which runs a step whose instruction reads a register again
;; (STEP-ONE -> READ-REG). The inner functions are lowered while READ-REG is
;; still in progress, its return type unknown; iterating them alone cannot
;; learn it, so ctil lowers them again in READ-REG's next pass.
(in-package :core)
(declaim (type (unsigned-byte 32) *acc* *pending* *sem*) (type (simple-array (unsigned-byte 32) (4)) *seen*))
(defvar *acc* 0)
(defvar *pending* 0)
(defvar *sem* 0)
(defvar *seen* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defun step-one ()
  (setq *acc* (wrap 32 (+ *acc* (read-reg 1) 10)))
  (setf (aref *seen* 1) (read-reg 2))   ; a binding of SETF's own holds the unknown return
  nil)
(defun sync ()
  (when (/= *pending* 0)
    (setq *pending* (- *pending* 1))
    (step-one))
  nil)
(defun read-reg (p)
  (declare (type (unsigned-byte 32) p))
  (sync)
  (case p
    (0 *acc*)
    (2 70000)
    (t (let ((v *sem*)) (setq *sem* 1) v))))
(define-entry main "main" ()
  (setq *pending* 3)
  (host-write-udec (read-reg 0)) (host-write-string " ")
  (host-write-udec (read-reg 1)) (host-write-string " ")
  (host-write-udec (aref *seen* 1)) (host-newline))
#-ctil (main)
