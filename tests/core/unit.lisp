;;;; unit.lisp - DEFUNIT (src/core/unit.lisp): what a declaration says, what is derived of it, and who runs the unit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defunit toy
  :isa toy :cpu *toy* :step toy-step
  :code (+toy-code+ #x100 :read :new *toy-code-new*)
  :memory (((+ +toy-code+ #x1000) #x200 :read :write))
  :registers ((toy-read toy-write) (0 box) (16 bank))
  :ran *toy-ran*
  :pages (#x10000 #x80000)
  :lost (setq *toy-lost* 1))

(let ((*print-pretty* nil))
  (dolist (k '(:isa :cpu :step :code :memory :registers :ran :pages :lost)) (format t "~S ~S~%" k (unit-get 'toy k)))
  ;; what a copy of the registers may stand for: not where a read acts (TAKEN) or time moves it (TICKS), nor a write that
  ;; does more or that no read gives back (SECRET)
  (dolist (w (unit-words 'toy)) (format t "words: ~S~%" w))
  (let ((reads (rest (first (unit-words 'toy)))))
    (loop for n below 18
          for at = (if (< n 16) (* 4 n) (* 4 (- n 16)))
          for name = (getf (find-if (lambda (r) (member at (reg-offsets r))) (device-registers (if (< n 16) 'box 'bank))) :name)
          unless (find n reads :key #'first) do (format t "~D, ~S, is no word~%" n name))))

(defun toy-run (max)
  "MAX instructions of the unit, as a machine runs them -> who ran each"
  (let ((left max) (who nil))
    (loop while (> left 0) do
      (let ((n (unit-steps toy left 0)))
        (if (= n 0) (progn (toy-step *toy*) (push :own who) (setq n 1)) (push (list :other n) who))
        (setq left (- left n) *toy-ran* (+ *toy-ran* n))
        (unit-again toy)))
    (unit-home toy)
    (reverse who)))

(format t "no other processor: open ~D, runs ~S, runner ~D~%" (toy-unit-open 0) (toy-run 3) *toy-runner*)
;; one that takes two at a time and none of the fourth, and for which a while begins after its third job
(let ((jobs 0) (homes 0))
  (defun toy-unit-open (check) (declare (ignore check)) (setq *toy-runner* 1) 1)
  (defun toy-unit-steps (max)
    (cond ((= (mod *toy-ran* 5) 4) 0)
          (t (when (= (incf jobs) 3) (setq *toy-runner* 2 *toy-host-until* (+ *toy-ran* 6))) (min max 2))))
  (defun toy-unit-home () (incf homes))
  (setq *toy-ran* 0)
  (format t "another: open ~D, runs ~S, " (toy-unit-open 0) (toy-run 20))
  (format t "runner ~D, home ~D~%" *toy-runner* homes))

;; a register that gives another's bits: a write of the other one in a run would leave its copy old
(defdevice twin :size #x20)
(defdevreg twin a #x00)
(defdevreg twin shown #x04 :access :ro :read (devreg twin a))
(defdevreg twin part #x08 :fields ((low 0 4 :is (logand (devreg twin a) 15))))
(defdevreg twin b (#x0C :count 2) :keep 3)
(defdevreg twin any #x14 :access :ro :read (devreg twin b (logand (devreg twin c) 1)))
(defdevreg twin c #x18 :access :ro)
(defdevreg twin of-c #x1C :access :ro :read (devreg twin c))
(define-device-access twin)
(defunit twins
  :isa toy :cpu *toy* :step toy-step :code (+toy-code+ #x100 :read) :memory (((+ +toy-code+ #x1000) #x200 :read))
  :registers ((twins-read twins-write) (0 twin)) :ran *toy-ran* :pages (#x10000 #x80000) :lost (setq *toy-lost* 1))
(dolist (w (unit-words 'twins)) (format t "words: ~S~%" w))

;; unit-register-writes: host-neutral state-writes across plain, :ro no-op, latch, cond-store, clear-set, :idle guard, and shared-slot aliasing
(defdevice rops :size #x20)
(defdevreg rops ro-noop #x00 :access :ro)
(defdevreg rops sem #x04 :slot t :read-acts t
  :read (let ((was (devreg rops sem))) (setf (devreg rops sem) 1) was)
  :write ((setf (devreg rops sem) 0)))
(defdevreg rops status #x08 :fields ((busy 0 1 :ro)))
(defdevreg rops start #x0C :access :ro :slot t
  :write ((when (= 0 (devfield rops status busy)) (setf (devreg rops start) (logand v #xFFFFFC)))
          (set-devfield rops status busy 1)))
(defdevreg rops ctrl #x10 :fields ((a 0 1 :clear-set 0 :keep) (sig 2 1 :act ((push :sig *said*)))))
;; alias-status shares storage with plain-rw: both map to slot 5 (*ROPS-SHARED*), so alias-start is included and updates slot 5 coherently
(defvar *rops-shared* 0)
(defdevreg rops plain-rw #x14 :var *rops-shared*)
(defdevreg rops alias-status #x18 :place *rops-shared* :fields ((busy 0 1 :ro)))
(defdevreg rops alias-start #x1C :access :ro :slot t
  :write ((when (= 0 (devfield rops alias-status busy)) (setf (devreg rops alias-start) (logand v #xFFFFFC)))
          (set-devfield rops alias-status busy 1)))
(define-device-access rops)
(defun rops-read (n) (rops-read n))
(defun rops-write (n v) (rops-write n v))
(defunit regops-unit
  :isa toy :cpu *toy* :step toy-step :code (+toy-code+ #x100 :read) :memory (((+ +toy-code+ #x1000) #x200 :read))
  :registers ((rops-read rops-write) (0 rops)) :ran *toy-ran* :pages (#x10000 #x80000) :lost (setq *toy-lost* 1))
(defunit regops-and-idle
  :isa toy :cpu *toy* :step toy-step :code (+toy-code+ #x100 :read) :memory (((+ +toy-code+ #x1000) #x200 :read))
  :registers ((rops-read rops-write) (0 rops)) :ran *toy-ran* :pages (#x10000 #x80000) :lost (setq *toy-lost* 1)
  :clock 1000000 :window 64 :span 64
  :idle (and (/= (logand *rops-ctrl* 1) 0) (not (/= (logand *rops-status* 1) 0))))
(let ((*print-pretty* nil))
  (format t "toy reg-writes slots: ~S~%" (getf (unit-register-writes 'toy) :slots))
  (format t "regops-unit: ~S~%" (unit-register-writes 'regops-unit))
  ;; unit-idle-masks: only top-level OR disjuncts yield guaranteed-zero masks; NOT/AND/IF/COND/WHEN/UNLESS stop
  (let ((ps '(*rops-ctrl* *rops-status*)))
    (format t "idle or: ~S~%" (unit-idle-masks '(or (/= (logand *rops-ctrl* 1) 0) (/= (logand *rops-status* 2) 0)) ps))
    (format t "idle not: ~S~%" (unit-idle-masks '(not (/= (logand *rops-ctrl* 1) 0)) ps))
    (format t "idle and: ~S~%" (unit-idle-masks '(and (/= (logand *rops-ctrl* 1) 0) (/= (logand *rops-status* 2) 0)) ps))
    (format t "idle if: ~S~%" (unit-idle-masks '(if (= *rops-status* 0) (/= (logand *rops-ctrl* 1) 0) (/= (logand *rops-ctrl* 2) 0)) ps))
    (format t "idle mixed or: ~S~%" (unit-idle-masks '(or (/= (logand *rops-ctrl* 1) 0)
                                                          (and (/= (logand *rops-ctrl* 2) 0) (= *rops-status* 0))
                                                          (not (/= (logand *rops-ctrl* 4) 0))
                                                          (when (= *rops-status* 0) (/= (logand *rops-ctrl* 8) 0))
                                                          (cond ((= *rops-status* 0) (/= (logand *rops-ctrl* 16) 0))))
                                                     ps))
    (format t "and-idle ctrl leave-when: ~S~%" (assoc :leave-when (cdr (assoc 4 (getf (unit-register-writes 'regops-and-idle) :writes)))))))
