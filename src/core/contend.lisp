;;;; contend.lisp - shared resources and their contention: which jobs run together, which wait for each other.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Jobs that run at once share resources: a memory's bandwidth (a PC's DRAM, which the CPU's clusters and an
;;;; integrated GPU share; a PS3's XDR), a link (a dGPU's PCIe), a bus that one master owns at a time (an Atari
;;;; 2600's, which the 6507 and the TIA share). A machine or a host declares its resources and its contention
;;;; algorithm with DEFCONTEND; the algorithm is the description's, as the machines differ (a 2600's bus is not a
;;;; PS3's EIB). docs/multigpu.md, "Contention".
;;;;
;;;; The model is pessimistic: a resource whose capacity is not known is taken as owned by one job at a time, and
;;;; two jobs on a shared resource get only its :efficiency of the capacity together (bank and row conflicts,
;;;; thrashed caches). Under it, CONTEND-SCHEDULE puts jobs that do not contend into one phase, in parallel, and
;;;; the jobs that do into phases of their own, one after the other: the solver's micromanagement. It runs at
;;;; build time on the work the build knows (static); CONTEND-TOGETHER-P, in the static subset, is the same
;;;; test of a pair for the run (dynamic), and a hybrid plan uses the build's phases with the run's test inside
;;;; them.
;;;;
;;;; The algorithms:
;;;;   :share      bandwidth: the jobs' bytes over (capacity x efficiency); a resource of no known capacity is
;;;;               :exclusive
;;;;   :exclusive  one job at a time: jobs on it never run together (a single bus, an unknown resource)

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *contend-models* nil
    "NAME -> (:algorithm A :resources ((resource :mbps N :efficiency-permille N) ...)), DEFCONTEND's")

  (defun register-contend (name algorithm resources)
    (unless (member algorithm '(:share :exclusive))
      (error "defcontend ~(~A~): no algorithm ~(~S~) (:share, :exclusive)" name algorithm))
    (setq *contend-models* (cons (list name :algorithm algorithm :resources resources)
                                 (remove name *contend-models* :key #'car)))
    name)

  (defun contend-model (name)
    (or (cdr (assoc name *contend-models*)) (error "no contention model ~(~A~)" name)))

  (defun contend-resource (model res)
    "RES's props in MODEL, or nil: an undeclared resource is not shared"
    (cdr (assoc res (getf (contend-model model) :resources))))

  (defun contend-exclusive-p (model res)
    "true when jobs on RES may not overlap: MODEL is :exclusive, or RES's capacity is not known (pessimistic). A
     resource MODEL does not declare is not shared"
    (let ((cell (assoc res (getf (contend-model model) :resources))))
      (and cell (or (eq (getf (contend-model model) :algorithm) :exclusive)
                    (null (getf (cdr cell) :mbps))))))

  (defun contend-bytes-fs (model res bytes together)
    "the femtoseconds of BYTES on RES, shared by TOGETHER jobs (its efficiency when more than one)"
    (let* ((r (contend-resource model res)) (mbps (getf r :mbps))
           (eff (if (> together 1) (or (getf r :efficiency-permille) 1000) 1000)))
      (if (and mbps (> bytes 0)) (floor (* bytes 1000000000000) (* mbps eff)) 0)))

  (defun contend-phase-time (model jobs)
    "a phase's time (femtoseconds) when JOBS, ((name :time-fs T :uses ((res . bytes) ...)) ...), run at once:
     the longest job's, or a shared resource's when the jobs' bytes on it take longer; nil when two of them share
     an exclusive resource"
    (let ((tt 0) (res nil))
      (loop for (nil . props) in jobs
            do (setq tt (max tt (getf props :time-fs)))
               (loop for (rname . bytes) in (getf props :uses)
                     when (> bytes 0)
                       do (let ((entry (assoc rname res)))
                            (if entry
                                (setf (first (cdr entry)) (+ (first (cdr entry)) bytes)
                                      (second (cdr entry)) (1+ (second (cdr entry))))
                                (push (list rname bytes 1) res)))))
      (loop for (name bytes n) in res
            when (and (> n 1) (contend-exclusive-p model name))
              return nil
            do (setq tt (max tt (contend-bytes-fs model name bytes n)))
            finally (return tt))))

  (defun contend-schedule (model jobs)
    "the phases of JOBS under MODEL: ((time-fs name ...) ...), in order. Longest job first, each job goes to the
     first phase it joins without making it longer than the phase and the job one after the other; else a phase
     of its own. -> the phases, and the total time"
    (let ((phases nil))
      (dolist (j (sort (copy-list jobs) #'> :key (lambda (j) (getf (cdr j) :time-fs))))
        (let* ((jtime (or (contend-phase-time model (list j)) 0))
               (target (loop for p in phases
                             for now = (contend-phase-time model (cdr p))
                             for with = (contend-phase-time model (cons j (cdr p)))
                             when (and with (<= with (+ now jtime)))
                               return p)))
          (if target
              (nconc target (list j))
              (setq phases (nconc phases (list (list :phase j)))))))
      (let ((out (loop for (nil . pjobs) in phases
                       collect (cons (contend-phase-time model pjobs) (mapcar #'car pjobs)))))
        (values out (reduce #'+ out :key #'car))))))

(defmacro defcontend (name &key algorithm resources doc)
  "the contention model NAME of a machine or a host: ALGORITHM (:share, :exclusive) and its RESOURCES ((resource
   :mbps N :efficiency-permille N) ...), :mbps nil when not known (then exclusive: pessimistic)"
  (declare (ignore doc))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-contend ',name ,algorithm ',resources)))

;; the run's test of a pair (the dynamic and the hybrid plans): 1 when jobs A and B together, on NRES resources of
;; capacity CAP[r] MB/s (0: not known), efficiency EFF[r] in thousandths and EXCL[r] 1 for an exclusive one, with
;; DA[r] and DB[r] bytes on each, end no later than one after the other; their times alone TA and TB (femtoseconds,
;; their own bytes' time included). Pessimistic: a resource both use that is exclusive, or of no known capacity,
;; makes them wait for each other
(defun contend-together-p (ta tb nres cap eff excl da db)
  (declare (type u64 ta tb) (type u32 nres)
           (type (simple-array u64 (8)) cap da db) (type (simple-array u32 (8)) eff)
           (type (simple-array u8 (8)) excl))
  (let ((tt (max ta tb)))
    (declare (type u64 tt))
    (dotimes (r nres)
      (when (and (> (aref da r) 0) (> (aref db r) 0))
        (when (or (= (aref excl r) 1) (= (aref cap r) 0))
          (return-from contend-together-p 0))
        ;; bytes x 10^9 / MB/s is femtoseconds at the whole capacity (u64 to 18 GB), x 1000 / EFF shared
        (let ((fs (floor (* (floor (* (+ (aref da r) (aref db r)) 1000000000) (aref cap r)) 1000) (aref eff r))))
          (declare (type u64 fs))
          (when (> fs tt) (setq tt fs)))))
    (if (<= tt (+ ta tb)) 1 0)))
