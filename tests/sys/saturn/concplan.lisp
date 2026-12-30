;;;; concplan.lisp - eval CORE:CONCPLAN verification for Saturn :STREAM units (saturn-vdp, saturn-scsp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(defun sat-cp-assert (cond msg &rest args)
  (unless cond
    (error "saturn_concplan failed: ~?" msg args)))

;; 1. Declared stream units & solver metadata
(sat-cp-assert (equal (units-stream) '(saturn-vdp saturn-scsp)) "units-stream order: ~S" (units-stream))
(sat-cp-assert (= (unit-role-code 'saturn-vdp) +cc-role-compute+) "saturn-vdp role code")
(sat-cp-assert (= (unit-role-code 'saturn-scsp) +cc-role-io-wait+) "saturn-scsp role code")
(sat-cp-assert (eq (unit-get 'saturn-vdp :pass-op) :gfx-raster) "saturn-vdp pass-op")
(sat-cp-assert (eq (unit-get 'saturn-vdp :pass-item) :pixel) "saturn-vdp pass-item")
(sat-cp-assert (= (sched:os-unit-role 0) +cc-role-compute+) "os-unit-role 0")
(sat-cp-assert (= (sched:os-unit-role 1) +cc-role-io-wait+) "os-unit-role 1")

;; 2. concplan-solve + concplan-verify across desktop, 2-core, 1-core, DOS, LV2, and deterministic
(let ((desktop-clusters '((0 :cores 4 :smt 2 :clock-mhz 4000 :l3-kib 16384 :capacity 1024)))
      (two-core-clusters '((0 :cores 2 :smt 1 :clock-mhz 3200 :l3-kib 4096 :capacity 1024)))
      (one-core-clusters '((0 :cores 1 :smt 1 :clock-mhz 3200 :l3-kib 512 :capacity 1024))))
  (isel::hostisa-register-conc-host :saturn-desktop 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters desktop-clusters :affinity t)
  (isel::hostisa-register-conc-host :saturn-2core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters two-core-clusters :affinity t)
  (isel::hostisa-register-conc-host :saturn-1core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :saturn-dos 'isel::dos
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :saturn-lv2 'isel::lv2 :host-cpu 'isel::ppc64))

(let* ((tasks (unit-conc-tasks))
       (syncs (unit-conc-syncs))
       (p-desk (concplan-solve :saturn-desktop tasks syncs))
       (p-2c   (concplan-solve :saturn-2core tasks syncs))
       (p-1c   (concplan-solve :saturn-1core tasks syncs))
       (p-dos  (concplan-solve :saturn-dos tasks syncs))
       (p-lv2  (concplan-solve :saturn-lv2 tasks syncs))
       (p-det  (concplan-solve :saturn-desktop tasks syncs :deterministic-p t)))
  (sat-cp-assert (= (length tasks) 3) "1 main + 2 Saturn stream units")
  (sat-cp-assert (= (length syncs) 4) "4 Saturn syncpoints")
  (sat-cp-assert (eq (car (concplan-verify :saturn-desktop tasks syncs p-desk)) :ok) "verify desktop")
  (sat-cp-assert (eq (car (concplan-verify :saturn-2core tasks syncs p-2c)) :ok) "verify 2-core")
  (sat-cp-assert (eq (car (concplan-verify :saturn-1core tasks syncs p-1c)) :ok) "verify 1-core")
  (sat-cp-assert (eq (car (concplan-verify :saturn-dos tasks syncs p-dos)) :ok) "verify dos")
  (sat-cp-assert (eq (car (concplan-verify :saturn-lv2 tasks syncs p-lv2)) :ok) "verify lv2")
  (sat-cp-assert (eq (car (concplan-verify :saturn-desktop tasks syncs p-det :deterministic-p t)) :ok) "verify det")
  (sat-cp-assert (not (eq (getf p-desk :execution) :fiber)) "desktop runs off-thread")
  (sat-cp-assert (not (eq (getf p-2c :execution) :fiber)) "2-core runs off-thread")
  (sat-cp-assert (and (eq (getf p-1c :execution) :fiber) (eq (getf p-1c :lock) :none)) "1-core forces fiber+none")
  (sat-cp-assert (and (eq (getf p-dos :execution) :fiber) (eq (getf p-dos :lock) :none)) "dos forces fiber+none")
  (sat-cp-assert (eq (getf p-lv2 :execution) :fiber) "lv2 stays fiber under CTIL_ONE_THREAD")
  (sat-cp-assert (and (eq (getf p-det :execution) :fiber) (eq (getf p-det :lock) :none)) "det forces fiber+none")
  (format t "saturn concplan: desktop=~S 2core=~S(~Dw) 1core=~S dos=~S lv2=~S det=~S~%"
          (getf p-desk :execution) (getf p-2c :execution) (getf p-2c :workers)
          (getf p-1c :execution) (getf p-dos :execution) (getf p-lv2 :execution) (getf p-det :execution)))
