;;;; concplan.lisp - eval CORE:CONCPLAN verification for N64 units (rsp, n64-rdp, n64-ai).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.n64)

(defun n64-cp-assert (cond msg &rest args)
  (unless cond
    (error "n64_concplan failed: ~?" msg args)))

;; 1. Declared windowed + stream units & solver metadata
(n64-cp-assert (equal (units-scheduled) '(rsp n64-rdp n64-ai)) "units-scheduled order: ~S" (units-scheduled))
(n64-cp-assert (equal (units-windowed) '(rsp)) "units-windowed: ~S" (units-windowed))
(n64-cp-assert (equal (units-stream) '(n64-rdp n64-ai)) "units-stream order: ~S" (units-stream))
(n64-cp-assert (= (unit-role-code 'rsp) +cc-role-compute+) "rsp role code")
(n64-cp-assert (= (unit-role-code 'n64-rdp) +cc-role-compute+) "n64-rdp role code")
(n64-cp-assert (= (unit-role-code 'n64-ai) +cc-role-io-wait+) "n64-ai role code")
(n64-cp-assert (eq (unit-get 'rsp :pass-op) :compute) "rsp pass-op")
(n64-cp-assert (eq (unit-get 'n64-rdp :pass-op) :gfx-raster) "n64-rdp pass-op")
(n64-cp-assert (eq (unit-get 'n64-rdp :pass-item) :pixel) "n64-rdp pass-item")
(n64-cp-assert (= (sched:os-unit-role 0) +cc-role-compute+) "os-unit-role 0")
(n64-cp-assert (= (sched:os-unit-role 1) +cc-role-compute+) "os-unit-role 1")
(n64-cp-assert (= (sched:os-unit-role 2) +cc-role-io-wait+) "os-unit-role 2")

;; 2. concplan-solve + concplan-verify across desktop, 2-core, 1-core, DOS, LV2, and deterministic
(let ((desktop-clusters '((0 :cores 4 :smt 2 :clock-mhz 4000 :l3-kib 16384 :capacity 1024)))
      (two-core-clusters '((0 :cores 2 :smt 1 :clock-mhz 3200 :l3-kib 4096 :capacity 1024)))
      (one-core-clusters '((0 :cores 1 :smt 1 :clock-mhz 3200 :l3-kib 512 :capacity 1024))))
  (isel::hostisa-register-conc-host :n64-desktop 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters desktop-clusters :affinity t)
  (isel::hostisa-register-conc-host :n64-2core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters two-core-clusters :affinity t)
  (isel::hostisa-register-conc-host :n64-1core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :n64-dos 'isel::dos
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :n64-lv2 'isel::lv2 :host-cpu 'isel::ppc64))

(let* ((tasks (unit-conc-tasks))
       (syncs (unit-conc-syncs))
       (p-desk (concplan-solve :n64-desktop tasks syncs))
       (p-2c   (concplan-solve :n64-2core tasks syncs))
       (p-1c   (concplan-solve :n64-1core tasks syncs))
       (p-dos  (concplan-solve :n64-dos tasks syncs))
       (p-lv2  (concplan-solve :n64-lv2 tasks syncs))
       (p-det  (concplan-solve :n64-desktop tasks syncs :deterministic-p t)))
  (n64-cp-assert (= (length tasks) 4) "1 main + 3 N64 units (rsp, n64-rdp, n64-ai)")
  (n64-cp-assert (= (length syncs) 5) "5 N64 syncpoints")
  (n64-cp-assert (eq (car (concplan-verify :n64-desktop tasks syncs p-desk)) :ok) "verify desktop")
  (n64-cp-assert (eq (car (concplan-verify :n64-2core tasks syncs p-2c)) :ok) "verify 2-core")
  (n64-cp-assert (eq (car (concplan-verify :n64-1core tasks syncs p-1c)) :ok) "verify 1-core")
  (n64-cp-assert (eq (car (concplan-verify :n64-dos tasks syncs p-dos)) :ok) "verify dos")
  (n64-cp-assert (eq (car (concplan-verify :n64-lv2 tasks syncs p-lv2)) :ok) "verify lv2")
  (n64-cp-assert (eq (car (concplan-verify :n64-desktop tasks syncs p-det :deterministic-p t)) :ok) "verify det")
  (n64-cp-assert (not (eq (getf p-desk :execution) :fiber)) "desktop runs off-thread")
  (n64-cp-assert (not (eq (getf p-2c :execution) :fiber)) "2-core runs off-thread")
  (n64-cp-assert (and (eq (getf p-1c :execution) :fiber) (eq (getf p-1c :lock) :none)) "1-core forces fiber+none")
  (n64-cp-assert (and (eq (getf p-dos :execution) :fiber) (eq (getf p-dos :lock) :none)) "dos forces fiber+none")
  (n64-cp-assert (eq (getf p-lv2 :execution) :fiber) "lv2 stays fiber under CTIL_ONE_THREAD")
  (n64-cp-assert (and (eq (getf p-det :execution) :fiber) (eq (getf p-det :lock) :none)) "det forces fiber+none")
  (format t "n64 concplan: desktop=~S 2core=~S(~Dw) 1core=~S dos=~S lv2=~S det=~S~%"
          (getf p-desk :execution) (getf p-2c :execution) (getf p-2c :workers)
          (getf p-1c :execution) (getf p-dos :execution) (getf p-lv2 :execution) (getf p-det :execution)))
