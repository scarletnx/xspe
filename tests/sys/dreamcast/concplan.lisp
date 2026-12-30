;;;; concplan.lisp - eval CORE:CONCPLAN verification for Dreamcast :STREAM units (dc-pvr, dc-aica).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

(defun dc-cp-assert (cond msg &rest args)
  (unless cond
    (error "dreamcast_concplan failed: ~?" msg args)))

;; 1. Declared stream units & solver metadata
(dc-cp-assert (equal (units-stream) '(dc-pvr dc-aica)) "units-stream order: ~S" (units-stream))
(dc-cp-assert (= (unit-role-code 'dc-pvr) +cc-role-compute+) "dc-pvr role code")
(dc-cp-assert (= (unit-role-code 'dc-aica) +cc-role-io-wait+) "dc-aica role code")
(dc-cp-assert (eq (unit-get 'dc-pvr :pass-op) :gfx-raster) "dc-pvr pass-op")
(dc-cp-assert (eq (unit-get 'dc-pvr :pass-item) :pixel) "dc-pvr pass-item")
(dc-cp-assert (= (sched:os-unit-role 0) +cc-role-compute+) "os-unit-role 0")
(dc-cp-assert (= (sched:os-unit-role 1) +cc-role-io-wait+) "os-unit-role 1")

;; 2. concplan-solve + concplan-verify across desktop, 2-core, 1-core, DOS, LV2, and deterministic
(let ((desktop-clusters '((0 :cores 4 :smt 2 :clock-mhz 4000 :l3-kib 16384 :capacity 1024)))
      (two-core-clusters '((0 :cores 2 :smt 1 :clock-mhz 3200 :l3-kib 4096 :capacity 1024)))
      (one-core-clusters '((0 :cores 1 :smt 1 :clock-mhz 3200 :l3-kib 512 :capacity 1024))))
  (isel::hostisa-register-conc-host :dc-desktop 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters desktop-clusters :affinity t)
  (isel::hostisa-register-conc-host :dc-2core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters two-core-clusters :affinity t)
  (isel::hostisa-register-conc-host :dc-1core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :dc-dos 'isel::dos
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :dc-lv2 'isel::lv2 :host-cpu 'isel::ppc64))

(let* ((tasks (unit-conc-tasks))
       (syncs (unit-conc-syncs))
       (p-desk (concplan-solve :dc-desktop tasks syncs))
       (p-2c   (concplan-solve :dc-2core tasks syncs))
       (p-1c   (concplan-solve :dc-1core tasks syncs))
       (p-dos  (concplan-solve :dc-dos tasks syncs))
       (p-lv2  (concplan-solve :dc-lv2 tasks syncs))
       (p-det  (concplan-solve :dc-desktop tasks syncs :deterministic-p t)))
  (dc-cp-assert (= (length tasks) 3) "1 main + 2 Dreamcast stream units")
  (dc-cp-assert (= (length syncs) 4) "4 Dreamcast syncpoints")
  (dc-cp-assert (eq (car (concplan-verify :dc-desktop tasks syncs p-desk)) :ok) "verify desktop")
  (dc-cp-assert (eq (car (concplan-verify :dc-2core tasks syncs p-2c)) :ok) "verify 2-core")
  (dc-cp-assert (eq (car (concplan-verify :dc-1core tasks syncs p-1c)) :ok) "verify 1-core")
  (dc-cp-assert (eq (car (concplan-verify :dc-dos tasks syncs p-dos)) :ok) "verify dos")
  (dc-cp-assert (eq (car (concplan-verify :dc-lv2 tasks syncs p-lv2)) :ok) "verify lv2")
  (dc-cp-assert (eq (car (concplan-verify :dc-desktop tasks syncs p-det :deterministic-p t)) :ok) "verify det")
  (dc-cp-assert (not (eq (getf p-desk :execution) :fiber)) "desktop runs off-thread")
  (dc-cp-assert (not (eq (getf p-2c :execution) :fiber)) "2-core runs off-thread")
  (dc-cp-assert (and (eq (getf p-1c :execution) :fiber) (eq (getf p-1c :lock) :none)) "1-core forces fiber+none")
  (dc-cp-assert (and (eq (getf p-dos :execution) :fiber) (eq (getf p-dos :lock) :none)) "dos forces fiber+none")
  (dc-cp-assert (eq (getf p-lv2 :execution) :fiber) "lv2 stays fiber under CTIL_ONE_THREAD")
  (dc-cp-assert (and (eq (getf p-det :execution) :fiber) (eq (getf p-det :lock) :none)) "det forces fiber+none")
  (format t "dreamcast concplan: desktop=~S 2core=~S(~Dw) 1core=~S dos=~S lv2=~S det=~S~%"
          (getf p-desk :execution) (getf p-2c :execution) (getf p-2c :workers)
          (getf p-1c :execution) (getf p-dos :execution) (getf p-lv2 :execution) (getf p-det :execution)))
