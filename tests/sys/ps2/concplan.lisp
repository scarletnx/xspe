;;;; concplan.lisp - verify PS2's declared :STREAM units (PS2-GS & PS2-SPU2) through CORE:CONCPLAN.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun ps2-cp-assert (cond msg &rest args)
  (unless cond
    (error "ps2_concplan failed: ~?" msg args)))

(ps2-cp-assert (equal (units-stream) '(sys.ps2::ps2-gs sys.ps2::ps2-spu2))
               "expected (ps2-gs ps2-spu2), got ~S" (units-stream))
(ps2-cp-assert (eq (unit-kind 'sys.ps2::ps2-gs) :stream) "ps2-gs kind")
(ps2-cp-assert (eq (unit-kind 'sys.ps2::ps2-spu2) :stream) "ps2-spu2 kind")
(ps2-cp-assert (= (unit-role-code 'sys.ps2::ps2-gs) +cc-role-compute+) "ps2-gs role")
(ps2-cp-assert (= (unit-role-code 'sys.ps2::ps2-spu2) +cc-role-io-wait+) "ps2-spu2 role")
(ps2-cp-assert (eq (unit-get 'sys.ps2::ps2-gs :pass-op) :gfx-raster) "ps2-gs pass-op")
(ps2-cp-assert (null (unit-get 'sys.ps2::ps2-gs :work-ns)) "ps2-gs omits hardcoded :work-ns")
(ps2-cp-assert (null (unit-get 'sys.ps2::ps2-spu2 :work-ns)) "ps2-spu2 omits hardcoded :work-ns")

(let ((desktop-clusters '((0 :cores 4 :smt 2 :clock-mhz 4000 :l3-kib 16384 :capacity 1024)))
      (two-core-clusters '((0 :cores 2 :smt 1 :clock-mhz 3200 :l3-kib 4096 :capacity 1024)))
      (one-core-clusters '((0 :cores 1 :smt 1 :clock-mhz 3200 :l3-kib 512 :capacity 1024))))
  (isel::hostisa-register-conc-host :ps2-desktop 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters desktop-clusters :affinity t)
  (isel::hostisa-register-conc-host :ps2-2core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters two-core-clusters :affinity t)
  (isel::hostisa-register-conc-host :ps2-1core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :ps2-dos 'isel::dos
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :ps2-lv2 'isel::lv2 :host-cpu 'isel::ppc64))

(let* ((tasks (unit-conc-tasks))
       (syncs (unit-conc-syncs))
       (p-desk (concplan-solve :ps2-desktop tasks syncs))
       (p-2c   (concplan-solve :ps2-2core tasks syncs))
       (p-1c   (concplan-solve :ps2-1core tasks syncs))
       (p-dos  (concplan-solve :ps2-dos tasks syncs))
       (p-lv2  (concplan-solve :ps2-lv2 tasks syncs))
       (p-det  (concplan-solve :ps2-desktop tasks syncs :deterministic-p t)))
  (ps2-cp-assert (= (length tasks) 3) "1 main + 2 PS2 stream tasks")
  (ps2-cp-assert (= (length syncs) 5) "5 declared PS2 syncpoints (3 GS + 2 SPU2)")
  (ps2-cp-assert (eq (car (concplan-verify :ps2-desktop tasks syncs p-desk)) :ok) "verify desktop")
  (ps2-cp-assert (eq (car (concplan-verify :ps2-2core tasks syncs p-2c)) :ok) "verify 2core")
  (ps2-cp-assert (eq (car (concplan-verify :ps2-1core tasks syncs p-1c)) :ok) "verify 1core")
  (ps2-cp-assert (eq (car (concplan-verify :ps2-dos tasks syncs p-dos)) :ok) "verify dos")
  (ps2-cp-assert (eq (car (concplan-verify :ps2-lv2 tasks syncs p-lv2)) :ok) "verify lv2")
  (ps2-cp-assert (eq (car (concplan-verify :ps2-desktop tasks syncs p-det :deterministic-p t)) :ok) "verify det")
  (ps2-cp-assert (not (eq (getf p-desk :execution) :fiber)) "desktop off-thread")
  (ps2-cp-assert (not (eq (getf p-2c :execution) :fiber)) "2core off-thread")
  (ps2-cp-assert (and (eq (getf p-1c :execution) :fiber) (eq (getf p-1c :lock) :none)) "1core fiber+none")
  (ps2-cp-assert (and (eq (getf p-dos :execution) :fiber) (eq (getf p-dos :lock) :none)) "dos fiber+none")
  (ps2-cp-assert (eq (getf p-lv2 :execution) :fiber) "lv2 fiber")
  (ps2-cp-assert (and (eq (getf p-det :execution) :fiber) (eq (getf p-det :lock) :none)) "det fiber+none")
  (format t "ps2_concplan: units=~D syncs=~D desktop=~S 2core=~S(~Dw) 1core=~S dos=~S lv2=~S det=~S PASS~%"
          (length (units-stream)) (length syncs)
          (getf p-desk :execution) (getf p-2c :execution) (getf p-2c :workers)
          (getf p-1c :execution) (getf p-dos :execution) (getf p-lv2 :execution) (getf p-det :execution)))
