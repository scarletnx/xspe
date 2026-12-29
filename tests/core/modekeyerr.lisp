;;;; modekeyerr.lisp - a float mode that declares one bit both :depends and :stale-at-fault is refused (core_modekey_err).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defregs toy (ctl :width 32))

(deffloat-mode toy :ctl
  :depends ((:mle (ctl (rounding 0 2))) (:lle (ctl (rounding 0 2))))
  :stale-at-fault ((:mle (ctl (result 1 3))) (:lle (ctl (result 2 2)))))

(format t "apart: ~S~%" (float-mode-stale-at-fault 'toy :lle))
(float-mode-stale-at-fault 'toy :mle)
