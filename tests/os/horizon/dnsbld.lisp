;;;; dnsbld.lisp - a build model with :net-host and :threads-host, for horizon_dns_host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(defmodel build :family build :role :build :machine :test :mode :mle :features (:net-host :threads-host))
