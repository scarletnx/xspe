;;;; llebuild.lisp - Android arm64 LLE build model for android_lle (independent of the host build's XSPE_MACHINE).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defmodel build :family build :role :build :machine :arm64 :cpu :a57 :mode :lle
  :abi :aapcs64 :features (:devices))
