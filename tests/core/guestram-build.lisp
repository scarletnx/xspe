;; guestram-build.lisp - a build whose host has 40 MiB for a program, its machine in a window of 256 MiB (core_guestram,
;; core_guestramslips), as cmake/switch.cmake writes one for the PS3's GameOS.
(in-package :core)
(defmodel build :family build :role :build
  :machine :toy :mem-size #x10000000 :host-ram (:mib 40 :kit 4 :free 8 :least 4 :most 16 :units t) :features ())
