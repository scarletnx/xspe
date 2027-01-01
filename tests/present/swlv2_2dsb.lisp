;;;; swlv2_2dsb.lisp - LV2 build model for present_swlv2_2dsw (as swlv2_2db.lisp, and XSPE_GPU=sw).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defmodel build :family build :role :build :machine :ps2 :mode :hle
  :platform :lv2 :picture-pixels 524288 :sw-raster 0)
