;;;; presenta8mem.lisp - the RSX's local memory for the Adreno's draws in place (XSPE_GPU=adreno)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; a8raster.lisp maps the guest memory a machine's surfaces live in for the GPU and draws them there; on the PS3
;;;; that is the RSX's local memory, whose place LV2 gives (gcmsys.lisp), so this file loads after LV2.

(in-package :sys.ps3.present)

(defun present::present-a8-guest-base () sys.ps3.lv2::rsx-local-base)
(defun present::present-a8-guest-size () sys.ps3.lv2::rsx-local-size)
