;;;; package.lisp - the ISA.TEGRADC package: the windows of a Tegra display controller put together, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.tegradc
  (:use :cl :core)
  (:export #:dcp #:make-dcp #:dcp-step #:dcp-window-insn #:+dcp-back+ #:+dcp-show+ #:+dcp-idle+
           #:+dcp-steps+ #:+dcp-window-steps+ #:+dcp-window-words+ #:+dcp-opaque+ #:+dcp-over+ #:+dcp-premultiplied+ #:+dcp-factors+))
