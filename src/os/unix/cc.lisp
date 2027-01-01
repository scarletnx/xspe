;;;; cc.lisp - a Unix to a C compiler: what the systems that derive from it share.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.cc)

(defcc-os unix () :macros (("__unix__" "1") ("__unix" "1")))
