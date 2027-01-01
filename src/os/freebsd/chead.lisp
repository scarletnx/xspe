;;;; chead.lisp - what FreeBSD's C headers have that the other Unix systems' do not.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.cc)

(defcc-header freebsd "stdlib.h"
  "const char *getprogname(void); void setprogname(const char *name);
")
