;;;; samename_strb.lisp - same-name-p refuses a string as its second argument (src/core/regs.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors

(in-package :core)

(same-name-p 'foo "FOO")
