;;;; coderoom.lisp - the build's step between the machine and its recompiler, on a host that says how much memory a program has
;;;; (src/files.cmake): the bytes of the code region become the build model's (guestram.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(build-code-room)
