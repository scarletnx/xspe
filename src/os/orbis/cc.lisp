;;;; cc.lisp - Orbis OS, the PlayStation 4's and 5's system, to a C compiler [CLANG23-OSMACROS].
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program sees a FreeBSD of version 9, the release that the system descends from, whose numbers its system calls
;;;; still have (README.md, hle/syscall.lisp); beside it, the two consoles' own macros. wchar_t has 2 bytes.
;;;; xcc compiles for it, and links nothing: an executable needs the console's SELF or ELF form and its stubs by NID.

(in-package :os.cc)

(defcc-os orbis-base (freebsd)
  :version 9 :wchar 2 :macros (("__SCE__" "1"))
  :link "an Orbis executable binds its libraries by NID, which xspe does not write yet")

(defcc-os orbis (orbis-base)
  :names ("orbis" "ps4") :triples ("ps4" "orbis") :machine "orbis" :macros (("__ORBIS__" "1")))

(defcc-os prospero (orbis-base)
  :names ("prospero" "ps5") :triples ("ps5" "prospero") :machine "prospero" :macros (("__PROSPERO__" "1")))
