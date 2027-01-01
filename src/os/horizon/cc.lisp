;;;; cc.lisp - Horizon (Switch OS) to a C compiler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Defines __HORIZON__ and __SWITCH__ for programs targeting Horizon. Its headers (chead.lisp) derive
;;;; HZ_SVCNO_* directly from src/os/horizon/gen/svc.lisp; its string/memory overlay (string.lisp) is shared
;;;; with src/os/horizon/nn so both xcc's libc and the HLE hooks derive from one declaration.

(in-package :os.cc)

(defcc-os horizon (unix)
  :names ("horizon" "nx") :triples ("horizon" "switch") :machine "horizon" :elf t
  :macros (("__HORIZON__" "1") ("__SWITCH__" "1") ("__ELF__" "1"))
  :link "a Horizon executable is an NRO for the homebrew loader, which xcc does not emit yet")
