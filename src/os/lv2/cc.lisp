;;;; cc.lisp - LV2 (PS3 GameOS) to a C compiler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Defines __PS3__, __LV2__ and __CELLOS_LV2__ for programs targeting GameOS. Its headers (chead.lisp) derive
;;;; LV2_NR_* and LV2_ARGS_* directly from src/os/lv2/svc.lisp; its ephemeral libc/SDK overlay (string.lisp,
;;;; libc.lisp) rides xcc's standard C library and <xcc/sys.h> with zero host syslibs.

(in-package :os.cc)

(defcc-os lv2 (unix)
  :names ("lv2" "ps3") :triples ("lv2" "ps3") :machine "lv2" :elf t
  :macros (("__PS3__" "1") ("__LV2__" "1") ("__CELLOS_LV2__" "1") ("__ELF__" "1"))
  :link "an LV2 executable links with PS3 PRX import stubs, which xcc does not emit yet")
