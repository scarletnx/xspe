;;;; tool.lisp - a tool of the build as a program of LV2 (cbcaot): it takes the memory that LV2 has free, and its arena ends
;;;; where that does (tools/ctil/resolute/lv2/lv2.c, CTIL_LV2_PARTS_GROW).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.lv2)

(defhost host-lv2-mem-end () u64
  "where the guest memory ends that has memory behind it"
  (error "HOST-LV2-MEM-END: no LV2 here"))

(defun rec::rec-aot-arena-top () (host-lv2-mem-end))
