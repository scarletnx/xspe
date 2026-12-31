;;;; grvfind.lisp - print the rules of grv's switch that the build finds (src/core/grvfind.lisp; cmake/isplans.cmake runs it).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(let ((found (core:cached-search-eval
              "grv-found" (list :v1 core:*grv-find-outer* core:*grv-find-leaves* *grv-fuse-samples* (grv-rule-list) (grv-kind-list))
              (lambda ()
                (multiple-value-list
                 (core:grv-find-rules :prove (lambda (r) (grv-prove-nested-rule r t)) :value #'grv-eval-rule-expr
                                      :samples *grv-fuse-samples*))))))
  (core:grv-write-found-rules (first found) (second found)))
