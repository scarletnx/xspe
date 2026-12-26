;;;; x86wasm.lisp - x86-64's forms on WebAssembly (wasmpair.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(print-wasm-forms (remove-duplicates (funcall (host-entry (isel-host :x86) :tiles))
                                     :key (lambda (tile) (getf tile :op)) :test #'equal :from-end t))
