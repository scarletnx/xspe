;;;; abierr_ret_ptr.lisp - hook-ret-place refuses :addr when :results declares empty :ptr () (src/core/hook.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(defabi-isa empty-res-ptr-isa :gprs ("D0" "A0" "SP" "LR"))
(defabi empty-res-ptr-abi :isa empty-res-ptr-isa :ref "test" :word-bits 32
  :sp "SP" :grows :down :align 8 :red-zone 0 :link "LR"
  :args (:int ("D0") :ptr ("A0"))
  :results (:int ("D0") :ptr ()))
(hook-ret-place :empty-res-ptr-abi :addr)
