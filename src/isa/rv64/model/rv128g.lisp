;;;; rv128g.lisp - RISC-V RV128G model (RV128IMAFD + Zicsr + Zifencei, XLEN = 128).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rv64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *rv-xlen* 128))

(defmodel rv128g :family rv64 :isa rv64
  :doc "RV128G: RV128IMAFD plus Zicsr and Zifencei (173 generated encodings)"
  :features (:i :m :a :f :d :zicsr :zifencei :xlen128))
