;;;; rv64g.lisp - the RISC-V model RV64G (IMAFD + Zicsr + Zifencei).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rv64)

(defmodel rv64g :family rv64 :isa rv64
  :doc "RV64G: RV64IMAFD plus Zicsr and Zifencei (all 156 generated encodings)"
  :features (:i :m :a :f :d :zicsr :zifencei))
