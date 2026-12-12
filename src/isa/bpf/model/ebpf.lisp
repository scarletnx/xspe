;;;; ebpf.lisp - extended BPF ISA v4 [RFC9669] [BINUTILS].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)
(defmodel ebpf :family bpf :isa ebpf :features (:v1 :v2 :v3 :v4 :packet :atomic)
  :doc "Little-endian eBPF v4 including the binutils register call and legacy packet forms")
