;;;; cbpf.lisp - classic BPF [PCAP105].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)
(defmodel cbpf :family bpf :isa cbpf :features (:classic :packet)
  :doc "Classic BPF with a packet buffer and 16 scratch words")
