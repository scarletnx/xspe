;;;; state.lisp - BPF slots, registers and packet input [RFC9669] [PCAP105].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bpf-id (isa suffix)
    (intern (concatenate 'string (symbol-name isa) "-" (symbol-name suffix)))))

(defmacro define-bpf-state (isa result-width &rest slots)
  `(progn
     (defisa ,isa :width 64 :endian :little :state ,isa)
     (defstruct ,isa
       (pc 0 :type u32) (npc 0 :type u32) (exc 0 :type u8)
       (result 0 :type ,(if (= result-width 64) 'u64 'u32))
       (size 0 :type u32)
       (code (make-array 8192 :element-type 'u64 :initial-element 0) :type (simple-array u64 (8192)))
       (wire 0 :type u32) (cap 0 :type u32)
       (packet (make-array 65536 :element-type 'u8 :initial-element 0) :type (simple-array u8 (65536)))
       ,@slots)
     (defcontrol ,isa :pc (,(bpf-id isa 'pc) cpu) :npc (,(bpf-id isa 'npc) cpu)
       :addr-width 32 :insn-bytes 8 :rel-base :npc)
     (defexceptions ,isa :place (,(bpf-id isa 'exc) cpu)
       :kinds ((:illegal 1) (:exit 2) (:bounds 3) (:reject 4) (:helper 5) (:btf 6)
               (:relocation 7) (:depth 8) (:alignment 9) (:truncated 10)))))

(define-bpf-state cbpf 32
  (a 0 :type u32) (x 0 :type u32)
  (m (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16))))

(define-bpf-state ebpf 64
  (r (make-array 11 :element-type 'u64 :initial-element 0) :type (simple-array u64 (11)))
  (depth 0 :type u8)
  (frames (make-array 384 :element-type 'u64 :initial-element 0) :type (simple-array u64 (384)))
  (request 0 :type u32) (kind 0 :type u8) (extra 0 :type u32))

(defregs cbpf
  (a :width 32 :role :gpr :slot cbpf-a)
  (x :width 32 :role :gpr :slot cbpf-x)
  (m :width 32 :count 16 :slot cbpf-m))
(defregs ebpf (r :width 64 :count 11 :role :gpr :slot ebpf-r))
(defmem ebpf :addr-width 64 :order :le :space 39)
