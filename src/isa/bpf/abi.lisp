;;;; abi.lisp - eBPF (RFC 9669) calling convention and automatic cBPF assignment.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [RFC9669]: 11 64-bit registers R0..R10 (R0 return, R1..R5 args, R6..R9 callee-saved, R10 read-only FP).
(defabi-isa ebpf
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10"))

;; [PCAP105]: classic BPF has accumulator A and index X with no function call ABI.
(defabi-isa cbpf
  :gprs ("A" "X"))

;; eBPF calling convention (Linux / IETF RFC 9669): R1-R5 arguments, R0 return value, R6-R9
;; callee-saved, R10 read-only frame pointer (512-byte stack frame growing down, 8-byte aligned).
(defabi ebpf-abi :isa ebpf :ref "[RFC9669] 2.1"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 64
  :sp "R10" :grows :down :align 8 :red-zone 0
  :fp "R10" :fp-optional nil :link :stack
  :args (:int ("R1" "R2" "R3" "R4" "R5"))
  :results (:int ("R0"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; Classic BPF has no published C calling convention; assign automatically.
(defabi-auto cbpf-auto :isa cbpf :word-bits 32 :align 4
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :ref "[PCAP105] automatic assignment (no published cBPF C ABI)")
