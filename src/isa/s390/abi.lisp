;;;; abi.lisp - IBM z/Architecture (s390x), ESA/390 (s390), and z/OS XPLINK calling conventions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defabi-isa s390
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; 64-bit z/Architecture Linux ELF psABI (s390x): R15 SP (8-byte aligned, 160-byte register save
;; area), R14 link, R11 optional FP, R2-R6 integer args (R6 also callee-saved), F0/F2/F4/F6 float
;; args, R2 int result, F0 float result, R6-R13 callee-saved, unsigned char, 16-byte long double.
(defabi s390x-sysv :isa s390 :ref "[S390XABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 160 :param-save 0)
  :word-bits 64
  :sp "R15" :grows :down :align 8 :red-zone 0
  :fp "R11" :fp-optional t :link "R14"
  :args (:int ("R2" "R3" "R4" "R5" "R6")
         :float ("F0" "F2" "F4" "F6"))
  :results (:int ("R2") :float ("F0"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13")
  :reserved ()
  :c-model (:char-signed nil :ldouble 16 :max-align 8)
  :object-model nil)

;; 31-bit ESA/390 Linux ELF psABI (s390): R15 SP (8-byte aligned, 96-byte register save area),
;; R14 link, R11 optional FP, R2-R6 integer args, F0/F2 float args, R2/R2:R3 int result, F0 float
;; result, R6-R13 callee-saved, unsigned char, 8-byte default long double.
(defabi s390-sysv :isa s390 :ref "[S390ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 96 :param-save 0)
  :word-bits 32
  :sp "R15" :grows :down :align 8 :red-zone 0
  :fp "R11" :fp-optional t :link "R14"
  :args (:int ("R2" "R3" "R4" "R5" "R6")
         :float ("F0" "F2"))
  :results (:int ("R2" "R3") :float ("F0"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13")
  :reserved ()
  :c-model (:char-signed nil :ldouble 8 :max-align 8)
  :object-model nil)

;; IBM z/OS XPLINK-64 linkage: R4 downward-growing stack pointer (biased by 2048 bytes),
;; R7 link register, R5 environment pointer (reserved), R1-R3 integer args, F0/F2/F4/F6 float
;; args, R3 int result, F0 float result, R8-R15 callee-saved, unsigned char, 16-byte long double.
(defabi s390-zos :isa s390 :ref "[ZOSLINK] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 128 :param-save 0)
  :word-bits 64
  :sp "R4" :grows :down :align 16 :red-zone 0
  :fp "R8" :fp-optional t :link "R7"
  :args (:int ("R1" "R2" "R3")
         :float ("F0" "F2" "F4" "F6"))
  :results (:int ("R3") :float ("F0"))
  :callee-saved ("R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :reserved ((:platform "R5"))
  :c-model (:char-signed nil :ldouble 16 :max-align 16)
  :object-model nil)
