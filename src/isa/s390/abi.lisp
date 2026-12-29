;;;; abi.lisp - IBM z/Architecture (s390x), ESA/390 (s390), and z/OS XPLINK calling conventions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defabi-isa s390
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  ;; [S390XABI] table 1.15: the floating-point registers are not in the order of their numbers; 64 and 65 are the PSW,
  ;; 66 and 67 are reserved (z/OS), 68-83 V16 to V31. A V register below 16 has the number of its F register
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "F0" "F2" "F4" "F6" "F1" "F3" "F5" "F7" "F8" "F10" "F12" "F14" "F9" "F11" "F13" "F15"
          "CR0" "CR1" "CR2" "CR3" "CR4" "CR5" "CR6" "CR7" "CR8" "CR9" "CR10" "CR11" "CR12" "CR13" "CR14" "CR15"
          "A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15"
          "PSWM" "PSWA" nil nil
          "V16" "V18" "V20" "V22" "V17" "V19" "V21" "V23" "V24" "V26" "V28" "V30" "V25" "V27" "V29" "V31"))

;; Linux on Z, 64 bits ([S390XABI] 1.2): R15 the stack pointer, 8-byte aligned; the caller leaves 160 bytes at it, the back
;; chain at 0 and the register save area from 8, and the arguments in memory come after them. R2-R6 and F0, F2, F4, F6
;; carry arguments, R6 saved all the same; R2 or F0 the result; V24-V31 the vector arguments (in the order V24, V26, V28,
;; V30, V25, V27, V29, V31) and V24 the vector result. F8-F15 are saved, not the right halves of V8-V15. R0, R1 and R14
;; are volatile. The access registers A0 and A1 have the thread pointer's left and right halves ([DREPPER-TLS] 3.4.8).
;;
;; Passed by the address of a copy: a long double, a 128-bit integer, a complex number, and a struct or union that is not
;; of 1, 2, 4 or 8 bytes. Returned at an address that the caller gives in R2, as a first argument: those, and every
;; struct and union. A struct with one float or double member is passed as that member.
(defabi s390x-sysv :isa s390 :ref "[S390XABI]"
  :unwind :flag
  :frame (:linkage 160 :param-save 0)
  :word-bits 64
  :sp "R15" :grows :down :align 8 :red-zone 0
  :fp "R11" :fp-optional t :link "R14"
  :args (:int ("R2" "R3" "R4" "R5" "R6")
         :float ("F0" "F2" "F4" "F6")
         :vec ("V24" "V26" "V28" "V30" "V25" "V27" "V29" "V31"))
  :results (:int ("R2") :float ("F0") :vec ("V24"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13")
  :callee-saved-bits ((fpr 8 15 0 64))
  :reserved ((:tls "A0:A1"))
  :c-model (:char-signed nil :ldouble 16 :max-align 8)
  :object-model nil)

;; Linux on S/390, 31 bits ([S390ABI], the same chapter for the 32-bit registers): 96 bytes at the stack pointer. F0 and F2
;; carry arguments; F4 and F6 are saved and the other F registers are not. A long long is in a register pair, the left
;; half in the lower register, any of R2 to R5 the first: R6 alone does not start one, and is not used then. Its result is
;; in R2 and R3. A long double has 16 bytes and goes by address. A0 has the thread pointer ([DREPPER-TLS] 3.4.7).
(defabi s390-sysv :isa s390 :ref "[S390ABI]"
  :unwind :flag
  :frame (:linkage 96 :param-save 0)
  :word-bits 32
  :sp "R15" :grows :down :align 8 :red-zone 0
  :fp "R11" :fp-optional t :link "R14"
  :args (:int ("R2" "R3" "R4" "R5" "R6")
         :float ("F0" "F2")
         :vec ("V24" "V26" "V28" "V30" "V25" "V27" "V29" "V31"))
  :results (:int ("R2" "R3") :float ("F0") :vec ("V24"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13")
  :callee-saved-bits ((fpr 4 4 0 64) (fpr 6 6 0 64))
  :reserved ((:tls "A0"))
  :c-model (:char-signed nil :ldouble 16 :max-align 8)
  :object-model nil)

;; z/OS XPLINK for AMODE 64 ([ZOSLINK] chapter 22): R4 is the stack pointer less 2048, a bias that no key here gives: the
;; frame starts at R4 + 2048 with 128 bytes of save and reserved areas, then the argument area, of 32 bytes at least.
;; Frames are aligned on 32 bytes. R5 comes with the callee's environment, R6 with its entry point, R7 with the return
;; address, none of them saved. The first three doublewords of the argument list are in R1-R3; a float argument is in the
;; next of F0, F2, F4, F6 and its doubleword is still counted; a long double has two of them. V24-V31 the vector ones, in
;; order. R3 the integer result, a small struct in R1-R3; F0 (F0, F2, F4, F6) and V24 the others. Saved: R8-R15, F8-F15,
;; V16-V23.
(defabi s390-zos :isa s390 :ref "[ZOSLINK]"
  :unwind :flag
  :frame (:linkage 128 :param-save 32)
  :word-bits 64
  :sp "R4" :grows :down :align 32 :red-zone 0
  :fp "R8" :fp-optional t :link "R7"
  :args (:int ("R1" "R2" "R3")
         :float ("F0" "F2" "F4" "F6")
         :vec ("V24" "V25" "V26" "V27" "V28" "V29" "V30" "V31"))
  :fp-consumes-int-slot t
  :results (:int ("R3") :float ("F0" "F2" "F4" "F6") :vec ("V24"))
  :callee-saved ("R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :callee-saved-bits ((fpr 8 15 0 64) (vrx 0 7 0 128))
  :reserved ((:platform "R5"))
  :c-model (:char-signed nil :ldouble 16 :max-align 8)
  :object-model nil)
