;;;; abi.lisp - additional RISC-V ELF psABI calling conventions (LP64, LP64F, ILP32, ILP32F, ILP32D, ILP32E).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFABI-ISA rv64 and DEFABI lp64d live in src/core/abi.lisp.

(in-package :core)

;; RISC-V RV64 LP64 (soft-float): X2 SP (16-byte aligned), X1 RA, X8 optional FP, X10-X17 int args,
;; X10-X11 int result, X8-X9 and X18-X27 callee-saved, X0 zero, X3 GP, X4 TP, unsigned char.
(defabi rv64-lp64 :isa rv64 :ref "[RVPSABI] \"Integer Calling Convention\""
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 64
  :sp "X2" :grows :down :align 16 :red-zone 0
  :fp "X8" :fp-optional t :link "X1"
  :args (:int ("X10" "X11" "X12" "X13" "X14" "X15" "X16" "X17"))
  :results (:int ("X10" "X11"))
  :callee-saved ("X8" "X9" "X18" "X19" "X20" "X21" "X22" "X23" "X24" "X25" "X26" "X27")
  :reserved ((:zero "X0") (:gp "X3") (:tls "X4"))
  :c-model (:char-signed nil :ldouble 16 :max-align 16)
  :object-model nil)

;; RISC-V RV64 LP64F (single-precision hardware floating-point calling convention).
(defabi rv64-lp64f :isa rv64 :ref "[RVPSABI] \"Hardware Floating-point Calling Convention\""
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 64
  :float-bits 32
  :sp "X2" :grows :down :align 16 :red-zone 0
  :fp "X8" :fp-optional t :link "X1"
  :args (:int ("X10" "X11" "X12" "X13" "X14" "X15" "X16" "X17")
         :float ("F10" "F11" "F12" "F13" "F14" "F15" "F16" "F17"))
  :results (:int ("X10" "X11") :float ("F10" "F11"))
  :callee-saved ("X8" "X9" "X18" "X19" "X20" "X21" "X22" "X23" "X24" "X25" "X26" "X27")
  :reserved ((:zero "X0") (:gp "X3") (:tls "X4"))
  :c-model (:char-signed nil :ldouble 16 :max-align 16)
  :object-model nil)

;; RISC-V RV32 ILP32 (soft-float): 32-bit registers, 16-byte stack alignment, 16-byte IEEE binary128 long double.
(defabi rv32-ilp32 :isa rv64 :ref "[RVPSABI] \"Integer Calling Convention\""
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "X2" :grows :down :align 16 :red-zone 0
  :fp "X8" :fp-optional t :link "X1"
  :args (:int ("X10" "X11" "X12" "X13" "X14" "X15" "X16" "X17"))
  :results (:int ("X10" "X11"))
  :callee-saved ("X8" "X9" "X18" "X19" "X20" "X21" "X22" "X23" "X24" "X25" "X26" "X27")
  :reserved ((:zero "X0") (:gp "X3") (:tls "X4"))
  :c-model (:char-signed nil :ldouble 16 :max-align 16)
  :object-model nil)

;; RISC-V RV32 ILP32F (single-precision hardware floating-point calling convention).
(defabi rv32-ilp32f :isa rv64 :ref "[RVPSABI] \"Hardware Floating-point Calling Convention\""
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :float-bits 32
  :sp "X2" :grows :down :align 16 :red-zone 0
  :fp "X8" :fp-optional t :link "X1"
  :args (:int ("X10" "X11" "X12" "X13" "X14" "X15" "X16" "X17")
         :float ("F10" "F11" "F12" "F13" "F14" "F15" "F16" "F17"))
  :results (:int ("X10" "X11") :float ("F10" "F11"))
  :callee-saved ("X8" "X9" "X18" "X19" "X20" "X21" "X22" "X23" "X24" "X25" "X26" "X27")
  :reserved ((:zero "X0") (:gp "X3") (:tls "X4"))
  :c-model (:char-signed nil :ldouble 16 :max-align 16)
  :object-model nil)

;; RISC-V RV32 ILP32D (double-precision hardware floating-point calling convention).
(defabi rv32-ilp32d :isa rv64 :ref "[RVPSABI] \"Hardware Floating-point Calling Convention\""
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :float-bits 64
  :sp "X2" :grows :down :align 16 :red-zone 0
  :fp "X8" :fp-optional t :link "X1"
  :args (:int ("X10" "X11" "X12" "X13" "X14" "X15" "X16" "X17")
         :float ("F10" "F11" "F12" "F13" "F14" "F15" "F16" "F17"))
  :results (:int ("X10" "X11") :float ("F10" "F11"))
  :callee-saved ("X8" "X9" "X18" "X19" "X20" "X21" "X22" "X23" "X24" "X25" "X26" "X27")
  :reserved ((:zero "X0") (:gp "X3") (:tls "X4"))
  :c-model (:char-signed nil :ldouble 16 :max-align 16)
  :object-model nil)

;; RISC-V RV32E ILP32E (embedded 16-register calling convention): X0-X15 only, 4-byte stack alignment,
;; X10-X15 (a0-a5) arguments, X10-X11 return, X8-X9 (s0-s1) callee-saved.
(defabi rv32-ilp32e :isa rv64 :ref "[RVPSABI] \"RV32E Calling Convention\""
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "X2" :grows :down :align 4 :red-zone 0
  :fp "X8" :fp-optional t :link "X1"
  :args (:int ("X10" "X11" "X12" "X13" "X14" "X15"))
  :results (:int ("X10" "X11"))
  :callee-saved ("X8" "X9")
  :reserved ((:zero "X0") (:gp "X3") (:tls "X4"))
  :c-model (:char-signed nil :ldouble 16 :max-align 4)
  :object-model nil)
