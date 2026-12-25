;;;; abi.lisp - additional x86 calling conventions (x86-64 x32, Win32, Darwin i386, DJGPP DOS, 16-bit DOS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFABI-ISAs x86-64 and i386, and DEFABIs sysv-x86-64, win64, and sysv-i386 live in src/core/abi.lisp.

(in-package :core)

;; 16-bit real-mode x86 (8086/80286) register names in ModRM encoding order
(defabi-isa i8086
  :gprs ("AX" "CX" "DX" "BX" "SP" "BP" "SI" "DI")
  :dwarf ("AX" "CX" "DX" "BX" "SP" "BP" "SI" "DI"))

;; System V AMD64 x32 ABI (ILP32 on x86-64): 64-bit registers and calling sequence of SysV AMD64,
;; with 32-bit int, long, and pointers (:ptr 4, :long 4), 16-byte stack alignment, 128-byte red zone.
(defabi x86-64-x32 :isa x86-64 :ref "[X86PSABI] 10, \"ILP32 Programming Model\""
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :hook-layout (:int-tag :gpr :float-tag :xmm :stack-unit :slots)
  :word-bits 64
  :sp "RSP" :grows :down :align 16 :red-zone 128
  :fp "RBP" :fp-optional t :link :stack
  :args (:int ("RDI" "RSI" "RDX" "RCX" "R8" "R9")
         :float ("XMM0" "XMM1" "XMM2" "XMM3" "XMM4" "XMM5" "XMM6" "XMM7"))
  :results (:int ("RAX" "RDX") :float ("XMM0" "XMM1"))
  :callee-saved ("RBX" "RBP" "R12" "R13" "R14" "R15")
  :reserved ()
  :c-model (:char-signed t :int 4 :long 4 :ptr 4 :ldouble 16 :max-align 16)
  :object-model nil)

;; Win32 IA-32 cdecl/stdcall ABI: arguments on stack, EAX/EDX integer return, ST0 x87 float return,
;; ESP 4-byte aligned, EBP optional FP, EBX/EBP/ESI/EDI callee-saved, 8-byte long double (= double).
(defabi i386-win32 :isa i386 :ref "[MSX86ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :hook-layout (:int-tag :gpr :float-tag :st)
  :word-bits 32
  :sp "ESP" :grows :down :align 4 :red-zone 0
  :fp "EBP" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("EAX" "EDX") :float ("ST0"))
  :callee-saved ("EBX" "EBP" "ESI" "EDI")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; Darwin / Mac OS X IA-32 Mach-O ABI: 16-byte stack alignment, 16-byte padded 80-bit x87 long double,
;; arguments on stack, EAX/EDX integer return, ST0 float return, EBX/EBP/ESI/EDI callee-saved.
(defabi i386-darwin :isa i386 :ref "[I386DARWIN] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :hook-layout (:int-tag :gpr :float-tag :st)
  :word-bits 32
  :sp "ESP" :grows :down :align 16 :red-zone 0
  :fp "EBP" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("EAX" "EDX") :float ("ST0"))
  :callee-saved ("EBX" "EBP" "ESI" "EDI")
  :reserved ()
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; 32-bit DOS / DJGPP DPMI cdecl ABI: 4-byte stack alignment, arguments on stack, EAX/EDX return,
;; ST0 x87 float return, EBX/EBP/ESI/EDI callee-saved, 12-byte x87 long double.
(defabi i386-dos :isa i386 :ref "[DJGPPABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :hook-layout (:int-tag :gpr :float-tag :st)
  :word-bits 32
  :sp "ESP" :grows :down :align 4 :red-zone 0
  :fp "EBP" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("EAX" "EDX") :float ("ST0"))
  :callee-saved ("EBX" "EBP" "ESI" "EDI")
  :reserved ()
  :c-model (:char-signed t :ldouble 12 :max-align 4)
  :object-model nil)

;; 16-bit real-mode MS-DOS C ABI (small model / ia16 cdecl): 16-bit int/ptr, 32-bit long,
;; arguments on stack right-to-left, AX (16-bit) / DX:AX (32-bit) return, SP 2-byte aligned,
;; BP optional FP, BX/BP/SI/DI callee-saved.
(defabi x86-16-dos :isa i8086 :ref "[IA16ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 16
  :sp "SP" :grows :down :align 2 :red-zone 0
  :fp "BP" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("AX" "DX") :float ("ST0"))
  :callee-saved ("BX" "BP" "SI" "DI")
  :reserved ()
  :c-model (:char-signed t :short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 8 :max-align 2)
  :object-model nil)
