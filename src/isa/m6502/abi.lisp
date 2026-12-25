;;;; abi.lisp - MOS 6502 / W65C816 calling conventions (llvm-mos, cc65, 65816 C ABI) and C data models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Hardware registers A, X, Y, Z (65CE02), S (hardware stack pointer), DP (65C816 direct page),
;; followed by the 32 zero-page imaginary registers RC0-RC31 used by llvm-mos and cc65.
(defabi-isa m6502
  :gprs ("A" "X" "Y" "Z" "S" "DP"
         "RC0" "RC1" "RC2" "RC3" "RC4" "RC5" "RC6" "RC7"
         "RC8" "RC9" "RC10" "RC11" "RC12" "RC13" "RC14" "RC15"
         "RC16" "RC17" "RC18" "RC19" "RC20" "RC21" "RC22" "RC23"
         "RC24" "RC25" "RC26" "RC27" "RC28" "RC29" "RC30" "RC31"))

;; LLVM-MOS calling convention ([LLVM-MOS-ABI] *(unverified: from memory)*):
;; soft stack pointer in RS0 (RC1:RC0), hardware page-1 return stack (:link :stack);
;; arguments in A, X, RC2-RC17; results in A (8b), A:X (16b), A:X:RC2:RC3 (32b);
;; RC20-RC31 (RS10-RS15) callee-saved; 16-bit int/ptr, unsigned char by default, 1-byte align.
(defabi m6502-llvmmos :isa m6502 :ref "[LLVM-MOS-ABI] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "RC0" :grows :down :align 1 :red-zone 0
  :fp nil :link :stack
  :args (:int ("A" "X" "RC2" "RC3" "RC4" "RC5" "RC6" "RC7"
               "RC8" "RC9" "RC10" "RC11" "RC12" "RC13" "RC14" "RC15" "RC16" "RC17"))
  :results (:int ("A" "X" "RC2" "RC3"))
  :callee-saved ("RC20" "RC21" "RC22" "RC23" "RC24" "RC25" "RC26" "RC27" "RC28" "RC29" "RC30" "RC31")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 8 :max-align 1 :char-signed nil)
  :object-model nil)

;; cc65 calling convention (__fastcall__ / C stack) ([CC65] *(unverified: from memory)*):
;; software parameter stack pointer sp in zero page (RC0/RC1), hardware page-1 return stack;
;; last argument (fastcall) in A (8b) / A:X (16b), return in A:X (16b) / A:X:sreg (32b);
;; no callee-saved GPRs; 16-bit int/ptr, unsigned char by default.
(defabi m6502-cc65 :isa m6502 :ref "[CC65] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "RC0" :grows :down :align 1 :red-zone 0
  :fp nil :link :stack
  :args (:int ("A" "X"))
  :results (:int ("A" "X" "RC2" "RC3"))
  :callee-saved ()
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)

;; W65C816 16-bit native mode / 24-bit address space C ABI (WDC816CC / ORCA/C convention)
;; ([W65C816S] *(unverified: from memory)*): 16-bit hardware stack pointer S, DP frame/direct page,
;; 24-bit pointers (:ptr 3), 16-bit int/short, 32-bit long, 64-bit long long, signed char.
(defabi m65816-cabi :isa m6502 :ref "[W65C816S] / W65C816 native C ABI *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "S" :grows :down :align 1 :red-zone 0
  :fp "DP" :fp-optional t :link :stack
  :args (:int ("A" "X" "Y"))
  :results (:int ("A" "X"))
  :callee-saved ("DP")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 3 :ldouble 8 :max-align 1 :char-signed t)
  :object-model nil)
