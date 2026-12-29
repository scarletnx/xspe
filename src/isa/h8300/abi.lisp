;;;; abi.lisp - Hitachi / Renesas H8/300, H8/300H, H8S, and H8SX calling conventions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [H8SX-SM] 1.5.1: 8 general registers ER0..ER7 (ER6=FP, ER7=SP; 16-bit R0..R7 on classic H8/300).
(defabi-isa h8300
  :gprs ("ER0" "ER1" "ER2" "ER3" "ER4" "ER5" "ER6" "ER7")
  :dwarf ("ER0" "ER1" "ER2" "ER3" "ER4" "ER5" "ER6" "ER7"))

;; The conventions are GCC's ([GCC-H8300]). Both the ELF and the Linux targets pass arguments in registers by default
;; (TARGET_DEFAULT has MASK_QUICKCALL): the first three words of the named arguments in ER0 to ER2, an argument that
;; does not fit wholly on the stack; a variadic function's unnamed ones on the stack (h8300_function_arg). A result of
;; up to 8 bytes is in ER0, ER1; a larger one, or one with no machine mode, in memory (h8300_return_in_memory), its
;; address the hidden first argument. ER0 to ER3 are the caller's (CALL_USED_REGISTERS), ER4 to ER6 the callee's.
;; Char is unsigned, int 16 bits without -mint32, wchar_t unsigned short. The ELF targets' double is a single
;; (DOUBLE_TYPE_MODE SFmode), which :c-model cannot say: its double has 8 bytes, those of the Linux target.

;; The classic H8/300, which GCC 10 still has ([GCC-H8300-10]): words of 16 bits (UNITS_PER_WORD 2), so R0 to
;; R2 for the arguments; 16-bit pointers; STACK_BOUNDARY and BIGGEST_ALIGNMENT 16.
(defabi h8300-elf :isa h8300 :ref "[GCC-H8300-10]"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 16
  :sp "ER7" :grows :down :align 2 :red-zone 0
  :fp "ER6" :fp-optional t :link :stack
  :args (:int ("ER0" "ER1" "ER2"))
  :results (:int ("ER0" "ER1"))
  :callee-saved ("ER4" "ER5" "ER6")
  :reserved ()
  :c-model (:char-signed nil :int 2 :long 4 :ptr 2 :ldouble 8 :max-align 2)
  :object-model nil)

;; H8/300H, H8S and H8SX in advanced or maximum mode with -mint32: STACK_BOUNDARY and BIGGEST_ALIGNMENT 32.
(defabi h8300h-elf :isa h8300 :ref "[GCC-H8300]"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "ER7" :grows :down :align 4 :red-zone 0
  :fp "ER6" :fp-optional t :link :stack
  :args (:int ("ER0" "ER1" "ER2"))
  :results (:int ("ER0" "ER1"))
  :callee-saved ("ER4" "ER5" "ER6")
  :reserved ()
  :c-model (:char-signed nil :ldouble 8 :max-align 4)
  :object-model nil)

;; The same without -mint32, GCC's default: a 16-bit int. The alignments stay 32 bits (16 with -malign-300).
(defabi h8300h-int16 :isa h8300 :ref "[GCC-H8300]"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "ER7" :grows :down :align 4 :red-zone 0
  :fp "ER6" :fp-optional t :link :stack
  :args (:int ("ER0" "ER1" "ER2"))
  :results (:int ("ER0" "ER1"))
  :callee-saved ("ER4" "ER5" "ER6")
  :reserved ()
  :c-model (:char-signed nil :int 2 :long 4 :ptr 4 :ldouble 8 :max-align 4)
  :object-model nil)
