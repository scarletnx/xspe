;;;; abi.lisp - Matsushita / Panasonic MN10300 and AM33 calling conventions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [MN10300ARCH]: r[0..7]=E0..E7 (AM33 extended), r[8..11]=A0..A3, r[12..15]=D0..D3, plus dedicated SP.
(defabi-isa mn10300
  :gprs ("E0" "E1" "E2" "E3" "E4" "E5" "E6" "E7" "A0" "A1" "A2" "A3" "D0" "D1" "D2" "D3" "SP")
  :dwarf ("D0" "D1" "D2" "D3" "A0" "A1" "A2" "A3" "SP" "MDR" "E0" "E1" "E2" "E3" "E4" "E5" "E6" "E7"))

;; MN10300 ELF ABI (GCC mn10300-elf): D0-D1 arguments, D0-D1 (or A0 for pointer) result, D2-D3
;; and A2-A3 callee-saved, A3 optional FP, dedicated SP (4-byte aligned), return address pushed
;; on stack; little-endian ILP32 *(unverified: from memory)*.
(defabi mn10300-elf :isa mn10300 :ref "[MN10300ARCH] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "SP" :grows :down :align 4 :red-zone 0
  :fp "A3" :fp-optional t :link :stack
  :args (:int ("D0" "D1"))
  :results (:int ("D0" "D1"))
  :callee-saved ("D2" "D3" "A2" "A3")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)

;; AM33 / AM33-2 Linux ABI: extends MN10300 with E4-E7 callee-saved extended registers
;; *(unverified: from memory)*.
(defabi am33-linux :isa mn10300 :ref "[MN10300ARCH] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "SP" :grows :down :align 4 :red-zone 0
  :fp "A3" :fp-optional t :link :stack
  :args (:int ("D0" "D1"))
  :results (:int ("D0" "D1"))
  :callee-saved ("D2" "D3" "A2" "A3" "E4" "E5" "E6" "E7")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
