;;;; abi.lisp - Zilog Z80 calling conventions (SDCC __sdcccall(1), __sdcccall(0), z88dk sccz80) and C data models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 8-bit registers A, B, C, D, E, H, L (paired as BC, DE, HL) plus 16-bit IX, IY, SP ([Z80UM]).
(defabi-isa z80
  :gprs ("A" "B" "C" "D" "E" "H" "L" "IX" "IY" "SP"))

;; SDCC Z80 default calling convention (__sdcccall(1)) ([SDCC] *(unverified: from memory)*):
;; little-endian, 16-bit int/ptr, unsigned char; first arg in A (8b) / HL (16b), second in L (8b) / DE (16b),
;; remaining on stack; return in A (8b) / DE (16b) / DE:HL (32b); IX optional FP, IX and IY callee-saved.
(defabi z80-sdcc :isa z80 :ref "[SDCC] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp "IX" :fp-optional t :link :stack
  :args (:int ("A" "L" "H" "E" "D"))
  :results (:int ("A" "E" "D" "L" "H"))
  :callee-saved ("IX" "IY")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)

;; SDCC Z80 legacy calling convention (__sdcccall(0)) ([SDCC] *(unverified: from memory)*):
;; all arguments on stack, return in L (8b) / HL (16b) / DE:HL (32b), IX and IY callee-saved.
(defabi z80-sdcc0 :isa z80 :ref "[SDCC] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp "IX" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("L" "H" "E" "D"))
  :callee-saved ("IX" "IY")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)

;; z88dk sccz80 calling convention ([Z88DK] *(unverified: from memory)*):
;; arguments pushed left-to-right on stack (single arg in HL for __z88dk_fastcall), return in HL (8/16b) /
;; DE:HL (32b), IX and IY callee-saved, signed char by default.
(defabi z80-sccz80 :isa z80 :ref "[Z88DK] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp "IX" :fp-optional t :link :stack
  :args (:int ("L" "H"))
  :results (:int ("L" "H" "E" "D"))
  :callee-saved ("IX" "IY")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed t)
  :object-model nil)
