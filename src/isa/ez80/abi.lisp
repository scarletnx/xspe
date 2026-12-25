;;;; abi.lisp - Zilog eZ80 calling conventions (24-bit ADL ZDS II/LLVM and 16-bit SDCC) and C data models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 8-bit A, 24-bit BC/DE/HL/IX/IY/SPL, 16-bit SPS ([EZ80UM] ch. 1-2).
(defabi-isa ez80
  :gprs ("A" "BC" "DE" "HL" "IX" "IY" "SPL" "SPS"))

;; Zilog eZ80 24-bit ADL C ABI (ZDS II / CE LLVM toolchain) ([EZ80-ADL-ABI] *(unverified: from memory)*):
;; 24-bit int and pointers (3 bytes), 16-bit short, 32-bit long, 64-bit long long, 32-bit float/double/ldouble;
;; arguments pushed on 24-bit SPL stack; return values in A (8b), HL (16/24b), E:UHL (32b), DE:HL/BC (64b);
;; IX optional frame pointer; IX and IY callee-saved.
(defabi ez80-adl :isa ez80 :ref "[EZ80-ADL-ABI] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 24
  :sp "SPL" :grows :down :align 1 :red-zone 0
  :fp "IX" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("HL" "DE" "BC" "A"))
  :callee-saved ("IX" "IY")
  :reserved ()
  :c-model (:short 2 :int 3 :long 4 :llong 8 :ptr 3 :ldouble 4 :max-align 1 :char-signed t)
  :object-model nil)

;; SDCC eZ80_z80 16-bit Z80-mode ABI (__sdcccall(1)) ([SDCC] *(unverified: from memory)*):
;; 16-bit int and pointers on 16-bit SPS stack, unsigned char by default; first arg in A (8b) / HL (16b),
;; second in DE (16b); return in A (8b) / DE (16b) / DE:HL (32b); IX and IY callee-saved.
(defabi ez80-sdcc :isa ez80 :ref "[SDCC] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SPS" :grows :down :align 1 :red-zone 0
  :fp "IX" :fp-optional t :link :stack
  :args (:int ("HL" "DE" "A"))
  :results (:int ("DE" "HL" "A"))
  :callee-saved ("IX" "IY")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)
