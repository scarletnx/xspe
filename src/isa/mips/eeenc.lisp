;;;; eeenc.lisp - the R5900's encodings apart from binutils' table: the fields it ignores.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; binutils names VCLIPw.xyz with its dest field fixed at xyz (1110).
;;;; The EE does not decode that field for COP2's Special2 group: [PCSX2]
;;;; R5900OpcodeTables.cpp picks the entry from bits 0-1 and 6-10 alone, and
;;;; a commercial game runs VCLIPw with dest 1111 on the console. The same
;;;; semantics (vu0.lisp), its dest bits a "." each. Loaded after
;;;; gen/opcodes.lisp, before any shared semantics expands (defmips.lisp).

(in-package :isa.mips)

(defmipsenc vclipw.xyz "0100101 .... ft:5 fs:5 00111111111" :in (:r5900)
  :args "+6+K,+7+N" :pinfo (:cp))
