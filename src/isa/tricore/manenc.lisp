;;;; manenc.lisp - TriCore encodings of the architecture manual that QEMU's table does not have.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; gen/opcodes.lisp is QEMU's tricore-opcodes.h, which has no WAIT and no
;;;; CACHEI.I. Both are in [TC16ARCH] Vol. 2 and [TC162ARCH] Vol. 2, chapter 3.

(in-package :isa.tricore)

(deftricoreenc sys.wait ".... 010110 .......... s1d:4 00001101" :bits 32 :fmt :sys)
(deftricoreenc bo.cachei-i-shortoff "off101:4 101010 off100:6 s2:4 s1d:4 10001001" :bits 32 :fmt :bo)
(deftricoreenc bo.cachei-i-postinc "off101:4 001010 off100:6 s2:4 s1d:4 10001001" :bits 32 :fmt :bo)
(deftricoreenc bo.cachei-i-preinc "off101:4 011010 off100:6 s2:4 s1d:4 10001001" :bits 32 :fmt :bo)

;;; CSFRs of [TC16ARCH] Vol. 1 and [TC162ARCH] Vol. 1, Table 21 "Core Special Function Registers", that
;;; csfr.h.inc does not name: AURIX has them, so they are here from TC1.6.1 on. The protection registers
;;; (DPRx, CPRx, DPRE, DPWE, CPXE) are ranges in TC-CSFR-CLASS.
(defmacro def-tc-manual-csfrs (access &rest names-and-offsets)
  `(progn ,@(loop for (name offset) on names-and-offsets by #'cddr
                  collect `(deftricorecsfr ,name ,offset :access ,access :since :tc161))))

(def-tc-manual-csfrs :all
  psw #xFE04 task-asi #x8004
  dcon1 #x9008 dcon2 #x9000 pcon1 #x9204 pcon2 #x9208
  pstr #x9200 dstr #x9010 datr #x9018 deadd #x901C
  fpu-trap-con #xA000 fpu-trap-pc #xA004 fpu-trap-opc #xA008
  fpu-trap-src1 #xA010 fpu-trap-src2 #xA014 fpu-trap-src3 #xA018
  tps-con #xE400 tps-timer0 #xE404 tps-timer1 #xE408 tps-timer2 #xE40C
  m-tr0evt #xF000 tr0adr #xF004 m-tr1evt #xF008 tr1adr #xF00C tr2evt #xF010 tr2adr #xF014
  tr3evt #xF018 tr3adr #xF01C tr4evt #xF020 tr4adr #xF024 tr5evt #xF028 tr5adr #xF02C
  tr6evt #xF030 tr6adr #xF034 tr7evt #xF038 tr7adr #xF03C trig-acc #xFD30)
(def-tc-manual-csfrs :endinit
  pma0 #x8100 pma1 #x8104 pma2 #x8108 dcon0 #x9040 pcon0 #x920C)
