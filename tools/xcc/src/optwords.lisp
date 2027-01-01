;;;; optwords.lisp - xcc's optimizer and who makes the words: what each gives the other
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The optimizer (opt.lisp, optsaves.lisp, optframe.lisp, opttail.lisp) works on the words of one function and does not
;;;; know what they were made from. Two make them: xcc's lowering (lower.lisp) and ctil's generator of C bitcode
;;;; (tools/ctil/src/cbcopt.lisp). Each has, in this package and before opt.lisp is read,
;;;;   - the store LW with the slots W (the words) and NW (how many), LAB (each label's word) and NLAB, PASS, FI, TG,
;;;;     NO-OPT, NDBG, DBG-WORD and EMIT-REL (1: an address must keep its mark), and by function SAVES and BIG (a frame that
;;;;     no 16-bit offset spans);
;;;;   - LW-OK and LREFUSE, NEWLAB, LW-VOL-ADD and LW-REL-ADD, TG-BIG-ENDIAN, IR-FRAME-BASE and IR-FRAME-OFF: the place
;;;;     of an object of the frame as an offset from r255;
;;;;   - OPT-SAY-LIMIT, which says that a function has more of something than the optimizer has room for;
;;;;   - OPT-INL-PASS-INLINE and OPT-INL-POST-FN: its inliner, if it has one of words (optinl.lisp).
;;;; It calls OPT-FN-BEGIN before a function's first word, FVAL-OBJECT for each object of the frame, and OPT-FN-END after
;;;; the last. A word has its branch's label beside it (BR-LAB), what an address is the address of (ADDR-ID), and a flag
;;;; of these (WFLAG).

(in-package :xcc)

(defconstant +of-addr+ 1 "li emitted by (address ...): value differs pass 1 vs pass 2, keep opaque")
(defconstant +of-save+ 2 "call-temp save/restore slot: never forward or alias local slots")
(defconstant +of-vol+  4 "volatile load/store: never forward, CSE, or eliminate")
(defconstant +of-dead+ 8 "instruction marked dead for compaction")
(defconstant +of-keep+ 16 "keep-one object-reg call-save/reload: distinct from temp +of-save+")
(defconstant +of-result+ 32 "a call's: times 1 + the width code (0 to 2) that its result is extended from; 0 not said")
(defconstant +of-rel+ 128 "li emitted by (address ...): relocatable image address for CBCREL01")
