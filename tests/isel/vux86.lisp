;; The PS2 vector units' FMAC instructions on x86-64 through the generic front (src/isel/front.lisp,
;; vux86.lisp): VF and ACC as 128-bit registers, an FMAC a lane map (src/isa/vu/micro.lisp's VU-FMAC)
;; of the EE's exact double operations (src/isa/mips/eefloat.lisp's -FORM macros). Each plan writes fd
;; (or ACC), MAC and status; it is checked on samples against the interpreter, and its proof is
;; reported. A guard leaves out the cases the plan does not take (vf0 as an operand, whose lanes are
;; constants): the recompiler falls back to the interpreter there. The products for now: a sum's
;; search (ADD, MADD) and a broadcast's (bc: four forms) run out of ctil's cons container.
(in-package :isel)

(defparameter *vu-names* (list 'isa.vu::mul 'isa.vu::mulq 'isa.vu::muli 'isa.vu::mula))
(print-vu-x86 *vu-names* 8)
(print-vu-x86-proofs *vu-names*)
