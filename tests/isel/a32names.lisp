;; the AArch32 instructions the isel tests cover (tests/isel/a32.lisp,
;; provea32.lisp): the data processing, loads and stores, branches and IT of
;; the three sets that compiled Vita code uses most, flags set and not, and
;; T16's NEGS, native only where its flags are dead (its V has no tiling: a
;; variant under the contract (dead-fields cpsr ...), search.lisp); the
;; VFP's loads, stores and moves between its registers and the core's (the S
;; and D registers, the trap conditions: an address not aligned, a vector
;; length in the FPSCR), VMRS and VMSR; a byte's and a doubleword's load and
;; store with P, U and W; their plans searched once for both tests
(in-package :isel)
(defparameter *a32-test-names*
  '(isa.a32::mov-i-t1 isa.a32::mov-r-t1 isa.a32::mov-r-t2 isa.a32::add-i-t1 isa.a32::add-i-t2
    isa.a32::add-r-t1 isa.a32::add-r-t2 isa.a32::sub-i-t1 isa.a32::sub-i-t2 isa.a32::sub-r-t1
    isa.a32::cmp-i-t1 isa.a32::cmp-r-t1 isa.a32::cmp-r-t2 isa.a32::ldr-i-t1 isa.a32::ldr-i-t2
    isa.a32::str-i-t1 isa.a32::str-i-t2 isa.a32::ldr-l-t1 isa.a32::ldrb-i-t1 isa.a32::strb-i-t1
    isa.a32::ldrh-i-t1 isa.a32::strh-i-t1 isa.a32::ldr-r-t1 isa.a32::str-r-t1 isa.a32::b-t1
    isa.a32::b-t2 isa.a32::bx-t1 isa.a32::blx-r-t1 isa.a32::it-t1 isa.a32::lsl-i-t1 isa.a32::lsr-i-t1
    isa.a32::and-r-t1 isa.a32::orr-r-t1 isa.a32::add-sp-i-t1 isa.a32::add-sp-i-t2
    isa.a32::sub-sp-i-t1 isa.a32::uxtb-t1 isa.a32::uxth-t1 isa.a32::cbnz-t1 isa.a32::tst-r-t1
    isa.a32::bl-i-t1 isa.a32::ldr-i-t3 isa.a32::ldr-i-t4 isa.a32::str-i-t3 isa.a32::mov-i-t2
    isa.a32::add-i-t3 isa.a32::cmp-i-t2 isa.a32::b-t3 isa.a32::b-t4 isa.a32::add-i-a1
    isa.a32::ldr-i-a1 isa.a32::mov-r-a1 isa.a32::b-a1 isa.a32::bl-i-a1 isa.a32::bx-a1 isa.a32::cmp-i-a1
    isa.a32::rsb-i-t1
    isa.a32::vldr-t1 isa.a32::vstr-t1 isa.a32::vmov-r-t2 isa.a32::vmov-s-t1 isa.a32::vmov-d-t1
    isa.a32::vabs-t2 isa.a32::vneg-t2 isa.a32::vmrs-t1 isa.a32::vmsr-t1 isa.a32::vmov-ss-t1
    isa.a32::ldrb-i-t3 isa.a32::strb-i-t3 isa.a32::ldrd-i-t1 isa.a32::strd-i-t1))
;; searched once for both tests: kept in the build's search cache (PAIR-SEARCH), where the fixture
;; isel_a32_search puts it
(setq *a32-x86-tilings* (pair-search "AArch32 -> x86-64, the isel tests' instructions"
                                     (lambda () (a32-x86-search *a32-test-names*))))
