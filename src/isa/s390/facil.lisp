;;;; facil.lisp - the facilities that this CPU has: STFL, STFLE, and the instructions of transactions and assists.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The facility bits are [ZPOP] figure 4-36 (4-98 to 4-104). A bit is one when the facility's instructions are described
;;;; here and do what the figure and chapters 7, 10 and 18 to 26 say. Not installed, among those with instructions of their
;;;; own: enhanced monitor (36), CMPSC's order preservation, enhancement and entropy encoding (38, 47, 54), CPU measurement
;;;; (67, 68), store hypervisor information (74), message-security-assist extensions 9 and 12 (155, 86) beyond the functions
;;;; that the queries of cpacf.lisp give, instruction-execution protection (130), multiple epochs (139), DEFLATE (151),
;;;; ultravisor calls and secure execution (158, 161), the ESA/390-compatibility mode (168), BEAR (193: LPSWEY is there all
;;;; the same, LBEAR and STBEAR are refused), processor activity (196, 197), concurrent functions (201), SORTL (150) and NNPA
;;;; (165: its query answers, its functions are refused).
;;;;
;;;; Transactions: the CPU has the transactional-execution facility (73) with the ineffective-nonconstrained-transaction
;;;; facility (170) and without the constrained one (50). By [ZPOP] 7-463 a TBEGIN then sets condition code 1 and nothing
;;;; else, the nesting depth stays zero, and TBEGINC is an operation exception.

(in-package :isa.s390)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *s390-facilities*
    '(0 1 2 3 4 5 6 7 8 9 10 11 13 14 16 17 18 19 20 21 22 23 24 25 26 27 28 30 31 32 33 34 35 37 40 41 42 44 45 48 49 51 52 53
      57 58 61 66 73 75 76 77 78 80 81 84 129 131 133 134 135 138 144 145 146 148 149 152 170 192 194 198 199)
    "the facility bits that are one")
  (defun facility-doubleword (n)
    (let ((v 0))
      (dolist (b *s390-facilities*) (when (= (floor b 64) n) (setq v (logior v (ash 1 (- 63 (mod b 64)))))))
      v)))

(defmacro facility-dw (i) "doubleword I of the facility list" 
  `(let ((fi ,i)) (cond ,@(loop for n from 0 to 3 collect `((= fi ,n) ,(facility-doubleword n))) (t 0))))

(defs390 stfl (:since :zarch) (:doc "Store Facility List: bits 0-31 at real location 200")
  (privileged)
  (z-real-write cpu 200 32 (ash (facility-dw 0) -32) 1)
  (x-exit))

(defs390 stfle (:since :zarch) (:doc "Store Facility List Extended")
  (let* ((a (ea-bd b1 d1)) (n (+ (logand (g64 0) 255) 1)) (have 4) (m (if (< n have) n have)))
    (align-or-spec a 7)
    (probe-store a (* 8 m))
    (dotimes (i m) (set-mem 64 (ea+ a (* 8 i)) (facility-dw i)))
    (set-g64 0 (logior (logand (g64 0) #xFFFFFFFFFFFFFF00) (- have 1)))
    (set-cc (if (< n have) 3 0))))

(defs390 ectg (:since :zarch) (:doc "Extract CPU Time")
  (let* ((a1 (ea-bd b1 d1)) (a2 (ea-bd b2 d2)) (a3 (s390-mask-addr cpu (g64 r1))) (v1 (mem 64 a1)) (v2 (mem 64 a2)) (v3 (mem 64 a3)))
    (set-g64 0 (wrap 64 (- v1 (s390-cpt cpu))))
    (set-g64 1 v2)
    (set-g64 r1 v3)))

;;; ---- transactions ----------------------------------------------------------------------------------------

(defmacro transactional-control () "the transactional-execution control, CR0 bit 8"
  '(when (= (cr-bit 0 8) 0) (raise :special-operation)))
(defmacro no-execute-target () "TBEGIN, TABORT and TEND may not be the target of an EXECUTE"
  '(let ((op (mem 16 (s390-mask-addr cpu (s390-pc cpu)))))
     (when (or (= (ash op -8) #x44) (= (logand op #xFF0F) #xC600)) (raise :execute))))
(defs390 tbegin (:since :zarch) (:doc "Transaction Begin: every transaction is aborted at once, CC 1")
  (no-execute-target)
  (transactional-control)
  (when (= (logand i2 3) 3) (raise :specification))
  (let ((a (ea-bd b1 d1)))
    (when (/= b1 0)
      (align-or-spec a 7)
      (probe-store a 256))
    (set-cc 1)))
(defs390 tbeginc (:since :zarch) (:doc "Constrained Transaction Begin: not installed, an operation exception") (raise :illegal))
(defs390 tend (:since :zarch) (:doc "Transaction End: never in a transaction, CC 2")
  (no-execute-target)
  (transactional-control)
  (set-cc 2))
(defs390 tabort (:since :zarch) (:doc "Transaction Abort: a special-operation exception outside a transaction")
  (no-execute-target)
  (when (< (ea-bd b1 d1) 256) (raise :specification))
  (raise :special-operation))
(defs390 etnd (:since :zarch) (:doc "Extract Transaction Nesting Depth: zero")
  (transactional-control)
  (set-g32 r1 0))
(defs390 ntstg (:since :zarch) (:doc "Nontransactional Store")
  (let ((a (ea-xby x2 b1 dl dh)))
    (align-or-spec a 7)
    (set-mem 64 a (g64 r1))))
;; the transaction-abort assist and the in-order-execution assist change no register, storage or condition code; the CPU
;; executes in order and has no transaction to help
(defs390 ppa (:since :zarch) (:doc "Perform Processor Assist: advice to the CPU alone") nil)
