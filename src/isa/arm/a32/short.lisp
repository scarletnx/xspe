;;;; short.lisp - the Arm short-descriptor page tables (VMSAv6 and v7, and the ARM926EJ-S's older ones) on core's page tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The format as data for DEFPT (src/core/pt.lisp), a machine's table by its CPU's CP15. The first level has an entry
;;;; for each MiB: a section, a supersection (16 MiB, the entry written 16 times) or a table; the second one for each
;;;; 4 KiB: a small page or a large one (64 KiB, 16 times). [ARMARM7] B3.5 *(unverified: from memory)*. The faults'
;;;; order is the architecture's pseudocode's: the walk (TranslationTableWalkSD) faults on a clear access flag itself,
;;;; whatever the domain, a manager's too; then CheckDomain; then, for a client alone, CheckPermission.
;;;;
;;;; The table's :env gives DACR, and AFE (SCTLR.AFE, 0 on a CPU without the access flag). What is left out: the
;;;; physical address bits 32 to 39 of a supersection, and before SCTLR.XP the four AP of a page of the older format.

(in-package :isa.a32)

(defptentry arm-short-table
  (kind 1 0 :present :is 1) (dom 8 5) (next 31 10 :next :shift 10))
(defptentry arm-short-section
  (kind 1 0 :present :is 2) (xn 4 4) (dom 8 5) (ap 11 10) (apx 15 15) (ng 17 17) (base 31 20 :target :shift 20))
(defptentry arm-short-supersection
  (kind 1 0 :present :is 2) (xn 4 4) (ap 11 10) (apx 15 15) (ng 17 17) (super 18 18 :present) (base 31 24 :target :shift 24))
(defptentry arm-short-large
  (kind 1 0 :present :is 1) (ap 5 4) (apx 9 9) (ng 11 11) (xn 15 15) (base 31 16 :target :shift 16))
(defptentry arm-short-small
  (xn 0 0) (kind 1 1 :present) (ap 5 4) (apx 9 9) (ng 11 11) (base 31 12 :target :shift 12))

(defmacro arm-short-ap-denied (apx ap xn)
  "the rights that APX:AP and XN deny a client of the domain ([ARMARM7] table B3-8)"
  `(logior (pt-rights-denied (logior (ash ,apx 2) ,ap)
                             (1 (:read :write :exec) ())
                             (2 (:read :write :exec) (:read :exec))
                             (3 (:read :write :exec) (:read :write :exec))
                             (5 (:read :exec) ())
                             (6 (:read :exec) (:read :exec))
                             (7 (:read :exec) (:read :exec)))
           (if (= ,xn 1) (pt-rights-denied 0 (0 (:read :write) (:read :write))) 0)))

(defmacro arm-short-domain (dom dacr)
  "the domain's field of DACR: 0 and 2 no access, 1 a client (its pages' permissions), 3 a manager (none checked)"
  `(ldb (byte 2 0) (ash ,dacr (- (* 2 ,dom)))))

(defptfmt arm-short
  :va-bits 32 :entry-bytes 4 :page-sizes ((:supersection 24) (:section 20) (:large 16) (:small 12))
  :levels ((:l1 :index (31 20) :entries ((arm-short-supersection :page :supersection :with ((dom 0)))
                                         (arm-short-section :page :section)
                                         (arm-short-table :next :l2)))
           (:l2 :index (19 12) :entries ((arm-short-large :page :large) (arm-short-small :page :small))))
  :deny ((+pt-no-access-flag+ (if (and (= afe 1) (= (logand ap 1) 0)) 63 0))
         (+pt-domain+ (if (= (logand (arm-short-domain dom dacr) 1) 0) 63 0))
         (+pt-denied+ (if (= (arm-short-domain dom dacr) 1) (arm-short-ap-denied apx ap xn) 0))))

;; the ARM926EJ-S: no supersection, no access flag. Its AP bits, four to a page, and SCTLR's S and R are not checked.
(defptfmt arm-short-v5
  :va-bits 32 :entry-bytes 4 :page-sizes ((:section 20) (:large 16) (:small 12))
  :levels ((:l1 :index (31 20) :entries ((arm-short-section :page :section) (arm-short-table :next :l2)))
           (:l2 :index (19 12) :entries ((arm-short-large :page :large) (arm-short-small :page :small))))
  :deny ((+pt-domain+ (if (= (logand (arm-short-domain dom dacr) 1) 0) 63 0))))

(when-a32-has (:cp15)
(defun arm-short-root (cpu va)
  "the first-level table that CPU's TTBCR chooses for VA, for DEFPT's :root (:by ..): TTBR0's, or TTBR1's where TTBCR.N is
   not 0 and one of VA's N top bits is not 0; none when TTBCR.PD0 or PD1 stops its walks"
  (declare (type arm cpu) (type u64 va))
  (let* ((ttbcr (aref (arm-cp15 cpu) +cp15-ttbcr+)) (n (logand ttbcr 7)))
    (declare (type u32 ttbcr n))
    (cond ((/= (ash (wrap 32 va) (- n 32)) 0)
           (if (logbitp 5 ttbcr) +pt-no-root+ (logand (aref (arm-cp15 cpu) +cp15-ttbr1+) #xFFFFC000)))
          ((logbitp 4 ttbcr) +pt-no-root+)
          (t (logand (aref (arm-cp15 cpu) +cp15-ttbr0+) (wrap 32 (- (ash 1 (- 14 n))))))))))

(defun arm-short-status (level reason)
  "the fault status of a FAULT hook's LEVEL and REASON ([ARMARM7] table B3-23)"
  (declare (type u8 level reason))
  (if (= reason +pt-no-access-flag+)
      (if (= level 0) 3 6)
      (+ (* 2 level) (cond ((= reason +pt-not-present+) 5) ((= reason +pt-domain+) 9) (t 13)))))
