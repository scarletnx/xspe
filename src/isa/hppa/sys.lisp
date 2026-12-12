;;;; sys.lisp - PA-RISC system, control register, space register, TLB, cache, and diagnostic instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.hppa)

(defconstant +psw-sm-mask+
  (logior +psw-w+ +psw-e+ +psw-o+ +psw-g+ +psw-f+ +psw-r+ +psw-q+ +psw-p+ +psw-d+ +psw-i+))

(defhppa break (:doc "Break Instruction Trap")
  (setf (aref (hppa-cr cpu) +cr-iir+) insn)
  (raise :break))

(defhppa mtsp (:doc "Move to Space Register")
  (setf (aref (hppa-sr cpu) (logand sp 7)) (hppa-gr-get r)))

(defhppa mfsp (:doc "Move from Space Register")
  (hppa-gr-set tgt (aref (hppa-sr cpu) (logand sp 7))))

(defhppa mtctl (:doc "Move to Control Register")
  (let ((val (hppa-gr-get r)))
    (declare (type u64 val))
    (if (= tgt +cr-sar+)
        (hppa-set-sar val)
        (setf (aref (hppa-cr cpu) (logand tgt 31)) val))))

(defhppa mtsarcm (:pa20-only t) (:doc "Move to Shift Amount Register Complement (SAR = ~r & 63)")
  (hppa-set-sar (lognot (hppa-gr-get r))))

(defhppa mfctl (:doc "Move from Control Register")
  (let ((idx (logand r 31)))
    (declare (type u8 idx))
    (hppa-gr-set tgt (aref (hppa-cr cpu) idx))))

(defhppa mfia (:doc "Move from Instruction Address (current IAOQ_F offset)")
  (hppa-gr-set tgt (logandc2 (hppa-iaoq-f cpu) 3)))

(defhppa mtsm (:doc "Move to System Mask")
  (let* ((val (logand (hppa-gr-get r) +psw-sm-mask+))
         (keep (logandc2 (hppa-psw cpu) +psw-sm-mask+)))
    (declare (type u64 val keep))
    (setf (hppa-psw cpu) (logior keep val))))

(defhppa ssm (:doc "Set System Mask")
  (let ((old (logand (hppa-psw cpu) +psw-sm-mask+)))
    (declare (type u64 old))
    (hppa-gr-set tgt old)
    (setf (hppa-psw cpu) (logior (hppa-psw cpu) (logand (wrap 64 i) +psw-sm-mask+)))))

(defhppa rsm (:doc "Reset System Mask")
  (let ((old (logand (hppa-psw cpu) +psw-sm-mask+)))
    (declare (type u64 old))
    (hppa-gr-set tgt old)
    (setf (hppa-psw cpu) (logandc2 (hppa-psw cpu) (logand (wrap 64 i) +psw-sm-mask+)))))

(defhppa sync (:doc "Synchronise Caches / Memory Ordering Barrier")
  nil)

(defhppa ldsid (:doc "Load Space Identifier")
  (let ((sidx (if (/= sp 0)
                  sp
                  (+ 4 (ldb (byte 2 30) (hppa-gr-get b))))))
    (declare (type u8 sidx))
    (hppa-gr-set tgt (aref (hppa-sr cpu) (logand sidx 7)))))

(defun hppa-restore-shadow (cpu)
  "copy the 7 shadow registers back to GR1, 8, 9, 16, 17, 24, 25"
  (declare (type hppa cpu))
  (let ((sh (hppa-shadow cpu))
        (gr (hppa-gr cpu)))
    (setf (aref gr 1)  (aref sh 0)
          (aref gr 8)  (aref sh 1)
          (aref gr 9)  (aref sh 2)
          (aref gr 16) (aref sh 3)
          (aref gr 17) (aref sh 4)
          (aref gr 24) (aref sh 5)
          (aref gr 25) (aref sh 6)))
  0)

(defun hppa-save-shadow (cpu)
  "copy GR1, 8, 9, 16, 17, 24, 25 into the 7 shadow registers"
  (declare (type hppa cpu))
  (let ((sh (hppa-shadow cpu))
        (gr (hppa-gr cpu)))
    (setf (aref sh 0) (aref gr 1)
          (aref sh 1) (aref gr 8)
          (aref sh 2) (aref gr 9)
          (aref sh 3) (aref gr 16)
          (aref sh 4) (aref gr 17)
          (aref sh 5) (aref gr 24)
          (aref sh 6) (aref gr 25)))
  0)

(defhppa rfi (:doc "Return from Interruption")
  (setf (hppa-psw cpu) (aref (hppa-cr cpu) +cr-ipsw+)
        (hppa-iaoq-f cpu) (aref (hppa-cr cpu) +cr-iiaoq+)
        (hppa-iaoq-b cpu) (wrap 64 (+ (aref (hppa-cr cpu) +cr-iiaoq+) 4))
        (hppa-iasq-f cpu) (aref (hppa-cr cpu) +cr-iiasq+)
        (hppa-iasq-b cpu) (aref (hppa-cr cpu) +cr-iiasq+)
        (hppa-branch-taken cpu) 2))

(defhppa rfi_r (:doc "Return from Interruption and Restore Shadow Registers")
  (hppa-restore-shadow cpu)
  (setf (hppa-psw cpu) (aref (hppa-cr cpu) +cr-ipsw+)
        (hppa-iaoq-f cpu) (aref (hppa-cr cpu) +cr-iiaoq+)
        (hppa-iaoq-b cpu) (wrap 64 (+ (aref (hppa-cr cpu) +cr-iiaoq+) 4))
        (hppa-iasq-f cpu) (aref (hppa-cr cpu) +cr-iiasq+)
        (hppa-iasq-b cpu) (aref (hppa-cr cpu) +cr-iiasq+)
        (hppa-branch-taken cpu) 2))

;;; ---- Cache, TLB and MMU management (architectural no-ops / identity translation at CPU level) ----

(defhppa nop (:doc "Cache Flush Displacement (NOP on coherent flat memory)")
  nil)

(defhppa nop_addrx (:doc "Cache Flush/Purge Indexed (updates base if m=1)")
  (when (/= m 0)
    (hppa-gr-set b (hppa-addr-mask (+ (hppa-gr-get b) (hppa-gr-get x))))))

(defhppa fic (:doc "Flush Instruction Cache (updates base if m=1)")
  (when (/= m 0)
    (hppa-gr-set b (hppa-addr-mask (+ (hppa-gr-get b) (hppa-gr-get x))))))

(defhppa probe (:doc "Probe Access Rights (returns 1 on flat memory)")
  (hppa-gr-set tgt 1))

(defhppa ixtlbx (:doc "PA-RISC 1.x Insert TLB Entry")
  nil)

(defhppa ixtlbxf (:doc "PCX-L / PCX-L2 Fast Insert TLB Entry")
  (feature-case (:pa20 (raise :illegal)) (t nil)))

(defhppa ixtlbt (:pa20-only t) (:doc "PA-RISC 2.0 Insert TLB Entry (IDTLBT/IITLBT)")
  nil)

(defhppa pxtlb (:doc "Purge TLB (updates base if m=1)")
  (when (/= m 0)
    (hppa-gr-set b (hppa-addr-mask (+ (hppa-gr-get b) (hppa-gr-get x))))))

(defhppa pxtlb_l (:pa20-only t) (:doc "Purge TLB Local (PA-RISC 2.0, updates base if m=1)")
  (when (/= m 0)
    (hppa-gr-set b (hppa-addr-mask (+ (hppa-gr-get b) (hppa-gr-get x))))))

(defhppa pxtlbe (:doc "Purge TLB Entry (updates base if m=1)")
  (when (/= m 0)
    (hppa-gr-set b (hppa-addr-mask (+ (hppa-gr-get b) (hppa-gr-get x))))))

(defhppa lpa (:doc "Load Physical Address (identity-mapped on flat CPU state)")
  (let* ((base (hppa-gr-get b))
         (pa (hppa-addr-mask (+ base (hppa-gr-get x)))))
    (declare (type u64 base pa))
    (when (/= m 0) (hppa-gr-set b pa))
    (hppa-gr-set tgt pa)))

(defhppa lci (:doc "Load Coherence Index (0 for coherent flat memory)")
  (hppa-gr-set tgt 0))

;;; ---- Firmware and diagnostic instructions ----

(defhppa halt (:doc "Firmware Halt")
  (setf (hppa-stop cpu) 1))

(defhppa reset (:doc "Firmware Reset")
  (setf (hppa-stop cpu) 2))

(defhppa getshadowregs (:doc "Firmware Restore Shadow Registers")
  (hppa-restore-shadow cpu))

(defhppa diag_btlb (:doc "Diagnostic Block TLB")
  nil)

(defhppa diag_cout (:doc "Diagnostic Console Output")
  nil)

(defhppa diag_getshadowregs_pa1 (:doc "PA-1.x Diagnostic Restore Shadow Registers")
  (hppa-restore-shadow cpu))

(defhppa diag_putshadowregs_pa1 (:doc "PA-1.x Diagnostic Save Shadow Registers")
  (hppa-save-shadow cpu))

(defhppa diag_mfdiag (:doc "Diagnostic Move from Diagnostic Register")
  (hppa-gr-set rt 0))

(defhppa diag_mtdiag (:doc "Diagnostic Move to Diagnostic Register")
  nil)

(defhppa diag_unimp (:doc "Unimplemented Diagnostic Instruction")
  nil)
