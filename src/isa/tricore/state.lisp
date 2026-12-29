;;;; state.lisp - Infineon TriCore architected state, flags, immediates, CSFR and CSA helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Architected state:
;;;;   d[0..15]    16 x 32-bit general-purpose data registers (E0..E14 are even/odd 64-bit pairs)
;;;;   a[0..15]    16 x 32-bit general-purpose address registers (A10=SP, A11=RA, A15=implicit base)
;;;;   psw         32-bit Program Status Word [TC162ARCH] Vol. 1, 3.3 "PSW": C(31), V(30), SV(29), AV(28),
;;;;               SAV(27) and, for the FPU, FS FI FV FZ FU in the same five bits, FX(26), RM(25..24);
;;;;               PRS[2](15, TC1.6.2), S(14), PRS[1:0](13..12), IO(11..10), IS(9), GW(8), CDE(7), CDC(6..0)
;;;;   pcxi/fcx/lcx Context Save Area (CSA) link registers
;;;;   csfr        Core Special Function Registers (word-indexed by offset >> 2, 16384 slots)
;;;;   pc, npc     32-bit program counter and next PC

(in-package :isa.tricore)

(defstruct (tricore (:conc-name tricore-))
  (d (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (a (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (psw #x00000B80 :type (unsigned-byte 32)) ; the reset value: IO=2 (Supervisor), IS=1, GW=1, CDE=1
  (pcxi 0 :type (unsigned-byte 32))
  (fcx 0 :type (unsigned-byte 32))
  (lcx 0 :type (unsigned-byte 32))
  (syscon 0 :type (unsigned-byte 32))
  (btv 0 :type (unsigned-byte 32))
  (biv 0 :type (unsigned-byte 32))
  (icr 0 :type (unsigned-byte 32))
  (isp 0 :type (unsigned-byte 32))
  (cpu-id 0 :type (unsigned-byte 32))
  (core-id 0 :type (unsigned-byte 32))
  ;; TC1.6.1+ MPU: data range pairs (DPR0_L, DPR0_U, ...) and code pairs (CPR0_L, ...);
  ;; TC1.6.1 has 16 and 8 of them here, TC1.6.2 18 and 10
  (dprs (make-array 36 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (36)))
  (cprs (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (20)))
  ;; Range enables per protection set PSW.PRS: DPRE_0..7, DPWE_0..7, CPXE_0..7 (4..7: TC1.6.2)
  (dpre (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (dpwe (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (cpxe (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (csfr (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16384)))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8))
  (tin 0 :type (unsigned-byte 8))
  (stop 0 :type (unsigned-byte 8))
  (refused 0 :type (unsigned-byte 8))
  (sys-mode 0 :type (unsigned-byte 8))
  ;; the model's place in *TC-REV-ORDER* (TC-START, TC-RESET): what PCXI, ICR, the CSFRs and the MPU are
  (rev 4 :type (unsigned-byte 8))
  ;; 1: a context save used the CSA that LCX points to; the FCD trap follows the operation
  (fcd 0 :type (unsigned-byte 8))
  ;; 1: WAIT suspended execution until an interrupt or an asynchronous event
  (waiting 0 :type (unsigned-byte 8))
  ;; what the system says of the initialisation state: bit 0 ENDINIT protection is on, bit 1 SAFETY_ENDINIT's
  (endinit 0 :type (unsigned-byte 8)))

;;; TriCore trap classes (architectural class = exc - 1 for 1..8) plus control codes
(defconstant +exc-none+ 0)
(defconstant +exc-mmu+ 1)       ; Trap Class 0: MMU
(defconstant +exc-prot+ 2)      ; Trap Class 1: Internal Protection
(defconstant +exc-inst+ 3)      ; Trap Class 2: Instruction Errors
(defconstant +exc-ctx+ 4)       ; Trap Class 3: Context Management
(defconstant +exc-bus+ 5)       ; Trap Class 4: System Bus & Peripheral Errors
(defconstant +exc-assert+ 6)    ; Trap Class 5: Assertion Traps
(defconstant +exc-syscall+ 7)   ; Trap Class 6: System Call
(defconstant +exc-nmi+ 8)       ; Trap Class 7: Non-Maskable Interrupt
(defconstant +exc-debug+ 9)     ; OCDS Debug event
(defconstant +exc-refused+ 16)
(defconstant +refused-undescribed+ 1)

;;; Trap Identification Numbers (TIN) [TC162ARCH] Vol. 1, Table 8 "Supported Traps"
(defconstant +tin-priv+ 1)      ; Class 1: Privileged Instruction
(defconstant +tin-mpr+ 2)       ; Class 1: Memory Protection Read
(defconstant +tin-mpw+ 3)       ; Class 1: Memory Protection Write
(defconstant +tin-mpx+ 4)       ; Class 1: Memory Protection Execution
(defconstant +tin-mpp+ 5)       ; Class 1: Memory Protection Peripheral Access
(defconstant +tin-mpn+ 6)       ; Class 1: Memory Protection Null Address
(defconstant +tin-grwp+ 7)      ; Class 1: Global Register Write Protection
(defconstant +tin-iopc+ 1)      ; Class 2: Illegal Opcode
(defconstant +tin-uopc+ 2)      ; Class 2: Unimplemented Opcode
(defconstant +tin-opd+ 3)       ; Class 2: Invalid Operand (an odd register pair)
(defconstant +tin-aln+ 4)       ; Class 2: Data Address Alignment
(defconstant +tin-mem+ 5)       ; Class 2: Invalid Memory Address
(defconstant +tin-fcd+ 1)       ; Class 3: Free Context List Depletion
(defconstant +tin-cdo+ 2)       ; Class 3: Call Depth Overflow
(defconstant +tin-cdu+ 3)       ; Class 3: Call Depth Underflow
(defconstant +tin-fcu+ 4)       ; Class 3: Free Context List Underflow
(defconstant +tin-csu+ 5)       ; Class 3: Call Stack Underflow
(defconstant +tin-ctyp+ 6)      ; Class 3: Context Type
(defconstant +tin-nest+ 7)      ; Class 3: Nesting Error
(defconstant +tin-pse+ 1)       ; Class 4: Program Fetch Synchronous Error
(defconstant +tin-dse+ 2)       ; Class 4: Data Access Synchronous Error
(defconstant +tin-dae+ 3)       ; Class 4: Data Access Asynchronous Error
(defconstant +tin-cae+ 4)       ; Class 4: Coprocessor Trap Asynchronous Error
(defconstant +tin-ovf+ 1)       ; Class 5: Arithmetic Overflow (TRAPV)
(defconstant +tin-sovf+ 2)      ; Class 5: Sticky Arithmetic Overflow (TRAPSV)

;;; Architectural CSFR bit masks [TC162ARCH] Vol. 1, chapters 3 to 5
(defconstant +syscon-fcdsf+ #x00000001)
(defconstant +syscon-proten+ #x00000002)
(defconstant +syscon-tproten+ #x00000004)
(defconstant +syscon-u1-ied+ #x00010000)
(defconstant +icr-ccpn-mask+ #x000000FF)
(defconstant +icr-ie-bit+ #x00008000)       ; ICR.IE of TC1.6.1 and later (bit 15)
(defconstant +icr-ie-bit-13+ #x00000100)    ; ICR.IE before (bit 8) [QEMU-TRICORE]
(defconstant +icr-pipn-shift+ 16)           ; ICR.PIPN[23:16]
(defconstant +pcxi-pcx-mask+ #x000FFFFF)    ; PCXS[19:16] | PCXO[15:0]
(defconstant +pcxi-ul-bit+ #x00100000)      ; PCXI.UL of TC1.6.1 and later (bit 20)
(defconstant +pcxi-pie-bit+ #x00200000)     ; PCXI.PIE (bit 21)
(defconstant +pcxi-pcpn-shift+ 22)          ; PCXI.PCPN[29:22]
(defconstant +pcxi-ul-bit-13+ #x00400000)   ; before: PCXI.UL is bit 22 [QEMU-TRICORE]
(defconstant +pcxi-pie-bit-13+ #x00800000)  ; PCXI.PIE bit 23
(defconstant +pcxi-pcpn-shift-13+ 24)       ; PCXI.PCPN[31:24]
(defconstant +rev-131+ 1)                   ; TRICORE-REV of the models, *TC-REV-ORDER*'s places
(defconstant +rev-161+ 3)
(defconstant +rev-162+ 4)

(defregs tricore
  (d :count 16 :width 32 :role :gpr :slot tricore-d)
  (a :count 16 :width 32 :slot tricore-a)
  (psw :width 32 :role :flags :codes (sav av sv v c) :slot tricore-psw
       :fields ((cdc 0 7) (cde 7) (gw 8) (is 9) (io 10 2) (prs 12 2) (s 14) (prs2 15) (rm 24 2) (fx 26)
                (sav 27) (av 28) (sv 29) (v 30) (c 31))))

(defcontrol tricore :pc (tricore-pc cpu) :npc (tricore-npc cpu) :addr-width 32 :insn-bytes :variable :rel-base :pc)
(defmem tricore :order :le :addr-width 32)

(defexceptions tricore :place (tricore-exc cpu)
  :exit (return-from tc-sem 0)
  :kinds ((:page-fault +exc-mmu+)
          (:protection +exc-prot+)
          (:illegal +exc-inst+)
          (:context +exc-ctx+)
          (:bus-error +exc-bus+)
          (:overflow +exc-assert+)
          (:syscall +exc-syscall+)
          (:nmi +exc-nmi+)
          (:debug +exc-debug+)
          (:not-described +exc-refused+)))

(defmacro refuse (what)
  `(progn (setf (tricore-refused cpu) ,what) (raise :not-described)))

(defmacro tc-trap (kind tin)
  "Raise the trap of class KIND (a DEFEXCEPTIONS kind) with TIN."
  `(progn (setf (tricore-tin cpu) ,tin) (raise ,kind)))

(defmacro tc-load (n a) `(with-isa (tricore) (mem ,n ,a)))
(defmacro tc-store (n a v) `(with-isa (tricore) (set-mem ,n ,a ,v)))

;;; ---- Register accessors (32-bit D/A and 64-bit E pairs) --------------------

(defmacro gd (r) `(reg d ,r))
(defmacro gds (r) `(sext 32 (reg d ,r)))
(defmacro set-d (r v) `(set-reg d ,r (wrap 32 ,v)))

(defmacro ga (r) `(reg a ,r))

(defmacro tc-grwp (r)
  "GRWP trap when R is a global address register (A0, A1, A8, A9) and PSW.GW is 0 [TC162ARCH] Vol. 1, 6.3.2."
  (if (integerp r)
      (when (= (logand r 6) 0)
        `(when (= (bit-at (tricore-psw cpu) 8) 0) (tc-trap :protection +tin-grwp+)))
      `(when (and (= (logand ,r 6) 0) (= (bit-at (tricore-psw cpu) 8) 0))
         (tc-trap :protection +tin-grwp+))))
(defmacro set-a (r v)
  (let ((vv (gensym "V")))
    `(let ((,vv (wrap 32 ,v)))
       (declare (type (unsigned-byte 32) ,vv))
       (tc-grwp ,r)
       (set-reg a ,r ,vv))))

(defmacro tc-pair (r)
  "OPD trap when R, the even register of a pair, is odd ([TC162ARCH] Vol. 1, 6.3.3 lets an implementation
   raise it; QEMU's CHECK_REG_PAIR does)."
  `(when (= (logand ,r 1) 1) (tc-trap :illegal +tin-opd+)))

;; 64-bit extended data register E[r] = (D[r+1] << 32) | D[r] (r even, else OPD)
(defmacro ge (r)
  (let ((rv (gensym "R")))
    `(progn
       (tc-pair ,r)
       (let ((,rv (logand ,r 14)))
         (logior (ash (reg d (logior ,rv 1)) 32) (reg d ,rv))))))
(defmacro set-e (r v)
  (let ((rv (gensym "R")) (vv (gensym "V")))
    `(let ((,vv (wrap 64 ,v)))
       (declare (type (unsigned-byte 64) ,vv))
       (tc-pair ,r)
       (let ((,rv (logand ,r 14)))
         (set-reg d ,rv (wrap 32 ,vv))
         (set-reg d (logior ,rv 1) (bit-field ,vv 32 32))))))

;;; ---- Split-immediate reconstruction helpers --------------------------------

;; ABS / ABSB 18-bit address: seg = off18[17:14] = off183, low 14 = off182:off181:off180
(defmacro tc-abs18 ()
  `(logior (ash off183 28) (ash off182 10) (ash off181 6) off180))

;; BO signed 10-bit offset: off101[3:0] << 6 | off100[5:0]
(defmacro tc-off10 ()
  `(sext 10 (logior (ash off101 6) off100)))

;; BOL signed 16-bit offset: off162[5:0] << 10 | off161[3:0] << 6 | off160[5:0]
(defmacro tc-off16 ()
  `(sext 16 (logior (ash off162 10) (ash off161 6) off160)))

;; B signed 24-bit halfword displacement: disp241[7:0] << 16 | disp240[15:0]
(defmacro tc-disp24 ()
  `(sext 24 (logior (ash disp241 16) disp240)))

;; B absolute 24-bit target (JA/JLA/CALLA/FCALLA): seg in bits 23..20 -> 31..28, low 20 << 1
(defmacro tc-abs24 ()
  `(let ((d (logior (ash disp241 16) disp240)))
     (logior (ash (bit-field d 20 4) 28) (ash (bit-field d 0 20) 1))))

;; BRN 5-bit bit position: (n1 << 4) | n0
(defmacro tc-brn-n () `(logior (ash n1 4) n0))

;;; ---- PSW arithmetic flag helpers -------------------------------------------

(defun tc-update-v-av (cpu v-bit av-bit)
  "Update PSW V, SV (sticky), AV, SAV (sticky)."
  (declare (type tricore cpu) (type (unsigned-byte 1) v-bit av-bit))
  (let* ((p (tricore-psw cpu))
         (sv (logior (bit-at p 29) v-bit))
         (sav (logior (bit-at p 27) av-bit)))
    (setf (tricore-psw cpu)
          (logior (logand p #x87FFFFFF)
                  (ash v-bit 30) (ash sv 29) (ash av-bit 28) (ash sav 27))))
  0)

(defun tc-update-c-v-av (cpu c-bit v-bit av-bit)
  "Update PSW C, V, SV, AV, SAV."
  (declare (type tricore cpu) (type (unsigned-byte 1) c-bit v-bit av-bit))
  (let* ((p (tricore-psw cpu))
         (sv (logior (bit-at p 29) v-bit))
         (sav (logior (bit-at p 27) av-bit)))
    (setf (tricore-psw cpu)
          (logior (logand p #x07FFFFFF)
                  (ash c-bit 31) (ash v-bit 30) (ash sv 29) (ash av-bit 28) (ash sav 27))))
  0)

(defun tc-av-of (res)
  "TriCore Advance Overflow bit: bit 31 XOR bit 30 of RES."
  (declare (type (unsigned-byte 32) res))
  (logxor (bit-at res 31) (bit-at res 30)))

(defun tc-sat32s (val)
  (declare (type (signed-byte 64) val))
  (cond ((> val 2147483647) 2147483647)
        ((< val -2147483648) #x80000000)
        (t (wrap 32 val))))

(defun tc-sat32u (val)
  (declare (type (signed-byte 64) val))
  (cond ((> val #xFFFFFFFF) #xFFFFFFFF)
        ((< val 0) 0)
        (t (wrap 32 val))))

;; Shared DEFSEMANTICS wrapper in the 32-bit ISA of one of the loaded models
(defmacro def-tc-semantics (name params &body body)
  `(defsemantics ,(tc-model-isa (first *tc-models*) 32) ,name ,params ,@body))
