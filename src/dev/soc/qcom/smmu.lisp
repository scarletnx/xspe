;;;; smmu.lisp - Qualcomm SM8975 ARM SMMU-500 (APPS-SMMU and Adreno GPU-SMMU).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Models the ARM SMMUv2 / MMU-500 programming interface used by Qualcomm Snapdragon
;;;; APPS-SMMU and Adreno GPU-SMMU (SM8975 "hawi" [MOTMSM-SM8975]; GPU SMMU window at
;;;; 0x03DA0000, APPS-SMMU base *(unverified)*):
;;;;   Global Register Space 0 (GR0, +00000h..+00FFFh):
;;;;     +0000h sCR0       configuration (CLIENTPD, GFIE, GCFGFIE, USFCFG)
;;;;     +0010h sACR       auxiliary control
;;;;     +0020h IDR0..IDR7 capabilities (64 SMRs, 16 context banks, 48-bit IAS/OAS, AArch64 PT)
;;;;     +0040h sGFAR      global fault address
;;;;     +0048h sGFSR      global fault status (W1C)
;;;;     +0800h SMR[0..63] stream match registers
;;;;     +0C00h S2CR[0..63] stream-to-context registers
;;;;   Global Register Space 1 (GR1, +01000h..+01FFFh):
;;;;     +0000h CBAR[0..15] context bank attribute registers
;;;;     +0400h CBA2R[0..15] AArch64 context bank attribute registers
;;;;   Context Banks (CB[0..15] at +08000h, stride #x1000 — 4 KiB page stride *(unverified)*):
;;;;     +0000h SCTLR, +0020h TTBR0_LO/HI, +0028h TTBR1_LO/HI, +0030h TCR, +0058h FSR, +0060h FAR_LO/HI.

(in-package :dev.soc.qcom)

(defconstant +qcom-smmu-smrs+ 64)
(defconstant +qcom-smmu-cbs+  16)

(defstruct (qcom-smmu (:include dev) (:conc-name qsmmu-))
  (scr0 #x00000001 :type u32)                ; CLIENTPD=1 at reset (bypass)
  (sacr 0 :type u32)
  (sgfar-lo 0 :type u32)
  (sgfar-hi 0 :type u32)
  (sgfsr 0 :type u32)
  (smr (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (s2cr (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (cbar (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (cba2r (make-array 16 :element-type 'u32 :initial-element 1) :type (simple-array u32 (16)))
  ;; Per-context-bank registers (16 banks)
  (cb-sctlr-arr (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (cb-ttbr0-arr (make-array 16 :element-type 'u64 :initial-element 0) :type (simple-array u64 (16)))
  (cb-ttbr1 (make-array 16 :element-type 'u64 :initial-element 0) :type (simple-array u64 (16)))
  (cb-tcr (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (cb-fsr (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (cb-far (make-array 16 :element-type 'u64 :initial-element 0) :type (simple-array u64 (16))))

(defun qsmmu-reset (m)
  (declare (type qcom-smmu m))
  (dev-reset m)
  (setf (qsmmu-scr0 m) #x00000001
        (qsmmu-sacr m) 0
        (qsmmu-sgfar-lo m) 0
        (qsmmu-sgfar-hi m) 0
        (qsmmu-sgfsr m) 0)
  (dotimes (i +qcom-smmu-smrs+)
    (setf (aref (qsmmu-smr m) i) 0
          (aref (qsmmu-s2cr m) i) 0))
  (dotimes (i +qcom-smmu-cbs+)
    (setf (aref (qsmmu-cbar m) i) 0
          (aref (qsmmu-cba2r m) i) 1
          (aref (qsmmu-cb-sctlr-arr m) i) 0
          (aref (qsmmu-cb-ttbr0-arr m) i) 0
          (aref (qsmmu-cb-ttbr1 m) i) 0
          (aref (qsmmu-cb-tcr m) i) 0
          (aref (qsmmu-cb-fsr m) i) 0
          (aref (qsmmu-cb-far m) i) 0))
  nil)

(defun qsmmu-cb-sctlr (m cb)
  (declare (type qcom-smmu m) (type u32 cb))
  (if (< cb +qcom-smmu-cbs+) (aref (qsmmu-cb-sctlr-arr m) cb) 0))

(defun qsmmu-cb-ttbr0 (m cb)
  (declare (type qcom-smmu m) (type u32 cb))
  (if (< cb +qcom-smmu-cbs+) (aref (qsmmu-cb-ttbr0-arr m) cb) 0))

;;; ---- Global Register Spaces GR0 (+0000h) and GR1 (+1000h) ------------------------------------

(defdevice qsmmu-gr :size #x2000 :width 32 :lanes t :state (qcom-smmu m :declared t)
  :rest 0)

(defdevreg qsmmu-gr scr0 #x0000 :place (qsmmu-scr0 m) :reset #x00000001)
(defdevreg qsmmu-gr sacr #x0010 :place (qsmmu-sacr m))
;; IDR0..IDR7 *(unverified)*: S1TS=1, S2TS=1, NTS=1, SMS=1, NUMSMRG=64, 4 KiB pages, 16 CBs, 48-bit IAS/OAS
(defdevreg qsmmu-gr idr0 #x0020 :access :ro :read #xF8000040)
(defdevreg qsmmu-gr idr1 #x0024 :access :ro :read #x00000010) ; 16 context banks, 4 KiB page size
(defdevreg qsmmu-gr idr2 #x0028 :access :ro :read #x00005055) ; PTFSv8_4K/64K, IAS=48, OAS=48, UBS=48
(defdevreg qsmmu-gr idr7 #x003C :access :ro :read #x00000021) ; SMMUv2.1
(defdevreg qsmmu-gr sgfar-lo #x0040 :access :ro :read (qsmmu-sgfar-lo m))
(defdevreg qsmmu-gr sgfar-hi #x0044 :access :ro :read (qsmmu-sgfar-hi m))
(defdevreg qsmmu-gr sgfsr #x0048 :keep 0 :read (qsmmu-sgfsr m)
  :write ((setf (qsmmu-sgfsr m) (logand (qsmmu-sgfsr m) (wrap 32 (lognot written))))))
(defdevreg qsmmu-gr smr  (#x0800 :count 64 :stride 4) :place (aref (qsmmu-smr m) i))
(defdevreg qsmmu-gr s2cr (#x0C00 :count 64 :stride 4) :place (aref (qsmmu-s2cr m) i))
(defdevreg qsmmu-gr cbar  (#x1000 :count 16 :stride 4) :place (aref (qsmmu-cbar m) i))
(defdevreg qsmmu-gr cba2r (#x1400 :count 16 :stride 4) :place (aref (qsmmu-cba2r m) i))

(define-device-access qsmmu-gr :read qsmmu-gr-read :write qsmmu-gr-write :reset qsmmu-gr-reg-reset)

;;; ---- Context Bank 4 KiB Window ---------------------------------------------------------------

(defdevice qsmmu-cb :size #x1000 :width 32 :lanes t :with ((cb u32)) :state (qcom-smmu m :declared t)
  :rest 0)

(defdevreg qsmmu-cb sctlr #x0000 :place (aref (qsmmu-cb-sctlr-arr m) (logand cb 15)))
(defdevreg qsmmu-cb ttbr0-lo #x0020 :keep 0 :read (ldb (byte 32 0) (aref (qsmmu-cb-ttbr0-arr m) (logand cb 15)))
  :write ((let* ((k (logand cb 15))
                 (cur (aref (qsmmu-cb-ttbr0-arr m) k))
                 (lo (dev-merge (ldb (byte 32 0) cur) v mask)))
            (declare (type u32 k lo) (type u64 cur))
            (setf (aref (qsmmu-cb-ttbr0-arr m) k) (logior (logand cur #xFFFFFFFF00000000) lo)))))
(defdevreg qsmmu-cb ttbr0-hi #x0024 :keep 0 :read (ldb (byte 32 32) (aref (qsmmu-cb-ttbr0-arr m) (logand cb 15)))
  :write ((let* ((k (logand cb 15))
                 (cur (aref (qsmmu-cb-ttbr0-arr m) k))
                 (hi (dev-merge (ldb (byte 32 32) cur) v mask)))
            (declare (type u32 k hi) (type u64 cur))
            (setf (aref (qsmmu-cb-ttbr0-arr m) k) (logior (ash hi 32) (ldb (byte 32 0) cur))))))
(defdevreg qsmmu-cb ttbr1-lo #x0028 :keep 0 :read (ldb (byte 32 0) (aref (qsmmu-cb-ttbr1 m) (logand cb 15)))
  :write ((let* ((k (logand cb 15))
                 (cur (aref (qsmmu-cb-ttbr1 m) k))
                 (lo (dev-merge (ldb (byte 32 0) cur) v mask)))
            (declare (type u32 k lo) (type u64 cur))
            (setf (aref (qsmmu-cb-ttbr1 m) k) (logior (logand cur #xFFFFFFFF00000000) lo)))))
(defdevreg qsmmu-cb ttbr1-hi #x002C :keep 0 :read (ldb (byte 32 32) (aref (qsmmu-cb-ttbr1 m) (logand cb 15)))
  :write ((let* ((k (logand cb 15))
                 (cur (aref (qsmmu-cb-ttbr1 m) k))
                 (hi (dev-merge (ldb (byte 32 32) cur) v mask)))
            (declare (type u32 k hi) (type u64 cur))
            (setf (aref (qsmmu-cb-ttbr1 m) k) (logior (ash hi 32) (ldb (byte 32 0) cur))))))
(defdevreg qsmmu-cb tcr #x0030 :place (aref (qsmmu-cb-tcr m) (logand cb 15)))
(defdevreg qsmmu-cb fsr #x0058 :keep 0 :read (aref (qsmmu-cb-fsr m) (logand cb 15))
  :write ((let ((k (logand cb 15)))
            (declare (type u32 k))
            (setf (aref (qsmmu-cb-fsr m) k) (logand (aref (qsmmu-cb-fsr m) k) (wrap 32 (lognot written)))))))
(defdevreg qsmmu-cb far-lo #x0060 :access :ro :read (ldb (byte 32 0) (aref (qsmmu-cb-far m) (logand cb 15))))
(defdevreg qsmmu-cb far-hi #x0064 :access :ro :read (ldb (byte 32 32) (aref (qsmmu-cb-far m) (logand cb 15))))

(define-device-access qsmmu-cb :read qsmmu-cb-read :write qsmmu-cb-write :reset qsmmu-cb-reg-reset)

(defun qsmmu-read (m off)
  (declare (type qcom-smmu m) (type u32 off))
  (cond ((< off #x2000) (qsmmu-gr-read m off))
        ((and (>= off #x8000) (< off #x18000))
         (qsmmu-cb-read m (ash (- off #x8000) -12) (logand off #xFFF)))
        (t 0)))

(defun qsmmu-write (m off v mask)
  (declare (type qcom-smmu m) (type u32 off v mask))
  (cond ((< off #x2000) (qsmmu-gr-write m off v mask))
        ((and (>= off #x8000) (< off #x18000))
         (qsmmu-cb-write m (ash (- off #x8000) -12) (logand off #xFFF) v mask)))
  nil)
