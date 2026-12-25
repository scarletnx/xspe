;;;; kgsl.lisp - Qualcomm SM8975 Adreno 850 KGSL (RBBM/CP) and GMU register windows.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware register windows for the Adreno 850 GPU (chip_id #x44051431) on SM8975 ("hawi",
;;;; [MOTMSM-SM8975], GPL-2.0-only, facts only; exact a8xx gen 2 RBBM/GMU register offsets
;;;; cross-checked with Mesa freedreno a6xx/a8xx register layout [MESAFD] *(unverified)*):
;;;;   - KGSL 3D0 window (base 0x03D00000, size 256 KiB):
;;;;     RBBM_SW_RESET_CMD (+00000h), RBBM_CHIP_ID (+00004h -> #x44051431),
;;;;     RBBM_INT_0_MASK (+00018h), RBBM_INT_0_STATUS (+0001Ch), RBBM_INT_CLEAR_CMD (+00020h),
;;;;     RBBM_STATUS (+00210h -> 0 idle), CP_RB_BASE (+00800h), CP_RB_BASE_HI (+00804h),
;;;;     CP_RB_CNTL (+00808h), CP_RB_RPTR (+00810h), CP_RB_WPTR (+00814h).
;;;;   - GMU CX/AO window (base 0x03D6A000, size 64 KiB *(unverified)*):
;;;;     GMU_HOST2GMU_INTR_SET (+00000h), GMU_GMU2HOST_INTR_INFO (+00004h),
;;;;     GMU_GMU2HOST_INTR_CLR (+00008h), GMU_GMU2HOST_INTR_MASK (+0000Ch),
;;;;     GMU_CM3_FW_INIT_RESULT (+0001Ch -> #xBABEFACE ready),
;;;;     GMU_HFI_CTRL_STATUS (+00024h), GMU_POWER_COUNTER_ENABLE (+00040h).

(in-package :dev.soc.qcom)

(defconstant +qcom-a850-chip-id+ #x44051431)

(defstruct (qcom-kgsl (:include dev) (:conc-name qkgsl-))
  (chip-id +qcom-a850-chip-id+ :type u32)
  (rbbm-int-mask 0 :type u32)
  (rbbm-int-st 0 :type u32)
  (cp-rb-base 0 :type u64)
  (cp-rb-cntl 0 :type u32)
  (cp-rb-rptr 0 :type u32)
  (cp-rb-wptr 0 :type u32)
  ;; GMU state
  (gmu-h2g 0 :type u32)
  (gmu-g2h-info 0 :type u32)
  (gmu-g2h-mask 0 :type u32)
  (gmu-fw-init #xBABEFACE :type u32)         ; GMU firmware initialised
  (gmu-hfi-status 0 :type u32)
  (gmu-pwr-en 0 :type u32))

(defun qkgsl-update-irq (k)
  (declare (type qcom-kgsl k))
  (let ((gpu-irq (if (/= (logand (qkgsl-rbbm-int-st k) (qkgsl-rbbm-int-mask k)) 0) 1 0))
        (gmu-irq (if (/= (logand (qkgsl-gmu-g2h-info k) (wrap 32 (lognot (qkgsl-gmu-g2h-mask k)))) 0) 2 0)))
    (declare (type u32 gpu-irq gmu-irq))
    (setf (dev-irq k) (logior gpu-irq gmu-irq)))
  nil)

(defun qkgsl-reset (k)
  (declare (type qcom-kgsl k))
  (dev-reset k)
  (setf (qkgsl-chip-id k) +qcom-a850-chip-id+
        (qkgsl-rbbm-int-mask k) 0
        (qkgsl-rbbm-int-st k) 0
        (qkgsl-cp-rb-base k) 0
        (qkgsl-cp-rb-cntl k) 0
        (qkgsl-cp-rb-rptr k) 0
        (qkgsl-cp-rb-wptr k) 0
        (qkgsl-gmu-h2g k) 0
        (qkgsl-gmu-g2h-info k) 0
        (qkgsl-gmu-g2h-mask k) 0
        (qkgsl-gmu-fw-init k) #xBABEFACE
        (qkgsl-gmu-hfi-status k) 0
        (qkgsl-gmu-pwr-en k) 0)
  nil)

(defun qkgsl-raise-irq (k bits)
  (declare (type qcom-kgsl k) (type u32 bits))
  (setf (qkgsl-rbbm-int-st k) (logior (qkgsl-rbbm-int-st k) bits))
  (qkgsl-update-irq k)
  nil)

;;; ---- KGSL 3D0 Register Window (256 KiB) ------------------------------------------------------

(defdevice qkgsl-3d :size #x40000 :width 32 :lanes t :state (qcom-kgsl k :declared t)
  :rest (if (< off #x4000) (dev-read k off) 0)
  :rest-write ((when (< off #x4000) (dev-store k off v mask))))

(defdevreg qkgsl-3d sw-reset #x00000 :keep 0 :read 0
  :write ((when (/= written 0)
            (setf (qkgsl-cp-rb-rptr k) 0 (qkgsl-cp-rb-wptr k) 0))))
(defdevreg qkgsl-3d chip-id  #x00004 :access :ro :read (qkgsl-chip-id k))
(defdevreg qkgsl-3d int-mask #x00018 :place (qkgsl-rbbm-int-mask k) :write ((qkgsl-update-irq k)))
(defdevreg qkgsl-3d int-st   #x0001C :access :ro :read (qkgsl-rbbm-int-st k))
(defdevreg qkgsl-3d int-clr  #x00020 :keep 0 :read 0
  :write ((setf (qkgsl-rbbm-int-st k) (logand (qkgsl-rbbm-int-st k) (wrap 32 (lognot written))))
          (qkgsl-update-irq k)))
(defdevreg qkgsl-3d status   #x00210 :access :ro :read 0) ; 0 = GPU idle
(defdevreg qkgsl-3d rb-base-lo #x00800 :keep 0 :read (ldb (byte 32 0) (qkgsl-cp-rb-base k))
  :write ((let ((lo (dev-merge (ldb (byte 32 0) (qkgsl-cp-rb-base k)) v mask)))
            (declare (type u32 lo))
            (setf (qkgsl-cp-rb-base k) (logior (logand (qkgsl-cp-rb-base k) #xFFFFFFFF00000000) lo)))))
(defdevreg qkgsl-3d rb-base-hi #x00804 :keep 0 :read (ldb (byte 32 32) (qkgsl-cp-rb-base k))
  :write ((let ((hi (dev-merge (ldb (byte 32 32) (qkgsl-cp-rb-base k)) v mask)))
            (declare (type u32 hi))
            (setf (qkgsl-cp-rb-base k) (logior (ash hi 32) (ldb (byte 32 0) (qkgsl-cp-rb-base k)))))))
(defdevreg qkgsl-3d rb-cntl #x00808 :place (qkgsl-cp-rb-cntl k))
(defdevreg qkgsl-3d rb-rptr #x00810 :access :ro :read (qkgsl-cp-rb-rptr k))
(defdevreg qkgsl-3d rb-wptr #x00814 :place (qkgsl-cp-rb-wptr k)
  :write (;; Synchronous ring drain: RPTR catches WPTR and signals CP_SW_INT (bit 1)
          (setf (qkgsl-cp-rb-rptr k) (qkgsl-cp-rb-wptr k))
          (qkgsl-raise-irq k 2)))

(define-device-access qkgsl-3d :read qkgsl-read :write qkgsl-write :reset qkgsl-3d-reg-reset)

;;; ---- GMU CX/AO Register Window (64 KiB) ------------------------------------------------------

(defdevice qgmu :size #x10000 :width 32 :lanes t :state (qcom-kgsl k :declared t)
  :rest 0)

(defdevreg qgmu h2g-intr #x0000 :place (qkgsl-gmu-h2g k)
  :write ((when (/= written 0)
            ;; Echo HFI message completion onto GMU2HOST bit 0
            (setf (qkgsl-gmu-g2h-info k) (logior (qkgsl-gmu-g2h-info k) 1))
            (qkgsl-update-irq k))))
(defdevreg qgmu g2h-info #x0004 :access :ro :read (qkgsl-gmu-g2h-info k))
(defdevreg qgmu g2h-clr  #x0008 :keep 0 :read 0
  :write ((setf (qkgsl-gmu-g2h-info k) (logand (qkgsl-gmu-g2h-info k) (wrap 32 (lognot written))))
          (qkgsl-update-irq k)))
(defdevreg qgmu g2h-mask #x000C :place (qkgsl-gmu-g2h-mask k) :write ((qkgsl-update-irq k)))
(defdevreg qgmu fw-init  #x001C :access :ro :read (qkgsl-gmu-fw-init k))
(defdevreg qgmu hfi-st   #x0024 :place (qkgsl-gmu-hfi-status k))
(defdevreg qgmu pwr-en   #x0040 :place (qkgsl-gmu-pwr-en k))

(define-device-access qgmu :read qgmu-read :write qgmu-write :reset qgmu-reg-reset)
