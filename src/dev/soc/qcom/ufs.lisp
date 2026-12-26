;;;; ufs.lisp - Qualcomm SM8975 UFS Host Controller (UFSHCI 4.x).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; JEDEC UFSHCI standard register set ([UFSHCI], *(unverified)* vendor-specific offsets)
;;;; at SM8975 base 0x01D84000 ([MOTMSM-SM8975]):
;;;;   +000h CAP        32 transfer slots, 8 task mgmt slots, 64-bit addressing
;;;;   +008h VER        UFSHCI 4.0 (#x00000400) *(unverified)*
;;;;   +010h HCPID      Qualcomm host controller product ID
;;;;   +014h HCMID      Qualcomm host controller manufacturer ID (#x0217)
;;;;   +020h IS         Interrupt Status (W1C; bit 0 UTRCS, bit 9 UTMRCS, bit 10 UCCS)
;;;;   +024h IE         Interrupt Enable
;;;;   +030h HCS        Host Controller Status (DP=1, UTRLRDY=1, UTMRLRDY=1, UCRDY=1)
;;;;   +034h HCE        Host Controller Enable (bit 0 HCE)
;;;;   +050h UTRLBA/U   UTP Transfer Request List Base Address
;;;;   +058h UTRLDBR    UTP Transfer Request List Doorbell (synchronous completion)
;;;;   +060h UTRLRSR    UTP Transfer Request List Run-Stop
;;;;   +070h UTMRLBA/U  UTP Task Management Request List Base Address
;;;;   +078h UTMRLDBR   UTP Task Management Doorbell
;;;;   +080h UTMRLRSR   UTP Task Management Run-Stop
;;;;   +090h UICCMD     UIC Command (DME_LINKSTARTUP/GET/SET complete with arg2 = 0 OK)
;;;;   +094h..+09Ch     UICCMDARG1..UICCMDARG3
;;;; Composes DEV.STORAGE.BLK:BLK for optional backing UFS LUN image.

(in-package :dev.soc.qcom)

(defconstant +ufs-is-utrcs+  #x00000001)     ; UTP Transfer Request Completion Status
(defconstant +ufs-is-utmrcs+ #x00000200)     ; UTP Task Management Completion Status
(defconstant +ufs-is-uccs+   #x00000400)     ; UIC Command Completion Status

(defstruct (qcom-ufs (:include dev) (:conc-name qufs-))
  (blk (make-blk) :type blk)
  (is 0 :type u32)
  (ie 0 :type u32)
  (hce 0 :type u32)
  (utrlba 0 :type u64)
  (utrldbr 0 :type u32)
  (utrlrsr 0 :type u32)
  (utmrlba 0 :type u64)
  (utmrldbr 0 :type u32)
  (utmrlrsr 0 :type u32)
  (uiccmd 0 :type u32)
  (uicarg1 0 :type u32)
  (uicarg2 0 :type u32)
  (uicarg3 0 :type u32)
  (link-up 0 :type u8))

(defun qufs-update-irq (u)
  (declare (type qcom-ufs u))
  (setf (dev-irq u) (if (/= (logand (qufs-is u) (qufs-ie u)) 0) 1 0))
  nil)

(defun qufs-reset (u)
  (declare (type qcom-ufs u))
  (dev-reset u)
  (setf (qufs-is u) 0
        (qufs-ie u) 0
        (qufs-hce u) 0
        (qufs-utrlba u) 0
        (qufs-utrldbr u) 0
        (qufs-utrlrsr u) 0
        (qufs-utmrlba u) 0
        (qufs-utmrldbr u) 0
        (qufs-utmrlrsr u) 0
        (qufs-uiccmd u) 0
        (qufs-uicarg1 u) 0
        (qufs-uicarg2 u) 0
        (qufs-uicarg3 u) 0
        (qufs-link-up u) 0)
  nil)

(defun qufs-attach (u path-ea path-len)
  "Attach a backing raw UFS image from stage buffer PATH-EA (PATH-LEN bytes) -> 1 ok, 0 error."
  (declare (type qcom-ufs u) (type u32 path-ea path-len))
  (blk-open (qufs-blk u) path-ea path-len 4096))

(defun qufs-hcs (u)
  (declare (type qcom-ufs u))
  (if (= (qufs-hce u) 0)
      0
      ;; Bit 3 UCRDY, bit 2 UTMRLRDY, bit 1 UTRLRDY, bit 0 DP (Device Present when link up)
      (logior #x0000000E (if (/= (qufs-link-up u) 0) 1 0))))

(defun qufs-uic-done-p (u)
  (declare (type qcom-ufs u))
  (if (logbitp 10 (qufs-is u)) 1 0))

;;; ---- UFSHCI MMIO (16 KiB) --------------------------------------------------------------------

(defdevice qufs :size #x4000 :width 32 :lanes t :state (qcom-ufs u :declared t)
  :rest (dev-read u off)
  :rest-write ((dev-store u off v mask)))

;; CAP: 64AS (bit 24), NUTMRS=7 (bits 18:16 => 8 slots), NUTRS=31 (bits 4:0 => 32 slots)
(defdevreg qufs cap   #x000 :access :ro :read #x0107001F)
(defdevreg qufs ver   #x008 :access :ro :read #x00000400) ; UFSHCI 4.0 *(unverified)*
(defdevreg qufs hcpid #x010 :access :ro :read #x00008975)
(defdevreg qufs hcmid #x014 :access :ro :read #x00000217) ; Qualcomm JEDEC ID *(unverified)*
(defdevreg qufs is    #x020 :keep 0 :read (qufs-is u)
  :write ((setf (qufs-is u) (logand (qufs-is u) (wrap 32 (lognot written))))
          (qufs-update-irq u)))
(defdevreg qufs ie    #x024 :place (qufs-ie u) :write ((qufs-update-irq u)))
(defdevreg qufs hcs   #x030 :access :ro :read (qufs-hcs u))
(defdevreg qufs hce   #x034 :place (qufs-hce u) :keep 1
  :write ((when (= (qufs-hce u) 0)
            (setf (qufs-link-up u) 0 (qufs-utrlrsr u) 0 (qufs-utmrlrsr u) 0))))
(defdevreg qufs utrlba-lo #x050 :keep 0 :read (ldb (byte 32 0) (qufs-utrlba u))
  :write ((let ((lo (dev-merge (ldb (byte 32 0) (qufs-utrlba u)) v mask)))
            (declare (type u32 lo))
            (setf (qufs-utrlba u) (logior (logand (qufs-utrlba u) #xFFFFFFFF00000000) lo)))))
(defdevreg qufs utrlba-hi #x054 :keep 0 :read (ldb (byte 32 32) (qufs-utrlba u))
  :write ((let ((hi (dev-merge (ldb (byte 32 32) (qufs-utrlba u)) v mask)))
            (declare (type u32 hi))
            (setf (qufs-utrlba u) (logior (ash hi 32) (ldb (byte 32 0) (qufs-utrlba u)))))))
(defdevreg qufs utrldbr #x058 :keep 0 :read (qufs-utrldbr u)
  :write ((when (and (/= written 0) (/= (qufs-utrlrsr u) 0))
            ;; Synchronous doorbell completion
            (setf (qufs-utrldbr u) 0
                  (qufs-is u) (logior (qufs-is u) +ufs-is-utrcs+))
            (qufs-update-irq u))))
(defdevreg qufs utrlrsr #x060 :place (qufs-utrlrsr u) :keep 1)
(defdevreg qufs utmrlba-lo #x070 :keep 0 :read (ldb (byte 32 0) (qufs-utmrlba u))
  :write ((let ((lo (dev-merge (ldb (byte 32 0) (qufs-utmrlba u)) v mask)))
            (declare (type u32 lo))
            (setf (qufs-utmrlba u) (logior (logand (qufs-utmrlba u) #xFFFFFFFF00000000) lo)))))
(defdevreg qufs utmrlba-hi #x074 :keep 0 :read (ldb (byte 32 32) (qufs-utmrlba u))
  :write ((let ((hi (dev-merge (ldb (byte 32 32) (qufs-utmrlba u)) v mask)))
            (declare (type u32 hi))
            (setf (qufs-utmrlba u) (logior (ash hi 32) (ldb (byte 32 0) (qufs-utmrlba u)))))))
(defdevreg qufs utmrldbr #x078 :keep 0 :read (qufs-utmrldbr u)
  :write ((when (and (/= written 0) (/= (qufs-utmrlrsr u) 0))
            (setf (qufs-utmrldbr u) 0
                  (qufs-is u) (logior (qufs-is u) +ufs-is-utmrcs+))
            (qufs-update-irq u))))
(defdevreg qufs utmrlrsr #x080 :place (qufs-utmrlrsr u) :keep 1)
(defdevreg qufs uiccmd #x090 :place (qufs-uiccmd u)
  :write ((when (= (qufs-uiccmd u) #x16)     ; DME_LINKSTARTUP
            (setf (qufs-link-up u) 1))
          (setf (qufs-uicarg2 u) 0           ; ConfigResultCode = 0 (SUCCESS)
                (qufs-is u) (logior (qufs-is u) +ufs-is-uccs+))
          (qufs-update-irq u)))
(defdevreg qufs uicarg1 #x094 :place (qufs-uicarg1 u))
(defdevreg qufs uicarg2 #x098 :place (qufs-uicarg2 u))
(defdevreg qufs uicarg3 #x09C :place (qufs-uicarg3 u))

(define-device-access qufs :read qufs-read :write qufs-write :reset qufs-reg-reset)
