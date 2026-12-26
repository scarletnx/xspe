;;;; qtimer.lisp - Qualcomm QTimer / ARM Generic Timer MMIO control (QTMR_AC) and frame (QTMR_V1).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Generic Timer memory-mapped frames as integrated in Qualcomm SM8975 ("hawi",
;;;; [MOTMSM-SM8975]): 19.2 MHz system counter (CNTFRQ_EL0 = 19200000 Hz) at 0x17810000.
;;;;   - QTMR_AC (Control frame, 4 KiB): CNTFRQ (+000h), CNTNSAR (+004h), CNTTID (+008h),
;;;;     CNTACR0..7 (+040h..+05Ch, full R/W access by default).
;;;;   - QTMR_V1 (Timer frame 0, 4 KiB): CNTPCT_LO (+000h), CNTPCT_HI (+004h), CNTVCT_LO (+008h),
;;;;     CNTVCT_HI (+00Ch), CNTFRQ (+010h), CNTP_CVAL_LO/HI (+020h/+024h), CNTP_TVAL (+028h),
;;;;     CNTP_CTL (+02Ch), CNTV_CVAL_LO/HI (+030h/+034h), CNTV_TVAL (+038h), CNTV_CTL (+03Ch).

(in-package :dev.soc.qcom)

(defconstant +qcom-qtimer-hz+ 19200000)

(defstruct (qcom-qtimer (:include dev) (:conc-name qt-))
  (count 0 :type u64)
  (freq +qcom-qtimer-hz+ :type u32)
  (nsar #x000000FF :type u32)                ; frames 0..7 non-secure accessible
  (cntacr (make-array 8 :element-type 'u32 :initial-element #x3F) :type (simple-array u32 (8)))
  (p-cval 0 :type u64)
  (p-ctl 0 :type u32)                        ; bit 0 ENABLE, bit 1 IMASK, bit 2 ISTATUS
  (v-cval 0 :type u64)
  (v-ctl 0 :type u32))

(defun qt-update-irq (q)
  (declare (type qcom-qtimer q))
  (let* ((p-en (logbitp 0 (qt-p-ctl q)))
         (p-hit (and p-en (>= (qt-count q) (qt-p-cval q))))
         (v-en (logbitp 0 (qt-v-ctl q)))
         (v-hit (and v-en (>= (qt-count q) (qt-v-cval q)))))
    (setf (qt-p-ctl q) (if p-hit (logior (qt-p-ctl q) 4) (logand (qt-p-ctl q) #xFFFFFFFB))
          (qt-v-ctl q) (if v-hit (logior (qt-v-ctl q) 4) (logand (qt-v-ctl q) #xFFFFFFFB)))
    (let ((p-irq (if (and p-hit (not (logbitp 1 (qt-p-ctl q)))) 1 0))
          (v-irq (if (and v-hit (not (logbitp 1 (qt-v-ctl q)))) 2 0)))
      (declare (type u32 p-irq v-irq))
      (setf (dev-irq q) (logior p-irq v-irq))))
  nil)

(defun qt-reset (q)
  (declare (type qcom-qtimer q))
  (dev-reset q)
  (setf (qt-count q) 0
        (qt-freq q) +qcom-qtimer-hz+
        (qt-nsar q) #x000000FF
        (qt-p-cval q) 0
        (qt-p-ctl q) 0
        (qt-v-cval q) 0
        (qt-v-ctl q) 0)
  (dotimes (i 8) (setf (aref (qt-cntacr q) i) #x3F))
  nil)

(defun qt-tick (q ticks)
  "Advance the 19.2 MHz QTimer counter by TICKS and refresh timer IRQ lines."
  (declare (type qcom-qtimer q) (type u64 ticks))
  (setf (qt-count q) (wrap 64 (+ (qt-count q) ticks)))
  (qt-update-irq q)
  nil)

;;; ---- QTMR_AC control frame (4 KiB) -----------------------------------------------------------

(defdevice qt-ac :size #x1000 :width 32 :lanes t :state (qcom-qtimer q :declared t)
  :rest 0)

(defdevreg qt-ac cntfrq #x000 :place (qt-freq q) :reset +qcom-qtimer-hz+)
(defdevreg qt-ac cntnsar #x004 :place (qt-nsar q) :reset #x000000FF)
(defdevreg qt-ac cnttid #x008 :access :ro :read #x00000017) ; frame 0 physical+virtual implemented
(defdevreg qt-ac cntacr (#x040 :count 8 :stride 4) :place (aref (qt-cntacr q) i) :keep #x3F)

(define-device-access qt-ac :read qt-ac-read :write qt-ac-write :reset qt-ac-reg-reset)

;;; ---- QTMR_V1 timer frame (4 KiB) -------------------------------------------------------------

(defdevice qt-frame :size #x1000 :width 32 :lanes t :state (qcom-qtimer q :declared t)
  :rest 0)

(defdevreg qt-frame cntpct-lo #x000 :access :ro :moves t :read (ldb (byte 32 0) (qt-count q)))
(defdevreg qt-frame cntpct-hi #x004 :access :ro :moves t :read (ldb (byte 32 32) (qt-count q)))
(defdevreg qt-frame cntvct-lo #x008 :access :ro :moves t :read (ldb (byte 32 0) (qt-count q)))
(defdevreg qt-frame cntvct-hi #x00C :access :ro :moves t :read (ldb (byte 32 32) (qt-count q)))
(defdevreg qt-frame cntfrq    #x010 :access :ro :read (qt-freq q))
(defdevreg qt-frame cntp-cval-lo #x020 :keep 0 :read (ldb (byte 32 0) (qt-p-cval q))
  :write ((let ((lo (dev-merge (ldb (byte 32 0) (qt-p-cval q)) v mask)))
            (declare (type u32 lo))
            (setf (qt-p-cval q) (logior (logand (qt-p-cval q) #xFFFFFFFF00000000) lo))
            (qt-update-irq q))))
(defdevreg qt-frame cntp-cval-hi #x024 :keep 0 :read (ldb (byte 32 32) (qt-p-cval q))
  :write ((let ((hi (dev-merge (ldb (byte 32 32) (qt-p-cval q)) v mask)))
            (declare (type u32 hi))
            (setf (qt-p-cval q) (logior (ash hi 32) (ldb (byte 32 0) (qt-p-cval q))))
            (qt-update-irq q))))
(defdevreg qt-frame cntp-tval #x028 :keep 0 :moves t :read (wrap 32 (- (qt-p-cval q) (qt-count q)))
  :write ((let ((tval (dev-merge 0 v mask)))
            (declare (type u32 tval))
            (setf (qt-p-cval q) (wrap 64 (+ (qt-count q) (sext 32 tval))))
            (qt-update-irq q))))
(defdevreg qt-frame cntp-ctl #x02C :keep 3 :place (qt-p-ctl q)
  :write ((qt-update-irq q)))
(defdevreg qt-frame cntv-cval-lo #x030 :keep 0 :read (ldb (byte 32 0) (qt-v-cval q))
  :write ((let ((lo (dev-merge (ldb (byte 32 0) (qt-v-cval q)) v mask)))
            (declare (type u32 lo))
            (setf (qt-v-cval q) (logior (logand (qt-v-cval q) #xFFFFFFFF00000000) lo))
            (qt-update-irq q))))
(defdevreg qt-frame cntv-cval-hi #x034 :keep 0 :read (ldb (byte 32 32) (qt-v-cval q))
  :write ((let ((hi (dev-merge (ldb (byte 32 32) (qt-v-cval q)) v mask)))
            (declare (type u32 hi))
            (setf (qt-v-cval q) (logior (ash hi 32) (ldb (byte 32 0) (qt-v-cval q))))
            (qt-update-irq q))))
(defdevreg qt-frame cntv-tval #x038 :keep 0 :moves t :read (wrap 32 (- (qt-v-cval q) (qt-count q)))
  :write ((let ((tval (dev-merge 0 v mask)))
            (declare (type u32 tval))
            (setf (qt-v-cval q) (wrap 64 (+ (qt-count q) (sext 32 tval))))
            (qt-update-irq q))))
(defdevreg qt-frame cntv-ctl #x03C :keep 3 :place (qt-v-ctl q)
  :write ((qt-update-irq q)))

(define-device-access qt-frame :read qt-frame-read :write qt-frame-write :reset qt-frame-reg-reset)
