;;;; slave.lisp - Philips CD-i SLAVE MCU, MK48T08 NVRAM/RTC & optional DVC hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [MAME] (src/mame/philips/cdi.cpp, cdislave.cpp) *(unverified)*:
;;;;   00310000h..0031FFFFh  SLAVE MCU (68HC05 front panel, IR remote, pointing
;;;;                         device, disc tray/TOC control, audio attenuation)
;;;;   00320000h..00323FFFh  MK48T08 8 KiB Timekeeper NVRAM + BCD RTC (odd bytes,
;;;;                         top 8 bytes 1FF8h..1FFFh = Control, Sec, Min, Hr,
;;;;                         Day, Date, Month, Year)
;;;;   00E00000h..00EFFFFFh  Optional Digital Video Cartridge (DVC / MPEG-1)
;;;;                         presence/control registers (clean refusal on decode)

(in-package :sys.cdi)

(declaim (type (simple-array u8 (16)) *slave-chan* *slave-resp*)
         (type (simple-array u8 (8192)) *nvram*)
         (type u8 *slave-resp-len* *slave-resp-pos* *slave-tray* *slave-att*
               *dvc-present* *dvc-refused-once*)
         (type u16 *ptr-last-x* *ptr-last-y*)
         (type u32 *dvc-ctrl* *dvc-stat* *dvc-refusals* *rtc-ticks*))

(defparameter *slave-chan* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *slave-resp* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *nvram* (make-array 8192 :element-type 'u8 :initial-element 0))
(defparameter *slave-resp-len* 0)
(defparameter *slave-resp-pos* 0)
(defparameter *slave-tray* 0)           ; 0: closed, 1: open
(defparameter *slave-att* #xFF)
(defparameter *ptr-last-x* 32768)
(defparameter *ptr-last-y* 32768)
(defparameter *dvc-present* 0)          ; 1 when --dvc is enabled
(defparameter *dvc-refused-once* 0)
(defparameter *dvc-ctrl* 0)
(defparameter *dvc-stat* #x0001)        ; Ready / Idle
(defparameter *dvc-refusals* 0)
(defparameter *rtc-ticks* 0)

(defun bin-to-bcd (v)
  (declare (type u8 v))
  (logior (ash (floor v 10) 4) (mod v 10)))

(defun nvram-init-rtc ()
  "Seed MK48T08 Timekeeper RTC registers (1FF8h..1FFFh) with a valid default date."
  (setf (aref *nvram* #x1FF8) #x00      ; Control (W=0, R=0)
        (aref *nvram* #x1FF9) #x00      ; Seconds (00, ST=0 running)
        (aref *nvram* #x1FFA) #x00      ; Minutes (00)
        (aref *nvram* #x1FFB) #x12      ; Hours (12)
        (aref *nvram* #x1FFC) #x01      ; Day of week (1)
        (aref *nvram* #x1FFD) #x01      ; Date (01)
        (aref *nvram* #x1FFE) #x01      ; Month (01)
        (aref *nvram* #x1FFF) #x93)     ; Year (1993)
  nil)

(defun slave-reset ()
  (dotimes (i 16) (setf (aref *slave-chan* i) 0 (aref *slave-resp* i) 0))
  (setq *slave-resp-len* 0 *slave-resp-pos* 0 *slave-tray* 0 *slave-att* #xFF
        *ptr-last-x* 32768 *ptr-last-y* 32768
        *dvc-ctrl* 0 *dvc-stat* #x0001 *dvc-refusals* 0 *dvc-refused-once* 0
        *rtc-ticks* 0)
  (nvram-init-rtc)
  (scc-irq-clear +scc-irq-ext3+)
  nil)

(defun slave-push-resp (b0 b1 b2 b3 len)
  (declare (type u8 b0 b1 b2 b3 len))
  (setf (aref *slave-resp* 0) b0
        (aref *slave-resp* 1) b1
        (aref *slave-resp* 2) b2
        (aref *slave-resp* 3) b3)
  (setq *slave-resp-len* len *slave-resp-pos* 0)
  (scc-irq-raise +scc-irq-ext3+)
  nil)

(defun slave-exec-cmd (cmd)
  "Handle SLAVE MCU command byte (front panel, disc status, pointing device) [MAME] *(unverified)*."
  (declare (type u8 cmd))
  (let ((mid (with-machine-model (cdi) (model-value :slave-id))))
    (declare (type u8 mid))
    (case cmd
      (#xF0 (slave-push-resp #xF0 (if (= *cdic-disc-open* 1) #x01 #x00) 0 0 2)) ; Disc status
      (#xF1 (setq *slave-tray* 0) (slave-push-resp #xF1 0 0 0 2))               ; Close tray
      (#xF2 (setq *slave-tray* 1) (slave-push-resp #xF2 0 0 0 2))               ; Open tray
      (#xF3 (slave-push-resp #xF3 mid #x01 0 3))                                ; Request version/ID
      (#xF4 (slave-push-resp #xF4 0 0 0 2))                                     ; Read front panel
      (#xF7 (slave-push-resp #xF7 *slave-att* 0 0 2))                           ; Audio attenuator
      (t    (slave-push-resp cmd 0 0 0 2))))
  nil)

(defun slave-tick-frame ()
  "Poll host HID pad/pointer once per frame and advance MK48T08 RTC once per second."
  ;; Advance MK48T08 RTC seconds when control bit 6 (read lock) is clear
  (with-machine-model (cdi)
    (let ((hz (model-value :frame-hz)))
      (declare (type u32 hz))
      (setq *rtc-ticks* (+ *rtc-ticks* 1))
      (when (>= *rtc-ticks* hz)
        (setq *rtc-ticks* 0)
        (when (not (logbitp 6 (aref *nvram* #x1FF8)))
          (let ((sec (+ (bcd-to-bin (logand (aref *nvram* #x1FF9) #x7F)) 1)))
            (declare (type u8 sec))
            (if (>= sec 60)
                (let ((min (+ (bcd-to-bin (aref *nvram* #x1FFA)) 1)))
                  (declare (type u8 min))
                  (setf (aref *nvram* #x1FF9) 0)
                  (if (>= min 60)
                      (setf (aref *nvram* #x1FFA) 0)
                      (setf (aref *nvram* #x1FFA) (bin-to-bcd min))))
                (setf (aref *nvram* #x1FF9) (bin-to-bcd sec))))))))
  ;; Poll host gamepad / pointer for CD-i pointing device packet
  (let* ((pad (host-hid-sample 0))
         (btns (logand pad #xFFFFFFFF))
         (lx (host-hid-axis 0 hid-lx))
         (ly (host-hid-axis 0 hid-ly))
         (dx (ash lx -10))
         (dy (ash ly -10))
         (b1 (if (logbitp 14 btns) 1 0))    ; South -> Button 1
         (b2 (if (logbitp 13 btns) 1 0)))   ; East  -> Button 2
    (declare (type u64 pad) (type u32 btns) (type s32 lx ly dx dy) (type u8 b1 b2))
    (when (logbitp 4 btns) (setq dy (- dy 4)))
    (when (logbitp 6 btns) (setq dy (+ dy 4)))
    (when (logbitp 7 btns) (setq dx (- dx 4)))
    (when (logbitp 5 btns) (setq dx (+ dx 4)))
    (when (or (/= dx 0) (/= dy 0) (/= b1 0) (/= b2 0))
      (let* ((cx (max -64 (min 63 dx)))
             (cy (max -64 (min 63 dy)))
             (p0 (logior #xC0 (ash b1 5) (ash b2 4)
                         (ash (logand (ash cy -4) 3) 2)
                         (logand (ash cx -4) 3)))
             (p1 (logand cx #x3F))
             (p2 (logand cy #x3F)))
        (declare (type s32 cx cy) (type u8 p0 p1 p2))
        (slave-push-resp p0 p1 p2 0 3))))
  nil)

(defun slave-read (off bytes)
  (declare (type u32 off bytes))
  (let* ((ch (logand (ash off -1) #x0F))
         (b (if (< *slave-resp-pos* *slave-resp-len*)
                (prog1 (aref *slave-resp* *slave-resp-pos*)
                  (setq *slave-resp-pos* (+ *slave-resp-pos* 1))
                  (when (>= *slave-resp-pos* *slave-resp-len*)
                    (scc-irq-clear +scc-irq-ext3+)))
                (aref *slave-chan* ch))))
    (declare (type u32 ch) (type u8 b))
    (if (= bytes 1) b (logior (ash b 8) b))))

(defun slave-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (let ((ch (logand (ash off -1) #x0F))
        (b (wrap 8 v)))
    (declare (type u32 ch) (type u8 b))
    (setf (aref *slave-chan* ch) b)
    (when (= ch 3) (setq *slave-att* b))
    (when (or (= ch 0) (= ch 7))
      (slave-exec-cmd b)))
  nil)

;;; ---- MK48T08 8 KiB Timekeeper NVRAM + RTC (00320000h..00323FFFh) -----------

(defun nvram-read (off bytes)
  "MK48T08 sits on odd bytes of the 16-bit bus (8192 bytes over 16 KiB window)."
  (declare (type u32 off bytes))
  (let ((idx (logand (ash off -1) #x1FFF)))
    (declare (type u32 idx))
    (case bytes
      (1 (aref *nvram* idx))
      (2 (aref *nvram* idx))
      (t (logior (ash (aref *nvram* idx) 16)
                 (aref *nvram* (logand (+ idx 1) #x1FFF)))))))

(defun nvram-write (off bytes v)
  (declare (type u32 off bytes v))
  (let ((idx (logand (ash off -1) #x1FFF)))
    (declare (type u32 idx))
    (case bytes
      (1 (setf (aref *nvram* idx) (wrap 8 v)))
      (2 (setf (aref *nvram* idx) (wrap 8 v)))
      (t (setf (aref *nvram* idx) (ldb (byte 8 16) v)
               (aref *nvram* (logand (+ idx 1) #x1FFF)) (ldb (byte 8 0) v)))))
  nil)

;;; ---- Optional Digital Video Cartridge (DVC / MPEG-1) Hooks (00E00000h) -----

(defun dvc-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (if (= *dvc-present* 0)
      #xFFFF
      (case (logand off #xFF)
        (#x00 #x4D50)                   ; DVC Presence ID ("MP") *(unverified)*
        (#x04 *dvc-ctrl*)
        (#x08 *dvc-stat*)
        (t 0))))

(defun dvc-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (when (= *dvc-present* 1)
    (case (logand off #xFF)
      (#x04 (setq *dvc-ctrl* v)
            (when (logbitp 0 v)
              (setq *dvc-refusals* (wrap 32 (+ *dvc-refusals* 1)))
              (when (= *dvc-refused-once* 0)
                (setq *dvc-refused-once* 1)
                (say 0 "cdi: DVC MPEG-1 decode requested but not described yet (refused)"))))
      (t nil)))
  nil)
