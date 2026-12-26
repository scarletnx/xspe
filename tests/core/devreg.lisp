;;;; devreg.lisp - DEFDEVREG (src/core/devreg.lisp): what each kind of field does on a read and a write, and a derived device.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun show (what &rest args) (format t "~A:~{ ~X~}~%" what args))

(defun put (off v &optional (mask #xFFFFFFFF))
  "a write, what it did, and what the register reads after it"
  (setq *said* nil)
  (box-write off v mask)
  (show (format nil "~2,'0X <- ~8,'0X~@[ of ~8,'0X~]" off v (unless (= mask #xFFFFFFFF) mask)) (box-read off))
  (when *said* (format t "  did ~S~%" (reverse *said*))))

(show "at first" *box-plain* *box-status* *box-secret* (aref *box-timing* 2))
(put #x00 #x12345678)
(put #x00 #xAABBCCDD #x0000FF00)
(put #x04 #xFFFFFFFF)
(put #x08 #x00000003)
(set-devfield box status error 1) (set-devfield box status busy 0)
(show "an error, not busy" (box-read #x08) (devfield box status mode))
(put #x08 #x00000002)
(put #x08 #x00008112)
(put #x0C #x00002A00)
(put #x0C #x00000102)
(put #x0C #x00000C03)
(put #x10 #x33)
(put #x14 #x44)
(show "kept, and not read" (devreg box secret))
(setf (devreg box count) 7)
(put #x18 #x99)
(put #x28 #xFF)
(put #x30 #x2)
(show "the three" (devreg box timing 0) (devreg box timing 1) (devreg box timing 2))
(put #x2C #x55)
;; a byte beside the bits that are 1: nothing of theirs is written, so no error is cleared and nothing goes or stops
(setf (devreg box status) #x1FF)
(put #x08 #x0000FF00 #x0000FF00)
(put #x08 #x00FF0000 #x00FF0000)
(put #x08 #x00000010 #x000000FF)
(setf (devreg box mask) #x87)
(put #x0C #xFFFF0000 #xFFFF0000)
(put #x0C #x00000100 #x0000FF00)
;; both bits of a pair: the first four fields stay as they were, the open one is set
(setf (devreg box pairs) #x305)
(put #x38 #x000000FF)
(put #x38 #x00000009)
(put #x38 #x00030000)
(put #x38 #x40000000)
(show "a read that takes" (box-read #x3C) (box-read #x3C))
(put #x3C #x7700 #xFF00)
(show "a read changes something" (devreg-read-changes-p 'box #x3C) (devreg-read-changes-p 'box #x08) (devreg-read-changes-p 'box #x34))
(show "an address past the window" (box-read #x1000))
(box-registers-reset)
(show "reset" *box-plain* *box-status* *box-mask* *box-secret* (aref *box-timing* 1))

(show "the value moves" (devreg-moves-p 'box #x1C) (devreg-moves-p 'box #x08) (devreg-moves-p 'box #x14) (devreg-moves-p 'box #x34))
;; an index is worked out once
(let ((n 0))
  (set-devfield bank word half #xAB (progn (setq n (+ n 1)) n))
  (show "one index" n (devreg bank word 0) (devreg bank word 1)))

(show "plain stores" (devreg-plain-store 'box #x00) (devreg-plain-store 'box #x04) (devreg-plain-store 'box #x08)
      (devreg-plain-store 'box #x0C) (devreg-plain-store 'box #x10) (devreg-plain-store 'box #x14)
      (devreg-plain-store 'box #x18) (devreg-plain-store 'box #x28) (devreg-plain-store 'box #x2C) (devreg-plain-store 'box #x38))

(let ((p (make-port-regs)) (w (make-wide-port-regs)))
  (port-write p 0 #xFFF) (wide-port-write w 0 #xFFF)
  (show "the control of each" (port-read p 0) (wide-port-read w 0))
  (wide-port-write w 4 5) (wide-port-write w 4 6)
  (show "the derived one, by the first one's body" (wide-port-read w 4) (wide-port-read w 8) (wide-port-read w #x10))
  (port-write p #x10 1)
  (show "the first one's window is 16 bytes: its control" (port-read p 0))
  (wide-port-registers-reset w)
  (show "reset" (wide-port-read w 0) (wide-port-read w 8) (wide-port-read w #x10)))

;;; direct unit tests for devreg-write-noop-p, devreg-latch, devreg-cond-store, devreg-guarded-clear-set
(format t "write-noop: ~S ~S ~S~%"
        (devreg-write-noop-p 'box #x1C) (devreg-write-noop-p 'box #x18) (devreg-write-noop-p 'box #x04))

(defdevice ops-dev :size #x40)
(defdevreg ops-dev ro-noop #x00 :access :ro)
(defdevreg ops-dev ro-act #x04 :access :ro :fields ((trig 0 1 :act ((push :trig *said*)))))
(defdevreg ops-dev sem #x08 :slot t :read-acts t
  :read (let ((was (devreg ops-dev sem))) (setf (devreg ops-dev sem) 1) was)
  :write ((setf (devreg ops-dev sem) 0)))
(defdevreg ops-dev status #x0C :fields ((busy 0 1 :ro)))
(defdevreg ops-dev start #x10 :access :ro :slot t
  :write ((when (= 0 (devfield ops-dev status busy)) (setf (devreg ops-dev start) (logand v #xFFFFFC)))
          (set-devfield ops-dev status busy 1)))
(defdevreg ops-dev gcs-ok #x14
  :fields ((a 0 1 :clear-set 0 :keep) (b 1 1 :clear-set 2 :keep) (sig 4 1 :act ((push :sig *said*))))
  :write ((when (logbitp 6 v) (push :g *said*))))
(defdevreg ops-dev gcs-nil #x18 :fields ((a 0 1 :clear-set 0 :keep) (plain 2 1)))
(defdevreg ops-dev gcs-w0c #x1C :fields ((a 0 1 :clear-set 0 :keep) (w0c 2 1 :w0c)))
(defdevreg ops-dev gcs-oob #x20 :fields ((a 0 1 :clear-set 0 :keep))
  :write ((when (logbitp 32 v) (push :oob *said*))))
(define-device-access ops-dev)

(let ((*print-pretty* nil))
  (format t "ops write-noop: ~S ~S~%" (devreg-write-noop-p 'ops-dev #x00) (devreg-write-noop-p 'ops-dev #x04))
  (format t "ops latch: ~S ~S~%" (devreg-latch 'ops-dev #x08) (devreg-latch 'box #x3C))
  (format t "ops cond-store: ~S ~S~%" (devreg-cond-store 'ops-dev #x10) (devreg-cond-store 'ops-dev #x0C))
  (format t "ops guarded-cs: ok ~S nil ~S w0c ~S oob ~S~%"
          (devreg-guarded-clear-set 'ops-dev #x14)
          (devreg-guarded-clear-set 'ops-dev #x18)
          (devreg-guarded-clear-set 'ops-dev #x1C)
          (devreg-guarded-clear-set 'ops-dev #x20)))
