;;;; css.lisp - the I/O instructions of the channel subsystem, over the machine's subchannels.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SSCH, TSCH, STSCH, MSCH, HSCH, CSCH, RSCH, XSCH, TPI, RCHP, SAL, SCHM, STCPS and STCRW ([ZPOP] chapter 14; ESA/390 and
;;;; S/370-XA have all but XSCH, which is ESA/390's). Each is privileged. GR1 is the subsystem-identification word: the
;;;; multiple-subchannel-set facility is not enabled, so its left half is 0001, or an operand exception.
;;;;
;;;; What a subchannel does is the machine's: the instructions check their operands and call the functions below, which a
;;;; machine defines again (they are notinline). SCH is the subchannel's number, A the operand's effective address, whose
;;;; storage has been probed; a function gives the condition code. Here they describe a CPU with no subchannel, no channel
;;;; path and no channel report: condition code 3, not operational; no interruption is pending.

(in-package :isa.s390)

(declaim (notinline s390-css-start s390-css-test s390-css-store s390-css-modify s390-css-signal s390-css-pending
                    s390-css-reset-path s390-css-monitor s390-css-limit s390-css-path-status s390-css-report))

(defun s390-css-start (cpu sch a)
  "START SUBCHANNEL with the operation-request block at A (32 bytes in command mode, 64 in transport mode)"
  (declare (type s390 cpu) (type (unsigned-byte 16) sch) (type (unsigned-byte 64) a) (ignore cpu sch a))
  3)
(defun s390-css-test (cpu sch a)
  "TEST SUBCHANNEL: the interruption-response block (64 bytes, 96 with extended measurement) stored at A"
  (declare (type s390 cpu) (type (unsigned-byte 16) sch) (type (unsigned-byte 64) a) (ignore cpu sch a))
  3)
(defun s390-css-store (cpu sch a)
  "STORE SUBCHANNEL: the 52-byte subchannel-information block stored at A"
  (declare (type s390 cpu) (type (unsigned-byte 16) sch) (type (unsigned-byte 64) a) (ignore cpu sch a))
  3)
(defun s390-css-modify (cpu sch a)
  "MODIFY SUBCHANNEL from the subchannel-information block at A"
  (declare (type s390 cpu) (type (unsigned-byte 16) sch) (type (unsigned-byte 64) a) (ignore cpu sch a))
  3)
(defun s390-css-signal (cpu sch what)
  "a signal to the subchannel: WHAT 0 CLEAR, 1 HALT, 2 RESUME, 3 CANCEL SUBCHANNEL"
  (declare (type s390 cpu) (type (unsigned-byte 16) sch) (type (unsigned-byte 8) what) (ignore cpu sch what))
  3)
(defun s390-css-pending (cpu mask)
  "TEST PENDING INTERRUPTION for the subclasses of MASK (subclass N at bit 7-N of it) -> 1 with the request cleared and
   its three words in the state's IOSID, IOPARM and IOID, else 0. An I/O interruption takes its request by it too"
  (declare (type s390 cpu) (type (unsigned-byte 8) mask) (ignore cpu mask))
  0)
(defun s390-css-reset-path (cpu path)
  "RESET CHANNEL PATH"
  (declare (type s390 cpu) (type (unsigned-byte 8) path) (ignore cpu path))
  3)
(defun s390-css-monitor (cpu control origin)
  "SET CHANNEL MONITOR: CONTROL is GR1's word, ORIGIN GR2"
  (declare (type s390 cpu) (type (unsigned-byte 32) control) (type (unsigned-byte 64) origin) (ignore cpu control origin))
  0)
(defun s390-css-limit (cpu a)
  "SET ADDRESS LIMIT"
  (declare (type s390 cpu) (type (unsigned-byte 32) a) (ignore cpu a))
  0)
(defun s390-css-path-status (cpu n)
  "word N (0 to 7) of the channel-path status: a one for each path in use"
  (declare (type s390 cpu) (type (unsigned-byte 8) n) (ignore cpu n))
  0)
(defun s390-css-report (cpu)
  "the pending channel-report word, cleared; 0 for none"
  (declare (type s390 cpu) (ignore cpu))
  0)

(defmacro subchannel () '(progn (when (/= (bit-field (g64 1) 16 16) 1) (raise :operand)) (wrap 16 (g64 1))))

(defmacro def-subchannel (name since doc fn len access)
  "an instruction with a subchannel and a storage operand of LEN bytes on a word boundary"
  `(defs390 ,name (:since ,since) (:doc ,doc)
     (privileged)
     (let ((a (ea-bd b1 d1)))
       (align-or-spec a 3)
       (let ((sch (subchannel)))
         (,access a ,len)
         (let ((cc (,fn cpu sch a))) (x-exit) (set-cc cc))))))
(def-subchannel ssch :s370xa "Start Subchannel" s390-css-start 12 probe-fetch)
(def-subchannel tsch :s370xa "Test Subchannel" s390-css-test 64 probe-store)
(def-subchannel stsch :s370xa "Store Subchannel" s390-css-store 52 probe-store)
(def-subchannel msch :s370xa "Modify Subchannel" s390-css-modify 52 probe-fetch)
(defmacro def-subchannel-signal (name since doc what)
  `(defs390 ,name (:since ,since) (:doc ,doc)
     (privileged)
     (let* ((sch (subchannel)) (cc (s390-css-signal cpu sch ,what))) (x-exit) (set-cc cc))))
(def-subchannel-signal csch :s370xa "Clear Subchannel" 0)
(def-subchannel-signal hsch :s370xa "Halt Subchannel" 1)
(def-subchannel-signal rsch :s370xa "Resume Subchannel" 2)
(def-subchannel-signal xsch :esa390 "Cancel Subchannel" 3)

(defs390 tpi (:since :s370xa) (:doc "Test Pending Interruption: CC 1 with the interruption code stored")
  (privileged)
  (let ((a (ea-bd b1 d1)))
    (align-or-spec a 3)
    (when (/= a 0) (probe-store a 8))
    (cond ((= (s390-css-pending cpu (wrap 8 (ash (reg cr 6) -24))) 0) (set-cc 0))
          ((/= a 0) (set-mem 32 a (s390-iosid cpu)) (set-mem 32 (ea+ a 4) (s390-ioparm cpu)) (set-cc 1))
          (t (z-real-write cpu 184 32 (s390-iosid cpu) (z-mode))
             (z-real-write cpu 188 32 (s390-ioparm cpu) (z-mode))
             (feature-case (:ar (z-real-write cpu 192 32 (s390-ioid cpu) (z-mode))) (t nil))   ; ESA/390's third word
             (set-cc 1)))))
(defs390 rchp (:since :s370xa) (:doc "Reset Channel Path")
  (privileged)
  (when (/= (bit-field (g64 1) 8 24) 0) (raise :operand))
  (let ((cc (s390-css-reset-path cpu (wrap 8 (g64 1))))) (x-exit) (set-cc cc)))
(defs390 schm (:since :s370xa) (:doc "Set Channel Monitor")
  (privileged)
  (when (or (/= (bit-field (g64 1) 2 26) 0) (and (= (bit-at (g64 1) 1) 1) (/= (logand (g64 2) 31) 0))) (raise :operand))
  (s390-css-monitor cpu (g32 1) (g64 2)))
(defs390 sal (:since :s370xa) (:doc "Set Address Limit: a 64K-byte boundary below 2G bytes")
  (privileged)
  (when (/= (logand (g64 1) #x8000FFFF) 0) (raise :operand))
  (s390-css-limit cpu (g32 1)))
(defs390 stcps (:since :s370xa) (:doc "Store Channel Path Status")
  (privileged)
  (let ((a (ea-bd b1 d1)))
    (align-or-spec a 31)
    (probe-store a 32)
    (dotimes (i 8) (set-mem 32 (ea+ a (* 4 i)) (s390-css-path-status cpu (wrap 8 i))))))
(defs390 stcrw (:since :s370xa) (:doc "Store Channel Report Word: CC 1 for none, zeros stored")
  (privileged)
  (let ((a (ea-bd b1 d1)))
    (align-or-spec a 3)
    (probe-store a 4)
    (let ((w (s390-css-report cpu)))
      (set-mem 32 a w)
      (set-cc (if (= w 0) 1 0)))))
