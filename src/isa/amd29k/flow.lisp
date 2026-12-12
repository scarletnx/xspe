;;;; flow.lisp - Am29000/Am29050 delayed branches, calls, asserts, emulate, iret and halt.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

;;; ---- PC-relative & absolute target address helpers ----

(defun a29k-pcrel (cpu immh imml)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) immh imml))
  (m32 (+ (a29k-pc cpu) (m32 (ash (a29k-sext16 immh imml) 2)))))

(defun a29k-abs (immh imml)
  (declare (type (unsigned-byte 8) immh imml))
  (m32 (ash (logior (ash (the (unsigned-byte 32) immh) 8) imml) 2)))

;;; ---- Unconditional and conditional delayed branches & calls ----

(defa29k jmp   () (a29k-schedule-branch cpu (a29k-pcrel cpu immh imml)))
(defa29k jmp.a () (a29k-schedule-branch cpu (a29k-abs immh imml)))
(defa29k jmpi  () (a29k-schedule-branch cpu (a29k-read-reg cpu rb +sr-ipb+)))

(defa29k call ()
  ;; Return address is PC + 8 (after the 1-instruction delay slot)
  (a29k-write-reg cpu ra (m32 (+ (a29k-pc cpu) 8)) +sr-ipa+)
  (a29k-schedule-branch cpu (a29k-pcrel cpu immh imml)))

(defa29k call.a ()
  (a29k-write-reg cpu ra (m32 (+ (a29k-pc cpu) 8)) +sr-ipa+)
  (a29k-schedule-branch cpu (a29k-abs immh imml)))

(defa29k calli ()
  (let ((target (a29k-read-reg cpu rb +sr-ipb+)))
    (a29k-write-reg cpu ra (m32 (+ (a29k-pc cpu) 8)) +sr-ipa+)
    (a29k-schedule-branch cpu target)))

(defa29k jmpt ()
  (when (not (zerop (logand (a29k-read-reg cpu ra +sr-ipa+) #x80000000)))
    (a29k-schedule-branch cpu (a29k-pcrel cpu immh imml))))

(defa29k jmpt.a ()
  (when (not (zerop (logand (a29k-read-reg cpu ra +sr-ipa+) #x80000000)))
    (a29k-schedule-branch cpu (a29k-abs immh imml))))

(defa29k jmpti ()
  (when (not (zerop (logand (a29k-read-reg cpu ra +sr-ipa+) #x80000000)))
    (a29k-schedule-branch cpu (a29k-read-reg cpu rb +sr-ipb+))))

(defa29k jmpf ()
  (when (zerop (logand (a29k-read-reg cpu ra +sr-ipa+) #x80000000))
    (a29k-schedule-branch cpu (a29k-pcrel cpu immh imml))))

(defa29k jmpf.a ()
  (when (zerop (logand (a29k-read-reg cpu ra +sr-ipa+) #x80000000))
    (a29k-schedule-branch cpu (a29k-abs immh imml))))

(defa29k jmpfi ()
  (when (zerop (logand (a29k-read-reg cpu ra +sr-ipa+) #x80000000))
    (a29k-schedule-branch cpu (a29k-read-reg cpu rb +sr-ipb+))))

(defa29k jmpfdec ()
  (let ((v (a29k-read-reg cpu ra +sr-ipa+)))
    (a29k-write-reg cpu ra (m32 (- v 1)) +sr-ipa+)
    (when (zerop (logand v #x80000000))
      (a29k-schedule-branch cpu (a29k-pcrel cpu immh imml)))))

(defa29k jmpfdec.a ()
  (let ((v (a29k-read-reg cpu ra +sr-ipa+)))
    (a29k-write-reg cpu ra (m32 (- v 1)) +sr-ipa+)
    (when (zerop (logand v #x80000000))
      (a29k-schedule-branch cpu (a29k-abs immh imml)))))

;;; ---- Assert traps (trap to VN when condition is FALSE) ----

(defmacro def-a29k-as (name (a b) pred)
  (let ((imm-name (intern (concatenate 'string (symbol-name name) ".I") :isa.amd29k)))
    `(progn
       (defa29k ,name ()
         (let ((,a (a29k-read-reg cpu ra +sr-ipa+))
               (,b (a29k-read-reg cpu rb +sr-ipb+)))
           (declare (type (unsigned-byte 32) ,a ,b))
           (unless ,pred (a29k-raise-trap cpu vn))))
       (defa29k ,imm-name ()
         (let ((,a (a29k-read-reg cpu ra +sr-ipa+))
               (,b (the (unsigned-byte 32) imm)))
           (declare (type (unsigned-byte 32) ,a ,b))
           (unless ,pred (a29k-raise-trap cpu vn)))))))

(def-a29k-as aseq  (a b) (= a b))
(def-a29k-as asneq (a b) (/= a b))
(def-a29k-as aslt  (a b) (< (a29k-s32 a) (a29k-s32 b)))
(def-a29k-as asltu (a b) (< a b))
(def-a29k-as asle  (a b) (<= (a29k-s32 a) (a29k-s32 b)))
(def-a29k-as asleu (a b) (<= a b))
(def-a29k-as asgt  (a b) (> (a29k-s32 a) (a29k-s32 b)))
(def-a29k-as asgtu (a b) (> a b))
(def-a29k-as asge  (a b) (>= (a29k-s32 a) (a29k-s32 b)))
(def-a29k-as asgeu (a b) (>= a b))

;;; ---- Emulate, interrupt return, halt ----

(defa29k emulate ()
  (setf (aref (a29k-sr cpu) +sr-ipa+) (ash (the (unsigned-byte 32) ra) 2)
        (aref (a29k-sr cpu) +sr-ipb+) (ash (the (unsigned-byte 32) rb) 2))
  (a29k-raise-trap cpu vn))

(defa29k iret ()
  (setf (aref (a29k-sr cpu) +sr-cps+) (aref (a29k-sr cpu) +sr-ops+)
        (a29k-dpend cpu) 0
        (a29k-npc cpu) (aref (a29k-sr cpu) +sr-pc1+)))

(defa29k iretinv (:models (:am29050))
  (setf (aref (a29k-sr cpu) +sr-cps+) (aref (a29k-sr cpu) +sr-ops+)
        (a29k-dpend cpu) 0
        (a29k-npc cpu) (aref (a29k-sr cpu) +sr-pc1+)))

(defa29k halt ()
  (setf (a29k-stop cpu) 1))
