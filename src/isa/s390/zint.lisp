;;;; zint.lisp - the interruptions of S/370-XA, ESA/390 and z/Architecture: the codes stored, the PSWs swapped.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sources: [ZPOP] 3-74 to 3-79, 6-2 to 6-16 and 6-49; [ESAPOP] 3-42 to 3-47 and chapter 6. A machine calls
;;;; Z-PROGRAM-INTERRUPT when a step has left an exception (s390-exc) that it wants its control program to have, and
;;;; Z-INTERRUPTS between two instructions. Both take Z: 1 for z/Architecture, with 16-byte PSWs at real 120-1FF, 0 for
;;;; the others, with 8-byte PSWs at real 0-7F. Prefixing applies: the locations are real.
;;;;
;;;; The old PSW has the address of the instruction itself after an exception that nullifies it, and of the next one
;;;; after one that suppresses, terminates or completes it (figure 6-1). A new PSW that is not valid makes a
;;;; specification exception with an instruction-length code of 0: it is left pending, the next one to take.
;;;; PER events and machine checks do not arise.

(in-package :isa.s390)

(defconstant +zint-ext+ 0)
(defconstant +zint-svc+ 1)
(defconstant +zint-program+ 2)
(defconstant +zint-io+ 4)
(defconstant +zint-restart+ 8)

(defun z-swap (cpu class z)
  "store the old PSW of the interruption CLASS and load its new one"
  (declare (type s390 cpu) (type (unsigned-byte 4) class) (type (unsigned-byte 1) z))
  (let ((bad 0) (restart (= class +zint-restart+)))
    (declare (type (unsigned-byte 1) bad))
    (if (= z 1)
        (let ((old (if restart #x120 (+ #x130 (* 16 class)))) (new (if restart #x1A0 (+ #x1B0 (* 16 class)))))
          (declare (type (unsigned-byte 16) old new))
          (z-real-write cpu old 64 (z-psw-image cpu) 1)
          (z-real-write cpu (+ old 8) 64 (s390-pc cpu) 1)
          (setq bad (z-set-psw cpu (z-real-read cpu new 64 1) (z-real-read cpu (+ new 8) 64 1))))
        (let ((old (if restart 8 (+ 24 (* 8 class)))) (new (if restart 0 (+ 88 (* 8 class)))))
          (declare (type (unsigned-byte 16) old new))
          (z-real-write cpu old 64 (x-psw-image cpu) 0)
          (setq bad (x-set-psw cpu (z-real-read cpu new 64 0)))))
    (setf (s390-exc cpu) 0)
    (when (= bad 1) (setf (s390-exc cpu) +exc-specification+ (s390-ilc cpu) 0)))
  nil)

(defun z-exc-nullifies-p (code)
  "true for the program exceptions that leave the instruction address at the instruction ([ZPOP] figure 6-1)"
  (declare (type (unsigned-byte 16) code))
  (or (= code +exc-segment+) (= code +exc-page+) (= code +exc-trace-table+)
      (and (>= code +exc-afx+) (<= code +exc-stack-op+) (/= code +exc-alet-spec+))
      (and (>= code +exc-asce-type+) (<= code #x3B))))

(defun z-store-identification (cpu code z)
  "what a program interruption of CODE stores beside its code: the DXC or VXC, the TEID, the EAID, MOVE PAGE's operands"
  (declare (type s390 cpu) (type (unsigned-byte 16) code) (type (unsigned-byte 1) z))
  (let* ((id (s390-teid cpu))
         (dat (or (= code +exc-segment+) (= code +exc-page+) (and (>= code +exc-asce-type+) (<= code #x3B))))
         (access (or dat (= code +exc-protection+)))
         ;; the exceptions that name an ASN, a PC number or the like
         (number (or (= code +exc-space-switch+) (and (>= code +exc-pc-spec+) (<= code +exc-lsx+)) (= code +exc-lste-seq+))))
    (declare (type (unsigned-byte 64) id))
    (when (or (= code +exc-data+) (= code +exc-vector+))
      (z-real-write cpu 144 32 (s390-dxc cpu) z))
    (cond ((and access (= z 1)) (z-real-write cpu 168 64 id 1))
          (access (z-real-write cpu 144 32 (logand id #x7FFFF007) 0))
          (number (z-real-write cpu (if (= z 1) 172 144) 32 (wrap 32 id) z)))
    (when (or (and access (= (logand id 3) +sp-ar+))
              (and (>= code +exc-alet-spec+) (<= code +exc-ext-auth+)) (= code +exc-aste-inst+))
      (z-real-write cpu 160 8 (s390-eaid cpu) z))
    (when (and dat (/= (logand id 4) 0)) (z-real-write cpu 162 8 (s390-oaid cpu) z)))
  nil)

(defun z-program-interrupt (cpu z)
  "take the program or supervisor-call interruption of the pending exception, which is cleared"
  (declare (type s390 cpu) (type (unsigned-byte 1) z))
  (let ((code (s390-exc cpu)) (ilc (s390-ilc cpu)))
    (declare (type (unsigned-byte 16) code) (type (unsigned-byte 8) ilc))
    ;; an exception of the fetch itself has not moved the address of the next instruction
    (unless (or (= ilc 0) (z-exc-nullifies-p code))
      (setf (s390-pc cpu)
            (s390-mask-addr cpu (if (= (s390-npc cpu) (s390-pc cpu)) (wrap 64 (+ (s390-pc cpu) (* 2 ilc))) (s390-npc cpu)))))
    (cond ((= code +exc-svc+)
           (z-real-write cpu 136 16 (* 2 ilc) z)
           (z-real-write cpu 138 16 (s390-svc-code cpu) z)
           (z-swap cpu +zint-svc+ z))
          (t
           (z-real-write cpu 140 16 (* 2 ilc) z)
           (z-real-write cpu 142 16 code z)
           (z-store-identification cpu code z)
           (z-swap cpu +zint-program+ z))))
  nil)

(defun z-external-interrupt (cpu code address parameter z)
  "an external interruption CODE, with the CPU ADDRESS when bit 6 of the code is one and the PARAMETER when bit 5 is:
   the clocks, the key and the signals of Z-INTERRUPTS, and those of a machine, like the service signal 2401"
  (declare (type s390 cpu) (type (unsigned-byte 16) code address) (type (unsigned-byte 32) parameter)
           (type (unsigned-byte 1) z))
  (when (/= (logand code #x400) 0) (z-real-write cpu 128 32 parameter z))
  (z-real-write cpu 132 16 (if (/= (logand code #x200) 0) address 0) z)
  (z-real-write cpu 134 16 code z)
  (z-swap cpu +zint-ext+ z)
  nil)

(defun z-restart (cpu z)
  "the restart interruption"
  (declare (type s390 cpu) (type (unsigned-byte 1) z))
  (z-swap cpu +zint-restart+ z)
  nil)

(defun z-interrupts (cpu z)
  "take the enabled external or I/O interruption that is pending, between instructions -> 1 when one was taken"
  (declare (type s390 cpu) (type (unsigned-byte 1) z))
  (setf (s390-extpend cpu) (logand (s390-extpend cpu) (logxor +extpend-itimer+ #xFF)))   ; S/370's alone
  (let ((x (s370-ext-code cpu)))                  ; the same sources, priorities and subclass masks ([ZPOP] 6-11)
    (declare (type (unsigned-byte 16) x))
    (cond ((/= x 0)
           (let ((done (cond ((= x +ext-key+) +extpend-key+) ((= x +ext-emergency+) +extpend-emergency+)
                             ((= x +ext-call+) +extpend-call+) (t 0))))
             (declare (type (unsigned-byte 8) done))
             (setf (s390-extpend cpu) (logand (s390-extpend cpu) (logxor done #xFF))))
           (z-external-interrupt cpu x (s390-cpuad cpu) 0 z)
           1)
          ((and (= (psw-bit 6) 1) (= (s390-css-pending cpu (wrap 8 (ash (aref (s390-cr cpu) 6) -24))) 1))
           (z-real-write cpu 184 32 (s390-iosid cpu) z)
           (z-real-write cpu 188 32 (s390-ioparm cpu) z)
           (z-real-write cpu 192 32 (s390-ioid cpu) z)
           (z-swap cpu +zint-io+ z)
           1)
          (t 0))))
