;;;; sys.lisp - Infineon TriCore CSFRs, CSA context chain, call depth, and system instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TC162ARCH] Vol. 1, chapters 3 (registers), 4 (tasks and contexts), 12
;;;; (debug), Vol. 2, chapter 3 for each instruction and Table 14 for the
;;;; privilege it needs. The layouts of PCXI and ICR before TC1.6.1 are
;;;; [QEMU-TRICORE] cpu.h's.

(in-package :isa.tricore)

;;; ---- Which CSFRs a model has -----------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *tc-safety-csfrs* '(#x900C #xFE14 #x9400)
    "SMACON, SYSCON, COMPAT: SAFETY_ENDINIT-protected from TC1.6.1 on [TC162ARCH] Vol. 1, 2.6")

  (defun tc-old-mpu-p (name)
    "Whether NAME is a register of the protection or MMU scheme that ends with TC1.6."
    (let ((s (symbol-name name)))
      (some (lambda (p) (and (> (length s) (length p)) (string= p s :end2 (length p))))
            '("DPR" "CPR" "DPM" "CPM" "MMU-")))))

(defmacro def-tc-csfr-class ()
  "TC-CSFR-CLASS from the CSFR tables (gen/csfr.lisp, manenc.lisp) and the ranges of the TC1.6.1+ MPU."
  (let ((groups nil))
    (dolist (c (tc-csfrs))
      (destructuring-bind (name off access since) c
        (let* ((class (cond ((or (eq access :ro) (= off #xFE08)) 4)
                            ((member off *tc-safety-csfrs*) 3)
                            ((eq access :endinit) 2)
                            (t 1)))
               (key (list class (tc-rev-rank since) (tc-old-mpu-p name)))
               (g (assoc key groups :test #'equal)))
          (if g (push off (cdr g)) (push (list key off) groups)))))
    `(defun tc-csfr-class (cpu off)
       "What the CSFR at OFF is on this model: 0 undefined, 1 writable, 2 writable while ENDINIT protection
        is off, 3 while SAFETY_ENDINIT's is, 4 read-only."
       (declare (type tricore cpu) (type (unsigned-byte 16) off))
       (let ((rev (tricore-rev cpu)))
         (declare (type (unsigned-byte 8) rev))
         (cond
           ((and (>= rev +rev-161+)
                 (or (and (>= off #xC000) (< off (if (= rev +rev-161+) #xC080 #xC090)))
                     (and (>= off #xD000) (< off (if (= rev +rev-161+) #xD040 #xD050)))
                     (and (>= off #xE000) (< off #xE030))
                     (and (= rev +rev-162+) (>= off #xE040) (< off #xE070))))
            (if (= (logand off 3) 0) 1 0))
           ((= off #xFE04) 1)
           ,@(loop for ((class since old) . offs) in groups
                   collect `((and (>= rev ,since) ,@(when old '((< rev +rev-161+)))
                                  (case off (,offs t) (t nil)))
                             ,class))
           (t 0))))))
(def-tc-csfr-class)

(defmacro def-tc-csfr-accessors (entries)
  "TC-CSFR-READ and TC-CSFR-WRITE from ((offset accessor :mask writable-bits) ...), the MPU's arrays, and
   the word array for the rest. Neither looks at privilege or protection: MFCR and MTCR do."
  (flet ((mpu (off body)
           `(((and (>= rev +rev-161+) (>= ,off #xC000) (<= ,off #xC08F))
              ,(funcall body `(aref (tricore-dprs cpu) (ash (- ,off #xC000) -2)) #xFFFFFFF8))
             ((and (>= rev +rev-161+) (>= ,off #xD000) (<= ,off #xD04F))
              ,(funcall body `(aref (tricore-cprs cpu) (ash (- ,off #xD000) -2)) #xFFFFFFE0))
             ,@(loop for (acc base mask) in '((tricore-cpxe #xE000 #x3FF) (tricore-dpre #xE010 #x3FFFF)
                                              (tricore-dpwe #xE020 #x3FFFF))
                     collect `((and (>= rev +rev-161+) (>= ,off ,base) (<= ,off ,(+ base 15)))
                               ,(funcall body `(aref (,acc cpu) (ash (- ,off ,base) -2)) mask))
                     collect `((and (>= rev +rev-161+) (>= ,off ,(+ base #x40)) (<= ,off ,(+ base #x4F)))
                               ,(funcall body `(aref (,acc cpu) (+ 4 (ash (- ,off ,(+ base #x40)) -2))) mask))))))
    `(progn
       (defun tc-csfr-read (cpu off)
         (declare (type tricore cpu) (type (unsigned-byte 16) off))
         (let ((rev (tricore-rev cpu)))
           (declare (type (unsigned-byte 8) rev))
           (cond ,@(loop for (addr acc) in entries collect `((= off ,addr) (,acc cpu)))
                 ,@(mpu 'off (lambda (place mask) (declare (ignore mask)) place))
                 (t (aref (tricore-csfr cpu) (ash off -2))))))
       (defun tc-csfr-write (cpu off val)
         (declare (type tricore cpu) (type (unsigned-byte 16) off) (type (unsigned-byte 32) val))
         (let ((rev (tricore-rev cpu)))
           (declare (type (unsigned-byte 8) rev))
           (cond ,@(loop for (addr acc . opts) in entries
                         for mask = (getf opts :mask #xFFFFFFFF)
                         collect `((= off ,addr)
                                   ,(case mask
                                      (0 nil)
                                      (#xFFFFFFFF `(setf (,acc cpu) val))
                                      (t `(setf (,acc cpu)
                                                (logior (logand (,acc cpu) ,(logxor #xFFFFFFFF mask))
                                                        (logand val ,mask)))))))
                 ,@(mpu 'off (lambda (place mask) `(setf ,place (logand val ,mask))))
                 (t (setf (aref (tricore-csfr cpu) (ash off -2)) val))))
         0))))

(def-tc-csfr-accessors
  ((#xFE00 tricore-pcxi)
   (#xFE04 tricore-psw)
   (#xFE08 tricore-pc      :mask 0)
   (#xFE14 tricore-syscon)
   (#xFE18 tricore-cpu-id  :mask 0)
   (#xFE1C tricore-core-id :mask 0)
   (#xFE20 tricore-biv)
   (#xFE24 tricore-btv     :mask #xFFFFFFFE)
   (#xFE28 tricore-isp)
   (#xFE2C tricore-icr     :mask #xFF00FFFF) ; ICR.PIPN is the interrupt system's
   (#xFE38 tricore-fcx     :mask #x000FFFFF)
   (#xFE3C tricore-lcx     :mask #x000FFFFF)))

(defun tc-set-cpu-id (cpu val)
  "Internal reset/start setter for the read-only CPU_ID CSFR (#xFE18)."
  (declare (type tricore cpu) (type (unsigned-byte 32) val))
  (setf (tricore-cpu-id cpu) val)
  0)

;;; The debug registers that DEBUG, RFM and the breakpoint trap use
(defmacro tc-dbg (off) `(aref (tricore-csfr cpu) ,(ash off -2)))
(defmacro tc-dbgsr () '(tc-dbg #xFD00))
(defmacro tc-swevt () '(tc-dbg #xFD10))
(defmacro tc-dms () '(tc-dbg #xFD40))
(defmacro tc-dcx () '(tc-dbg #xFD44))
(defmacro tc-dbgtcr () '(tc-dbg #xFD48))

(defun tc-csfr-refused (cpu off val)
  "Why writing VAL to the CSFR at OFF would start a function that is not described (a +REFUSED-...+), or 0."
  (declare (type tricore cpu) (type (unsigned-byte 16) off) (type (unsigned-byte 32) val))
  (let ((new (>= (tricore-rev cpu) +rev-161+)))
    (cond ((and (= off #xFE14) (not new) (/= (logand val +syscon-proten+) 0)) +refused-old-mpu+)
          ((and (= off #xFE14) new (/= (logand val +syscon-tproten+) 0)) +refused-tps+)
          ;; FPU_TRAP_CON: FXE FUE FZE FVE FIE are bits 22..18
          ((and (= off #xA000) (/= (logand val #x007C0000) 0)) +refused-fpu-trap+)
          ((and (or (= off #xFD08) (= off #xFD0C) (= off #xFD20) (= off #xFD24)
                    (and (>= off #xF000) (< off #xF040) (= (logand off 7) 0)))
                (= (logand (tc-dbgsr) 1) 1) (/= (logand val 7) 0))
           +refused-trigger+)
          (t 0))))

;;; ---- Privilege: PSW.IO is 0 User-0, 1 User-1, 2 Supervisor -----------------

(defmacro tc-supervisor-only ()
  '(when (/= (bit-field (tricore-psw cpu) 10 2) 2) (tc-trap :protection +tin-priv+)))

(defmacro tc-user1-or-supervisor ()
  "ENABLE, DISABLE and RESTORE: User-1 too, unless SYSCON.U1_IED takes that away."
  '(let ((io (bit-field (tricore-psw cpu) 10 2)))
     (when (or (= io 0) (and (= io 1) (/= (logand (tricore-syscon cpu) +syscon-u1-ied+) 0)))
       (tc-trap :protection +tin-priv+))))

;;; ---- ICR and PCXI, by the model's layout -----------------------------------

(defun tc-ie-mask (cpu)
  "The bit of ICR.IE."
  (declare (type tricore cpu))
  (if (>= (tricore-rev cpu) +rev-161+) +icr-ie-bit+ +icr-ie-bit-13+))

(defun tc-set-ie (cpu ie)
  (declare (type tricore cpu) (type (unsigned-byte 1) ie))
  (let ((m (tc-ie-mask cpu)))
    (declare (type (unsigned-byte 32) m))
    (setf (tricore-icr cpu)
          (if (= ie 1) (logior (tricore-icr cpu) m) (logandc2 (tricore-icr cpu) m))))
  0)

(defun tc-set-ccpn (cpu prio)
  (declare (type tricore cpu) (type (unsigned-byte 8) prio))
  (setf (tricore-icr cpu) (logior (logand (tricore-icr cpu) #xFFFFFF00) prio))
  0)

(defun tc-pcxi-ul-mask (cpu)
  (declare (type tricore cpu))
  (if (>= (tricore-rev cpu) +rev-161+) +pcxi-ul-bit+ +pcxi-ul-bit-13+))

(defun tc-make-pcxi (cpu link ul)
  "PCXI: PCPN = ICR.CCPN, PIE = ICR.IE, UL (1: an upper context), and the CSA link."
  (declare (type tricore cpu) (type (unsigned-byte 32) link) (type (unsigned-byte 1) ul))
  (let* ((new (>= (tricore-rev cpu) +rev-161+))
         (icr (tricore-icr cpu))
         (ccpn (logand icr +icr-ccpn-mask+)))
    (declare (type (unsigned-byte 32) icr ccpn))
    (logior (if new (ash ccpn +pcxi-pcpn-shift+) (ash ccpn +pcxi-pcpn-shift-13+))
            (cond ((= (logand icr (tc-ie-mask cpu)) 0) 0)
                  (new +pcxi-pie-bit+)
                  (t +pcxi-pie-bit-13+))
            (if (= ul 1) (tc-pcxi-ul-mask cpu) 0)
            (logand link +pcxi-pcx-mask+))))

(defun tc-icr-from-pcxi (cpu pcxi)
  "ICR.IE and ICR.CCPN from PCXI.PIE and PCXI.PCPN."
  (declare (type tricore cpu) (type (unsigned-byte 32) pcxi))
  (let ((new (>= (tricore-rev cpu) +rev-161+)))
    (tc-set-ie cpu (if new (bit-at pcxi 21) (bit-at pcxi 23)))
    (tc-set-ccpn cpu (if new (bit-field pcxi +pcxi-pcpn-shift+ 8) (bit-field pcxi +pcxi-pcpn-shift-13+ 8))))
  0)

;;; ---- Call depth counting, PSW.CDC [TC162ARCH] Vol. 1, 4.3 ------------------
;;;
;;; CDC is a run of ones, a zero, and a counter in the bits below: 0cccccc, 10ccccc, .. 1111110 (no counter:
;;; every call overflows). 1111111 turns counting off.

(defun tc-cdc-mask (cdc)
  "The mask of the counter in CDC."
  (declare (type (unsigned-byte 8) cdc))
  (cond ((< cdc #x40) #x3F) ((< cdc #x60) #x1F) ((< cdc #x70) #x0F)
        ((< cdc #x78) #x07) ((< cdc #x7C) #x03) ((< cdc #x7E) #x01) (t 0)))

(defun tc-cdc-full-p (psw)
  "Whether a call overflows the counter: it is on and all ones."
  (declare (type (unsigned-byte 32) psw))
  (let* ((cdc (logand psw #x7F)) (m (tc-cdc-mask cdc)))
    (declare (type (unsigned-byte 8) cdc m))
    (and (/= cdc #x7F) (= (logand cdc m) m))))

(defun tc-cdc-zero-p (psw)
  "The manual's cdc_zero(): the counter is off or 0."
  (declare (type (unsigned-byte 32) psw))
  (let ((cdc (logand psw #x7F)))
    (declare (type (unsigned-byte 8) cdc))
    (or (= cdc #x7F) (= (logand cdc (tc-cdc-mask cdc)) 0))))

;;; ---- Context Save Area (CSA) upper & lower context chain -------------------
;;;
;;; Upper context (16 words, PCXI.UL = 1):
;;;   +0 PCXI, +4 PSW, +8 A10, +12 A11, +16..+28 D8..D11, +32..+44 A12..A15, +48..+60 D12..D15
;;; Lower context (16 words, PCXI.UL = 0):
;;;   +0 PCXI, +4 A11, +8 A2,  +12 A3,  +16..+28 D0..D3,  +32..+44 A4..A7,   +48..+60 D4..D7

(defun tc-csa-ea (link)
  "Effective memory address of a CSA entry from a PCXI/FCX link word: seg[19:16]<<28 | off[15:0]<<6."
  (declare (type (unsigned-byte 32) link))
  (logior (ash (bit-field link 16 4) 28) (ash (bit-field link 0 16) 6)))

(defun tc-pcx-check (cpu ul)
  "Whether PCXI names a context of kind UL -> 1, or 0 with the CSU or CTYP trap posted."
  (declare (type tricore cpu) (type (unsigned-byte 1) ul))
  (let ((pcxi (tricore-pcxi cpu)))
    (cond ((= (logand pcxi +pcxi-pcx-mask+) 0) (tc-fault cpu +exc-ctx+ +tin-csu+))
          ((/= (b2i (/= (logand pcxi (tc-pcxi-ul-mask cpu)) 0)) ul) (tc-fault cpu +exc-ctx+ +tin-ctyp+))
          (t 1))))

(defmacro def-tc-ctx-ops (kind ul-bit first-slot slots)
  "TC-STORE-, TC-LOAD-, TC-SAVE- and TC-RESTORE-kind-CTX for the registers SLOTS, (offset place) from +8 on.
   FIRST-SLOT is the place of +4, which a load (LDLCX, LDUCX) leaves alone and a restore writes."
  (let ((store-fn (intern (format nil "TC-STORE-~A-CTX" kind) :isa.tricore))
        (load-fn  (intern (format nil "TC-LOAD-~A-CTX" kind) :isa.tricore))
        (save-fn  (intern (format nil "TC-SAVE-~A-CTX" kind) :isa.tricore))
        (rest-fn  (intern (format nil "TC-RESTORE-~A-CTX" kind) :isa.tricore)))
    `(progn
       (def-tc-semantics ,store-fn ((ea (unsigned-byte 32)))
         (with-isa (tricore)
           (set-mem 32 ea (tricore-pcxi cpu))
           (set-mem 32 (wrap 32 (+ ea 4)) ,first-slot)
           ,@(loop for (off place) in slots
                   collect `(set-mem 32 (wrap 32 (+ ea ,off)) ,place)))
         0)

       (def-tc-semantics ,load-fn ((ea (unsigned-byte 32)))
         (with-isa (tricore)
           ,@(loop for (off place) in slots
                   collect `(setf ,place (mem 32 (wrap 32 (+ ea ,off))))))
         0)

       (def-tc-semantics ,save-fn ()
         ;; FCU when the free list is empty; the use of LCX's area posts FCD for after the operation
         (let ((fcx (logand (tricore-fcx cpu) +pcxi-pcx-mask+)))
           (declare (type (unsigned-byte 32) fcx))
           (if (= fcx 0)
               (tc-fault cpu +exc-ctx+ +tin-fcu+)
               (let* ((ea (tc-csa-ea fcx))
                      (next-fcx (logand (with-isa (tricore) (mem 32 ea)) +pcxi-pcx-mask+)))
                 (declare (type (unsigned-byte 32) ea next-fcx))
                 (,store-fn cpu ea)
                 (setf (tricore-pcxi cpu) (tc-make-pcxi cpu fcx ,ul-bit)
                       (tricore-fcx cpu) next-fcx)
                 (when (= fcx (logand (tricore-lcx cpu) +pcxi-pcx-mask+))
                   (setf (tricore-syscon cpu) (logior (tricore-syscon cpu) +syscon-fcdsf+)
                         (tricore-fcd cpu) 1)))))
         0)

       (def-tc-semantics ,rest-fn ()
         (when (= (tc-pcx-check cpu ,ul-bit) 1)
           (let* ((link (logand (tricore-pcxi cpu) +pcxi-pcx-mask+))
                  (ea (tc-csa-ea link)))
             (declare (type (unsigned-byte 32) link ea))
             (with-isa (tricore)
               (setf (tricore-pcxi cpu) (mem 32 ea)
                     ,first-slot (mem 32 (wrap 32 (+ ea 4))))
               (,load-fn cpu ea)
               (set-mem 32 ea (tricore-fcx cpu)))
             (setf (tricore-fcx cpu) link)))
         0))))

;; +16..+60 of both contexts are twelve words: D[8..11] A[12..15] D[12..15], and D[0..3] A[4..7] D[4..7]
(defmacro def-tc-contexts (&rest specs)
  `(progn
     ,@(loop for (kind ul first w2 w3 low) in specs
             collect `(def-tc-ctx-ops ,kind ,ul ,first
                        ((8 (aref (tricore-a cpu) ,w2)) (12 (aref (tricore-a cpu) ,w3))
                         ,@(loop for (acc from) in `((tricore-d ,low) (tricore-a ,(+ low 4)) (tricore-d ,(+ low 4)))
                                 for base from 16 by 16
                                 append (loop for i below 4
                                              collect `(,(+ base (* 4 i)) (aref (,acc cpu) ,(+ from i))))))))))
(def-tc-contexts
  (upper 1 (tricore-psw cpu) 10 11 8)
  (lower 0 (aref (tricore-a cpu) 11) 2 3 0))

;;; ---- CALL, RET, RFE, BISR --------------------------------------------------

(def-tc-semantics tc-enter-call ()
  "What CALL, CALLA and CALLI do before they branch: count the call and save the upper context. The saved
   PSW has the count before the call, the new one the count with it. The caller looks at the trap posted."
  (let ((psw (tricore-psw cpu)))
    (declare (type (unsigned-byte 32) psw))
    (cond ((= (logand (tricore-fcx cpu) +pcxi-pcx-mask+) 0) (tc-fault cpu +exc-ctx+ +tin-fcu+))
          ((and (= (bit-at psw 7) 1) (tc-cdc-full-p psw)) (tc-fault cpu +exc-ctx+ +tin-cdo+))
          (t
           (setf (tricore-psw cpu) (logior psw #x80))
           (tc-save-upper-ctx cpu)
           (when (and (= (bit-at psw 7) 1) (/= (logand psw #x7F) #x7F))
             (setf (tricore-psw cpu) (+ (logior psw #x80) 1))))))
  0)

(defmacro do-tc-call (target)
  `(let ((to ,target) (ra (tricore-npc cpu)))
     (declare (type (unsigned-byte 32) to ra))
     (tc-enter-call cpu)
     (when (/= (tricore-exc cpu) 0) (return-from tc-sem 0))
     (set-a 11 ra)
     (branch-to to)))

(defmacro do-tc-ret ()
  '(let ((ra (logandc2 (ga 11) 1)) (psw (tricore-psw cpu)))
     (declare (type (unsigned-byte 32) ra psw))
     (when (and (= (bit-at psw 7) 1) (/= (logand psw #x7F) #x7F) (tc-cdc-zero-p psw))
       (tc-trap :context +tin-cdu+))
     (tc-restore-upper-ctx cpu)
     (when (/= (tricore-exc cpu) 0) (return-from tc-sem 0))
     ;; RET leaves PSW.RM as the callee set it; TC1.3 restores the whole word [QEMU-TRICORE] helper_ret
     (when (>= (tricore-rev cpu) +rev-131+)
       (setf (tricore-psw cpu) (logior (logand (tricore-psw cpu) #xFCFFFFFF) (logand psw #x03000000))))
     (branch-to ra)))

(defmacro do-tc-rfe ()
  '(let ((ra (logandc2 (ga 11) 1)) (psw (tricore-psw cpu)) (pcxi (tricore-pcxi cpu)))
     (declare (type (unsigned-byte 32) ra psw pcxi))
     (when (= (tc-pcx-check cpu 1) 0) (return-from tc-sem 0))
     (when (and (= (bit-at psw 7) 1) (not (tc-cdc-zero-p psw))) (tc-trap :context +tin-nest+))
     (tc-restore-upper-ctx cpu)
     (tc-icr-from-pcxi cpu pcxi)
     (end-block)
     (branch-to ra)))

(defmacro do-tc-bisr (prio)
  `(progn
     (tc-supervisor-only)
     (tc-save-lower-ctx cpu)
     (when (/= (tricore-exc cpu) 0) (return-from tc-sem 0))
     (tc-set-ccpn cpu (wrap 8 ,prio))
     (tc-set-ie cpu 1)
     (end-block)))

(deftricore sr.ret  (:doc "16-bit RET") (do-tc-ret))
(deftricore sys.ret (:doc "RET")        (do-tc-ret))
(deftricore sr.rfe  (:doc "16-bit RFE") (do-tc-rfe))
(deftricore sys.rfe (:doc "RFE")        (do-tc-rfe))
(deftricore sc.bisr (:doc "16-bit BISR const8") (do-tc-bisr const8))
(deftricore rc.bisr (:doc "BISR const9")        (do-tc-bisr const9))

;;; ---- CSFR instructions -----------------------------------------------------

;; an undefined register reads as undefined data ([TC162ARCH] Vol. 1, 3.11); it is 0 here
(deftricore rlc.mfcr (:doc "MFCR D[c], const16")
  (set-d d (if (= (tc-csfr-class cpu const16) 0) 0 (tc-csfr-read cpu const16))))

(defun tc-write-dbgsr (cpu val)
  "A software write of DBGSR: PEVT and SUSP, and HALT[0] when the mask bit HALT[1] is written as 1; it can
   be set only while DE is 1. The other fields are the debug hardware's."
  (declare (type tricore cpu) (type (unsigned-byte 32) val))
  (let* ((old (tc-dbgsr))
         (halt (cond ((= (bit-at val 2) 0) (bit-at old 1))
                     ((= (bit-at val 1) 0) 0)
                     ((= (bit-at old 0) 1) 1)
                     (t (bit-at old 1)))))
    (declare (type (unsigned-byte 32) old) (type (unsigned-byte 1) halt))
    (setf (tc-dbgsr) (logior (logand old #xFFFFFF6D) (logand val #x90) (ash halt 1)))
    halt))

(deftricore rlc.mtcr (:doc "MTCR const16, D[a]")
  (tc-supervisor-only)
  (let ((class (tc-csfr-class cpu const16))
        (no (tc-csfr-refused cpu const16 (gd s1))))
    (declare (type (unsigned-byte 8) class no))
    (end-block)
    (cond ((/= no 0) (refuse no))
          ((and (= const16 #xFD00) (= class 1))
           (when (= (tc-write-dbgsr cpu (gd s1)) 1) (raise :debug)))
          ((or (= class 1)
               (and (= class 2) (= (logand (tricore-endinit cpu) 1) 0))
               (and (= class 3) (= (logand (tricore-endinit cpu) 2) 0)))
           (tc-csfr-write cpu const16 (gd s1)))
          ;; SYSCON.FCDSF alone is outside SAFETY_ENDINIT; other protected writes leave the register
          ((= const16 #xFE14)
           (setf (tricore-syscon cpu) (logior (logandc2 (tricore-syscon cpu) 1) (logand (gd s1) 1))))
          (t nil))))

;;; ---- CSA context instructions ----------------------------------------------

(deftricore sys.svlcx (:doc "SVLCX") (tc-save-lower-ctx cpu))
(deftricore sys.rslcx (:doc "RSLCX") (tc-restore-lower-ctx cpu))

(defmacro tc-ctx-ea (ea access)
  "EA for a context of 16 words: 64-byte aligned, and not in a peripheral segment (MEM)."
  `(let ((e ,ea))
     (declare (type (unsigned-byte 32) e))
     (when (>= (ash e -28) 14) (tc-trap :illegal +tin-mem+))
     (tc-check e 512 64 ,access)
     e))

(defmacro def-tc-ctx-insns (&rest specs)
  `(progn
     ,@(loop for (op fn access) in specs
             collect `(deftricore ,(tc-name :abs op) (:doc ,(format nil "~A off18" op))
                        (,fn cpu (tc-ctx-ea (tc-abs18) ,access)))
             collect `(deftricore ,(tc-name :bo op '-shortoff) (:doc ,(format nil "~A A[b], off10" op))
                        (,fn cpu (tc-ctx-ea (tc-ea (ga s2) (tc-off10)) ,access))))))
(def-tc-ctx-insns
  (ldlcx tc-load-lower-ctx 0) (stlcx tc-store-lower-ctx 1)
  (lducx tc-load-upper-ctx 0) (stucx tc-store-upper-ctx 1))

;;; ---- Interrupt enable, synchronisation, traps ------------------------------

(deftricore sys.enable (:doc "ENABLE")
  (tc-user1-or-supervisor) (tc-set-ie cpu 1) (end-block))
(deftricore sys.disable (:doc "DISABLE")
  (tc-user1-or-supervisor) (tc-set-ie cpu 0) (end-block))
(deftricore sys.disable-d (:since :tc16) (:doc "DISABLE D[a]: D[a] <- ICR.IE")
  (tc-user1-or-supervisor)
  (set-d s1d (b2i (/= (logand (tricore-icr cpu) (tc-ie-mask cpu)) 0)))
  (tc-set-ie cpu 0)
  (end-block))
(deftricore sys.restore (:since :tc16) (:doc "RESTORE D[a]: ICR.IE <- D[a][0]")
  (tc-user1-or-supervisor) (tc-set-ie cpu (logand (gd s1d) 1)) (end-block))

(deftricore sys.wait (:since :tc161) (:doc "WAIT until the next enabled interrupt or asynchronous event")
  (setf (tricore-waiting cpu) 1)
  (end-block))

(deftricore sys.dsync (:doc "DSYNC") (order-accesses :ll :ls :ss :sl) (end-block))
(deftricore sys.isync (:doc "ISYNC") (order-accesses :ll :ls :ss :sl) (end-block))

(deftricore sys.rstv (:doc "RSTV") (setf (tricore-psw cpu) (logand (tricore-psw cpu) #x87FFFFFF)))
(deftricore sys.trapv (:doc "TRAPV")
  (when (= (bit-at (tricore-psw cpu) 30) 1) (tc-trap :overflow +tin-ovf+)))
(deftricore sys.trapsv (:doc "TRAPSV")
  (when (= (bit-at (tricore-psw cpu) 29) 1) (tc-trap :overflow +tin-sovf+)))
(deftricore rc.syscall (:doc "SYSCALL const9") (tc-trap :syscall (wrap 8 const9)))

;;; ---- Debug [TC162ARCH] Vol. 1, chapter 12 ----------------------------------

(def-tc-semantics tc-take-breakpoint ((ret (unsigned-byte 32)))
  "The breakpoint trap, 12.4.5: the debug context at DCX, and the monitor at DMS."
  (let ((dcx (tc-dcx)) (psw (tricore-psw cpu)))
    (declare (type (unsigned-byte 32) dcx psw))
    (with-isa (tricore)
      (set-mem 32 dcx (tricore-pcxi cpu))
      (set-mem 32 (wrap 32 (+ dcx 4)) psw)
      (set-mem 32 (wrap 32 (+ dcx 8)) (aref (tricore-a cpu) 10))
      (set-mem 32 (wrap 32 (+ dcx 12)) (aref (tricore-a cpu) 11)))
    (setf (aref (tricore-a cpu) 11) ret)
    (when (= (bit-at psw 9) 0) (setf (aref (tricore-a cpu) 10) (tricore-isp cpu)))
    (setf (tricore-pcxi cpu)
          (logior (tc-make-pcxi cpu (tricore-pcxi cpu) 0) (logand (tricore-pcxi cpu) (tc-pcxi-ul-mask cpu)))
          ;; PRS 0, IO 2, GW 0, IS 1, CDE 0, CDC 0
          (tricore-psw cpu) (logior (logand psw #xFFFF4000) #xA00)
          (tc-dbgtcr) 1)
    (tc-set-ie cpu 0))
  0)

(defmacro do-tc-debug ()
  "DEBUG: nothing while the core debug is off, else the action of SWEVT. BBM 0 is a break after the
   instruction, so its breakpoint trap returns past it."
  '(when (= (bit-at (tc-dbgsr) 0) 1)
     (let* ((ev (tc-swevt)) (action (logand ev 7)) (st (tc-dbgsr)))
       (declare (type (unsigned-byte 32) ev action st))
       (end-block)
       (when (>= action 4) (refuse +refused-break-interrupt+))
       (when (/= action 0)
         ;; EVTSRC 2 (SWEVT), PREVSUSP <- SUSP, SUSP <- SWEVT.SUSP
         (setf (tc-dbgsr) (logior (logand st #xFFFFE0AF) (ash 2 8) (ash (bit-at st 4) 6) (ash (bit-at ev 5) 4))))
       (cond ((= action 2)
              (setf (tc-dbgsr) (logior (tc-dbgsr) 2))
              (raise :debug))
             ((and (= action 3) (= (logand (tc-dbgtcr) 1) 0))
              (tc-take-breakpoint cpu (if (= (bit-at ev 3) 1) (insn-pc) (tricore-npc cpu)))
              (branch-to (logandc2 (tc-dms) 1)))
             (t nil)))))
(deftricore sr.debug  (:doc "16-bit DEBUG") (do-tc-debug))
(deftricore sys.debug (:doc "DEBUG")        (do-tc-debug))

(deftricore sys.rfm (:doc "RFM: return from the debug monitor")
  (tc-supervisor-only)
  (when (= (bit-at (tc-dbgsr) 0) 1)
    (let ((ra (logandc2 (ga 11) 1)) (dcx (tc-dcx)))
      (declare (type (unsigned-byte 32) ra dcx))
      (tc-icr-from-pcxi cpu (tricore-pcxi cpu))
      (setf (tricore-pcxi cpu) (mem 32 dcx)
            (tricore-psw cpu) (mem 32 (wrap 32 (+ dcx 4)))
            (aref (tricore-a cpu) 10) (mem 32 (wrap 32 (+ dcx 8)))
            (aref (tricore-a cpu) 11) (mem 32 (wrap 32 (+ dcx 12)))
            (tc-dbgtcr) 0)
      (end-block)
      (branch-to ra))))
