;;;; loop.lisp - TI TMS320C64x+ software pipelined loop buffer (SPLOOP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TIC6X-CPU] chapter 7. The body of the loop is one iteration of DYNLEN cycles; the
;;;; buffer keeps the instructions of each of its cycles and starts it again every II cycles.
;;;; As in the hardware, each cycle C of the body is valid or not. In a cycle whose number
;;;; within the stage is LBC the valid cycles C = LBC, LBC + II, ... of the body run beside
;;;; the packet from program memory. Loading (or reloading) makes them valid in order; draining
;;;; makes them invalid in order. An invocation that drains (LP-OLD) and the reloaded one after
;;;; it (LP-LIVE) may overlap, so there are two of each.

(in-package :isa.c6x)

;;; ---- The instructions ----

(defc6xfn sploop-start (kind ii creg z)
  "KIND 1 SPLOOP, 2 SPLOOPD, 3 SPLOOPW."
  (when (or (/= (c6x-lp-on cpu) 0) (> ii 14)) (raise :loop))
  (let* ((again (if (and (/= (c6x-lp-back cpu) 0) (/= (logand (reg cr +cr-tsr+) +tsr-splx+) 0)) 1 0))
         ;; Back from an interrupt SPLOOPD tests ILC at once, as SPLOOP does.
         (kind (if (and (= again 1) (= kind 2)) 1 kind))
         (ilc (reg cr +cr-ilc+))
         (age (wrap 32 (- (c6x-cycle cpu) (c6x-lp-ilc-at cpu)))))
    (when (and (= kind 1) (>= age 1) (<= age 3)) (raise :loop))
    (setf (c6x-lp-on cpu) 2 (c6x-lp-kind cpu) kind (c6x-lp-ii cpu) ii
          (c6x-lp-creg cpu) creg (c6x-lp-z cpu) z
          (c6x-lp-hist cpu) (if (= (mcall pred-ok creg z) 1) 31 0)
          (c6x-lp-pc cpu) (c6x-epc cpu)
          (c6x-lp-again cpu) again
          (c6x-lp-cyc cpu) 0 (c6x-lp-lbc cpu) 0 (c6x-lp-live cpu) 0
          (c6x-lp-fill cpu) 1 (c6x-lp-fc cpu) 0 (c6x-lp-into cpu) 0 (c6x-lp-dynlen cpu) 0
          (c6x-lp-drain cpu) 0 (c6x-lp-dc cpu) 0 (c6x-lp-olbc cpu) 0 (c6x-lp-old cpu) 0
          (c6x-lp-delay cpu) 0 (c6x-lp-kr cpu) 0 (c6x-lp-wait cpu) 0 (c6x-lp-rl cpu) 0
          (c6x-lp-intd cpu) 0 (c6x-lp-off cpu) 0
          (c6x-lp-act cpu) (if (and (= kind 1) (= ilc 0)) 2 1))
    (when (and (= kind 1) (/= ilc 0)) (set-reg cr +cr-ilc+ (- ilc 1)))
    0))

;; The condition says whether the loop is reloaded, or for SPLOOPW goes on: it does not
;; predicate the instruction.
(defc6x sploop.nfu (:doc "[cond] sploop ii" :always (mcall sploop-start 1 (+ cstb 1) creg z)))
(defc6x sploopd.nfu (:doc "[cond] sploopd ii" :always (mcall sploop-start 2 (+ cstb 1) creg z)))
(defc6x sploopw.nfu (:doc "[cond] sploopw ii"
                     :always (progn (when (= creg 0) (raise :illegal))
                                    (mcall sploop-start 3 (+ cstb 1) creg z))))

(defun c6x-fetch-delay (ii field)
  "FSTG * II + FCYC of SPKERNEL's field: the stage from its high end, bits reversed (table 3-29)."
  (declare (type (unsigned-byte 32) ii field))
  (let ((bits (cond ((= ii 1) 0) ((= ii 2) 1) ((<= ii 4) 2) ((<= ii 8) 3) (t 4))) (stage 0) (i 0))
    (declare (type (unsigned-byte 32) bits stage i))
    (loop while (< i (- 6 bits)) do
      (setq stage (logior stage (ash (logand (ash field (- (- 5 i))) 1) i))
            i (+ i 1)))
    (wrap 32 (+ (* stage ii) (logand field (- (ash 1 bits) 1))))))

(defun c6x-kernel (cpu delay reload)
  "The packet is the last of the body. Outside a loop that loads it is a NOP."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) delay reload))
  (when (and (= (c6x-lp-on cpu) 1) (= (c6x-lp-fill cpu) 1) (= (c6x-lp-dynlen cpu) 0))
    (setf (c6x-lp-dynlen cpu) (+ (c6x-lp-fc cpu) 1)
          (c6x-lp-delay cpu) delay
          (c6x-lp-kr cpu) reload))
  0)
(defc6x spkernel.nfu_2 (:doc "spkernel fstg, fcyc") (c6x-kernel cpu (c6x-fetch-delay (c6x-lp-ii cpu) fstgfcyc) 0))
(defc6x spkernelr.nfu (:doc "spkernelr") (c6x-kernel cpu 0 1))

;; Mask bits: L1 L2 S1 S2 D1 D2 M1 M2 from bit 0.
(defc6x spmask.nfu (:doc "spmask units")
  (when (/= (c6x-lp-on cpu) 0) (setf (c6x-lp-mask cpu) mask)))
(defc6x spmaskr.nfu (:doc "spmaskr units (and reload in the next cycle)")
  (when (/= (c6x-lp-on cpu) 0)
    (setf (c6x-lp-mask cpu) mask)
    (when (/= (c6x-lp-wait cpu) 0) (setf (c6x-lp-rl cpu) 1))))

;;; ---- One cycle of the buffer ----

(defc6xfn loop-begin ()
  "The start of a cycle: read the condition, enable the next reloaded cycle, drain the next one."
  (setf (c6x-lp-mask cpu) 0)
  (when (= (c6x-lp-on cpu) 1)
    (setf (c6x-lp-hist cpu) (logand (logior (ash (c6x-lp-hist cpu) 1)
                                            (mcall pred-ok (c6x-lp-creg cpu) (c6x-lp-z cpu)))
                                    31))
    (when (and (= (c6x-lp-fill cpu) 2) (< (c6x-lp-fc cpu) (c6x-lp-dynlen cpu)) (/= (c6x-lp-act cpu) 2))
      (c6x-loop-valid cpu (c6x-lp-fc cpu)))
    (when (/= (c6x-lp-drain cpu) 0)
      (setf (c6x-lp-old cpu)
            (logand (c6x-lp-old cpu)
                    (logxor (ash (the (unsigned-byte 64) 1) (min (c6x-lp-dc cpu) 63)) #xFFFFFFFFFFFFFFFF)))))
  0)

(defc6xfn loop-fetches ()
  "1 if packets come from program memory in this cycle (7.12)."
  (let ((fill (c6x-lp-fill cpu)) (dynlen (c6x-lp-dynlen cpu)) (dc (c6x-lp-dc cpu)))
    (cond
      ((/= (c6x-lp-on cpu) 1) 1)
      ((and (= fill 1) (= dynlen 0)) 1)
      ((and (= fill 2) (< (c6x-lp-fc cpu) dynlen) (= (c6x-lp-off cpu) 0)) 1)
      ((or (/= (c6x-lp-act cpu) 0) (/= (c6x-lp-intd cpu) 0)) 0)
      ((= (c6x-lp-drain cpu) 0) (c6x-lp-wait cpu))
      ((and (>= dc (c6x-lp-delay cpu)) (< (+ dc (c6x-lp-ii cpu)) dynlen)) 1)
      (t 0))))

(defc6xfn loop-fault ()
  (mcall loop-idle)
  (mcall note-exception +exc-loop+))

(defc6xfn loop-reload ()
  "The buffer starts again in the next cycle, with ILC from RILC (7.9.6)."
  (let ((rilc (reg cr +cr-rilc+))
        (age (wrap 32 (- (c6x-cycle cpu) 1 (c6x-lp-rilc-at cpu)))))
    (setf (c6x-lp-act cpu) (if (= rilc 0) 2 1)
          (c6x-lp-live cpu) 0 (c6x-lp-lbc cpu) 0
          (c6x-lp-fill cpu) 2 (c6x-lp-fc cpu) 0 (c6x-lp-into cpu) 0
          (c6x-lp-wait cpu) 0 (c6x-lp-rl cpu) 0 (c6x-lp-off cpu) 0)
    (when (/= rilc 0) (set-reg cr +cr-ilc+ (- rilc 1)))
    (when (and (>= age 1) (<= age 3)) (mcall loop-fault))
    0))

(defc6xfn loop-over ()
  "The last iteration has started: reload now, when the program says so, or not at all."
  (setf (c6x-lp-act cpu) 0)
  ;; The condition four cycles before the boundary decides.
  (when (and (/= (c6x-lp-creg cpu) 0) (/= (logand (c6x-lp-hist cpu) 16) 0))
    (if (and (= (c6x-lp-kr cpu) 1) (= (c6x-lp-fill cpu) 0))
        (mcall loop-reload)
        (setf (c6x-lp-wait cpu) 1)))
  0)

(defun c6x-loop-drain (cpu)
  "The valid cycles of the body drain from the next cycle on; what still loads joins them."
  (declare (type c6x-cpu cpu))
  (setf (c6x-lp-old cpu) (c6x-lp-live cpu)
        (c6x-lp-live cpu) 0 (c6x-lp-act cpu) 0
        (c6x-lp-olbc cpu) 0 (c6x-lp-dc cpu) 0 (c6x-lp-drain cpu) 1
        (c6x-lp-into cpu) (if (/= (c6x-lp-fill cpu) 0) 1 0))
  0)

(defc6xfn loop-boundary ()
  "The end of a stage of the invocation that is not draining."
  (let* ((ii (c6x-lp-ii cpu)) (ilc (reg cr +cr-ilc+)) (while (if (= (c6x-lp-kind cpu) 3) 1 0))
         (early (if (and (/= (c6x-lp-kind cpu) 1) (< (c6x-lp-cyc cpu) 4)) 1 0)))
    (cond
      ;; An invocation of no iterations passes as nops up to its last stage boundary.
      ((= (c6x-lp-act cpu) 2) (when (= (c6x-lp-fill cpu) 0) (mcall loop-over)))
      ((= early 1) nil)
      ;; SPLOOPW ends without an epilog when the condition was false three cycles before.
      ((and (= while 1) (= (logand (c6x-lp-hist cpu) 8) 0)) (mcall loop-idle))
      ((and (= while 0) (= ilc 0))
       (if (/= (c6x-lp-drain cpu) 0)
           (mcall loop-fault)
           (progn (c6x-loop-drain cpu) (mcall loop-over))))
      ;; An interrupt drains the loop first, if enough iterations are left to start it again.
      ((and (= (c6x-lp-fill cpu) 0) (= (c6x-lp-drain cpu) 0) (= (c6x-lp-wait cpu) 0)
            (or (= while 1) (>= (* ilc ii) (c6x-lp-dynlen cpu)))
            (/= (mcall pending-interrupt) 0))
       (c6x-loop-drain cpu)
       (setf (c6x-lp-intd cpu) 1))
      ((= while 0) (set-reg cr +cr-ilc+ (- ilc 1))))
    0))

(defc6xfn loop-drained ()
  "The epilog is over."
  (setf (c6x-lp-drain cpu) 0 (c6x-lp-old cpu) 0 (c6x-lp-into cpu) 0)
  (when (/= (c6x-lp-intd cpu) 0)
    (let ((m (mcall pending-interrupt)))
      ;; The return address is SPLOOP's packet, and SPLX in the saved TSR says why.
      (if (/= m 0)
          (progn (setf (c6x-lp-on cpu) 0 (c6x-pc cpu) (c6x-lp-pc cpu)) (mcall take-interrupt m))
          (mcall loop-idle))))
  0)

(defc6xfn loop-end ()
  "The end of a cycle in which the loop buffer is active."
  (cond
    ((= (c6x-lp-on cpu) 2)                     ; the cycle of SPLOOP itself
     (setf (c6x-lp-on cpu) 1)
     (set-reg cr +cr-tsr+ (logior (reg cr +cr-tsr+) +tsr-splx+)))
    ((= (c6x-lp-on cpu) 1)
     (let ((ii (c6x-lp-ii cpu)) (boundary 0))
       (declare (type (unsigned-byte 32) boundary))
       (setf (c6x-lp-cyc cpu) (min 7 (+ (c6x-lp-cyc cpu) 1)))
       (when (/= (c6x-lp-fill cpu) 0)
         ;; What was loaded in this cycle is valid from the next one on.
         (when (and (= (c6x-lp-fill cpu) 1) (/= (c6x-lp-act cpu) 2)
                    (or (= (c6x-lp-dynlen cpu) 0) (< (c6x-lp-fc cpu) (c6x-lp-dynlen cpu))))
           (c6x-loop-valid cpu (c6x-lp-fc cpu)))
         (setf (c6x-lp-fc cpu) (+ (c6x-lp-fc cpu) 1))
         ;; Loading lasts to the end of its last stage.
         (when (and (/= (c6x-lp-dynlen cpu) 0) (>= (c6x-lp-fc cpu) (c6x-lp-dynlen cpu))
                    (= (rem (c6x-lp-fc cpu) ii) 0))
           (setf (c6x-lp-fill cpu) 0)))
       (when (/= (c6x-lp-drain cpu) 0)
         (setf (c6x-lp-dc cpu) (+ (c6x-lp-dc cpu) 1)
               (c6x-lp-olbc cpu) (rem (+ (c6x-lp-olbc cpu) 1) ii)))
       (setf (c6x-lp-lbc cpu) (+ (c6x-lp-lbc cpu) 1))
       (when (= (c6x-lp-lbc cpu) ii) (setq boundary 1) (setf (c6x-lp-lbc cpu) 0))
       (cond
         ((and (= (c6x-lp-fill cpu) 1) (= (c6x-lp-dynlen cpu) 0) (>= (c6x-lp-fc cpu) 48))
          (mcall loop-fault))
         ;; SPLOOPW still tests its condition while it drains for an interrupt.
         ((and (/= (c6x-lp-intd cpu) 0) (= (c6x-lp-kind cpu) 3) (= (c6x-lp-olbc cpu) 0)
               (= (logand (c6x-lp-hist cpu) 8) 0))
          (mcall loop-idle))
         (t
          (when (and (= boundary 1) (/= (c6x-lp-act cpu) 0)) (mcall loop-boundary))
          (when (and (= (c6x-lp-on cpu) 1) (/= (c6x-lp-wait cpu) 0) (= (c6x-lp-fill cpu) 0)
                     (or (= (c6x-lp-rl cpu) 1) (= (c6x-lp-kr cpu) 1)))
            (mcall loop-reload))
          (when (and (= (c6x-lp-on cpu) 1) (/= (c6x-lp-drain cpu) 0) (/= (c6x-lp-dynlen cpu) 0)
                     (>= (+ (c6x-lp-dc cpu) ii) (c6x-lp-dynlen cpu))
                     (or (= (c6x-lp-into cpu) 0) (= (c6x-lp-fill cpu) 0)))
            (mcall loop-drained))
          (when (and (= (c6x-lp-on cpu) 1) (= (c6x-lp-act cpu) 0) (= (c6x-lp-drain cpu) 0)
                     (= (c6x-lp-fill cpu) 0) (= (c6x-lp-wait cpu) 0))
            (mcall loop-idle))))))
    (t 0))
  0)
