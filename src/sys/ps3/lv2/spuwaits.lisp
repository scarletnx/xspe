;;;; spuwaits.lisp - SPU wait-turn proof and multi-line wait: one turn proved, the others counted or slept.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Written by hand, for the SPU alone: the cycle finder, the places' backoff, the lines read and the clock's rule. Wanted
;;;; is DEFINE-WAIT-TURN with its state by unit, memory that is read as an input, and a declared clock (#6839).
;;;;
;;;; An SPU with no work often polls main memory via MFC GET into a local-store buffer and reads its
;;;; decrementer once per turn across calls and several blocks. Following core/waitturn.lisp (Brent's
;;;; cycle finder and per-PC exponential backoff, kept per SPU slot so host threads never collide):
;;;;   - Each SPU instruction's classification and GPR read/write slots are derived directly from
;;;;     isa.spu's DEFINSN bodies at compile time (no hardcoded opcodes).
;;;;   - A GET is a read: each 128-byte main-memory line read is recorded with its bytes; local-store
;;;;     regions written by GETs are saved before the first overwrite and compared at turn end.
;;;;     PUTs, DMA list commands, mailbox/signal/event channel accesses, and LS store instructions
;;;;     refuse the proof with an explicit reason; channels 16-23 and tag-status waits do not.
;;;;   - Decrementer reads (SPU_RdDec) are allowed in one form: a single read per turn whose value is
;;;;     only kept (or copied / unsigned wrap-checked against the previous turn's value via clgt/bg),
;;;;     excluded from end-of-turn register equality and bounding the sleep deadline before the
;;;;     decrementer passes 0; any other use refuses the proof.
;;;;   - Deterministic scheduler: remaining whole turns in the slice are counted bit-exact.
;;;;   - Host threads: the slot compares its watched 128-byte lines directly for concplan's
;;;;     sched-conc-sync-spin-budget, then enters a bounded sleep on *spu-line-watch* woken immediately
;;;;     by line-stored / bytes-stored / spu-shared-line / spu-far-wrote / spu-ls-external-wrote /
;;;;     spu-wake / kernel stop / decrementer deadline; direct local-store helpers (spu-ls-put*,
;;;;     spu-ls-from-mem) note the generation bump and plain PPU/RSX stores are picked up on the
;;;;     next <= 1 ms bounded recheck.

(in-package :sys.ps3.lv2)

(defconstant +spu-wait-most+ 2048)         ; max instructions per proof attempt (multi-call / multi-GET loops)
(defconstant +spu-wait-places+ 256)        ; per-slot PC table size (power of 2)
(defconstant +spu-wait-max-lines+ 16)      ; max distinct 128-byte watched lines per slot (= +spu-line-watch-max+)
(defconstant +spu-wait-max-ls-spans+ 32)   ; max saved LS ranges per turn
(defconstant +spu-wait-ls-buf-bytes+ 2048) ; max unique LS bytes saved per turn (16 * 128B)

;; Refusal reasons (0 = proved / none; 1..10 = why refused)
(defconstant +spu-wait-why-none+ 0)
(defconstant +spu-wait-why-ls-store+ 1)
(defconstant +spu-wait-why-put+ 2)
(defconstant +spu-wait-why-dma-list+ 3)
(defconstant +spu-wait-why-channel+ 4)
(defconstant +spu-wait-why-dec-use+ 5)
(defconstant +spu-wait-why-stop+ 6)
(defconstant +spu-wait-why-limit+ 7)
(defconstant +spu-wait-why-lines+ 8)
(defconstant +spu-wait-why-mem-changed+ 9)
(defconstant +spu-wait-why-budget+ 10)
(defconstant +spu-wait-why-max+ 11)

;; Packed instruction classification in *spu-wait-insn-info*:
;;   bits 0..3:  kind (+spu-wi-*+)
;;   bits 4..7:  4-bit mask of 7-bit register slots read as GPRs (slot s = bits [7*s .. 7*s+6])
;;   bits 8..10: 3-bit slot written as GPR (0..3), or 4 = none
(defconstant +spu-wi-refuse+ 0)
(defconstant +spu-wi-ok+ 1)
(defconstant +spu-wi-ls-store+ 2)
(defconstant +spu-wi-rdch+ 3)
(defconstant +spu-wi-wrch+ 4)
(defconstant +spu-wi-rchcnt+ 5)
(defconstant +spu-wi-copy-imm0+ 6)  ; ori / ai (pure copy when i10 == 0)
(defconstant +spu-wi-copy-rr+ 7)    ; or / and (pure copy when ra == rb)
(defconstant +spu-wi-wrap-clgt+ 8)  ; clgt rt, ra, rb (unsigned ra > rb)
(defconstant +spu-wi-wrap-bg+ 9)    ; bg rt, ra, rb (unsigned rb >= ra)
(defconstant +spu-wi-event-br+ 10)  ; bisled (reads pending events)

;;; ---- Compile-time instruction table derived from isa.spu DEFINSNs ----------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spu-wait-expand-form (x)
    "Expand ISA.SPU's own macros in X, keeping reg/set-reg/mem/set-mem/spu-stop/spu-halt/channel calls."
    (cond ((or (atom x) (eq (car x) 'quote)) x)
          ((and (symbolp (car x))
                (eq (symbol-package (car x)) (find-package :isa.spu))
                (macro-function (car x))
                (not (member (symbol-name (car x)) '("SPU-STOP" "SPU-HALT") :test #'string=)))
           (spu-wait-expand-form (macroexpand-1 x)))
          ((member (car x) '(let let*))
           (list* (car x)
                  (mapcar (lambda (b) (if (consp b) (list (first b) (spu-wait-expand-form (second b))) b))
                          (second x))
                  (mapcar #'spu-wait-expand-form (cddr x))))
          ((eq (car x) 'declare) x)
          ((eq (car x) 'cond)
           (cons 'cond (mapcar (lambda (c) (mapcar #'spu-wait-expand-form c)) (cdr x))))
          ((eq (car x) 'case)
           (list* 'case (spu-wait-expand-form (second x))
                  (mapcar (lambda (c) (cons (first c) (mapcar #'spu-wait-expand-form (cdr c)))) (cddr x))))
          ((eq (car x) 'lambda)
           (list* 'lambda (second x) (mapcar #'spu-wait-expand-form (cddr x))))
          (t (cons (car x) (mapcar #'spu-wait-expand-form (cdr x))))))

  (defun spu-wait-field-slot (insn sym)
    "Map GPR field symbol SYM of INSN to its 7-bit slot index (0..3 for bit positions 0, 7, 14, 21), or NIL."
    (when (symbolp sym)
      (let ((f (find (symbol-name sym) (insn-fields insn)
                     :key (lambda (x) (symbol-name (first x))) :test #'string=)))
        (when (and f (= (third f) 7) (= (mod (second f) 7) 0))
          (floor (second f) 7)))))

  (defun spu-wait-classify-insn (insn)
    "Derive packed u16 (kind | read-slots<<4 | write-slot<<8) from INSN's DEFINSN body and fields."
    (let* ((body (mapcar #'spu-wait-expand-form (insn-body insn)))
           (name (symbol-name (insn-name insn)))
           (has-set-mem nil)
           (has-rdch nil)
           (has-wrch nil)
           (has-rchcnt nil)
           (has-evbr nil)
           (has-stop nil)
           (read-mask 0)
           (write-slot 4))
      (labels ((walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote)) nil)
                       ((eq (car x) 'declare) nil)
                       ((eq (car x) 'cond)
                        (dolist (c (cdr x)) (mapc #'walk c)))
                       ((eq (car x) 'case)
                        (walk (second x))
                        (dolist (c (cddr x)) (mapc #'walk (cdr c))))
                       ((member (car x) '(let let*))
                        (dolist (b (second x)) (when (consp b) (walk (second b))))
                        (mapc #'walk (cddr x)))
                       ((eq (car x) 'lambda)
                        (mapc #'walk (cddr x)))
                       ((eq (car x) 'core::set-mem)
                        (setq has-set-mem t)
                        (mapc #'walk (cdr x)))
                       ((and (symbolp (car x)) (string= (symbol-name (car x)) "SET-MEM"))
                        (setq has-set-mem t)
                        (mapc #'walk (cdr x)))
                       ((and (symbolp (car x)) (string= (symbol-name (car x)) "SPU-CHAN-READ"))
                        (setq has-rdch t)
                        (mapc #'walk (cdr x)))
                       ((and (symbolp (car x)) (string= (symbol-name (car x)) "SPU-CHAN-WRITE"))
                        (setq has-wrch t)
                        (mapc #'walk (cdr x)))
                       ((and (symbolp (car x)) (string= (symbol-name (car x)) "SPU-CHAN-COUNT"))
                        (setq has-rchcnt t)
                        (mapc #'walk (cdr x)))
                       ((and (symbolp (car x)) (string= (symbol-name (car x)) "SPU-EVENT-PENDING"))
                        (setq has-evbr t)
                        (mapc #'walk (cdr x)))
                       ((and (symbolp (car x)) (member (symbol-name (car x)) '("SPU-STOP" "SPU-HALT") :test #'string=))
                        (setq has-stop t))
                       ((and (symbolp (car x)) (string= (symbol-name (car x)) "REG")
                             (symbolp (second x)) (string= (symbol-name (second x)) "GPR"))
                        (let ((s (spu-wait-field-slot insn (third x))))
                          (unless s
                            (error "spu-wait-classify-insn: ~A reads non-7-bit-field GPR ~S" name (third x)))
                          (setq read-mask (logior read-mask (ash 1 s))))
                        (mapc #'walk (cdddr x)))
                       ((and (symbolp (car x)) (string= (symbol-name (car x)) "SET-REG")
                             (symbolp (second x)) (string= (symbol-name (second x)) "GPR"))
                        (let ((s (spu-wait-field-slot insn (third x))))
                          (unless s
                            (error "spu-wait-classify-insn: ~A writes non-7-bit-field GPR ~S" name (third x)))
                          (setq write-slot s))
                        (mapc #'walk (cdddr x)))
                       (t (mapc #'walk (cdr x))))))
        (mapc #'walk body))
      (let ((kind (cond (has-set-mem +spu-wi-ls-store+)
                        (has-rdch +spu-wi-rdch+)
                        (has-wrch +spu-wi-wrch+)
                        (has-rchcnt +spu-wi-rchcnt+)
                        (has-evbr +spu-wi-event-br+)
                        (has-stop +spu-wi-refuse+)
                        ((member name '("ORI" "AI") :test #'string=) +spu-wi-copy-imm0+)
                        ((member name '("OR" "AND") :test #'string=) +spu-wi-copy-rr+)
                        ((string= name "CLGT") +spu-wi-wrap-clgt+)
                        ((string= name "BG") +spu-wi-wrap-bg+)
                        (t +spu-wi-ok+))))
        (logior kind (ash read-mask 4) (ash write-slot 8))))))

(defmacro define-spu-wait-table ()
  (let* ((insns (isa-insn-list 'isa.spu::spu))
         (n (1+ (reduce #'max insns :key #'insn-index :initial-value 0)))
         (arr (make-array n :element-type '(unsigned-byte 16) :initial-element 0)))
    (dolist (i insns)
      (setf (aref arr (insn-index i)) (spu-wait-classify-insn i)))
    `(progn
       (defconstant +spu-wait-insn-n+ ,n)
       (declaim (type (simple-array (unsigned-byte 16) (,n)) *spu-wait-insn-info*))
       (defparameter *spu-wait-insn-info*
         (let ((v (make-array ,n :element-type '(unsigned-byte 16) :initial-element 0)))
           ,@(loop for k below n
                   when (/= (aref arr k) 0)
                   collect `(setf (aref v ,k) ,(aref arr k)))
           v)))))

(define-spu-wait-table)

;;; ---- Per-slot state and statistics (excluded from save states via define-run-variables) ------

(declaim (type (unsigned-byte 8) *spu-idle-skip*)
         (type (unsigned-byte 64) *spu-wait-skips* *spu-wait-turns-skipped* *spu-wait-insns*
               *spu-wait-sleeps*)
         (type (simple-array (unsigned-byte 64) (16)) *spu-wait-refused*
               *spu-wait-turn-skips* *spu-wait-turn-turns* *spu-wait-turn-insns* *spu-wait-turn-sleeps*
               *spu-wait-ls-gen0* *spu-wait-dec-tb* *spu-wait-snap-lsgen*
               *spu-wait-dec-lo* *spu-wait-dec-hi* *spu-wait-wrap-lo* *spu-wait-wrap-hi*)
         (type (simple-array (unsigned-byte 32) (256)) *spu-wait-turn-refused* *spu-wait-saved-u32*)
         (type (simple-array (unsigned-byte 8) (16)) *spu-wait-last-why* *spu-wait-active*
               *spu-wait-nlines* *spu-wait-ls-n* *spu-wait-has-dec* *spu-wait-dec-pending*)
         (type (simple-array (unsigned-byte 32) (16)) *spu-wait-ls-used* *spu-wait-dec-val*
               *spu-wait-snap-ev* *spu-wait-snap-cnt*)
         (type (simple-array (unsigned-byte 32) (4096)) *spu-wait-place-pc*)
         (type (simple-array (unsigned-byte 16) (4096)) *spu-wait-place-pause* *spu-wait-place-pass*)
         (type (simple-array (unsigned-byte 128) (2048)) *spu-wait-saved-gpr*)
         (type (simple-array (unsigned-byte 128) (16)) *spu-wait-saved-fpscr*)
         (type (simple-array (unsigned-byte 64) (256)) *spu-wait-lines*)
         (type (simple-array (unsigned-byte 8) (32768)) *spu-wait-data* *spu-wait-ls-buf*)
         (type (simple-array (unsigned-byte 32) (512)) *spu-wait-ls-addr* *spu-wait-ls-len* *spu-wait-ls-off*))

(defparameter *spu-idle-skip* 1 "1: SPU wait-turn proofs enabled (--no-idle-skip: 0)")
(defparameter *spu-wait-skips* 0 "SPU waits proved (deterministic slices skipped + host waits entered)")
(defparameter *spu-wait-turns-skipped* 0 "SPU wait loop turns counted without running (or absorbed in host spin/sleep)")
(defparameter *spu-wait-insns* 0 "SPU instructions counted without running (deterministic)")
(defparameter *spu-wait-sleeps* 0 "SPU host-thread proved waits that entered sleep")
(defparameter *spu-wait-refused* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
  "SPU wait-turn proof refusals by reason code (+spu-wait-why-*+)")

(defparameter *spu-wait-turn-skips* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *spu-wait-turn-turns* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *spu-wait-turn-insns* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *spu-wait-turn-sleeps* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *spu-wait-turn-refused* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *spu-wait-last-why* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *spu-wait-active* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))

(defparameter *spu-wait-place-pc* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF))
(defparameter *spu-wait-place-pause* (make-array 4096 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *spu-wait-place-pass* (make-array 4096 :element-type '(unsigned-byte 16) :initial-element 0))

(defparameter *spu-wait-saved-gpr* (make-array 2048 :element-type '(unsigned-byte 128) :initial-element 0))
(defparameter *spu-wait-saved-fpscr* (make-array 16 :element-type '(unsigned-byte 128) :initial-element 0))
(defparameter *spu-wait-saved-u32* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *spu-wait-ls-gen0* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))

(defparameter *spu-wait-nlines* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *spu-wait-lines* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *spu-wait-data* (make-array 32768 :element-type '(unsigned-byte 8) :initial-element 0))

(defparameter *spu-wait-ls-n* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *spu-wait-ls-used* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *spu-wait-ls-addr* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *spu-wait-ls-len* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *spu-wait-ls-off* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *spu-wait-ls-buf* (make-array 32768 :element-type '(unsigned-byte 8) :initial-element 0))

(defparameter *spu-wait-has-dec* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *spu-wait-dec-pending* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *spu-wait-dec-val* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *spu-wait-dec-tb* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *spu-wait-dec-lo* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *spu-wait-dec-hi* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *spu-wait-wrap-lo* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *spu-wait-wrap-hi* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *spu-wait-snap-ev* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *spu-wait-snap-cnt* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *spu-wait-snap-lsgen* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))

(define-run-variables *spu-idle-skip* *spu-wait-skips* *spu-wait-turns-skipped* *spu-wait-insns*
  *spu-wait-sleeps* *spu-wait-refused*
  *spu-wait-turn-skips* *spu-wait-turn-turns* *spu-wait-turn-insns* *spu-wait-turn-sleeps*
  *spu-wait-turn-refused* *spu-wait-last-why* *spu-wait-active*
  *spu-wait-place-pc* *spu-wait-place-pause* *spu-wait-place-pass*
  *spu-wait-saved-gpr* *spu-wait-saved-fpscr* *spu-wait-saved-u32* *spu-wait-ls-gen0*
  *spu-wait-nlines* *spu-wait-lines* *spu-wait-data*
  *spu-wait-ls-n* *spu-wait-ls-used* *spu-wait-ls-addr* *spu-wait-ls-len* *spu-wait-ls-off* *spu-wait-ls-buf*
  *spu-wait-has-dec* *spu-wait-dec-pending* *spu-wait-dec-val* *spu-wait-dec-tb*
  *spu-wait-dec-lo* *spu-wait-dec-hi* *spu-wait-wrap-lo* *spu-wait-wrap-hi*
  *spu-wait-snap-ev* *spu-wait-snap-cnt* *spu-wait-snap-lsgen*
  *spu-wait-insn-info*)

;;; ---- Reset & per-slot place backoff (per-slot wait-place-worth-p) ----------------------------

(defun spu-wait-clear-pending (slot)
  "Clear pending post-sleep decrementer refresh and active wait-turn flags for SLOT on park, restart or stop."
  (declare (type (unsigned-byte 32) slot))
  (setf (aref *spu-wait-dec-pending* slot) 0
        (aref *spu-wait-active* slot) 0)
  nil)

(defun spu-wait-slot-clear (slot)
  "Reset per-slot wait-turn sleep/place state when SLOT is allocated, parked, released or reset."
  (declare (type (unsigned-byte 32) slot))
  (let ((pbase (* slot +spu-wait-places+)))
    (declare (type (unsigned-byte 32) pbase))
    (setf (aref *spu-wait-sleeping* slot) 0
          (aref *spu-wait-want-sleep* slot) 0
          (aref *spu-wait-active* slot) 0
          (aref *spu-wait-nlines* slot) 0
          (aref *spu-wait-ls-n* slot) 0
          (aref *spu-wait-ls-used* slot) 0
          (aref *spu-wait-has-dec* slot) 0
          (aref *spu-wait-dec-pending* slot) 0
          (aref *spu-wait-dec-lo* slot) 0
          (aref *spu-wait-dec-hi* slot) 0
          (aref *spu-wait-wrap-lo* slot) 0
          (aref *spu-wait-wrap-hi* slot) 0
          (aref *spu-wait-last-why* slot) +spu-wait-why-none+
          (aref *spu-wait-turn-skips* slot) 0
          (aref *spu-wait-turn-turns* slot) 0
          (aref *spu-wait-turn-insns* slot) 0
          (aref *spu-wait-turn-sleeps* slot) 0)
    (dotimes (r 16) (setf (aref *spu-wait-turn-refused* (+ (* slot 16) r)) 0))
    (dotimes (k +spu-wait-places+)
      (setf (aref *spu-wait-place-pc* (+ pbase k)) #xFFFFFFFF
            (aref *spu-wait-place-pause* (+ pbase k)) 0
            (aref *spu-wait-place-pass* (+ pbase k)) 0)))
  nil)

(defun spu-wait-reset ()
  "Reset all global and per-slot SPU wait-turn state."
  (setq *spu-wait-skips* 0 *spu-wait-turns-skipped* 0 *spu-wait-insns* 0
        *spu-wait-sleeps* 0 *spu-wait-wakes* 0)
  (dotimes (r 16) (setf (aref *spu-wait-refused* r) 0))
  (dotimes (s spu-max) (spu-wait-slot-clear s))
  nil)

(declaim (inline spu-wait-place-idx))
(defun spu-wait-place-idx (slot tag)
  (declare (type (unsigned-byte 32) slot tag))
  (+ (* slot +spu-wait-places+)
     (logand tag (- +spu-wait-places+ 1))))

(defun spu-wait-place-worth-p (slot pc)
  "Per-slot wait-place-worth-p keyed by 256-byte LS code region (64 instructions): true on a repeated
   visit to the same region when its backoff pass count is 0, so multi-block/call loops whose length
   is coprime to the slice quantum trigger on the second visit instead of waiting L/gcd(L,quantum) slices."
  (declare (type (unsigned-byte 32) slot pc))
  (let* ((tag (ash pc -8))
         (k (spu-wait-place-idx slot tag)))
    (declare (type (unsigned-byte 32) tag k))
    (cond ((/= (aref *spu-wait-place-pc* k) tag)
           (setf (aref *spu-wait-place-pc* k) tag
                 (aref *spu-wait-place-pause* k) 0
                 (aref *spu-wait-place-pass* k) 0)
           nil)
          ((= (aref *spu-wait-place-pass* k) 0) t)
          (t (setf (aref *spu-wait-place-pass* k) (- (aref *spu-wait-place-pass* k) 1))
             nil))))

(defun spu-wait-place-ended (slot pc proved)
  "Update per-slot backoff for PC's 256-byte region: reset on PROVED=1, double pause up to 1024 on failure."
  (declare (type (unsigned-byte 32) slot pc) (type (unsigned-byte 8) proved))
  (let* ((tag (ash pc -8))
         (k (spu-wait-place-idx slot tag))
         (was (if (= (aref *spu-wait-place-pc* k) tag) (aref *spu-wait-place-pause* k) 0))
         (pause (if (/= proved 0) 0 (min 1024 (max 1 (* 2 was))))))
    (declare (type (unsigned-byte 32) tag k was pause))
    (setf (aref *spu-wait-place-pc* k) tag
          (aref *spu-wait-place-pause* k) pause
          (aref *spu-wait-place-pass* k) pause))
  nil)

(defun spu-wait-note-refusal (slot why)
  "Record a proof refusal with reason WHY for SLOT (thread-local; folded under sched_lock in spu-slot-after)."
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 8) why))
  (setf (aref *spu-wait-last-why* slot) why)
  (when (and (> why 0) (< why +spu-wait-why-max+))
    (let ((idx (+ (* slot 16) why)))
      (declare (type (unsigned-byte 32) idx))
      (setf (aref *spu-wait-turn-refused* idx) (wrap 32 (+ (aref *spu-wait-turn-refused* idx) 1)))))
  nil)

(defun spu-wait-fold-stats (slot)
  "Under sched_lock in spu-slot-after: fold SLOT's per-turn wait-turn stats into global counters."
  (declare (type (unsigned-byte 32) slot))
  (let ((sk (aref *spu-wait-turn-skips* slot))
        (tn (aref *spu-wait-turn-turns* slot))
        (in (aref *spu-wait-turn-insns* slot))
        (sl (aref *spu-wait-turn-sleeps* slot)))
    (declare (type (unsigned-byte 64) sk tn in sl))
    (when (/= sk 0)
      (setq *spu-wait-skips* (wrap 64 (+ *spu-wait-skips* sk)))
      (setf (aref *spu-wait-turn-skips* slot) 0))
    (when (/= tn 0)
      (setq *spu-wait-turns-skipped* (wrap 64 (+ *spu-wait-turns-skipped* tn)))
      (setf (aref *spu-wait-turn-turns* slot) 0))
    (when (/= in 0)
      (setq *spu-wait-insns* (wrap 64 (+ *spu-wait-insns* in)))
      (setf (aref *spu-wait-turn-insns* slot) 0))
    (when (/= sl 0)
      (setq *spu-wait-sleeps* (wrap 64 (+ *spu-wait-sleeps* sl)))
      (setf (aref *spu-wait-turn-sleeps* slot) 0)))
  (let ((base (* slot 16)))
    (declare (type (unsigned-byte 32) base))
    (dotimes (r +spu-wait-why-max+)
      (let ((c (aref *spu-wait-turn-refused* (+ base r))))
        (declare (type (unsigned-byte 32) c))
        (when (/= c 0)
          (setf (aref *spu-wait-refused* r) (wrap 64 (+ (aref *spu-wait-refused* r) c))
                (aref *spu-wait-turn-refused* (+ base r)) 0)))))
  nil)

;;; ---- 128-bit GPR bitmask helpers (portable across 32-bit and 64-bit hosts) -------------------

(defmacro sw-bit-p (lo hi r)
  `(let ((r# ,r))
     (declare (type (unsigned-byte 32) r#))
     (if (< r# 64) (logbitp r# ,lo) (logbitp (- r# 64) ,hi))))

(defmacro sw-bit-set (lo hi r)
  `(let ((r# ,r))
     (declare (type (unsigned-byte 32) r#))
     (if (< r# 64)
         (setq ,lo (logior ,lo (wrap 64 (ash 1 r#))))
         (setq ,hi (logior ,hi (wrap 64 (ash 1 (- r# 64))))))))

(defmacro sw-bit-clr (lo hi r)
  `(let ((r# ,r))
     (declare (type (unsigned-byte 32) r#))
     (if (< r# 64)
         (setq ,lo (logandc2 ,lo (wrap 64 (ash 1 r#))))
         (setq ,hi (logandc2 ,hi (wrap 64 (ash 1 (- r# 64))))))))

;;; ---- State snapshot, LS span saving, and 128B main-memory line snapshots ---------------------

(defun spu-wait-pack-counts (cpu)
  (declare (type isa.spu:spu cpu))
  (logior (isa.spu:spu-sig1-count cpu)
          (ash (isa.spu:spu-sig2-count cpu) 1)
          (ash (isa.spu:spu-in-mbox-count cpu) 2)
          (ash (isa.spu:spu-out-mbox-count cpu) 5)
          (ash (isa.spu:spu-out-intr-mbox-count cpu) 6)))

(defun spu-wait-save-state (slot cpu)
  "Snapshot SLOT's architected registers and MFC/channel state for Brent's cycle check."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu))
  (let ((gpr (isa.spu:spu-gpr cpu))
        (gbase (* slot 128))
        (ubase (* slot 16)))
    (declare (type (unsigned-byte 32) gbase ubase))
    (dotimes (i 128)
      (setf (aref *spu-wait-saved-gpr* (+ gbase i)) (aref gpr i)))
    (setf (aref *spu-wait-saved-fpscr* slot) (isa.spu:spu-fpscr cpu)
          (aref *spu-wait-saved-u32* (+ ubase 0)) (isa.spu:spu-srr0 cpu)
          (aref *spu-wait-saved-u32* (+ ubase 1)) (isa.spu:spu-ie cpu)
          (aref *spu-wait-saved-u32* (+ ubase 2)) (isa.spu:spu-status cpu)
          (aref *spu-wait-saved-u32* (+ ubase 3)) (isa.spu:spu-event-mask cpu)
          (aref *spu-wait-saved-u32* (+ ubase 4)) (isa.spu:spu-event-stat cpu)
          (aref *spu-wait-saved-u32* (+ ubase 5)) (isa.spu:spu-mfc-lsa cpu)
          (aref *spu-wait-saved-u32* (+ ubase 6)) (isa.spu:spu-mfc-eah cpu)
          (aref *spu-wait-saved-u32* (+ ubase 7)) (isa.spu:spu-mfc-eal cpu)
          (aref *spu-wait-saved-u32* (+ ubase 8)) (isa.spu:spu-mfc-size cpu)
          (aref *spu-wait-saved-u32* (+ ubase 9)) (isa.spu:spu-mfc-tag cpu)
          (aref *spu-wait-saved-u32* (+ ubase 10)) (isa.spu:spu-mfc-tag-mask cpu)
          (aref *spu-wait-saved-u32* (+ ubase 11)) (isa.spu:spu-mfc-tag-update cpu)
          (aref *spu-wait-saved-u32* (+ ubase 12)) (isa.spu:spu-mfc-tag-req cpu)
          (aref *spu-wait-saved-u32* (+ ubase 13)) (isa.spu:spu-mfc-tag-busy cpu)
          (aref *spu-wait-saved-u32* (+ ubase 14)) (isa.spu:spu-mfc-qcount cpu)
          (aref *spu-wait-saved-u32* (+ ubase 15)) (spu-wait-pack-counts cpu)
          (aref *spu-wait-ls-gen0* slot) (aref *spu-ls-gen* slot)
          (aref *spu-wait-nlines* slot) 0
          (aref *spu-wait-ls-n* slot) 0
          (aref *spu-wait-ls-used* slot) 0))
  nil)

(defun spu-wait-ls-save-linear (slot ls start size)
  "Save pre-turn bytes of non-wrapping LS range [START, START+SIZE) not yet covered by earlier spans -> T on success."
  (declare (type (unsigned-byte 32) slot start size)
           (type (simple-array (unsigned-byte 8) (262144)) ls))
  (let* ((sbase (* slot +spu-wait-max-ls-spans+))
         (bbase (* slot +spu-wait-ls-buf-bytes+))
         (end (+ start size))
         (cur start))
    (declare (type (unsigned-byte 32) sbase bbase end cur))
    ;; Fast path: already completely covered by an existing span (common case: repeated GET into same 128B buffer)
    (let ((n (aref *spu-wait-ls-n* slot)))
      (declare (type (unsigned-byte 32) n))
      (dotimes (k n)
        (let* ((a (aref *spu-wait-ls-addr* (+ sbase k)))
               (ae (+ a (aref *spu-wait-ls-len* (+ sbase k)))))
          (declare (type (unsigned-byte 32) a ae))
          (when (and (>= start a) (<= end ae))
            (return-from spu-wait-ls-save-linear t)))))
    (loop while (< cur end) do
      (let ((n (aref *spu-wait-ls-n* slot))
            (jumped 0)
            (next-stop end))
        (declare (type (unsigned-byte 32) n next-stop) (type (unsigned-byte 8) jumped))
        (dotimes (k n)
          (let* ((a (aref *spu-wait-ls-addr* (+ sbase k)))
                 (ae (+ a (aref *spu-wait-ls-len* (+ sbase k)))))
            (declare (type (unsigned-byte 32) a ae))
            (cond ((and (>= cur a) (< cur ae))
                   (setq cur ae jumped 1)
                   (return))
                  ((and (> a cur) (< a next-stop))
                   (setq next-stop a)))))
        (when (= jumped 0)
          (let ((len (- next-stop cur))
                (used (aref *spu-wait-ls-used* slot)))
            (declare (type (unsigned-byte 32) len used))
            (when (or (>= n +spu-wait-max-ls-spans+)
                      (> (+ used len) +spu-wait-ls-buf-bytes+))
              (return-from spu-wait-ls-save-linear nil))
            (setf (aref *spu-wait-ls-addr* (+ sbase n)) cur
                  (aref *spu-wait-ls-len* (+ sbase n)) len
                  (aref *spu-wait-ls-off* (+ sbase n)) used
                  (aref *spu-wait-ls-n* slot) (+ n 1)
                  (aref *spu-wait-ls-used* slot) (+ used len))
            (dotimes (i len)
              (setf (aref *spu-wait-ls-buf* (+ bbase used i)) (aref ls (+ cur i))))
            (setq cur next-stop))))))
  t)

(defun spu-wait-ls-save (slot cpu lsa size)
  "Save pre-turn LS bytes for [LSA, LSA+SIZE) wrapping modulo 256 KiB -> T on success."
  (declare (type (unsigned-byte 32) slot lsa size) (type isa.spu:spu cpu))
  (when (= size 0) (return-from spu-wait-ls-save t))
  (let* ((ls (isa.spu:spu-ls cpu))
         (start (logand lsa #x3FFFF)))
    (declare (type (unsigned-byte 32) start))
    (if (<= (+ start size) #x40000)
        (spu-wait-ls-save-linear slot ls start size)
        (let ((first (- #x40000 start)))
          (declare (type (unsigned-byte 32) first))
          (and (spu-wait-ls-save-linear slot ls start first)
               (spu-wait-ls-save-linear slot ls 0 (- size first)))))))

(defun spu-wait-ls-same-p (slot cpu)
  "True when every LS byte overwritten by GETs during SLOT's turn matches its pre-turn value."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu))
  (let ((ls (isa.spu:spu-ls cpu))
        (sbase (* slot +spu-wait-max-ls-spans+))
        (bbase (* slot +spu-wait-ls-buf-bytes+))
        (n (aref *spu-wait-ls-n* slot)))
    (declare (type (unsigned-byte 32) sbase bbase n))
    (dotimes (k n t)
      (let ((a (aref *spu-wait-ls-addr* (+ sbase k)))
            (len (aref *spu-wait-ls-len* (+ sbase k)))
            (off (aref *spu-wait-ls-off* (+ sbase k))))
        (declare (type (unsigned-byte 32) a len off))
        (dotimes (i len)
          (unless (= (aref ls (+ a i)) (aref *spu-wait-ls-buf* (+ bbase off i)))
            (return-from spu-wait-ls-same-p nil)))))))

(defun spu-wait-record-lines (slot ea size)
  "Record every 128-byte main-memory line in [EA, EA+SIZE) for SLOT with its current 128 bytes -> T on success."
  (declare (type (unsigned-byte 32) slot ea size))
  (when (= size 0) (return-from spu-wait-record-lines t))
  (let ((lbase (* slot +spu-wait-max-lines+))
        (dbase (* slot +spu-wait-max-lines+ 128))
        (first (logand ea (lognot 127)))
        (last (logand (+ ea (- size 1)) (lognot 127))))
    (declare (type (unsigned-byte 32) lbase dbase first last))
    (let ((line first))
      (declare (type (unsigned-byte 32) line))
      (loop
        (let ((n (aref *spu-wait-nlines* slot))
              (found 0))
          (declare (type (unsigned-byte 32) n) (type (unsigned-byte 8) found))
          (dotimes (k n)
            (when (= (aref *spu-wait-lines* (+ lbase k)) line)
              (setq found 1)
              (return)))
          (when (= found 0)
            (when (>= n +spu-wait-max-lines+)
              (return-from spu-wait-record-lines nil))
            (setf (aref *spu-wait-lines* (+ lbase n)) line
                  (aref *spu-wait-nlines* slot) (+ n 1))
            (let ((off (+ dbase (* n 128))))
              (declare (type (unsigned-byte 32) off))
              (dotimes (i 128)
                (setf (aref *spu-wait-data* (+ off i)) (mem-read 8 (+ line i)))))))
        (when (= line last) (return))
        (setq line (wrap 32 (+ line 128))))))
  t)

(defun spu-wait-verify-get-bytes (slot cpu lsa ea size)
  "After a GET of [EA, EA+SIZE) into LS at LSA, verify LS bytes match the recorded line snapshots."
  (declare (type (unsigned-byte 32) slot lsa ea size) (type isa.spu:spu cpu))
  (when (= size 0) (return-from spu-wait-verify-get-bytes t))
  (let ((ls (isa.spu:spu-ls cpu))
        (lbase (* slot +spu-wait-max-lines+))
        (dbase (* slot +spu-wait-max-lines+ 128))
        (n (aref *spu-wait-nlines* slot))
        (i 0))
    (declare (type (unsigned-byte 32) lbase dbase n i))
    (loop while (< i size) do
      (let* ((cur-ea (wrap 32 (+ ea i)))
             (line (logand cur-ea (lognot 127)))
             (in-line (logand cur-ea 127))
             (chunk (min (- size i) (- 128 in-line)))
             (idx +spu-wait-max-lines+))
        (declare (type (unsigned-byte 32) cur-ea line in-line chunk idx))
        (dotimes (k n)
          (when (= (aref *spu-wait-lines* (+ lbase k)) line)
            (setq idx k)
            (return)))
        (when (>= idx +spu-wait-max-lines+)
          (return-from spu-wait-verify-get-bytes nil))
        (let ((doff (+ dbase (* idx 128) in-line)))
          (declare (type (unsigned-byte 32) doff))
          (dotimes (j chunk)
            (unless (= (aref ls (logand (+ lsa i j) #x3FFFF))
                       (aref *spu-wait-data* (+ doff j)))
              (return-from spu-wait-verify-get-bytes nil))))
        (setq i (+ i chunk)))))
  t)

(defun spu-wait-lines-changed-p (slot)
  "True when any of SLOT's watched 128-byte main-memory lines differs from its snapshot."
  (declare (type (unsigned-byte 32) slot))
  (let ((n (aref *spu-wait-nlines* slot))
        (lbase (* slot +spu-wait-max-lines+))
        (dbase (* slot +spu-wait-max-lines+ 128)))
    (declare (type (unsigned-byte 32) n lbase dbase))
    (dotimes (k n nil)
      (let ((line (wrap 32 (aref *spu-wait-lines* (+ lbase k))))
            (off (+ dbase (* k 128))))
        (declare (type (unsigned-byte 32) line off))
        (dotimes (i 128)
          (unless (= (mem-read 8 (+ line i)) (aref *spu-wait-data* (+ off i)))
            (return-from spu-wait-lines-changed-p t)))))))

(defun spu-wait-state-same-p (slot cpu dec-lo dec-hi)
  "True when SLOT's architected state matches its saved snapshot, excluding GPRs in (DEC-LO, DEC-HI)."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu)
           (type (unsigned-byte 64) dec-lo dec-hi))
  (let ((ubase (* slot 16)))
    (declare (type (unsigned-byte 32) ubase))
    (unless (and (= (isa.spu:spu-fpscr cpu) (aref *spu-wait-saved-fpscr* slot))
                 (= (isa.spu:spu-srr0 cpu) (aref *spu-wait-saved-u32* (+ ubase 0)))
                 (= (isa.spu:spu-ie cpu) (aref *spu-wait-saved-u32* (+ ubase 1)))
                 (= (isa.spu:spu-status cpu) (aref *spu-wait-saved-u32* (+ ubase 2)))
                 (= (isa.spu:spu-event-mask cpu) (aref *spu-wait-saved-u32* (+ ubase 3)))
                 (= (isa.spu:spu-event-stat cpu) (aref *spu-wait-saved-u32* (+ ubase 4)))
                 (= (isa.spu:spu-mfc-lsa cpu) (aref *spu-wait-saved-u32* (+ ubase 5)))
                 (= (isa.spu:spu-mfc-eah cpu) (aref *spu-wait-saved-u32* (+ ubase 6)))
                 (= (isa.spu:spu-mfc-eal cpu) (aref *spu-wait-saved-u32* (+ ubase 7)))
                 (= (isa.spu:spu-mfc-size cpu) (aref *spu-wait-saved-u32* (+ ubase 8)))
                 (= (isa.spu:spu-mfc-tag cpu) (aref *spu-wait-saved-u32* (+ ubase 9)))
                 (= (isa.spu:spu-mfc-tag-mask cpu) (aref *spu-wait-saved-u32* (+ ubase 10)))
                 (= (isa.spu:spu-mfc-tag-update cpu) (aref *spu-wait-saved-u32* (+ ubase 11)))
                 (= (isa.spu:spu-mfc-tag-req cpu) (aref *spu-wait-saved-u32* (+ ubase 12)))
                 (= (isa.spu:spu-mfc-tag-busy cpu) (aref *spu-wait-saved-u32* (+ ubase 13)))
                 (= (isa.spu:spu-mfc-qcount cpu) (aref *spu-wait-saved-u32* (+ ubase 14)))
                 (= (spu-wait-pack-counts cpu) (aref *spu-wait-saved-u32* (+ ubase 15)))
                 (= (aref *spu-ls-gen* slot) (aref *spu-wait-ls-gen0* slot))
                 (= (aref *spu-far-hi* slot) 0))
      (return-from spu-wait-state-same-p nil)))
  (let ((gpr (isa.spu:spu-gpr cpu))
        (gbase (* slot 128)))
    (declare (type (unsigned-byte 32) gbase))
    (dotimes (i 128)
      (unless (sw-bit-p dec-lo dec-hi i)
        (unless (= (aref gpr i) (aref *spu-wait-saved-gpr* (+ gbase i)))
          (return-from spu-wait-state-same-p nil)))))
  (spu-wait-ls-same-p slot cpu))

;;; ---- Decrementer deadline and host wake predicates -------------------------------------------

(defun spu-wait-dec-rem-ticks (slot cpu)
  "Remaining timebase ticks before decrementer passes 0 for SLOT (0 if already at/past 0)."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu))
  (cond ((= (aref *spu-wait-has-dec* slot) 1)
         (let ((elapsed (wrap 64 (- (ppu-timebase) (aref *spu-wait-dec-tb* slot))))
               (val (aref *spu-wait-dec-val* slot)))
           (declare (type (unsigned-byte 64) elapsed) (type (unsigned-byte 32) val))
           (if (>= elapsed val) 0 (wrap 32 (- val elapsed)))))
        ((and (= (isa.spu:spu-ie cpu) 1)
              (logtest (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-tm+)
              (= (isa.spu:spu-dec-frozen cpu) 0))
         (let ((rem (wrap 64 (- (isa.spu:spu-dec cpu)
                                (wrap 64 (- (ppu-timebase) (isa.spu:spu-dec-tb cpu)))))))
           (declare (type (unsigned-byte 64) rem))
           (if (/= (ash rem -32) 0) 0 (wrap 32 rem))))
        (t #xFFFFFFFF)))

(defun spu-wait-dec-tracked-p (slot cpu)
  "True when SLOT's proved sleep must wake before the decrementer passes 0."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu))
  (or (= (aref *spu-wait-has-dec* slot) 1)
      (and (= (isa.spu:spu-ie cpu) 1)
           (logtest (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-tm+)
           (= (isa.spu:spu-dec-frozen cpu) 0))))

(defun spu-wait-dec-due-p (slot cpu)
  "True when SLOT's decrementer is close enough to passing 0 (within host sleep lateness) that sleep must end."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu))
  (when (spu-wait-dec-tracked-p slot cpu)
    (let* ((rem (spu-wait-dec-rem-ticks slot cpu))
           (late-us (floor (+ (host-wait-late) 999) 1000))
           (rem-us (floor (* (wrap 64 rem) 1000000) +ppu-timebase-hz+)))
      (declare (type (unsigned-byte 64) rem late-us rem-us))
      (or (<= rem 80) (<= rem-us late-us)))))

(defun spu-wait-dec-usec (slot cpu)
  "Max sleep duration in microseconds for SLOT's proved wait-turn sleep: bounded by SPU-LR-RECHECK-USEC (the look for
   plain PPU/RSX stores, which wake nobody) and strictly before the decrementer passes 0, or UNIT-RECHECK-READY
   when the decrementer is already due."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu))
  (if (not (spu-wait-dec-tracked-p slot cpu))
      spu-lr-recheck-usec
      (let* ((rem (spu-wait-dec-rem-ticks slot cpu))
             (late-us (floor (+ (host-wait-late) 999) 1000))
             (rem-us (floor (* (wrap 64 rem) 1000000) +ppu-timebase-hz+)))
        (declare (type (unsigned-byte 64) rem late-us rem-us))
        (if (or (<= rem 80) (<= rem-us late-us))
            unit-recheck-ready
            (min spu-lr-recheck-usec (max 1 (- rem-us late-us)))))))

(defun spu-wait-wake-needed-p (slot cpu)
  "True when any wake source (watched line changed, external LS write, mailbox/signal/event/interrupt,
   or decrementer deadline) requires ending SLOT's proved wait-turn sleep."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu))
  (or (/= (aref *spu-ls-gen* slot) (aref *spu-wait-snap-lsgen* slot))
      (/= (aref *spu-far-hi* slot) 0)
      (/= (isa.spu:spu-event-stat cpu) (aref *spu-wait-snap-ev* slot))
      (/= (spu-wait-pack-counts cpu) (aref *spu-wait-snap-cnt* slot))
      (isa.spu:spu-interrupt-pending cpu)
      (spu-wait-dec-due-p slot cpu)
      (spu-wait-lines-changed-p slot)))

(defun spu-wait-watch-fill (slot)
  "Copy SLOT's proved watched 128-byte line addresses into *spu-line-watch* -> count written."
  (declare (type (unsigned-byte 32) slot))
  (let ((n (min (aref *spu-wait-nlines* slot) +spu-line-watch-max+))
        (lbase (* slot +spu-wait-max-lines+))
        (wbase (* slot +spu-line-watch-max+)))
    (declare (type (unsigned-byte 32) n lbase wbase))
    (dotimes (k n)
      (setf (aref *spu-line-watch* (+ wbase k)) (aref *spu-wait-lines* (+ lbase k))))
    n))

(defun spu-wait-refresh-dec (slot cpu)
  "On host-mode wake from a proved wait turn that read SPU_RdDec, refresh GPRs holding cur_dec
   so an exit branch preceding SPU_RdDec does not see a stale pre-sleep value. If the decrementer
   already wrapped past 0 during sleep, keep wrap-check prev_dec registers at 0 so clgt/bg still
   detects the wrap on the next turn. One look at the clock gives both, and it is the decrementer's own: the
   proof's (*spu-wait-dec-tb*) was taken before SPU_RdDec ran, so a value counted from there can lie below the
   decrementer, and the next read above it would be a wrap that never happened."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu))
  (when (= (aref *spu-wait-dec-pending* slot) 1)
    (setf (aref *spu-wait-dec-pending* slot) 0)
    (when (and (= (aref *spu-wait-has-dec* slot) 1)
               (= (isa.spu:spu-dec-frozen cpu) 0))
      (let* ((lo (aref *spu-wait-dec-lo* slot))
             (hi (aref *spu-wait-dec-hi* slot))
             (wlo (aref *spu-wait-wrap-lo* slot))
             (whi (aref *spu-wait-wrap-hi* slot))
             (cur (isa.spu::spu-dec-value cpu))
             (passed (if (> cur (aref *spu-wait-dec-val* slot)) 1 0))
             (gpr (isa.spu:spu-gpr cpu)))
        (declare (type (unsigned-byte 64) lo hi wlo whi) (type (unsigned-byte 32) cur)
                 (type (unsigned-byte 8) passed))
        (when (/= (logior lo hi) 0)
          (dotimes (i 128)
            (when (sw-bit-p lo hi i)
              (let ((v (if (and (= passed 1) (sw-bit-p wlo whi i)) 0 cur)))
                (declare (type (unsigned-byte 32) v))
                (setf (aref gpr i) (ash v 96)))))))))
  nil)

(defun spu-wait-wake-external (slot)
  "Wake SLOT from a proved wait-turn sleep after an external LS write (spu-far-wrote or PPU/HLE LS write)."
  (declare (type (unsigned-byte 32) slot))
  (when (= (aref *spu-wait-sleeping* slot) 1)
    (if (= (host-sched-held) 1)
        (when (= (aref *spu-wait-sleeping* slot) 1)
          (setf (aref *spu-wait-sleeping* slot) 0)
          (spu-line-unwatch slot)
          (setq *spu-wait-wakes* (wrap 64 (+ *spu-wait-wakes* 1)))
          (sched-unit-wake slot))
        (progn
          (sched-lock-enter +sched-lc-unit-wake+)
          (when (= (aref *spu-wait-sleeping* slot) 1)
            (setf (aref *spu-wait-sleeping* slot) 0)
            (spu-line-unwatch slot)
            (setq *spu-wait-wakes* (wrap 64 (+ *spu-wait-wakes* 1)))
            (sched-unit-wake slot))
          (sched-lock-leave))))
  nil)

;;; ---- The proof loop (Brent's cycle finder over SPU instructions + GETs + single decrementer) -

(defun spu-wait-rdch-ok-p (ch)
  (declare (type (unsigned-byte 32) ch))
  (or (= ch isa.spu::+mfc-rdtagstat+)
      (= ch isa.spu::+spu-rdeventmask+)
      (= ch isa.spu::+mfc-rdtagmask+)
      (= ch isa.spu::+spu-rdmachstat+)
      (= ch isa.spu::+spu-rdsrr0+)))

(defun spu-wait-wrch-prep-p (ch)
  (declare (type (unsigned-byte 32) ch))
  (or (and (>= ch isa.spu::+mfc-lsa+) (<= ch isa.spu::+mfc-tagid+))
      (= ch isa.spu::+mfc-wrtagmask+)
      (= ch isa.spu::+mfc-wrtagupdate+)))

(defun spu-wait-rchcnt-ok-p (ch)
  (declare (type (unsigned-byte 32) ch))
  (or (= ch isa.spu::+spu-rddec+)
      (= ch isa.spu::+spu-rdeventmask+)
      (= ch isa.spu::+mfc-rdtagmask+)
      (= ch isa.spu::+spu-rdmachstat+)
      (= ch isa.spu::+spu-rdsrr0+)
      (and (>= ch isa.spu::+mfc-lsa+) (<= ch isa.spu::+mfc-rdtagstat+))))

(defun spu-wait-cmd-class (cmd)
  "Classify MFC_Cmd opcode CMD declaratively via defcommands mfc -> 0=get, 1=fence, 2=put, 3=list, 4=unknown."
  (declare (type (unsigned-byte 32) cmd))
  (command-case isa.spu::mfc (logand cmd #xFF)
    (isa.spu::mfc-get 0)
    ((isa.spu::mfc-barrier isa.spu::mfc-eieio isa.spu::mfc-sync) 1)
    ((isa.spu::mfc-put isa.spu::mfc-putr isa.spu::mfc-putllc isa.spu::mfc-putlluc
      isa.spu::mfc-putqlluc isa.spu::mfc-sndsig isa.spu::mfc-getllar) 2)
    ((isa.spu::mfc-getl isa.spu::mfc-putl isa.spu::mfc-putrl) 3)
    (t 4)))

;; Result of spu-wait-prove is communicated via *spu-wait-prove-turn* (per-slot: >0 proved turn length, 0 refused)
(declaim (type (simple-array (unsigned-byte 32) (16)) *spu-wait-prove-turn*))
(defparameter *spu-wait-prove-turn* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(define-run-variables *spu-wait-prove-turn*)

(defun spu-wait-prove (slot cpu budget)
  "Run up to (min budget +spu-wait-most+) SPU instructions of SLOT (CPU) proving a no-effect wait turn.
   Returns the number of instructions actually executed; sets *spu-wait-prove-turn*[SLOT] to the proved
   turn length (>0) on success, or 0 on refusal (with *spu-wait-last-why*[SLOT] naming the reason)."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu) (type (unsigned-byte 64) budget))
  (setf (aref *spu-wait-prove-turn* slot) 0
        (aref *spu-wait-last-why* slot) +spu-wait-why-none+
        (aref *spu-wait-has-dec* slot) 0)
  (let ((pc0 (isa.spu:spu-pc cpu))
        (ie0 (isa.spu:spu-ie cpu))
        (ls (isa.spu:spu-ls cpu))
        (gpr (isa.spu:spu-gpr cpu))
        (n 0) (at 0) (times 0) (keep 1)
        (cur-dec-lo 0) (cur-dec-hi 0)
        (wr-lo 0) (wr-hi 0)
        (bad-in-lo 0) (bad-in-hi 0)
        (wrap-lo 0) (wrap-hi 0)
        (dec-reads 0) (dec-val 0) (dec-tb 0)
        (refuse +spu-wait-why-none+))
    (declare (type (unsigned-byte 32) pc0 ie0 n at times keep dec-reads dec-val)
             (type (unsigned-byte 64) cur-dec-lo cur-dec-hi wr-lo wr-hi bad-in-lo bad-in-hi wrap-lo wrap-hi dec-tb)
             (type (unsigned-byte 8) refuse))
    (spu-wait-save-state slot cpu)
    (loop
      (when (>= n budget)
        (setq refuse +spu-wait-why-budget+)
        (return))
      (when (>= n +spu-wait-most+)
        (setq refuse +spu-wait-why-limit+)
        (return))
      (when (and (= (isa.spu:spu-ie cpu) 1) (isa.spu:spu-interrupt-pending cpu))
        (setq refuse +spu-wait-why-stop+)
        (return))
      (let* ((pc (isa.spu:spu-pc cpu))
             (insn (logior (ash (aref ls pc) 24) (ash (aref ls (+ pc 1)) 16)
                           (ash (aref ls (+ pc 2)) 8) (aref ls (+ pc 3))))
             (idx (isa.spu:spu-decode insn))
             (info (if (and (>= idx 0) (< idx +spu-wait-insn-n+)) (aref *spu-wait-insn-info* idx) 0))
             (kind (logand info #xF))
             (rmask (logand (ash info -4) #xF))
             (wslot (logand (ash info -8) #x7)))
        (declare (type (unsigned-byte 32) pc insn)
                 (type (signed-byte 32) idx)
                 (type (unsigned-byte 16) info)
                 (type (unsigned-byte 8) kind rmask wslot))
        ;; Hard-refused instruction classes before stepping
        (cond
          ((= kind +spu-wi-ls-store+)
           (setq refuse +spu-wait-why-ls-store+)
           (return))
          ((= kind +spu-wi-event-br+)
           (setq refuse +spu-wait-why-channel+)
           (return))
          ((= kind +spu-wi-refuse+)
           (setq refuse +spu-wait-why-stop+)
           (return))
          ((= kind +spu-wi-rdch+)
           (let ((ch (ldb (byte 7 7) insn))
                 (rt (ldb (byte 7 0) insn)))
             (declare (type (unsigned-byte 32) ch rt))
             (cond
               ((= ch isa.spu::+spu-rddec+)
                (if (= (isa.spu:spu-dec-frozen cpu) 1)
                    (progn
                      (isa.spu:spu-step cpu)
                      (setq n (+ n 1))
                      (sw-bit-clr cur-dec-lo cur-dec-hi rt)
                      (sw-bit-set wr-lo wr-hi rt))
                    (if (> dec-reads 0)
                        (progn (setq refuse +spu-wait-why-dec-use+) (return))
                        (progn
                          (setq dec-tb (ppu-timebase))
                          (isa.spu:spu-step cpu)
                          (setq n (+ n 1)
                                dec-reads 1
                                dec-val (ldb (byte 32 96) (aref gpr rt)))
                          (sw-bit-set cur-dec-lo cur-dec-hi rt)
                          (sw-bit-set wr-lo wr-hi rt)))))
               ((spu-wait-rdch-ok-p ch)
                (isa.spu:spu-step cpu)
                (setq n (+ n 1))
                (sw-bit-clr cur-dec-lo cur-dec-hi rt)
                (sw-bit-set wr-lo wr-hi rt))
               (t (setq refuse +spu-wait-why-channel+) (return)))))
          ((= kind +spu-wi-rchcnt+)
           (let ((ch (ldb (byte 7 7) insn))
                 (rt (ldb (byte 7 0) insn)))
             (declare (type (unsigned-byte 32) ch rt))
             (unless (spu-wait-rchcnt-ok-p ch)
               (setq refuse +spu-wait-why-channel+)
               (return))
             (isa.spu:spu-step cpu)
             (setq n (+ n 1))
             (sw-bit-clr cur-dec-lo cur-dec-hi rt)
             (sw-bit-set wr-lo wr-hi rt)))
          ((= kind +spu-wi-wrch+)
           (let ((ch (ldb (byte 7 7) insn))
                 (rt (ldb (byte 7 0) insn)))
             (declare (type (unsigned-byte 32) ch rt))
             ;; Using decrementer value as a channel operand is disallowed
             (when (sw-bit-p cur-dec-lo cur-dec-hi rt)
               (setq refuse +spu-wait-why-dec-use+)
               (return))
             (unless (sw-bit-p wr-lo wr-hi rt)
               (sw-bit-set bad-in-lo bad-in-hi rt))
             (cond
               ((spu-wait-wrch-prep-p ch)
                (isa.spu:spu-step cpu)
                (setq n (+ n 1)))
               ((= ch isa.spu::+mfc-cmd+)
                (let* ((cmd (ldb (byte 32 96) (aref gpr rt)))
                       (cc (spu-wait-cmd-class cmd)))
                  (declare (type (unsigned-byte 32) cmd) (type (unsigned-byte 8) cc))
                  (cond
                    ((= cc 2) (setq refuse +spu-wait-why-put+) (return))
                    ((= cc 3) (setq refuse +spu-wait-why-dma-list+) (return))
                    ((= cc 4) (setq refuse +spu-wait-why-stop+) (return))
                    ((= cc 1) ; barrier / eieio / sync
                     (isa.spu:spu-step cpu)
                     (setq n (+ n 1)))
                    (t ; mfc-get
                     (let ((lsa (logand (isa.spu:spu-mfc-lsa cpu) #x3FFFF))
                           (ea (isa.spu:spu-mfc-eal cpu))
                           (size (isa.spu:spu-mfc-size cpu)))
                       (declare (type (unsigned-byte 32) lsa ea size))
                       (when (/= (isa.spu:spu-mfc-qcount cpu) 0)
                         (setq refuse +spu-wait-why-dma-list+)
                         (return))
                       (when (>= ea isa.spu::+mfc-spu-space+)
                         (setq refuse +spu-wait-why-channel+)
                         (return))
                       (unless (isa.spu::mfc-size-ok lsa ea size)
                         (setq refuse +spu-wait-why-stop+)
                         (return))
                       (unless (spu-wait-ls-save slot cpu lsa size)
                         (setq refuse +spu-wait-why-lines+)
                         (return))
                       (unless (spu-wait-record-lines slot ea size)
                         (setq refuse +spu-wait-why-lines+)
                         (return))
                       (isa.spu:spu-step cpu)
                       (setq n (+ n 1))
                       ;; Keep recompiler local-code table coherent if GET touched a code page
                       (when (> size 0) (spu-ls-changed slot lsa size))
                       (unless (spu-wait-verify-get-bytes slot cpu lsa ea size)
                         (setq refuse +spu-wait-why-mem-changed+)
                         (return)))))))
               (t (setq refuse +spu-wait-why-channel+) (return)))))
          (t
           ;; Pure ALU / float / LS load / branch / copy / wrap-compare
           (let ((rt (ldb (byte 7 0) insn))
                 (ra (ldb (byte 7 7) insn))
                 (rb (ldb (byte 7 14) insn))
                 (handled 0))
             (declare (type (unsigned-byte 32) rt ra rb) (type (unsigned-byte 8) handled))
             ;; Pure copy of a decrementer register: ori/ai with i10=0, or/and with ra=rb
             (cond
               ((and (= kind +spu-wi-copy-imm0+)
                     (= (ldb (byte 10 14) insn) 0)
                     (sw-bit-p cur-dec-lo cur-dec-hi ra))
                (isa.spu:spu-step cpu)
                (setq n (+ n 1) handled 1)
                (sw-bit-set cur-dec-lo cur-dec-hi rt)
                (sw-bit-set wr-lo wr-hi rt))
               ((and (= kind +spu-wi-copy-rr+)
                     (= ra rb)
                     (sw-bit-p cur-dec-lo cur-dec-hi ra))
                (isa.spu:spu-step cpu)
                (setq n (+ n 1) handled 1)
                (sw-bit-set cur-dec-lo cur-dec-hi rt)
                (sw-bit-set wr-lo wr-hi rt))
               ;; Unsigned wrap-only check: clgt rt, cur_dec, prev_dec (must yield 0)
               ((and (= kind +spu-wi-wrap-clgt+)
                     (sw-bit-p cur-dec-lo cur-dec-hi ra)
                     (not (sw-bit-p cur-dec-lo cur-dec-hi rb))
                     (not (sw-bit-p wr-lo wr-hi rb)))
                (isa.spu:spu-step cpu)
                (setq n (+ n 1) handled 1)
                (unless (= (aref gpr rt) 0)
                  (setq refuse +spu-wait-why-dec-use+)
                  (return))
                (sw-bit-set wrap-lo wrap-hi rb)
                (sw-bit-clr cur-dec-lo cur-dec-hi rt)
                (sw-bit-set wr-lo wr-hi rt))
               ;; Unsigned wrap-only check: bg rt, cur_dec, prev_dec (must yield 1 in every word)
               ((and (= kind +spu-wi-wrap-bg+)
                     (sw-bit-p cur-dec-lo cur-dec-hi ra)
                     (not (sw-bit-p cur-dec-lo cur-dec-hi rb))
                     (not (sw-bit-p wr-lo wr-hi rb)))
                (isa.spu:spu-step cpu)
                (setq n (+ n 1) handled 1)
                (unless (= (aref gpr rt) (logior (wrap 128 (ash #x0000000100000001 64)) #x0000000100000001))
                  (setq refuse +spu-wait-why-dec-use+)
                  (return))
                (sw-bit-set wrap-lo wrap-hi rb)
                (sw-bit-clr cur-dec-lo cur-dec-hi rt)
                (sw-bit-set wr-lo wr-hi rt)))
             (when (= handled 0)
               ;; Any other read of a decrementer register refuses the proof
               (dotimes (s 4)
                 (when (logbitp s rmask)
                   (let ((r (logand (ash insn (- (* s 7))) #x7F)))
                     (declare (type (unsigned-byte 32) r))
                     (when (sw-bit-p cur-dec-lo cur-dec-hi r)
                       (setq refuse +spu-wait-why-dec-use+)
                       (return))
                     (unless (sw-bit-p wr-lo wr-hi r)
                       (sw-bit-set bad-in-lo bad-in-hi r)))))
               (when (/= refuse +spu-wait-why-none+) (return))
               (isa.spu:spu-step cpu)
               (setq n (+ n 1))
               (when (< wslot 4)
                 (let ((wd (logand (ash insn (- (* wslot 7))) #x7F)))
                   (declare (type (unsigned-byte 32) wd))
                   (sw-bit-clr cur-dec-lo cur-dec-hi wd)
                   (sw-bit-set wr-lo wr-hi wd))))))))
      ;; Post-step check: must still be running with unchanged interrupt enable
      (when (or (not (logtest (isa.spu:spu-status cpu) isa.spu:+spu-running+))
                (/= (isa.spu:spu-ie cpu) ie0))
        (setq refuse +spu-wait-why-stop+)
        (return))
      ;; Returned to pc0: check for proved cycle (Brent's algorithm)
      (when (= (isa.spu:spu-pc cpu) pc0)
        (setq times (+ times 1))
        ;; Verify decrementer taint soundness:
        ;;   1. No register holding dec at turn end was read for a non-allowed purpose before being written.
        ;;   2. Every prev_dec register used in clgt/bg now holds cur_dec at turn end.
        (let ((bad-dec (or (/= (logand cur-dec-lo bad-in-lo) 0)
                           (/= (logand cur-dec-hi bad-in-hi) 0)
                           (/= (logand wrap-lo (lognot cur-dec-lo)) 0)
                           (/= (logand wrap-hi (lognot cur-dec-hi)) 0))))
          (when bad-dec
            (setq refuse +spu-wait-why-dec-use+)
            (return))
          (when (spu-wait-state-same-p slot cpu cur-dec-lo cur-dec-hi)
            ;; Re-verify main memory lines did not mutate during the proof turn
            (if (spu-wait-lines-changed-p slot)
                (progn (setq refuse +spu-wait-why-mem-changed+) (return))
                (progn
                  (setf (aref *spu-wait-prove-turn* slot) (- n at)
                        (aref *spu-wait-has-dec* slot) (if (> dec-reads 0) 1 0)
                        (aref *spu-wait-dec-val* slot) dec-val
                        (aref *spu-wait-dec-tb* slot) dec-tb
                        (aref *spu-wait-dec-lo* slot) cur-dec-lo
                        (aref *spu-wait-dec-hi* slot) cur-dec-hi
                        (aref *spu-wait-wrap-lo* slot) wrap-lo
                        (aref *spu-wait-wrap-hi* slot) wrap-hi
                        ;; what was compared, not what stands there now: a write since then must still wake it
                        (aref *spu-wait-snap-ev* slot) (aref *spu-wait-saved-u32* (+ (* slot 16) 4))
                        (aref *spu-wait-snap-cnt* slot) (aref *spu-wait-saved-u32* (+ (* slot 16) 15))
                        (aref *spu-wait-snap-lsgen* slot) (aref *spu-wait-ls-gen0* slot))
                  (return)))))
        ;; Brent's power-of-two snapshot advance
        (when (= times keep)
          (spu-wait-save-state slot cpu)
          (setq at n times 0 keep (* 2 keep)
                cur-dec-lo 0 cur-dec-hi 0
                wr-lo 0 wr-hi 0
                bad-in-lo 0 bad-in-hi 0
                wrap-lo 0 wrap-hi 0
                dec-reads 0 dec-val 0 dec-tb 0))))
    ;; Record refusal (budget end mid-turn is not counted as a backoff miss)
    (when (and (= (aref *spu-wait-prove-turn* slot) 0) (/= refuse +spu-wait-why-none+))
      (spu-wait-note-refusal slot refuse))
    n))

;;; ---- Deterministic mode entry point ----------------------------------------------------------

(defun spu-wait-try-det (slot cpu budget)
  "Deterministic scheduler: try proving a wait turn for SLOT within BUDGET -> instructions run + counted (0 if not tried)."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu) (type (unsigned-byte 64) budget))
  (when (or (= *spu-idle-skip* 0)
            (< budget 8)
            (not (logtest (isa.spu:spu-status cpu) isa.spu:+spu-running+)))
    (return-from spu-wait-try-det 0))
  (let ((pc (isa.spu:spu-pc cpu)))
    (declare (type (unsigned-byte 32) pc))
    (unless (or (= (aref *spu-wait-active* slot) 1)
                (spu-wait-place-worth-p slot pc))
      (return-from spu-wait-try-det 0))
    (let* ((ran (spu-wait-prove slot cpu budget))
           (turn (aref *spu-wait-prove-turn* slot))
           (why (aref *spu-wait-last-why* slot)))
      (declare (type (unsigned-byte 64) ran) (type (unsigned-byte 32) turn) (type (unsigned-byte 8) why))
      (if (> turn 0)
          (let* ((rem (- budget ran))
                 (turns (floor rem turn))
                 (counted (* turn turns)))
            (declare (type (unsigned-byte 64) rem turns counted))
            (spu-wait-place-ended slot pc 1)
            (setf (aref *spu-wait-active* slot) 1)
            (when (> counted 0)
              (setf (isa.spu:spu-insn-count cpu) (wrap 64 (+ (isa.spu:spu-insn-count cpu) counted))
                    (aref *spu-wait-turn-skips* slot) (wrap 64 (+ (aref *spu-wait-turn-skips* slot) 1))
                    (aref *spu-wait-turn-turns* slot) (wrap 64 (+ (aref *spu-wait-turn-turns* slot) turns))
                    (aref *spu-wait-turn-insns* slot) (wrap 64 (+ (aref *spu-wait-turn-insns* slot) counted))))
            (+ ran counted))
          (progn
            (unless (= why +spu-wait-why-budget+)
              (spu-wait-place-ended slot pc 0)
              (setf (aref *spu-wait-active* slot) 0))
            ran)))))

;;; ---- Host-thread mode: Phase A direct line spin, then Phase B bounded sleep ------------------

(defun spu-wait-spin-wait (slot cpu)
  "Phase A (unlocked): compare watched 128-byte lines directly for concplan's sched-conc-sync-spin-budget
   (derived from concplan, never hardcoded) -> T when woken during spin, NIL to transition to sleep."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu))
  (let ((budget (aref *spu-lr-spin-budget* slot))
        (way (aref *spu-lr-spin-way* slot))
        (mhz (aref *spu-lr-spin-mhz* slot))
        (nlines (aref *spu-wait-nlines* slot)))
    (declare (type (unsigned-byte 64) budget) (type (unsigned-byte 8) way nlines)
             (type (unsigned-byte 32) mhz))
    ;; Always check once immediately before deciding to sleep
    (when (or (spu-wait-wake-needed-p slot cpu)
              (/= *sched-stop* sched-stop-running)
              (/= *sched-world-stop* 0))
      (return-from spu-wait-spin-wait t))
    (when (and (> budget 0) (> mhz 0))
      (let ((left budget) (spent 0))
        (declare (type (unsigned-byte 64) left spent))
        (loop
          (let ((slice (min left 500)))
            (declare (type (unsigned-byte 64) slice))
            (when (spu-wait-dec-tracked-p slot cpu)
              (let* ((rem (spu-wait-dec-rem-ticks slot cpu))
                     (rem-ns (floor (* (wrap 64 rem) 1000000000) +ppu-timebase-hz+)))
                (declare (type (unsigned-byte 64) rem rem-ns))
                (when (<= rem-ns 1000) (return-from spu-wait-spin-wait t))
                (when (< rem-ns slice) (setq slice rem-ns))))
            (if (= nlines 1)
                (let* ((ea (wrap 32 (aref *spu-wait-lines* (* slot +spu-wait-max-lines+))))
                       (off (* slot +spu-wait-max-lines+ 128))
                       (w0 (logior (ash (aref *spu-wait-data* off) 24)
                                   (ash (aref *spu-wait-data* (+ off 1)) 16)
                                   (ash (aref *spu-wait-data* (+ off 2)) 8)
                                   (aref *spu-wait-data* (+ off 3)))))
                  (declare (type (unsigned-byte 32) ea off w0))
                  (without-lock (machine)
                    (host-wait-word ea w0 slice way mhz)))
                (without-lock (machine)
                  (host-wait-run slice way mhz)))
            (setq left (- left slice) spent (+ spent slice))
            (when (or (spu-wait-wake-needed-p slot cpu)
                      (/= *sched-stop* sched-stop-running)
                      (/= *sched-world-stop* 0))
              (setf (aref *spu-lr-spin-hit-ns* slot) (max 1 spent)
                    (aref *spu-lr-spin-hits-turn* slot) (+ (aref *spu-lr-spin-hits-turn* slot) 1)
                    (aref *spu-wait-turn-turns* slot) (wrap 64 (+ (aref *spu-wait-turn-turns* slot) 1)))
              (return-from spu-wait-spin-wait t))
            (when (= left 0)
              (return-from spu-wait-spin-wait nil)))))))
  nil)

(defun spu-wait-try-host (slot cpu budget)
  "Host-thread mode: try proving a wait turn for SLOT within BUDGET -> instructions executed.
   On proof: runs Phase A spin; if still unchanged, sets worker-private *spu-wait-want-sleep*[SLOT] = 1
   so spu-slot-after commits *spu-wait-sleeping*[SLOT] = 1 under sched_lock."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu) (type (unsigned-byte 64) budget))
  (setf (aref *spu-wait-want-sleep* slot) 0)
  (when (or (= *spu-idle-skip* 0)
            (< budget 8)
            (not (logtest (isa.spu:spu-status cpu) isa.spu:+spu-running+)))
    (return-from spu-wait-try-host 0))
  (let ((pc (isa.spu:spu-pc cpu)))
    (declare (type (unsigned-byte 32) pc))
    (unless (or (= (aref *spu-wait-active* slot) 1)
                (spu-wait-place-worth-p slot pc))
      (return-from spu-wait-try-host 0))
    (let* ((ran (spu-wait-prove slot cpu budget))
           (turn (aref *spu-wait-prove-turn* slot))
           (why (aref *spu-wait-last-why* slot)))
      (declare (type (unsigned-byte 64) ran) (type (unsigned-byte 32) turn) (type (unsigned-byte 8) why))
      (if (> turn 0)
          (progn
            (spu-wait-place-ended slot pc 1)
            (setf (aref *spu-wait-turn-skips* slot) (wrap 64 (+ (aref *spu-wait-turn-skips* slot) 1))
                  (aref *spu-wait-dec-pending* slot) (aref *spu-wait-has-dec* slot))
            (if (spu-wait-spin-wait slot cpu)
                ;; Woken during spin (or stop/world-stop): refresh cur_dec GPRs and let rec handle the wake
                (progn
                  (spu-wait-refresh-dec slot cpu)
                  (setf (aref *spu-wait-active* slot) 0))
                ;; Spin exhausted without change: request Phase B bounded sleep (committed under sched_lock)
                (setf (aref *spu-wait-want-sleep* slot) 1
                      (aref *spu-wait-active* slot) 0
                      (aref *spu-wait-turn-turns* slot) (wrap 64 (+ (aref *spu-wait-turn-turns* slot) 1))
                      (aref *spu-wait-turn-sleeps* slot) (wrap 64 (+ (aref *spu-wait-turn-sleeps* slot) 1))))
            ran)
          (progn
            (unless (= why +spu-wait-why-budget+)
              (spu-wait-place-ended slot pc 0)
              (setf (aref *spu-wait-active* slot) 0))
            ran)))))

;;; ---- Diagnostics and summary logging ---------------------------------------------------------

(defun spu-wait-last-why (slot)
  "Last refusal reason code (+spu-wait-why-*+) for SLOT."
  (declare (type (unsigned-byte 32) slot))
  (aref *spu-wait-last-why* slot))

(defun spu-wait-write-why (why)
  "Write human-readable reason string for refusal code WHY to host log."
  (declare (type (unsigned-byte 8) why))
  (host-write-string
    (case why
      (0 "proved")
      (1 "LS store")
      (2 "DMA PUT / atomic / sndsig")
      (3 "DMA list command")
      (4 "disallowed channel")
      (5 "non-trivial decrementer use")
      (6 "stop/halt/wait/interrupt")
      (7 "turn limit or state changed")
      (8 "line or LS buffer cap")
      (9 "watched memory changed")
      (10 "budget ended mid-turn")
      (t "unknown")))
  nil)

(defun spu-wait-refused-total ()
  (let ((sum 0))
    (declare (type (unsigned-byte 64) sum))
    (dotimes (r +spu-wait-why-max+ sum)
      (unless (= r +spu-wait-why-budget+)
        (setq sum (wrap 64 (+ sum (aref *spu-wait-refused* r))))))))

(defun spu-wait-summary ()
  "Log SPU wait-turn skipped/counted turns and refusal counts by reason."
  (let ((refused (spu-wait-refused-total)))
    (declare (type (unsigned-byte 64) refused))
    (when (and (>= lib:*fmt-verbose* 1)
               (or (/= *spu-wait-skips* 0) (/= *spu-wait-turns-skipped* 0) (/= refused 0)))
      (lib:say-on 1 "run: spu wait-turns proved " (udec *spu-wait-skips*)
                  ", turns skipped " (udec *spu-wait-turns-skipped*)
                  ", insns counted " (udec *spu-wait-insns*))
      (when (/= *spu-wait-sleeps* 0)
        (lib:say-on 1 ", sleeps " (udec *spu-wait-sleeps*) ", wakes " (udec *spu-wait-wakes*)))
      (when (/= refused 0)
        (lib:say-on 1 ", refused " (udec refused) " (")
        (let ((first 1))
          (declare (type (unsigned-byte 8) first))
          (loop for r from 1 below +spu-wait-why-max+ do
            (let ((c (aref *spu-wait-refused* r)))
              (declare (type (unsigned-byte 64) c))
              (when (and (/= r +spu-wait-why-budget+) (/= c 0))
                (when (= first 0) (host-write-string ", "))
                (setq first 0)
                (spu-wait-write-why (wrap 8 r))
                (host-write-string " ")
                (host-write-udec c)))))
        (host-write-string ")"))
      (host-newline)))
  nil)
