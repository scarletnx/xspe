;;;; ctrl.lisp - semantics of DXBC SM 5.0/5.1 structured control flow and declarations ([DXBCSPEC]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors mem.lisp: structured control-flow instructions (if/else/endif,
;;;; loop/endloop, break/breakc, continue/continuec, ret/retc) and shader
;;;; declarations (dcl_*) stay as named calls in instantiated trees so a
;;;; translator or reference evaluator sees them directly.
;;;;
;;;; Reference execution state:
;;;;   *dxbc-cf-if-stack*   nested if frames: (outer-active taken-p)
;;;;   *dxbc-cf-loop-stack* nested loop frames: (outer-active broken-p continued-p)
;;;;   *dxbc-cf-returned*   t once ret/retc fires while active
;;;;   *dxbc-decls*         hash table of shader declarations (kind . slot) -> spec

(in-package :isa.dxbc)

;;; ---- structured control flow state -------------------------------------------------------------

(defvar *dxbc-cf-if-stack* nil
  "Stack of active IF frames: each element is (outer-active taken-p).")
(defvar *dxbc-cf-loop-stack* nil
  "Stack of active LOOP frames: each element is (outer-active broken-p continued-p).")
(defvar *dxbc-cf-returned* nil
  "Non-NIL after RET/RETC executes in an active lane.")

(defun dxbc-cf-reset ()
  "Reset structured control-flow execution state for a new shader invocation."
  (setq *dxbc-cf-if-stack* nil
        *dxbc-cf-loop-stack* nil
        *dxbc-cf-returned* nil)
  0)

(defun dxbc-cf-active-p ()
  "Non-NIL when the current lane is actively executing (not returned, inside taken IFs, not broken/continued)."
  (and (not *dxbc-cf-returned*)
       (every (lambda (f) (and (first f) (second f))) *dxbc-cf-if-stack*)
       (every (lambda (f) (and (first f) (not (second f)) (not (third f)))) *dxbc-cf-loop-stack*)))

(defun dxbc-cf-test (cond test-nz)
  "Evaluate a DXBC branch condition: nonzero test (_nz) when TEST-NZ /= 0, zero test (_z) when 0."
  (if (/= test-nz 0) (/= cond 0) (= cond 0)))

(defun dxbc-cf-if (cond test-nz)
  "Enter a structured IF block; returns 1 if the IF body is active, else 0."
  (let* ((outer (dxbc-cf-active-p))
         (taken (and outer (dxbc-cf-test cond test-nz))))
    (push (list outer taken) *dxbc-cf-if-stack*)
    (if taken 1 0)))

(defun dxbc-cf-else ()
  "Flip the innermost IF frame to its ELSE arm; returns 1 if the ELSE body is active, else 0."
  (unless *dxbc-cf-if-stack*
    (error "DXBC else without matching if"))
  (let* ((top (car *dxbc-cf-if-stack*))
         (outer (first top))
         (taken (and outer (not (second top)))))
    (setf (second top) taken)
    (if (dxbc-cf-active-p) 1 0)))

(defun dxbc-cf-endif ()
  "Close the innermost IF/ELSE block; returns 1 if active after closing, else 0."
  (unless *dxbc-cf-if-stack*
    (error "DXBC endif without matching if"))
  (pop *dxbc-cf-if-stack*)
  (if (dxbc-cf-active-p) 1 0))

(defun dxbc-cf-loop ()
  "Enter a structured LOOP block; returns 1 if the loop body is active, else 0."
  (let ((outer (dxbc-cf-active-p)))
    (push (list outer nil nil) *dxbc-cf-loop-stack*)
    (if outer 1 0)))

(defun dxbc-cf-endloop ()
  "End a LOOP iteration: clears continue; pops the frame when broken or inactive; returns 1 if loop repeats."
  (unless *dxbc-cf-loop-stack*
    (error "DXBC endloop without matching loop"))
  (let ((top (car *dxbc-cf-loop-stack*)))
    (cond ((or (not (first top)) (second top) *dxbc-cf-returned*)
           (pop *dxbc-cf-loop-stack*)
           0)
          (t
           (setf (third top) nil)
           1))))

(defun dxbc-cf-break (&optional (cond 1) (test-nz 1))
  "Break out of the innermost LOOP when active and condition holds; returns 1 if broken, else 0."
  (unless *dxbc-cf-loop-stack*
    (error "DXBC break outside loop"))
  (if (and (dxbc-cf-active-p) (dxbc-cf-test cond test-nz))
      (progn (setf (second (car *dxbc-cf-loop-stack*)) t) 1)
      0))

(defun dxbc-cf-continue (&optional (cond 1) (test-nz 1))
  "Skip the rest of the current LOOP iteration when active and condition holds; returns 1 if continued, else 0."
  (unless *dxbc-cf-loop-stack*
    (error "DXBC continue outside loop"))
  (if (and (dxbc-cf-active-p) (dxbc-cf-test cond test-nz))
      (progn (setf (third (car *dxbc-cf-loop-stack*)) t) 1)
      0))

(defun dxbc-cf-ret (&optional (cond 1) (test-nz 1))
  "Return from the current shader invocation when active and condition holds; returns 1 if returned, else 0."
  (if (and (dxbc-cf-active-p) (dxbc-cf-test cond test-nz))
      (progn (setq *dxbc-cf-returned* t) 1)
      0))

(defdxbc if (cond test-nz)
  "Structured conditional branch: execute body if COND matches TEST-NZ (_nz when /= 0, _z when 0)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-cf-if cond test-nz)))

(defdxbc else ()
  "Structured ELSE arm of the innermost IF."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-cf-else)))

(defdxbc endif ()
  "Close the innermost structured IF/ELSE block."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-cf-endif)))

(defdxbc loop ()
  "Begin a structured LOOP block."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-cf-loop)))

(defdxbc endloop ()
  "End a structured LOOP iteration (or exit loop if broken/inactive)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-cf-endloop)))

(defdxbc break ()
  "Unconditionally exit the innermost LOOP."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-cf-break)))

(defdxbc breakc (cond test-nz)
  "Conditionally exit the innermost LOOP when COND matches TEST-NZ."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-cf-break cond test-nz)))

(defdxbc continue ()
  "Unconditionally skip to the end of the current LOOP iteration."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-cf-continue)))

(defdxbc continuec (cond test-nz)
  "Conditionally skip to the end of the current LOOP iteration when COND matches TEST-NZ."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-cf-continue cond test-nz)))

(defdxbc ret ()
  "Return from the current shader function / entry point."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-cf-ret)))

(defdxbc retc (cond test-nz)
  "Conditionally return when COND matches TEST-NZ."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-cf-ret cond test-nz)))

;;; ---- shader declarations -----------------------------------------------------------------------

(defvar *dxbc-decls* (make-hash-table :test 'equal)
  "Reference table of declared DXBC shader metadata: (kind . key) -> spec.")

(defun dxbc-decls-reset ()
  "Clear recorded DXBC shader declarations."
  (clrhash *dxbc-decls*)
  0)

(defun dxbc-decl-record (kind key value)
  "Record a DXBC shader declaration of KIND for KEY with VALUE."
  (setf (gethash (cons kind key) *dxbc-decls*) value)
  0)

(defun dxbc-decl-get (kind key)
  "Look up a recorded DXBC shader declaration of KIND for KEY."
  (gethash (cons kind key) *dxbc-decls*))

(defdxbc dcl_globalflags (flags)
  "Declare global shader compilation flags (refactoring allowed, etc.)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :global-flags 0 flags)))

(defdxbc dcl_temps (count)
  "Declare the number of temporary registers r0..r(COUNT-1)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :temps 0 count)))

(defdxbc dcl_thread_group (x y z)
  "Declare compute shader thread group dimensions (X, Y, Z)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :thread-group 0 (list x y z))))

(defdxbc dcl_input (reg mask)
  "Declare shader input register REG with component mask MASK."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :input reg mask)))

(defdxbc dcl_output (reg mask)
  "Declare shader output register REG with component mask MASK."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :output reg mask)))

(defdxbc dcl_cbuffer (slot size)
  "Declare constant buffer SLOT of SIZE 16-byte vectors."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :cbuffer slot size)))

(defdxbc dcl_uav_raw (slot flags)
  "Declare raw byte-address UAV u[SLOT] with FLAGS."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :uav-raw slot flags)))

(defdxbc dcl_uav_structured (slot stride flags)
  "Declare structured UAV u[SLOT] with byte STRIDE and FLAGS."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :uav-structured slot (list stride flags))))

(defdxbc dcl_tgsm_raw (slot bytes)
  "Declare raw thread-group shared memory g[SLOT] of BYTES bytes."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :tgsm-raw slot bytes)))

(defdxbc dcl_tgsm_structured (slot stride count)
  "Declare structured thread-group shared memory g[SLOT] of COUNT elements of byte STRIDE."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :tgsm-structured slot (list stride count))))

(defdxbc dcl_res_raw (slot)
  "Declare raw byte-address SRV resource t[SLOT]."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :res-raw slot t)))

(defdxbc dcl_res_structured (slot stride)
  "Declare structured SRV resource t[SLOT] with byte STRIDE."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-decl-record :res-structured slot stride)))
