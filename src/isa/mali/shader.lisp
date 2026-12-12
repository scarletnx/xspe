;;;; shader.lisp - Mali reference shader issue, flow and subgroup inputs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluated only. [MESABI] bifrost/ISA.xml and valhall/ISA.xml,
;;;; [MESAPAN] kraid/isa-v9-v14.xml. The caller resolves register ports,
;;;; immediates, segments and staging registers before issue. A step
;;;; returns the destination bits. Inputs of a collective are snapshots.

(in-package :isa.mali)

;; A work group shares a rendezvous and its byte image. Each
;; invocation records the generation which must finish before issue.
(defstruct mali-barrier (size 1) (arrived 0) (generation 0))

(defstruct (mali-shader (:conc-name ms-))
  (pc 0) (stack nil) (live t) (clock 0) (barrier (make-mali-barrier)) (generation 0) (events nil)
  (lane 0) (active 1) (participants 1)
  (left (make-array 32 :initial-element 0))
  (right (make-array 32 :initial-element 0))
  (registers (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
  (memory (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
  (segments (make-array 8 :initial-element 0))
  (resources (make-array 32 :initial-element nil))
  (pending nil) (table 0)
  (tile (make-array 32 :initial-element 0))
  (coverage #xffff) (depth 0) (stencil 0))

(defun ms-operation (name)
  "Resolve a shader form or instantiate the ALU form with default modifiers."
  (let* ((key (string-left-trim "+*" name))
         (sem (find-mali-sem key)))
    (or (gethash key *mali-shader-ops*)
        (when sem
          (let ((args (subseq '(s0 s1 s2 s3) 0 (length (msem-srcs sem)))))
            (setf (gethash key *mali-shader-ops*)
                  (eval `(lambda (s ,@args)
                           (declare (ignorable s ,@args))
                           ,(mali-sem-form sem :srcs args))))))
        (error "Mali: unknown shader operation ~A" name))))

(defun mali-read (s first count)
  "Read adjacent registers, least significant word first."
  (let ((out 0))
    (dotimes (i count out)
      (setq out (logior out (ash (aref (ms-registers s) (+ first i)) (* 32 i)))))))

(defun mali-write (s first count value)
  (unless (<= 0 first (+ first count) 64) (error "Mali: invalid staging range"))
  (dotimes (i count value)
    (setf (aref (ms-registers s) (+ first i)) (ldb (byte 32 (* 32 i)) value))))

(defun mali-ready-p (s)
  (and (ms-live s) (= (ms-generation s) (mali-barrier-generation (ms-barrier s)))))

(defun mali-step (s name &rest args)
  "One resolved instruction. Unit prefixes name the same operation."
  (unless (ms-live s) (error "Mali: inactive invocation"))
  (unless (mali-ready-p s) (error "Mali: invocation waits at a barrier"))
  (let ((op (ms-operation name)))
    (incf (ms-pc s))
    (incf (ms-clock s))
    (apply op s args)))

;; [MESABI] BRANCHZ and BRANCHZI. Offsets count from the next instruction.
;; Bifrost clause targets are supplied in the same logical PC units.
(defun ms-branch (s take offset)
  (when take (incf (ms-pc s) offset))
  (ms-pc s))

(defmalisem "NOP" :shader (s) (ms-pc s))
(defmalisem "ADR" :shader (s offset) (wrap 32 (+ (* 8 (1- (ms-pc s))) offset)))
(defmalisem "BRANCH" :shader (s test offset &key zero)
  (ms-branch s (if zero (zerop test) (not (zerop test))) (sext 27 offset)))
(defmalisem "JUMP" :shader (s target &key (test 1) relative)
  (unless (zerop test) (setf (ms-pc s) (if relative (+ (ms-pc s) target) target)))
  (ms-pc s))
(defmalisem "JUMP_EX" :shader (s target &key (test 1) (mode :none) (link (ms-pc s)))
  (unless (zerop test)
    (ecase mode
      (:call (push link (ms-stack s)))
      (:return (setq target (or (pop (ms-stack s)) (error "Mali: empty return stack"))))
      (:replace (unless (ms-stack s) (error "Mali: empty return stack"))
                (setf (first (ms-stack s)) link))
      (:none nil))
    (setf (ms-pc s) target))
  (ms-pc s))
(defmalisem "BRANCH_DIVERG" :shader (s offset)
  (ms-branch s (/= (ms-active s) (ms-participants s)) offset))
(defmalisem "BRANCH_NO_DIVERG" :shader (s offset)
  (ms-branch s (= (ms-active s) (ms-participants s)) offset))
(defmalisem "BRANCH_LOWBITS.f32" :shader (s a offset)
  (ms-branch s (not (zerop (wrap 23 a))) offset))

(defmalisem "BARRIER" :shader (s)
  (let ((sync (ms-barrier s)))
    (incf (ms-generation s))
    (when (= (incf (mali-barrier-arrived sync)) (mali-barrier-size sync))
      (setf (mali-barrier-arrived sync) 0)
      (incf (mali-barrier-generation sync)))
    (ms-generation s)))

;; Job messages go to the job manager in issue order (newest first).
(defmalisem "DOORBELL" :shader (s &optional (payload 0)) (push (list :doorbell payload) (ms-events s)))
(defmalisem "EUREKA" :shader (s &optional (payload 0)) (push (list :eureka payload) (ms-events s)))
(defmalisem "KABOOM" :shader (s &optional (payload 0)) (push (list :kaboom payload) (ms-events s)))
(defmalisem "LD_GCLK" :shader (s) (wrap 64 (ms-clock s)))
(defmalisem "LD_GCLK.u64" :shader (s) (wrap 64 (ms-clock s)))

(defun ms-mask (s width bits mask)
  (let ((base (* width (floor (ms-lane s) width))) (result 0))
    (dotimes (i width result)
      (when (and (logbitp (+ base i) mask)
                 (not (zerop (wrap bits (aref (ms-left s) (+ base i))))))
        (setf result (logior result (ash 1 i)))))))

(defun ms-vote (s bits all)
  (let ((mask (ms-mask s 32 bits (ms-active s))))
    (if all (= mask (ms-active s)) (not (zerop mask)))))

(defmalisem "BRANCHC.i16" :shader (s offset &key all) (ms-branch s (ms-vote s 16 all) offset))
(defmalisem "BRANCHC.i32" :shader (s offset &key all) (ms-branch s (ms-vote s 32 all) offset))
(defmalisem "WMASK" :shader (s &optional (width 16)) (ms-mask s width 32 (ms-participants s)))

(defun ms-permute (s index width op inactive)
  (let* ((i (mod (ms-lane s) width))
         (j (ecase op (:index index) (:xor (logxor i index)) (:add (+ i index)) (:sub (- i index))))
         (lane (+ (- (ms-lane s) i) (mod j width))))
    (if (logbitp lane (ms-active s)) (aref (ms-left s) lane) inactive)))

(defmalisem "CLPER" :shader (s i &key (width 16) (op :index) (inactive 0))
  (ms-permute s i width op inactive))
(defmalisem "CLPER.i32" :shader (s i &key (width 16) (op :index) (inactive 0))
  (ms-permute s i width op inactive))
(defmalisem "CLPER_OLD.i32" :shader (s i) (ms-permute s i 4 :index 0))
(defmalisem "CLPER_OR" :shader (s i x &optional (width 16))
  (logior x (ms-permute s i width :index 0)))

;; [MESABI] MMUL. One 4 by 4 tile per 16 lanes. Each packed
;; component supplies another term of the inner product.
(defun ms-matrix (s kind acc)
  (let* ((base (logandc2 (ms-lane s) 15))
         (row (logand (ms-lane s) 12)) (col (mod (ms-lane s) 4)))
    (dotimes (k 4 acc)
      (let ((x (aref (ms-left s) (+ base row k)))
            (y (aref (ms-right s) (+ base (* 4 k) col))))
        (setq acc
              (ecase kind
                (:f32 (ffma :f32 :rne x y acc))
                (:f16 (ffma :f16 :rne x y acc))
                (:v2f16
                 (dotimes (i 2 acc)
                   (setq acc (ffma :f32 :rne
                               (fcvt :f32 :f16 :rne (ldb (byte 16 (* 16 i)) x))
                               (fcvt :f32 :f16 :rne (ldb (byte 16 (* 16 i)) y)) acc))))
                (:v4s8 (mali-dot-add t 0 x y acc))
                (:v4u8 (mali-dot-add nil 0 x y acc))))))))

(defmalisem "MMUL.f32" :shader (s acc) (ms-matrix s :f32 acc))
(defmalisem "MMUL.f16" :shader (s acc) (ms-matrix s :f16 acc))
(defmalisem "MMUL.v2f16" :shader (s acc) (ms-matrix s :v2f16 acc))
(defmalisem "MMUL.v4s8" :shader (s acc) (ms-matrix s :v4s8 acc))
(defmalisem "MMUL.v4u8" :shader (s acc) (ms-matrix s :v4u8 acc))
