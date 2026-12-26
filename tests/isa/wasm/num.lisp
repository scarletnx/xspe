;;;; num.lisp - every numeric instruction on edge operands, one hash of its results a line.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; wasm_num evaluates it, lower_wasm_num compiles it: the two golden files must say the same, so that a value which
;;;; only one of the two forms takes (a 128-bit complement below zero) shows. That the results are WebAssembly's is
;;;; for wasm_engine_* and wasm_spec to say, on the same instructions.

(in-package :isa.wasm)

(defvar *cpu* (make-wasm))
(declaim (type wasm *cpu*))

(defconstant +rounds+ 48)
(declaim (type (simple-array u64 (16)) *edges*))
(defvar *edges*
  (make-array 16 :element-type 'u64 :initial-contents '(#x0000000000000000 #xFFFFFFFFFFFFFFFF #x8000000080000000 #x8000000000000000 #x7FFFFFFF7FFFFFFF #x7FFFFFFFFFFFFFFF
        #x0000000100000001 #x8080808080808080 #x7F7F7F7F7F7F7F7F #x7FC000007F800000 #xFF800000FFC00001 #x7FF8000000000000
        #x3FF0000000000000 #xBF8000003F000000 #x4F0000004EFFFFFF #x0123456789ABCDEF)))

(declaim (type u64 *seed* *hash*))
(defparameter *seed* 525)
(defparameter *hash* 0)

(defun num-roll ()
  "the next of the edges, or now and then any 64 bits"
  (setq *seed* (wrap 64 (+ (* *seed* 6364136223846793005) 1442695040888963407)))
  (if (= (ldb (byte 3 40) *seed*) 0) *seed* (aref *edges* (ldb (byte 4 50) *seed*))))

(defun num-mix (v)
  (declare (type u64 v))
  (setq *hash* (wrap 64 (* (logxor *hash* v (ash *hash* -29)) #x9E3779B97F4A7C15)))
  nil)

(defun num-operand (slot width)
  (declare (type u32 slot width))
  (let ((low (num-roll)) (high (num-roll)))
    (declare (type u64 low high))
    (setf (aref (wasm-stack *cpu*) slot)
          (cond ((= width 32) (wrap 32 low)) ((= width 64) low) (t (logior low (ash (wrap 128 high) 64)))))
    nil))

(defun num-run (word)
  "the instruction on the operands in the stack: its trap or its result into the hash"
  (declare (type u64 word))
  (setf (wasm-exc *cpu*) 0)
  (wasm-execute *cpu* word)
  (num-mix (wasm-exc *cpu*))
  (when (= (wasm-exc *cpu*) 0)
    (num-mix (wasm-sp *cpu*))
    (num-mix (wrap 64 (aref (wasm-stack *cpu*) 0)))
    (num-mix (wrap 64 (ash (aref (wasm-stack *cpu*) 0) -64))))
  nil)

(defmacro num-rows ()
  `(progn
     ,@(loop for (row . lane) in (engine-rows) for pops = (first (sixth row))
             collect `(progn
                        (setq *hash* 0)
                        (dotimes (round +rounds+)
                          ,@(loop for type in pops for k from 0 collect `(num-operand ,k ,(wasm-width type)))
                          (setf (wasm-sp *cpu*) ,(length pops) (wasm-imm *cpu*) ,(or lane 0)
                                (wasm-lane *cpu*) ,(if (and lane (< lane 256)) lane 0))
                          (num-run ,(wasm-key (second row) (third row))))
                        (host-write-string ,(format nil "~A~@[/~X~] " (car row) lane))
                        (host-write-hex *hash* 16) (host-newline)))))

(defun num-all () (num-rows) 0)
(define-entry main "main" () (num-all))
#-ctil (main)
