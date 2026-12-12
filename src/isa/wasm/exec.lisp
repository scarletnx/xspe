;;;; exec.lisp - instantiate every binary production from the WebAssembly grammar [WASM3] [WASMTH].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.wasm)

(defmacro define-wasm ()
  `(progn
     ,@(loop for (name byte sub fields key) in (reverse *productions*)
             for mnemonic = (intern (string-upcase name))
             collect `(definsn wasm ,mnemonic ,(format nil "~40,'0B" (wasm-key byte sub))
                        ,(wasm-body key)))))

(define-wasm)
(defun wasm-illegal (cpu word)
  (declare (type wasm cpu) (type (unsigned-byte 40) word) (ignore word))
  (with-isa (wasm) (raise :illegal)))

(define-decoder wasm-decode wasm)
(define-executor wasm-execute wasm :illegal wasm-illegal)

;; Reference execution of a validated expression. Resolve byte boundaries
;; and block exits once. Only the normalised executor goes into a kit.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun wasm-link (bytes)
    (let ((code (make-array (length bytes))) (open nil) (pc 0))
      (loop while (< pc (length bytes)) do
        (multiple-value-bind (name args next word) (wasm-read bytes pc)
          (let* ((row (gethash word *by-code*)) (op (car (fifth row)))
                 (entry (list op args next word nil nil)))
            (setf (aref code pc) entry)
            (case op
              ((:block :loop :if :try_table) (push entry open))
              (:else (unless (eq (caar open) :if) (error "unexpected ~A" name))
                     (setf (fifth (car open)) next))
              (:end (when open (setf (sixth (pop open)) next))))
            (setq pc next))))
      (when open (error "unterminated WebAssembly block"))
      code))

  (defun wasm-bind (cpu row args)
    (let* ((fields (fourth row)) (key (fifth row)) (a (first args)) (b (second args)))
      (loop for k in fields for v in args do
        (when (and (member k '(:memidx :tableidx :dataidx :elemidx)) (/= v 0))
          (setf (wasm-exc cpu) 16))
        (when (eq k :laneidx)
          (let ((n (if (eq (second key) :v128) (floor 128 (parse-integer (symbol-name (third key))))
                       (parse-integer (symbol-name (fourth key))))))
            (when (>= v n) (error "invalid lane ~D" v))
            (setf (wasm-lane cpu) v))))
      (setf (wasm-imm cpu)
            (case (car fields)
              (:memarg (second a))
              (:lanes (loop for x in a for i from 0 sum (ash x (* 8 i))))
              (:i64 (wrap 64 a))
              ((:i32 :heaptype) (wrap 32 a))
              (t (if (and (integerp a) (>= a 0)) a 0)))
            (wasm-index cpu)
            (case (car fields)
              (:memarg (third a))
              (:castop (wrap 32 (fourth args)))
              (t (if (integerp b) b 0))))))

  (defun wasm-run (cpu bytes &optional (budget 10000))
    (let ((code (wasm-link bytes)) (frames nil))
      (loop while (and (< (wasm-pc cpu) (length bytes)) (= (wasm-exc cpu) 0)) do
        (when (< (decf budget) 0) (error "WebAssembly step limit"))
        (let ((entry (aref code (wasm-pc cpu))) (branch nil))
          (destructuring-bind (op args next word alternate exit) entry
            (setf (wasm-npc cpu) next (wasm-taken cpu) 0)
            (wasm-bind cpu (gethash word *by-code*) args)
            (case op
              ((:block :loop :if :try_table)
               (when (or (and (integerp (car args)) (>= (car args) 0)) (second args))
                 (setf (wasm-exc cpu) 16))
               (push (list entry (- (wasm-sp cpu) (if (eq op :if) 1 0))) frames)
               (setf (wasm-target cpu) (or alternate (1- exit))))
              (:end (pop frames))
              ((:else :br :br_if :br_table :br_on_null :br_on_non_null :br_on_cast :br_on_cast_fail)
               (let* ((depth (case op
                               (:else 0)
                               ((:br_on_cast :br_on_cast_fail) (second args))
                               (:br_table (let ((i (if (plusp (wasm-sp cpu))
                                                       (aref (wasm-stack cpu) (1- (wasm-sp cpu))) 0)))
                                            (or (nth i (first args)) (second args))))
                               (t (first args))))
                      (tail (nthcdr depth frames)) (block (caar tail))
                      (again (eq (car block) :loop)))
                 (when (> depth (length frames)) (error "unknown label"))
                 (setf branch tail (wasm-target cpu)
                       (cond (again (third block)) (block (sixth block)) (t (length bytes)))))))
            (when (= (wasm-exc cpu) 0) (wasm-execute cpu word))
            (when (= (wasm-exc cpu) 0)
              (when (and branch (= (wasm-taken cpu) 1))
                (let* ((block (caar branch)) (base (second (car branch)))
                       (again (eq (car block) :loop))
                       (result (and (not again) (not (eql (first (second block)) -64)))))
                  (when result
                    (setf (aref (wasm-stack cpu) base) (aref (wasm-stack cpu) (1- (wasm-sp cpu)))))
                  (setf (wasm-sp cpu) (+ base (if result 1 0)) frames (if again branch (cdr branch)))))
              (setf (wasm-pc cpu) (wasm-npc cpu))))))
      cpu)))
