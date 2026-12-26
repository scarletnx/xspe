;;;; engine.lisp - every numeric instruction of the description on edge operands, as a script for JavaScript engines.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For each production whose typing takes and gives numbers only, one exported function reads the operands from
;;;; memory, runs the instruction and stores its result: the module is the emitter's (src/isa/wasm/emit.lisp),
;;;; the choice, the operands' types and the results' are the generated typing's. The script this prints holds the
;;;; module, the operands and what WASM-EXECUTE gives for them; engine.js, before it, runs the module in the engine
;;;; and compares (tests.cmake: the tests wasm_engine_<engine>). A line: the function, the instruction, its result's
;;;; lane type, N when an arithmetic NaN may be any quiet one ([WASM3] 4.3.3), E when the bits are exact, R when the
;;;; instruction is relaxed; then the cases, operands and result in hexadecimal, or t for a trap.

(in-package :isa.wasm)

(defconstant +engine-at+ #x1000 "where the module is written")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun engine-moves (type)
    (ecase type (:i32 '("i32.load" "i32.store" 2)) (:i64 '("i64.load" "i64.store" 3)) (:f32 '("f32.load" "f32.store" 2))
      (:f64 '("f64.load" "f64.store" 3)) (:v128 '("v128.load" "v128.store" 4)))))

(defmacro emit-engine-module ()
  (let ((rows (engine-rows)))
    `(progn
       (wasm-module-begin +engine-at+ #x40000)
       (with-section (:type) (wasm-emit-count 1) (wasm-emit-functype (:i32) ()))
       (with-section (:func) (wasm-emit-count ,(length rows)) (dotimes (k ,(length rows)) (wasm-emit-count 0)))
       (with-section (:mem) (wasm-emit-count 1) (wasm-emit-limits :i32 1))
       (with-section (:export)
         (wasm-emit-count ,(1+ (length rows)))
         (wasm-emit-name "m") (wasm-emit-extern :mem) (wasm-emit-count 0)
         ,@(loop for i below (length rows)
                 collect `(progn (wasm-emit-name ,(format nil "f~D" i)) (wasm-emit-extern :func) (wasm-emit-count ,i))))
       (with-section (:code)
         (wasm-emit-count ,(length rows))
         ,@(loop for (row . lane) in rows for (pops pushes) = (sixth row)
                 collect `(with-size
                            (wasm-emit-count 0)
                            (wasm-emit "local.get" 0)
                            ,@(loop for type in pops for at from 0 by 16 for (load store align) = (engine-moves type)
                                    collect `(progn (wasm-emit "local.get" 0) (wasm-emit ,load (,align ,at))))
                            (wasm-emit ,(car row) ,@(when lane (list lane)))
                            (wasm-emit ,(second (engine-moves (car pushes))) (,(third (engine-moves (car pushes))) 48))
                            (wasm-emit "end"))))
       (wasm-module-end))))

;;; the operands

(defvar *seed* 525)
(defun roll (n)
  (setq *seed* (wrap 64 (+ (* *seed* 6364136223846793005) 1442695040888963407)))
  (mod (ash *seed* -33) n))

(defun int-edges (w)
  (append (list 0 1 2 (1- w) w (1+ w) (ash 1 (1- w)) (1- (ash 1 (1- w))) (ones w) (1- (ones w)) (1+ (ash 1 (1- w))))
          (list (wrap w #x5555555555555555) (wrap w #x0123456789ABCDEF) (wrap w #xFEDCBA9876543210))
          ;; a lane at a narrower type's bounds
          (loop for n in '(8 16 32) when (< n w) append (list (ash 1 (1- n)) (ones n) (ash 1 n) (wrap w (- (ash 1 (1- n))))
                                                            (wrap w (- -1 (ash 1 (1- n))))))))

(defun float-ratio (f n d)
  (ecase f
    (:f32 (fdiv :f32 :rne (int-to-f :f32 :rne n) (int-to-f :f32 :rne d)))
    (:f64 (fdiv :f64 :rne (int-to-f :f64 :rne n) (int-to-f :f64 :rne d)))))

(defun float-edges (f)
  (let* ((w (wasm-width f)) (m (if (= w 32) 23 52)) (inf (- (ash 1 (1- w)) (ash 1 m))) (sign (ash 1 (1- w))))
    (flet ((num (n d) (float-ratio f n d)))
      (let ((l (append (list 0 1 (1- (ash 1 m)) (ash 1 m) (1- inf) inf (logior inf (ash 1 (1- m))) (logior inf 1) (ones (1- w)))
                       (list (num 1 1) (num 1 2) (num 3 2) (num 5 2) (num 1 3) (num 10 1) (1- (num 1 2)) (1+ (num 1 1)))
                       ;; the integer types' bounds, and the values beside them
                       (loop for b in '(31 32 63 64) for v = (num (ash 1 b) 1) append (list (1- v) v (1+ v)))
                       (list (num (1- (ash 1 31)) 1) (num (ash 1 (1- m)) 1) (1+ (num (ash 1 (1- m)) 1))))))
        (append l (mapcar (lambda (x) (logior x sign)) l))))))

(defun edges (type)
  (if (member type '(:f32 :f64)) (float-edges type) (int-edges (wasm-width type))))

(defun pick (l) (nth (roll (length l)) l))

(defun lane-type (key)
  "the type of the lanes that KEY's vector instruction reads"
  (let ((ty (if (member (car key) '(:vnarrow :vcvtop :vextunop :vextbinop :vextternop)) (fifth key) (second key))))
    (if (eq ty :v128) :i32 ty)))

(defun operand (type key)
  (if (eq type :v128)
      (let* ((ty (lane-type key)) (w (wasm-width ty)) (l (edges ty)))
        (loop for i below (floor 128 w) sum (ash (if (= (roll 4) 0) (wrap w (roll (ash 1 40))) (pick l)) (* i w))))
      (pick (edges type))))

(defun cases (pops key)
  "the operands: every edge of one, every pair of edges of two scalars, a sample of the rest"
  (cond ((member :v128 pops) (loop repeat 60 collect (mapcar (lambda (type) (operand type key)) pops)))
        ((cdr pops)
         (let* ((a (edges (car pops))) (b (edges (second pops))) (all (* (length a) (length b))) (step (max 1 (floor all 400))))
           (loop for i from 0 below all by step for j = (if (> step 1) (+ i (roll step)) i)
                 when (< j all) collect (list (nth (floor j (length b)) a) (nth (mod j (length b)) b)))))
        (t (mapcar #'list (append (edges (car pops)) (loop repeat 20 collect (wrap (wasm-width (car pops)) (* (roll (ash 1 31)) (roll (ash 1 31))))))))))

(defun run-one (cpu row lane operands)
  "the result of ROW on OPERANDS, or NIL for a trap"
  (loop for v in operands for i from 0 do (setf (aref (wasm-stack cpu) i) v))
  (setf (wasm-sp cpu) (length operands) (wasm-exc cpu) 0
        (wasm-imm cpu) (or lane 0) (wasm-lane cpu) (if (and lane (< lane 256)) lane 0))
  (wasm-execute cpu (wasm-key (second row) (third row)))
  (cond ((/= (wasm-exc cpu) 0) nil)
        ((/= (wasm-sp cpu) 1) (error "~A leaves ~D values" (car row) (wasm-sp cpu)))
        (t (aref (wasm-stack cpu) 0))))

(defun result-lanes (row)
  (let* ((key (fifth row)) (push (car (second (sixth row)))) (ty (second key)))
    (cond ((not (eq push :v128)) push)
          ((and (member ty '(:f32 :f64)) (not (eq (car key) :vrelop))) ty)
          (t :v128))))

(defun result-mark (row)
  (cond ((search "relaxed" (car row)) "R")
        ((some (lambda (s) (search s (car row))) '(".abs" ".neg" "copysign" "reinterpret" "pmin" "pmax" "splat" "_lane")) "E")
        (t "N")))

(let ((size (emit-engine-module)) (cpu (make-wasm)) (n 0))
  (when (= size 0) (error "the module is refused: ~D" *we-why*))
  (format t "const MODULE=\"")
  (dotimes (i size) (format t "~2,'0x" (mem-read 8 (+ +engine-at+ i))))
  (format t "\";~%const CASES=`~%")
  (loop for (row . lane) in (engine-rows) for i from 0 for (pops) = (sixth row) do
    (format t "~D ~A~@[/~X~] ~(~A~) ~A" i (car row) lane (result-lanes row) (result-mark row))
    (dolist (operands (cases pops (fifth row)))
      (incf n)
      (let ((r (run-one cpu row lane operands)))
        (format t " ~{~X,~}~:[t~;~:*~X~]" operands r)))
    (terpri))
  (format t "`;~%main(~D);~%" n))
