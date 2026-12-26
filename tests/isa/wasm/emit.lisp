;;;; emit.lisp - a module with each instruction of the edition in a function of its own, as WebAssembly text.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The generated typing makes the functions: an instruction's operands are locals of the types that it pops, its
;;;; results go back to locals of theirs, and its indexes name what the module has: memory, table, segment and
;;;; function 0, then, in 3.0, memory and table 1, whose addresses have 64 bits. The module's own validator must
;;;; accept it. The text is the module's bytes, each function's on a line that ends with the instruction's name, so
;;;; that wasm-tools can validate it and name each function's instruction itself (tests wasm_val_*: val.py).

(in-package :isa.wasm)

(defconstant +em-at+ #x1000 "where the module is written")
(defconstant +em-room+ #x10000)
(defconstant +em-functions+ 1024)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun em-types ()
    "the types of a function's locals, in their order"
    (append '(:i32 :i64 :f32 :f64) (when (wasm-has :wasm20) '(:v128 :funcref :externref))))

  (defun em-rows ()
    "((production . I)...): I is the index of the memory or table that the instruction uses"
    (loop for row in (reverse *productions*) for typing = (sixth row)
          unless (eq (caar typing) :beyond)
            append (cons (cons row 0)
                         (when (and (wasm-has :wasm30) (or (find :mem (cddr typing) :key #'car) (find :table (cddr typing) :key #'car)))
                           (list (cons row 1))))))

  (defun em-field (kind place typing i)
    "a value of the immediate KIND, the instruction's PLACE-th"
    (ecase kind
      ;; the natural alignment, as a power of two
      (:memarg (let ((bits (fourth (find-if (lambda (p) (member (car p) '(:align :align=))) (cddr typing)))))
                 (list* (1- (integer-length (floor bits 8))) (+ 300 i) (when (= i 1) '(1)))))
      ((:memidx :tableidx) i)
      ((:labelidx :funcidx :typeidx :localidx :globalidx :dataidx :elemidx :reserved) 0)
      (:labels '(0 1 0)) (:blocktype :i32) (:types '(:i64)) (:heaptype :func)
      (:i32 -123456) (:i64 -1234567890123) (:f32 #x3FC00000) (:f64 #x3FF8000000000000)
      (:bytes #x0F0E0D0C0B0A09080706050403020100)
      (:lanes #x1F1E1D1C1B1A19181716151413121110)
      (:laneidx (1- (third (find-if (lambda (p) (and (eq (car p) :lane) (= (second p) place))) (cddr typing)))))))

  (defun em-type (term typing i)
    "the value type that TERM of TYPING stands for in the module"
    (flet ((address () (if (= i 1) :i64 :i32)))
      (cond ((consp term) (ecase (car term) (:min (em-type (second term) typing i)) (:ref :funcref) (:valtype :i64)))
            ((member term (em-types)) term)
            ((member term '(:at :at1 :at2)) (address))
            ((member term '(:rt :rt1 :rt2 :ref)) :funcref)
            ;; a local's or global's type, or any (drop, select)
            ((eq term :t) :i32)
            (t (error "no type ~S in ~S" term typing)))))

  (defun em-sequence-p (term) (and (keywordp term) (char= (char (symbol-name term) (1- (length (symbol-name term)))) #\*)))

  (defun em-local (type) (or (position type (em-types)) (error "no local of ~S" type)))

  (defun em-instruction (row i)
    (destructuring-bind (name byte sub fields key typing &rest more) row
      (declare (ignore byte sub more))
      (flet ((it () `(wasm-emit ,name ,@(loop for k in fields for place from 0 collect (em-field k place typing i)))))
        (case (first key)
          ;; the instructions with a body, and the delimiters, which stand in one
          ((:block :loop) `(,(it) (wasm-emit "i32.const" 1) (wasm-emit "end") (wasm-emit "drop")))
          (:if `((wasm-emit "local.get" 0) ,(it) (wasm-emit "i32.const" 1) (wasm-emit "else") (wasm-emit "i32.const" 2)
                 (wasm-emit "end") (wasm-emit "drop")))
          (:else `((wasm-emit "local.get" 0) (wasm-emit "if" :empty) ,(it) (wasm-emit "end")))
          (:end `((wasm-emit "block" :empty) ,(it)))
          (t (destructuring-bind (pops &optional pushes &rest premises) typing
               (declare (ignore premises))
               ;; the labels and types named by index 0 take and give nothing
               `((wasm-emit "block" :empty)
                 ,@(loop for term in pops unless (em-sequence-p term)
                         collect `(wasm-emit "local.get" ,(em-local (em-type term typing i))))
                 ,(it)
                 ,@(loop for term in (reverse pushes) unless (or (eq term :any) (em-sequence-p term))
                         collect `(wasm-emit "local.set" ,(em-local (em-type term typing i))))
                 (wasm-emit "end")))))))))

(declaim (type (simple-array u32 (1024)) *em-ends*) (type u32 *em-code*))
(defvar *em-ends* (make-array 1024 :element-type 'u32 :initial-element 0))
(defparameter *em-code* 0 "the first function's place")

(defmacro em-functions ()
  "a function of the program for each instruction: its body"
  `(progn ,@(loop for (row . i) in (em-rows) for n from 0
                  collect `(defun ,(intern (format nil "EM-F~D" n)) ()
                             (with-size
                               (wasm-emit-count ,(length (em-types)))
                               ,@(loop for type in (em-types) collect '(wasm-emit-count 1) collect `(wasm-emit-valtype ,type))
                               ,@(em-instruction row i)
                               (wasm-emit "end"))
                             (setf (aref *em-ends* ,n) *we-at*)
                             nil))))
(em-functions)

(defmacro em-module ()
  (let* ((rows (em-rows)) (n (length rows)) (later (wasm-has :wasm20)) (two (wasm-has :wasm30)))
    (when (> n +em-functions+) (error "~D functions" n))
    `(progn
       (wasm-module-begin +em-at+ +em-room+)
       (with-section (:type) (wasm-emit-count 1) (wasm-emit-functype () ()))
       (with-section (:func) (wasm-emit-count ,n) (dotimes (k ,n) (wasm-emit-count 0)))
       (with-section (:table)
         (wasm-emit-count ,(if two 2 1))
         ;; before 2.0 an element type is the one of functions, before it is a value type
         (wasm-emit-u8 ,(wasm-format :heaptypes :func)) (wasm-emit-limits :i32 1 10)
         ,@(when two '((wasm-emit-valtype :funcref) (wasm-emit-limits :i64 1 10))))
       (with-section (:mem) (wasm-emit-count ,(if two 2 1)) (wasm-emit-limits :i32 1 2) ,@(when two '((wasm-emit-limits :i64 1 2))))
       (with-section (:global) (wasm-emit-count 1) (wasm-emit-valtype :i32) (wasm-emit-u8 1) (wasm-emit "i32.const" 7) (wasm-emit "end"))
       ,@(when later
           ;; a passive segment each: function 0, and three bytes
           '((with-section (:elem) (wasm-emit-count 1) (wasm-emit-u8 1) (wasm-emit-u8 0) (wasm-emit-count 1) (wasm-emit-count 0))
             (with-section (:datacnt) (wasm-emit-count 1))))
       (with-section (:code)
         (wasm-emit-count ,n)
         (setq *em-code* *we-at*)
         ,@(loop for k below n collect `(,(intern (format nil "EM-F~D" k)))))
       ,@(when later
           '((with-section (:data) (wasm-emit-count 1) (wasm-emit-u8 1) (wasm-emit-count 3) (wasm-emit-fixed #x030201 3))))
       (wasm-module-end))))

(defun em-line (from to)
  (declare (type u32 from to))
  (host-write-string "  \"")
  (dotimes (k (- to from)) (host-write-string "\\") (host-write-hex (mem-read 8 (+ from k)) 2))
  (host-write-string "\"")
  nil)

(defmacro em-lines ()
  `(progn
     ,@(loop for (row . i) in (em-rows) for n from 0
             collect `(progn (em-line ,(if (= n 0) '*em-code* `(aref *em-ends* ,(1- n))) (aref *em-ends* ,n))
                             (host-write-string ,(format nil " ;; ~A~:[~; 1~]~%" (car row) (= i 1)))))))

(defmacro em-tail (size) `(em-line (aref *em-ends* ,(1- (length (em-rows)))) (+ +em-at+ ,size)))

(define-entry main "main" ()
  (let ((n (em-module)))
    (declare (type u32 n))
    (when (= n 0) (host-write-string ";; refused: ") (host-write-dec *we-why*) (host-newline))
    (host-write-string "(module binary") (host-newline)
    (em-line +em-at+ *em-code*) (host-newline)
    (em-lines)
    (em-tail n)
    (host-write-string ")") (host-newline)
    (let ((why (wasm-validate +em-at+ n #x20000 #x10000)))
      (declare (type u32 why))
      (host-write-string ";; the validator: ") (host-write-dec why)
      (unless (= why 0) (host-write-string " at ") (host-write-dec *wv-place*))
      (host-newline))))
#-ctil (main)
