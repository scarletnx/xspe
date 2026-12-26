;;;; wasm.lisp - tools/isameas's WebAssembly: a module that times each instruction in an engine, and the engine's model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The core here is an engine (V8, SpiderMonkey, JavaScriptCore, Wasmtime), and a class is one instruction. Nothing
;;;; names an instruction to measure: they are the productions that the generated typing gives number operands and
;;;; one number result, and the loads (an address in, a number out). The module is the emitter's
;;;; (src/isa/wasm/emit.lisp) and times itself: it imports WASI's clock_time_get and fd_write, so an engine's shell
;;;; needs these two functions and no more, and runs every kernel in a loop that it doubles until it takes a
;;;; millisecond, then keeps the fastest of eight. wasm.py runs an engine on it and writes the results.
;;;;
;;;; A kernel is a function of a count. As in isameas.lisp, the latency chain feeds each instruction's result to the
;;;; next one's first operand of the result's type. An instruction without one (i64.eq, a conversion) is not measured:
;;;; its operands would never change, and an engine takes it out of the loop. The throughput block runs twelve such
;;;; chains side by side: what is left is the rate, or a twelfth of the latency when that is more. The other operands
;;;; are 1 (1.0 in a float's lanes), read from memory before the loop, two in turn, so that no compiler knows them. A
;;;; load's chain reads address 0, whose bytes are 0.
;;;;
;;;; Each figure is over the reference's, the first kernel of each module, timed beside it: a chain of i32.add and
;;;; i32.xor in turn, one cycle of the core each, which no algebra makes shorter (JavaScriptCore folds a chain of
;;;; i32.add). An engine may still see through a chain (f64.neg twice), and a core that predicts what a load reads: a
;;;; latency below 0.7 or a throughput below 0.1 is such a one, not a price, and the instruction is left out
;;;; (wasm.py).
;;;;
;;;; Two modules, because an engine refuses a module whole: the relaxed SIMD instructions are in the second.

(in-package :isa.wasm)

(defconstant +im-at+ #x10000)
(defconstant +im-room+ #x100000)
(defconstant +im-rows+ 1024 "where the module leaves its results: IM-EMIT-START")
(defconstant +im-lat-n+ 64)
(defconstant +im-chains+ 12)
(defconstant +im-passes+ 5)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *im-types* '(:i32 :i64 :f32 :f64 :v128))
  (defvar *im-kernels* nil "((row . :lat or :tp)...) of the module being written")

  (defun im-type (term) (if (eq term :at) :i32 term))

  (defun im-row-p (row)
    (destructuring-bind (name byte sub fields key (pops &optional pushes &rest premises) &rest more) row
      (declare (ignore name byte sub more))
      (and pops (= (length pushes) 1) (member (car pushes) *im-types*)
           (every (lambda (x) (or (eq x :at) (member x *im-types*))) pops)
           (not (eq (car key) :atomic))
           (every (lambda (p) (member (car p) '(:lane :mem :align))) premises)
           (subsetp fields '(:laneidx :lanes :memarg))
           (or (not (member :at pops)) (null (cdr pops)))
           (im-chain row))))

  (defun im-chain (row)
    "the operand that takes the result of the instruction before, or nil"
    (destructuring-bind (pops pushes &rest premises) (sixth row)
      (declare (ignore premises))
      (position (car pushes) pops :key #'im-type)))

  (defun im-relaxed-p (row) (search "relaxed" (first row)))

  (defun im-module-kernels (relaxed)
    (loop for row in (reverse *productions*)
          when (and (im-row-p row) (eq (and relaxed t) (and (im-relaxed-p row) t)))
            append (list (cons row :lat) (cons row :tp))))

  (defun im-lane-type (row)
    "the type of the lanes of ROW's vector operands: what a 1 is"
    (let ((ty (find-if (lambda (x) (member x '(:f32 :f64))) (reverse (cdr (fifth row)))))) (or ty :i32)))

  (defun im-constant (type row k)
    "the address of the K-th constant 1 of TYPE"
    (+ 256 (* 32 (position (if (eq type :v128) (list :v128 (im-lane-type row)) (list type))
                           '((:i32) (:i64) (:f32) (:f64) (:v128 :i32) (:v128 :f32) (:v128 :f64)) :test #'equal))
       (* 16 k)))

  (defun im-load (type) (ecase type (:i32 '("i32.load" 2)) (:i64 '("i64.load" 3)) (:f32 '("f32.load" 2)) (:f64 '("f64.load" 3)) (:v128 '("v128.load" 4))))
  (defun im-store (type) (ecase type (:i32 '("i32.store" 2)) (:i64 '("i64.store" 3)) (:f32 '("f32.store" 2)) (:f64 '("f64.store" 3)) (:v128 '("v128.store" 4))))

  (defun im-fields (row)
    (let ((align (find :align (cddr (sixth row)) :key #'car)))
      (loop for k in (fourth row)
            collect (ecase k (:laneidx 0) (:lanes #x0F0E0D0C0B0A09080706050403020100)
                      (:memarg (list (1- (integer-length (floor (fourth align) 8))) 0))))))

  (defun im-reference ()
    "the body of the first kernel: IM-KERNEL's of a latency, the operands' constants locals 2 and 3"
    `((wasm-emit-count 1) (wasm-emit-count 3) (wasm-emit-valtype :i32)
      ,@(loop for local in '(2 3)
              append `((wasm-emit "i32.const" 0) (wasm-emit "i32.load" (2 256)) (wasm-emit "local.set" ,local)))
      (wasm-emit "loop" :empty)
      ,@(loop for n below +im-lat-n+
              append `((wasm-emit "local.get" 1) (wasm-emit "local.get" ,(+ 2 (mod n 2)))
                       (wasm-emit ,(if (evenp n) "i32.add" "i32.xor")) (wasm-emit "local.set" 1)))
      (wasm-emit "local.get" 0) (wasm-emit "i32.const" -1) (wasm-emit "i32.add") (wasm-emit "local.tee" 0)
      (wasm-emit "br_if" 0) (wasm-emit "end")
      (wasm-emit "i32.const" 0) (wasm-emit "local.get" 1) (wasm-emit "i32.store" (2 768))))

  (defun im-kernel (row mode)
    "the body of a kernel: its count is local 0; then the chains or destinations, then each operand's two constants"
    (destructuring-bind (pops pushes &rest premises) (sixth row)
      (declare (ignore premises))
      (let* ((chain (im-chain row)) (out (car pushes)) (dests (if (eq mode :lat) 1 +im-chains+))
             (loads (member :at pops))
             ;; an operand's constant K: local 1 + dests + 2 * operand + K
             (groups (append (list (list dests out)) (loop for p in pops collect (list 2 (im-type p))))))
        (flet ((const (i k) (+ 1 dests (* 2 i) (mod k 2)))
               (get-constant (i k)
                 (if loads '((wasm-emit "i32.const" 0) (wasm-emit "i32.load" (2 0)))
                     (let ((type (im-type (nth i pops))))
                       `((wasm-emit "i32.const" 0)
                         (wasm-emit ,(first (im-load type)) (,(second (im-load type)) ,(im-constant type row k))))))))
          `((wasm-emit-count ,(length groups))
            ,@(loop for (n type) in groups collect `(wasm-emit-count ,n) collect `(wasm-emit-valtype ,type))
            ,@(loop for i below (length pops)
                    append (loop for k below 2 append (append (get-constant i k) `((wasm-emit "local.set" ,(const i k))))))
            ,@(loop for d below dests append `((wasm-emit "local.get" ,(const chain 0)) (wasm-emit "local.set" ,(1+ d))))
            (wasm-emit "loop" :empty)
            ,@(loop for n below (if (eq mode :lat) +im-lat-n+ (* +im-passes+ +im-chains+)) for d = (1+ (mod n dests))
                    append `(,@(loop for i below (length pops)
                                     collect `(wasm-emit "local.get" ,(if (eql i chain) d (const i (+ n (floor n dests))))))
                             (wasm-emit ,(first row) ,@(im-fields row))
                             (wasm-emit "local.set" ,d)))
            (wasm-emit "local.get" 0) (wasm-emit "i32.const" -1) (wasm-emit "i32.add") (wasm-emit "local.tee" 0)
            (wasm-emit "br_if" 0) (wasm-emit "end")
            ;; every destination read, or the loop would do nothing
            ,@(loop for d below dests
                    append `((wasm-emit "i32.const" 0) (wasm-emit "local.get" ,(1+ d))
                             (wasm-emit ,(first (im-store out)) (,(second (im-store out)) 768))))))))))

(defmacro im-clock (at) `(progn (wasm-emit "i32.const" 1) (wasm-emit "i64.const" 0) (wasm-emit "i32.const" ,at) (wasm-emit "call" 0) (wasm-emit "drop")))

(defun im-emit-time ()
  "function 2, time(kernel, count) -> nanoseconds"
  (with-size
    (wasm-emit-count 0)
    (im-clock 512)
    (wasm-emit "local.get" 1) (wasm-emit "local.get" 0) (wasm-emit "call_indirect" 0 0)
    (im-clock 520)
    (wasm-emit "i32.const" 0) (wasm-emit "i64.load" (3 520))
    (wasm-emit "i32.const" 0) (wasm-emit "i64.load" (3 512)) (wasm-emit "i64.sub") (wasm-emit "end")))

(defun im-emit-start (n)
  "function 3, _start: each of the N kernels timed, the reference beside it (the core's clock moves in a run), then all
   the results to file 1, 24 bytes for each kernel: its nanoseconds, the counts of the kernel and of the reference
   (32 bits each), the reference's nanoseconds. Locals: 0 the kernel, 1 its count, 2 the runs left, 3 the reference's
   count; 4 the kernel's best, 5 this one, 6 the reference's best"
  (declare (type u32 n))
  (with-size
    (wasm-emit-count 2) (wasm-emit-count 4) (wasm-emit-valtype :i32) (wasm-emit-count 3) (wasm-emit-valtype :i64)
    (wasm-emit "loop" :empty)
    (wasm-emit "i32.const" 16) (wasm-emit "local.set" 1)
    ;; the count doubled until the kernel takes a millisecond
    (wasm-emit "loop" :empty)
    (wasm-emit "local.get" 1) (wasm-emit "i32.const" 1) (wasm-emit "i32.shl") (wasm-emit "local.set" 1)
    (wasm-emit "local.get" 0) (wasm-emit "local.get" 1) (wasm-emit "call" 2) (wasm-emit "local.tee" 4)
    (wasm-emit "i64.const" 1000000) (wasm-emit "i64.lt_u")
    (wasm-emit "local.get" 1) (wasm-emit "i32.const" #x10000000) (wasm-emit "i32.lt_u") (wasm-emit "i32.and")
    (wasm-emit "br_if" 0) (wasm-emit "end")
    ;; the first kernel is the reference
    (wasm-emit "local.get" 0) (wasm-emit "i32.eqz") (wasm-emit "if" :empty)
    (wasm-emit "local.get" 1) (wasm-emit "local.set" 3) (wasm-emit "end")
    (wasm-emit "i64.const" -1) (wasm-emit "local.set" 6)
    (wasm-emit "i32.const" 8) (wasm-emit "local.set" 2)
    (wasm-emit "loop" :empty)
    (macrolet ((best (kernel count place)
                 `(progn
                    (wasm-emit ,@kernel) (wasm-emit "local.get" ,count) (wasm-emit "call" 2) (wasm-emit "local.tee" 5)
                    (wasm-emit "local.get" ,place) (wasm-emit "local.get" 5) (wasm-emit "local.get" ,place)
                    (wasm-emit "i64.lt_u") (wasm-emit "select") (wasm-emit "local.set" ,place))))
      (best ("i32.const" 0) 3 6)
      (best ("local.get" 0) 1 4))
    (wasm-emit "local.get" 2) (wasm-emit "i32.const" -1) (wasm-emit "i32.add") (wasm-emit "local.tee" 2)
    (wasm-emit "br_if" 0) (wasm-emit "end")
    (macrolet ((keep (local store align at)
                 `(progn
                    (wasm-emit "local.get" 0) (wasm-emit "i32.const" 24) (wasm-emit "i32.mul") (wasm-emit "local.get" ,local)
                    (wasm-emit ,store (,align (+ +im-rows+ ,at))))))
      (keep 4 "i64.store" 3 0) (keep 1 "i32.store" 2 8) (keep 3 "i32.store" 2 12) (keep 6 "i64.store" 3 16))
    (wasm-emit "local.get" 0) (wasm-emit "i32.const" 1) (wasm-emit "i32.add") (wasm-emit "local.tee" 0)
    (wasm-emit "i32.const" n) (wasm-emit "i32.lt_u") (wasm-emit "br_if" 0) (wasm-emit "end")
    ;; an iovec at 528: the results' address and size
    (wasm-emit "i32.const" 0) (wasm-emit "i32.const" +im-rows+) (wasm-emit "i32.store" (2 528))
    (wasm-emit "i32.const" 0) (wasm-emit "i32.const" (* 24 n)) (wasm-emit "i32.store" (2 532))
    (wasm-emit "i32.const" 1) (wasm-emit "i32.const" 528) (wasm-emit "i32.const" 1) (wasm-emit "i32.const" 536)
    (wasm-emit "call" 1) (wasm-emit "drop") (wasm-emit "end")))

(defmacro im-write-module (relaxed)
  "-> the size of the module at +IM-AT+ of the kernels that RELAXED takes"
  (let* ((kernels (im-module-kernels relaxed)) (n (1+ (length kernels))))
    `(progn
       (wasm-module-begin +im-at+ +im-room+)
       (with-section (:type)
         (wasm-emit-count 5)
         (wasm-emit-functype (:i32) ()) (wasm-emit-functype () ()) (wasm-emit-functype (:i32 :i64 :i32) (:i32))
         (wasm-emit-functype (:i32 :i32 :i32 :i32) (:i32)) (wasm-emit-functype (:i32 :i32) (:i64)))
       (with-section (:import)
         (wasm-emit-count 2)
         (wasm-emit-name "wasi_snapshot_preview1") (wasm-emit-name "clock_time_get") (wasm-emit-extern :func) (wasm-emit-count 2)
         (wasm-emit-name "wasi_snapshot_preview1") (wasm-emit-name "fd_write") (wasm-emit-extern :func) (wasm-emit-count 3))
       (with-section (:func)
         (wasm-emit-count ,(+ n 2)) (wasm-emit-count 4) (wasm-emit-count 1) (dotimes (k ,n) (wasm-emit-count 0)))
       (with-section (:table) (wasm-emit-count 1) (wasm-emit-valtype :funcref) (wasm-emit-limits :i32 ,n))
       (with-section (:mem) (wasm-emit-count 1) (wasm-emit-limits :i32 1))
       (with-section (:export)
         (wasm-emit-count 2)
         (wasm-emit-name "memory") (wasm-emit-extern :mem) (wasm-emit-count 0)
         (wasm-emit-name "_start") (wasm-emit-extern :func) (wasm-emit-count 3))
       (with-section (:elem)
         (wasm-emit-count 1) (wasm-emit-count 0) (wasm-emit "i32.const" 0) (wasm-emit "end")
         (wasm-emit-count ,n) (dotimes (k ,n) (wasm-emit-count (+ k 4))))
       (with-section (:code)
         (wasm-emit-count ,(+ n 2))
         (im-emit-time) (im-emit-start ,n)
         (with-size ,@(im-reference) (wasm-emit "end"))
         ,@(loop for (row . mode) in kernels collect `(with-size ,@(im-kernel row mode) (wasm-emit "end"))))
       (with-section (:data)
         ;; the constants, IM-CONSTANT's table: each twice
         (wasm-emit-count 1) (wasm-emit-count 0) (wasm-emit "i32.const" 256) (wasm-emit "end") (wasm-emit-count 224)
         (dotimes (k 2) (wasm-emit-fixed 1 16))
         (dotimes (k 2) (wasm-emit-fixed 1 16))
         (dotimes (k 2) (wasm-emit-fixed #x3F800000 16))
         (dotimes (k 2) (wasm-emit-fixed #x3FF0000000000000 16))
         (dotimes (k 2) (wasm-emit-fixed #x00000001000000010000000100000001 16))
         (dotimes (k 2) (wasm-emit-fixed #x3F8000003F8000003F8000003F800000 16))
         (dotimes (k 2) (wasm-emit-fixed #x3FF00000000000003FF0000000000000 16)))
       (wasm-module-end))))

(defun im-print-module (size kernels out)
  (when (or (= size 0) (/= (wasm-validate +im-at+ size #x200000 #x100000) 0))
    (error "the module is refused: ~D ~D" *we-why* *wv-place*))
  (format out "module ")
  (dotimes (i size) (format out "~2,'0x" (mem-read 8 (+ +im-at+ i))))
  (format out "~%reference lat ~D~%" +im-lat-n+)
  (loop for (row . mode) in kernels do (format out "~A ~(~A~) ~D~%" (first row) mode (if (eq mode :lat) +im-lat-n+ (* +im-passes+ +im-chains+)))))

(defun im-write-model (in name doc out)
  "the model of the results at IN: (instruction latency throughput) forms"
  (let ((n 0))
    (with-open-file (s out :direction :output :if-exists :supersede)
      (format s ";;;; ~(~A~).lisp - WebAssembly cost model ~(~A~) (generated, do not edit).~%" name name)
      (format s ";;;; SPDX-License-Identifier: GPL-3.0-or-later~%;;;;~%")
      (format s ";;;; Generated by tools/isameas/wasm.lisp: ~A.~%" doc)
      (format s ";;;; Regenerate with the target isameas_wasm (tools/isameas/README.md).~%;;;;~%")
      (format s ";;;; A row: (instruction (:x latency reciprocal-throughput uops \"ports\" source)), in cycles~%")
      (format s ";;;; (an integer add of a chain is one); :x is measured. An instruction without a row was not, and WASM-INSN-COST gives it the~%")
      (format s ";;;; price of its kind in GENERIC-CPU.~%~%(in-package :isa.wasm)~%~%")
      (format s "(defcostmodel ~(~A~) :isa :wasm :role :cpu :unit :cycle~%  :doc ~S~%  :rows~%  (" name doc)
      (dolist (r (isameas::%read-file-forms in))
        (destructuring-bind (insn lat tp) r
          (let ((name (intern (string-upcase insn) :isa.wasm)))
            (unless (find-insn 'wasm name) (error "no instruction ~A" insn))
            (unless (= n 0) (format s "~%   "))
            (incf n)
            (isameas::im-print s (list (intern (string-upcase insn) :keyword)
                                       (list :x (isameas::im-round lat) (isameas::im-round tp) nil "" :x))))))
      (format s "))~%"))
    (format t "isameas: ~D instructions measured, written to ~A~%" n out)))

(let ((step (%setting "isameas")))
  (cond ((equal step "gen")
         (with-open-file (s (%setting "isameas-out") :direction :output :if-exists :supersede)
           (im-print-module (im-write-module nil) (im-module-kernels nil) s)
           (im-print-module (im-write-module t) (im-module-kernels t) s)))
        ((equal step "model")
         (im-write-model (%setting "isameas-in") (%setting "isameas-name") (%setting "isameas-doc") (%setting "isameas-out")))
        (t (error "isameas: --set isameas=gen or isameas=model"))))
