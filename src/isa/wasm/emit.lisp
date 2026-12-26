;;;; emit.lisp - WebAssembly modules written into guest memory: sections, types and instructions [WASM3] 5.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host role's encoder, in the static subset: a kit writes a binary module with it, no tool beside it. Every
;;;; opcode, immediate kind, type byte and section number is the generated tables' (gen/opcodes.lisp,
;;;; gen/module.lisp), resolved when the forms expand; the operands are run-time values.
;;;;
;;;;   (wasm-module-begin at room)  a module at guest AT, at most ROOM bytes: its magic and version
;;;;   (with-section (:type) ...)   a section, its size filled in after BODY; one out of a module's order is refused
;;;;   (with-size ...)              a sized run of bytes: a function's body
;;;;   (wasm-emit-functype (:i32 :i32) (:i64))   (wasm-emit-limits :i32 min max flags)
;;;;   (wasm-emit-valtype :i32)  (wasm-emit-extern :func)  (wasm-emit-name "f")  (wasm-emit-count n)
;;;;   (wasm-emit "i32.const" x)    an instruction and its immediates
;;;;   (wasm-module-end)            the module's size in bytes, 0 when it was refused (*WE-WHY*)
;;;;
;;;; An instruction's immediates, in its production's order: a constant is a value of its bits (an i32's or i64's
;;;; may be negative); a memory argument is (ALIGN OFFSET [MEMORY]); a block type is a value type's keyword,
;;;; :EMPTY or a form giving a type index; a heap or value type is a keyword; a vector of labels or types is a list;
;;;; sixteen lanes are one 128-bit value, lane 0 lowest; anything else is an index. An instruction, a type or a
;;;; limit that the build's edition does not have stops the expansion.

(in-package :isa.wasm)

(declaim (type u32 *we-from* *we-at* *we-end* *we-why* *we-rank*))
(defparameter *we-from* 0 "the module's first byte, a guest address")
(defparameter *we-at* 0 "the emitter's next byte")
(defparameter *we-end* 0 "the first byte past its room")
(defparameter *we-why* 0 "why the module is refused: 0 it is not, 1 no room, 2 a section out of order")
(defparameter *we-rank* 0 "the place in a module's order of the last section written, from 1")

(defun wasm-emit-u8 (b)
  (declare (type u32 b))
  (if (>= *we-at* *we-end*)
      (when (= *we-why* 0) (setq *we-why* 1))
      (progn (mem-write 8 *we-at* (wrap 8 b)) (setq *we-at* (+ *we-at* 1))))
  nil)

(defun wasm-emit-fixed (v bytes)
  "the BYTES bytes of V, little-endian"
  (declare (type u128 v) (type u32 bytes))
  (dotimes (k bytes) (wasm-emit-u8 (wrap 8 (ash v (- (* 8 k))))))
  nil)

(defun wasm-emit-count (v)
  "V as an unsigned LEB128, its shortest form ([WASM3] 5.2.2): an index, a count, a size"
  (declare (type u64 v))
  (let ((v v))
    (declare (type u64 v))
    (loop while (>= v 128) do (wasm-emit-u8 (logior 128 (wrap 7 v))) (setq v (ash v -7)))
    (wasm-emit-u8 (wrap 8 v))))

(defun wasm-emit-signed (v)
  "V, 64 bits of two's complement, as a signed LEB128, its shortest form"
  (declare (type u64 v))
  (let ((v v))
    (declare (type u64 v))
    ;; done when the bits from bit 6 up are all the sign's
    (loop until (or (= (ash v -6) 0) (= (ash v -6) #x3FFFFFFFFFFFFFF))
          do (wasm-emit-u8 (logior 128 (wrap 7 v)))
             (setq v (logior (ash v -7) (if (logbitp 63 v) (ash 127 57) 0))))
    (wasm-emit-u8 (wrap 7 v))))

(defun wasm-emit-hole ()
  "five bytes for a size to be known later -> their address"
  (let ((at *we-at*))
    (dotimes (k 5) (wasm-emit-u8 0))
    at))

(defun wasm-emit-fill (at)
  "the size of what follows the hole AT written into it: an LEB128 of all its five bytes, which 5.2.2 allows"
  (declare (type u32 at))
  (when (= *we-why* 0)
    (let ((n (- *we-at* at 5)))
      (declare (type u32 n))
      (dotimes (k 5) (mem-write 8 (+ at k) (logior (wrap 7 (ash n (- (* 7 k)))) (if (< k 4) 128 0))))))
  nil)

(defun wasm-emit-section-begin (id rank)
  "a section's number and the hole for its size; RANK 0, a custom section, may stand anywhere"
  (declare (type u32 id rank))
  (when (/= rank 0)
    (when (and (<= rank *we-rank*) (= *we-why* 0)) (setq *we-why* 2))
    (setq *we-rank* rank))
  (wasm-emit-u8 id)
  (wasm-emit-hole))

(defun wasm-module-begin (at room)
  (declare (type u32 at room))
  (setq *we-from* at *we-at* at *we-end* (wrap 32 (+ at room)) *we-why* 0 *we-rank* 0)
  (wasm-emit-fixed +wasm-magic+ 8))

(defun wasm-module-end ()
  (if (= *we-why* 0) (- *we-at* *we-from*) 0))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun wasm-valtype-byte (type)
    "the one-byte form of the value type TYPE; a reference to an abstract heap type has its byte"
    (ecase type
      ((:i32 :i64 :f32 :f64) (wasm-format :numtypes type))
      (:v128 (unless (wasm-has :wasm20) (error "v128 before WebAssembly 2.0")) (wasm-format :numtypes type))
      ((:funcref :externref) (wasm-heaptype-byte (if (eq type :funcref) :func :extern)))))

  (defun wasm-heaptype-byte (type)
    (unless (wasm-has (if (member type '(:func :extern)) :wasm20 :wasm30)) (error "no heap type ~S in this edition" type))
    (wasm-format :heaptypes type))

  (defun wasm-emit-field (kind x)
    "the form that writes the immediate X of KIND"
    (case kind
      (:i32 `(wasm-emit-signed (wrap 64 (sext 32 (wrap 32 ,x)))))
      (:i64 `(wasm-emit-signed (wrap 64 ,x)))
      (:f32 `(wasm-emit-fixed ,x 4)) (:f64 `(wasm-emit-fixed ,x 8)) ((:bytes :lanes) `(wasm-emit-fixed ,x 16))
      ((:laneidx :castop) `(wasm-emit-u8 ,x))
      (:reserved (unless (eql x 0) (error "a reserved field of ~S" x)) '(wasm-emit-u8 0))
      (:memarg
       (destructuring-bind (align offset &optional (memory 0)) x
         (if (eql memory 0)
             `(progn (wasm-emit-count ,align) (wasm-emit-count ,offset))
             (progn (unless (wasm-has :wasm30) (error "a memory index before WebAssembly 3.0"))
                    `(progn (wasm-emit-count (+ 64 ,align)) (wasm-emit-count ,memory) (wasm-emit-count ,offset))))))
      (:blocktype
       (cond ((eq x :empty) '(wasm-emit-u8 #x40))
             ((keywordp x) `(wasm-emit-u8 ,(wasm-valtype-byte x)))
             ((wasm-has :wasm20) `(wasm-emit-signed (wrap 64 ,x)))
             (t (error "a block type of a type index before WebAssembly 2.0"))))
      (:heaptype (if (keywordp x) `(wasm-emit-u8 ,(wasm-heaptype-byte x)) `(wasm-emit-signed (wrap 64 ,x))))
      (:types `(progn (wasm-emit-count ,(length x)) ,@(loop for y in x collect `(wasm-emit-u8 ,(wasm-valtype-byte y)))))
      (:labels `(progn (wasm-emit-count ,(length x)) ,@(loop for y in x collect `(wasm-emit-count ,y))))
      (:catches
       `(progn (wasm-emit-count ,(length x))
               ,@(loop for (tag . indexes) in x
                       collect `(progn (wasm-emit-u8 ,tag) ,@(loop for y in indexes collect `(wasm-emit-count ,y))))))
      (t `(wasm-emit-count ,x)))))

(defmacro wasm-emit (name &rest args)
  "the instruction NAME (a string, its text form) with its immediates ARGS"
  (destructuring-bind (byte sub fields &rest rest)
      (cdr (or (gethash name *by-name*) (error "no WebAssembly instruction ~S in this edition" name)))
    (declare (ignore rest))
    (unless (= (length args) (length fields)) (error "~A takes the immediates ~S, not ~S" name fields args))
    `(progn (wasm-emit-u8 ,byte)
            ,@(when sub `((wasm-emit-count ,sub)))
            ,@(mapcar #'wasm-emit-field fields args))))

(defmacro with-size (&body body)
  (let ((at (gensym "AT")))
    `(let ((,at (wasm-emit-hole))) (declare (type u32 ,at)) ,@body (wasm-emit-fill ,at))))

(defmacro with-section ((name) &body body)
  "the section NAME of the generated table :SECTIONS, whose order is a module's"
  (let* ((rows (cdr (find :sections *formats* :key #'car)))
         (place (or (position name rows :key #'car) (error "no WebAssembly section ~S" name))) (at (gensym "AT")))
    `(let ((,at (wasm-emit-section-begin ,(second (nth place rows)) ,place)))
       (declare (type u32 ,at))
       ,@body
       (wasm-emit-fill ,at))))

(defmacro wasm-emit-valtype (type) `(wasm-emit-u8 ,(wasm-valtype-byte type)))
(defmacro wasm-emit-extern (kind) `(wasm-emit-u8 ,(wasm-format :externs kind)))

(defmacro wasm-emit-functype (params results)
  (unless (or (wasm-has :wasm20) (<= (length results) 1)) (error "several results before WebAssembly 2.0"))
  `(progn (wasm-emit-u8 ,(wasm-format :composite :func))
          ,@(loop for types in (list params results)
                  collect `(wasm-emit-count ,(length types))
                  append (loop for y in types collect `(wasm-emit-valtype ,y)))))

(defmacro wasm-emit-limits (address min &optional max shared)
  "the limits of a memory or table of ADDRESS (:i32, :i64): MIN and, when given, MAX; SHARED: a shared memory"
  (when (and (eq address :i64) (not (wasm-has :wasm30))) (error "64-bit addresses before WebAssembly 3.0"))
  (when (and shared (not (and max (wasm-has :threads)))) (error "a shared memory needs threads and a maximum"))
  (let ((flags (loop for (byte at maxp) in (cdr (find :limits *formats* :key #'car))
                     when (and (eq at address) (= maxp (if max 1 0))) do (return byte))))
    ;; [WASMTH]: the flags of a shared memory have bit 1
    `(progn (wasm-emit-u8 ,(logior flags (if shared 2 0))) (wasm-emit-count ,min) ,@(when max `((wasm-emit-count ,max))))))

(defmacro wasm-emit-name (string)
  "a name: a constant string of ASCII"
  (unless (every (lambda (c) (< (char-code c) 128)) string) (error "a name of ASCII, not ~S" string))
  `(progn (wasm-emit-count ,(length string)) ,@(loop for c across string collect `(wasm-emit-u8 ,(char-code c)))))
