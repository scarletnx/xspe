;;;; binary.lisp - WebAssembly instruction stream and LEB128 fields [WASM3] sections 5.1-5.3.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.wasm)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *productions* nil)
  (defvar *by-name* (make-hash-table :test 'equal))
  (defvar *by-code* (make-hash-table :test 'eql))
  (defvar *prefixes* nil)

  (defvar *formats* nil "the generated tables of the types' and modules' format: (name row...)")

  (defun wasm-has (feature)
    "does the build's edition have FEATURE (:wasm10, :wasm20, :wasm30, :threads)?"
    (model-has-all (isa-model 'wasm) (list feature)))

  (defun wasm-format (name key)
    "the byte of KEY in the generated table NAME"
    (let ((row (or (find name *formats* :key #'car) (error "no WebAssembly table ~S" name))))
      (loop for (byte word) in (cdr row) when (eq word key) do (return byte)
            finally (error "no ~S in the WebAssembly table ~S" key name))))

  (defun wasm-key (byte sub) (logior byte (ash (or sub 0) 8)))

  (defun wasm-leb (n bits signed)
    (unless (typep n (list (if signed 'signed-byte 'unsigned-byte) bits))
      (error "WebAssembly integer ~D outside ~D bits" n bits))
    (let* ((b (wrap 7 n)) (more (ash n -7))
           (sign (if (and signed (logbitp 6 b)) -1 0)))
      (if (= more sign) (list b) (cons (+ 128 b) (wasm-leb more bits signed)))))

  (defun wasm-fixed (n bytes)
    (unless (and (integerp n) (<= 0 n) (< n (ash 1 (* bytes 8)))) (error "bad fixed field ~S" n))
    (loop for i below bytes collect (lane-le 8 n i)))

  (defun wasm-encode-field (kind x)
    (case kind
      (:i32 (wasm-leb x 32 t)) (:i64 (wasm-leb x 64 t))
      (:f32 (wasm-fixed x 4)) (:f64 (wasm-fixed x 8)) (:bytes (wasm-fixed x 16))
      (:laneidx (wasm-fixed x 1))
      (:castop (when (> x 3) (error "bad cast flags")) (wasm-fixed x 1))
      (:lanes (unless (and (= (length x) 16) (every (lambda (i) (<= 0 i 31)) x))
                (error "bad shuffle lanes")) (coerce x 'list))
      (:memarg
       (destructuring-bind (align offset &optional (memory 0)) x
         (unless (<= 0 align 63) (error "bad alignment"))
         (unless (or (zerop memory) (wasm-has :wasm30)) (error "a memory index before WebAssembly 3.0"))
         (append (wasm-leb (+ align (if (zerop memory) 0 64)) 32 nil)
                 (unless (zerop memory) (wasm-leb memory 32 nil)) (wasm-leb offset (if (wasm-has :wasm30) 64 32) nil))))
      ((:blocktype :heaptype :valtype)
       (if (consp x) (append (wasm-fixed (car x) 1) (wasm-leb (second x) 33 t))
           (wasm-leb x 33 t)))
      ((:labels :types :catches)
       (append (wasm-leb (length x) 32 nil)
               (loop for item in x append
                 (ecase kind
                   (:labels (wasm-leb item 32 nil))
                   (:types (wasm-encode-field :valtype item))
                   (:catches (cons (car item) (loop for v in (cdr item) append (wasm-leb v 32 nil))))))))
      (:reserved (unless (zerop x) (error "bad reserved field")) '(0))
      (t (wasm-leb x 32 nil))))

  (defun wasm-assemble (name &rest args)
    (destructuring-bind (mnemonic byte sub fields &rest rest) (or (gethash name *by-name*) (error "unknown wasm ~S" name))
      (declare (ignore mnemonic rest))
      (unless (= (length args) (length fields)) (error "wasm ~A needs ~S" name fields))
      (coerce (append (list byte) (and sub (wasm-leb sub 32 nil))
                      (loop for k in fields for x in args append (wasm-encode-field k x))) 'vector)))

  (defun wasm-read (bytes &optional (pos 0))
    "Decode one instruction. Return name, immediates, next byte position and normalised word."
    (labels ((octet ()
               (when (>= pos (length bytes)) (error "truncated WebAssembly instruction"))
               (prog1 (aref bytes pos) (incf pos)))
             (leb (bits &optional signed)
               (let ((v 0))
                 (loop for shift from 0 below bits by 7 for b = (octet) do
                   (setq v (logior v (ash (wrap 7 b) shift)))
                   (when (< b 128)
                     (when (and signed (logbitp 6 b)) (decf v (ash 1 (+ shift 7))))
                     (unless (typep v (list (if signed 'signed-byte 'unsigned-byte) bits))
                       (error "WebAssembly LEB overflow at ~D" pos))
                     (return-from leb v)))
                 (error "unterminated WebAssembly LEB at ~D" pos)))
             (fixed (count) (loop for i below count sum (ash (octet) (* 8 i))))
             (field (k)
               (case k
                 (:i32 (leb 32 t)) (:i64 (leb 64 t))
                 (:f32 (fixed 4)) (:f64 (fixed 8)) (:bytes (fixed 16))
                 (:reserved (unless (= (octet) 0) (error "bad fence immediate")) 0)
                 (:castop (let ((flags (octet))) (when (> flags 3) (error "bad cast flags")) flags))
                 (:laneidx (octet))
                 (:lanes (loop repeat 16 for i = (octet) do (when (> i 31) (error "bad shuffle index")) collect i))
                 (:memarg (let* ((flags (leb 32)) (mem (if (and (logbitp 6 flags) (wasm-has :wasm30)) (leb 32) 0)))
                            (when (> flags (if (wasm-has :wasm30) 127 63)) (error "bad memarg flags"))
                            (list (wrap 6 flags) (leb (if (wasm-has :wasm30) 64 32)) mem)))
                 (:heaptype (leb 33 t))
                 ((:valtype :blocktype)
                  (let ((b (octet)))
                    (if (member b '(#x63 #x64)) (list b (leb 33 t)) (progn (decf pos) (leb 33 t)))))
                 (:types (loop repeat (leb 32) collect (field :valtype)))
                 (:labels (loop repeat (leb 32) collect (leb 32)))
                 (:catches (loop repeat (leb 32) for tag = (octet)
                                 collect (ecase tag ((0 1) (list tag (leb 32) (leb 32))) ((2 3) (list tag (leb 32))))))
                 (t (leb 32)))))
      (let* ((byte (octet)) (sub (and (member byte *prefixes*) (leb 32)))
             (word (wasm-key byte sub))
             (row (or (gethash word *by-code*) (error "reserved WebAssembly opcode ~X/~S" byte sub)))
             (args (mapcar #'field (fourth row))))
        (values (car row) args pos word)))))

;; A production (gen/opcodes.lisp, tools/isagen/wasm.lisp): its row is (name byte sub fields key typing const).
;; The build's edition has those of its features; OLDER are the immediates an earlier edition reads there, CONST
;; the premises under which the instruction is constant, or :NO.
(defmacro defwasm (name byte sub fields key edition typing &key (const '(:never)) older)
  (when (wasm-has edition)
    (let ((row (list name byte sub
                     (let ((old (assoc (getf (find-model (isa-model 'wasm)) :edition) older)))
                       (if old (second old) fields))
                     key typing (if (and (not (eq (car const) :never)) (wasm-has (car const))) (cdr const) :no))))
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         (let ((row ',row))
           (when ,sub (pushnew ,byte *prefixes*))
           (push row *productions*)
           (setf (gethash ,name *by-name*) row (gethash ,(wasm-key byte sub) *by-code*) row))))))

(defmacro defwasm-format (name rows)
  `(eval-when (:compile-toplevel :load-toplevel :execute) (push '(,name ,@rows) *formats*)))
