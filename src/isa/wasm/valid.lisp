;;;; valid.lisp - the validation of a WebAssembly module, from the generated typing rules [WASM3] 3, 5.5.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (wasm-validate at size work room) -> +WV-VALID+, or why the module of SIZE bytes at guest AT is refused:
;;;;   +WV-MALFORMED+ not the binary format, +WV-INVALID+ against a typing rule, +WV-UNSUPPORTED+ a type of the
;;;;   3.0 GC, exceptions or function reference proposals, which this description refuses by name (README.md),
;;;;   +WV-SPACE+ its tables do not fit the ROOM bytes at guest WORK. *WV-PLACE* is the offset it stopped at.
;;;;
;;;; The instructions are checked by the algorithm of [WASM3] A.3, a stack of operand types and one of blocks.
;;;; What an instruction pops, pushes and requires is its production's row (gen/opcodes.lisp); DEFINE-WASM-VALID
;;;; gives each kind of premise its meaning once, and instructions of one typing share one arm. A type is its byte
;;;; in the binary format, 0 one that is not known (after a branch); a sequence of types is a u64: how many, and
;;;; in the low 32 bits the guest address of their bytes in the module.

(in-package :isa.wasm)

(defconstant +wv-valid+ 0)
(defconstant +wv-malformed+ 1)
(defconstant +wv-invalid+ 2)
(defconstant +wv-unsupported+ 3)
(defconstant +wv-space+ 4)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun wv-type (type)
    "the byte of a term's type"
    (case type
      (:funcref (wasm-format :heaptypes :func)) (:externref (wasm-format :heaptypes :extern))
      (t (wasm-format :numtypes type))))
  (defun wv-section (name)
    (or (second (assoc name (cdr (find :sections *formats* :key #'car)))) (error "no section ~S" name))))

(defmacro wv-byte (type) (wv-type type))
(defmacro wv-section-id (name) (wv-section name))

(declaim (type u32 *wv-why* *wv-place* *wv-from* *wv-end* *wv-top* *wv-room* *wv-sp* *wv-fp* *wv-frames* *wv-const*
               *wv-locals* *wv-nlocals* *wv-seen*))
(defparameter *wv-why* 0 "the first refusal, or 0")
(defparameter *wv-place* 0 "its offset in the module")
(defparameter *wv-from* 0 "the module's guest address")
(defparameter *wv-end* 0 "the address after the section, or the function, being read")
(defparameter *wv-top* 0 "the first free byte of the workspace")
(defparameter *wv-room* 0 "the address after it")
(defparameter *wv-sp* 0 "the operand types' next byte: they grow up from *WV-TOP*")
(defparameter *wv-fp* 0 "the innermost block's record: they grow down from the workspace's end")
(defparameter *wv-frames* 0 "the address after the outermost one")
(defparameter *wv-const* 0 "1 in a constant expression")
(defparameter *wv-locals* 0 "the function's locals' types, a byte each")
(defparameter *wv-nlocals* 0)
(defparameter *wv-seen* 0 "the globals that a constant expression may name")
;; the index spaces, by an external type's number (:EXTERNS), then the types, the element and the data segments
(defconstant +wv-types+ 5)                    ; after the tags', which are not read
(defconstant +wv-elems+ 6)
(defconstant +wv-datas+ 7)
(defparameter *wv-n* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *wv-base* (make-array 8 :element-type 'u32 :initial-element 0))
(declaim (type (simple-array u32 (8)) *wv-n* *wv-base*))
;; each section's contents, by its number: where they begin (0: there is none) and end
(defparameter *wv-sec* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *wv-sec-end* (make-array 16 :element-type 'u32 :initial-element 0))
(declaim (type (simple-array u32 (16)) *wv-sec* *wv-sec-end*))

(defun wv-fail (why)
  (declare (type u32 why))
  (when (= *wv-why* 0) (setq *wv-why* why *wv-place* (wrap 32 (- *wasm-at* *wv-from*))))
  nil)

;; FEATURE-CASE where no instruction names the ISA
(defmacro edition-case (&rest clauses) `(with-isa (wasm) (feature-case ,@clauses)))
(defmacro wv-need (test &optional (why '+wv-invalid+)) `(unless ,test (wv-fail ,why)))
(defmacro wv-okay () '(= *wv-why* 0))

;;; ---- reading -------------------------------------------------------------------------------------------------

(defun wv-peek-u8 ()
  "the byte at *WASM-AT* without advancing, or 0 and malformed when at or past *WV-END*"
  (if (< *wasm-at* *wv-end*)
      (mem-read 8 *wasm-at*)
      (progn (wv-fail +wv-malformed+) 0)))

(defun wv-u8 ()
  "the byte at *WASM-AT*, advancing it, or 0 and malformed when at or past *WV-END*"
  (if (< *wasm-at* *wv-end*)
      (wasm-fetch-u8)
      (progn (wv-fail +wv-malformed+) 0)))

(defun wv-leb (bits signed)
  "a bounded LEB128 of at most BITS bits within *WV-END* (SIGNED 1: sign-extended to 64)"
  (declare (type u32 bits signed))
  (let ((v 0) (shift 0) (n 0) (most (floor (+ bits 6) 7)))
    (declare (type u64 v) (type u32 shift n most))
    (loop
      (when (>= *wasm-at* *wv-end*) (wv-fail +wv-malformed+) (return 0))
      (let ((b (wasm-fetch-u8)))
        (declare (type u32 b))
        (setq v (logior v (wrap 64 (ash (logand b 127) shift))) n (1+ n) shift (+ shift 7))
        (when (< b 128)
          ;; the last byte's bits past BITS are zero, or copies of the sign ([WASM3] 5.2.2)
          (when (= n most)
            (let* ((over (- bits (* 7 (1- most)) signed)) (top (ash b (- over))))
              (declare (type u32 over top))
              (unless (or (= top 0) (and (= signed 1) (= top (ash 127 (- over)))))
                (wv-fail +wv-malformed+))))
          (when (and (= signed 1) (< shift 64) (logbitp 6 b))
            (setq v (logior v (wrap 64 (lognot (- (ash 1 shift) 1))))))
          (return v))
        (when (>= n most) (wv-fail +wv-malformed+) (return 0))))))

(defun wv-u32 () (wrap 32 (wv-leb 32 0)))
(defun wv-u64 () (wv-leb 64 0))

(defun wv-skip (n)
  (declare (type u32 n))
  (if (> n (- *wv-end* (min *wasm-at* *wv-end*)))
      (wv-fail +wv-malformed+)
      (setq *wasm-at* (wrap 32 (+ *wasm-at* n))))
  nil)

(defun wv-count ()
  "a vector's length: each element has a byte at least, so one past the section's bytes is malformed"
  (let ((n (wv-u32)))
    (declare (type u32 n))
    (if (and (wv-okay) (<= n (- *wv-end* *wasm-at*))) n (progn (wv-fail +wv-malformed+) 0))))

(defun wv-name ()
  "a name: UTF-8 ([WASM3] 5.2.4, Unicode table 3-7) -> its address and length as a sequence"
  (let* ((n (wv-count)) (at *wasm-at*) (stop (wrap 32 (+ at n))) (more 0) (low 128) (high 191))
    (declare (type u32 n at stop more low high))
    (loop while (and (wv-okay) (< *wasm-at* stop)) do
      (let ((b (wasm-fetch-u8)))
        (declare (type u32 b))
        (cond ((> more 0)
               (wv-need (<= low b high) +wv-malformed+)
               (setq more (1- more) low 128 high 191))
              ((< b 128))
              ((<= #xC2 b #xDF) (setq more 1))
              ((<= #xE0 b #xEF)
               (setq more 2)
               (when (= b #xE0) (setq low #xA0))
               (when (= b #xED) (setq high #x9F)))
              ((<= #xF0 b #xF4)
               (setq more 3)
               (when (= b #xF0) (setq low #x90))
               (when (= b #xF4) (setq high #x8F)))
              (t (wv-fail +wv-malformed+)))))
    (wv-need (= more 0) +wv-malformed+)
    (logior (wrap 64 (ash n 32)) at)))

(defmacro define-wv-types ()
  (let ((numbers (loop for (byte word) in (cdr (find :numtypes *formats* :key #'car))
                       when (or (not (eq word :v128)) (wasm-has :wasm20)) collect byte))
        (heaps (loop for (byte nil) in (cdr (find :heaptypes *formats* :key #'car)) collect byte))
        (refs (list (wv-type :funcref) (wv-type :externref))))
    `(progn
       (defun wv-ref-p (type)
         (declare (type u32 type))
         (or ,@(loop for b in refs collect `(= type ,b))))
       (defun wv-valtype ()
         "a value type's byte; one of the GC proposal's is unsupported"
         (let ((b (wv-u8)))
           (declare (type u32 b))
           (case b
             (,numbers b)
             ,@(cond ((wasm-has :wasm30) `((,refs b) ((,@(set-difference heaps refs) #x63 #x64) (wv-fail +wv-unsupported+) 0)))
                     ((wasm-has :wasm20) `((,refs b)))
                     ;; before 2.0 a table's element type alone
                     (t nil))
             (t (wv-fail +wv-malformed+) 0))))
       (defun wv-reftype ()
         "a reference type's byte"
         ,(if (wasm-has :wasm20)
              '(let ((b (wv-valtype)))
                 (declare (type u32 b))
                 (wv-need (wv-ref-p b) +wv-malformed+)
                 b)
              `(let ((b (wv-u8))) (wv-need (= b ,(wv-type :funcref)) +wv-malformed+) b)))
       (defun wv-heaptype ()
         "a heap type -> its nullable reference's byte; a type index or another heap type is unsupported"
         (let* ((b (wv-peek-u8)) (v (if (wv-okay) (wv-leb 33 1) 0)))
           (declare (type u32 b) (type u64 v))
           (if (not (wv-okay)) 0
               (cond ((or ,@(loop for r in refs collect `(= b ,r))) b)
                     ((or (not (logbitp 63 v)) ,@(loop for h in heaps collect `(= b ,h)))
                      (wv-fail ,(if (wasm-has :wasm30) '+wv-unsupported+ '+wv-malformed+)) 0)
                     (t (wv-fail +wv-malformed+) 0))))))))

(define-wv-types)

(defmacro wv-seq (n at) `(logior (wrap 64 (ash (wrap 64 ,n) 32)) ,at))
(defmacro wv-seq-n (s) `(wrap 32 (ash ,s -32)))
(defmacro wv-seq-at (s) `(wrap 32 ,s))

(defun wv-types ()
  "a vector of value types -> the sequence"
  (let* ((n (wv-count)) (at *wasm-at*))
    (declare (type u32 n at))
    (let ((k 0))
      (declare (type u32 k))
      (loop while (and (< k n) (wv-okay)) do (wv-valtype) (setq k (1+ k))))
    (wv-seq n at)))

(defun wv-labels ()
  "a vector of labels, passed over -> how many, and the first one's address"
  (let* ((n (wv-count)) (at *wasm-at*) (k 0))
    (declare (type u32 n at k))
    (loop while (and (< k n) (wv-okay)) do (wv-u32) (setq k (1+ k)))
    (wv-seq n at)))

;;; ---- the index spaces ----------------------------------------------------------------------------------------

(defun wv-take (n bytes)
  "room for N entries of BYTES bytes -> its address"
  (declare (type u32 n bytes))
  (let ((at *wv-top*) (size (* (wrap 64 n) bytes)))
    (declare (type u32 at) (type u64 size))
    (if (> size (- *wv-room* at)) (wv-fail +wv-space+) (setq *wv-top* (wrap 32 (+ at size))))
    at))

(defun wv-alloc (space n bytes)
  "room for N entries of SPACE, which has none yet"
  (declare (type u32 space n bytes))
  (setf (aref *wv-base* space) (wv-take n bytes) (aref *wv-n* space) 0)
  nil)

(defun wv-entry (space x)
  "the 8-byte entry X of SPACE (16 bytes for the types'): its address; one past the space is invalid -> 0"
  (declare (type u32 space x))
  (if (< x (aref *wv-n* space))
      (wrap 32 (+ (aref *wv-base* space) (* x (if (= space +wv-types+) 16 8))))
      (progn (wv-fail +wv-invalid+) 0)))

(defun wv-word (space x k)
  "word K of an entry, 0 for one there is not"
  (declare (type u32 space x k))
  (let ((e (wv-entry space x)))
    (declare (type u32 e))
    (if (= e 0) 0 (mem-read 32 (+ e (* 4 k))))))

(defun wv-add (space a b)
  (declare (type u32 space a b))
  (when (wv-okay)
    (let ((e (wrap 32 (+ (aref *wv-base* space) (* 8 (aref *wv-n* space))))))
      (declare (type u32 e))
      (mem-write 32 e a)
      (mem-write 32 (+ e 4) b)
      (setf (aref *wv-n* space) (+ (aref *wv-n* space) 1))))
  nil)

(defun wv-type-seq (x k)
  "the parameters (K 0) or the results (1) of function type X"
  (declare (type u32 x k))
  (let ((e (wv-entry +wv-types+ x)))
    (declare (type u32 e))
    (if (= e 0) 0 (mem-read 64 (+ e (* 8 k))))))

(defmacro wv-space (kind) (wasm-format :externs kind))

(defun wv-func-seq (x k)
  (declare (type u32 x k))
  (wv-type-seq (wv-word (wv-space :func) x 0) k))

(defun wv-declare-func (x)
  "function X named outside the functions: REF.FUNC may take it ([WASM3] 3.4.9, REFS)"
  (declare (type u32 x))
  (let ((e (wv-entry (wv-space :func) x)))
    (declare (type u32 e))
    (when (/= e 0) (mem-write 32 (+ e 4) 1)))
  nil)

;;; ---- the operands and the blocks -----------------------------------------------------------------------------
;;; A block's record: 0 its label's types, 8 its results, 16 its parameters, 24 the operands' height, 28 what it
;;; is, bit 0 an if before its else, bit 1 its rest is not reached.

(defconstant +wv-frame+ 32)

(defun wv-push (type)
  (declare (type u32 type))
  (if (>= *wv-sp* *wv-fp*)
      (wv-fail +wv-space+)
      (progn (mem-write 8 *wv-sp* type) (setq *wv-sp* (+ *wv-sp* 1))))
  nil)

(defun wv-peek (k)
  "the type of the operand K below the top: 0 not known; an operand that the block does not have is invalid"
  (declare (type u32 k))
  (let ((height (mem-read 32 (+ *wv-fp* 24))))
    (declare (type u32 height))
    (cond ((< k (- *wv-sp* height)) (mem-read 8 (- *wv-sp* k 1)))
          ((logbitp 1 (mem-read 32 (+ *wv-fp* 28))) 0)
          (t (wv-fail +wv-invalid+) 0))))

(defun wv-pop (type)
  "pop an operand of TYPE (0: of any) -> what is known of its type"
  (declare (type u32 type))
  (let ((v (wv-peek 0)))
    (declare (type u32 v))
    (wv-need (or (= type 0) (= v 0) (= v type)))
    (when (> *wv-sp* (mem-read 32 (+ *wv-fp* 24))) (setq *wv-sp* (- *wv-sp* 1)))
    (if (= type 0) v type)))

(defun wv-match (seq)
  "the topmost operands have the types of SEQ"
  (declare (type u64 seq))
  (let ((n (wv-seq-n seq)) (k 0))
    (declare (type u32 n k))
    (loop while (and (< k n) (wv-okay)) do
      (let ((v (wv-peek k)))
        (declare (type u32 v))
        (wv-need (or (= v 0) (= v (mem-read 8 (+ (wv-seq-at seq) (- n k 1))))))
        (setq k (1+ k)))))
  nil)

(defun wv-pop-seq (seq)
  (declare (type u64 seq))
  (let ((n (wv-seq-n seq)))
    (declare (type u32 n))
    (loop while (and (> n 0) (wv-okay)) do
      (setq n (1- n))
      (wv-pop (mem-read 8 (+ (wv-seq-at seq) n)))))
  nil)

(defun wv-push-seq (seq)
  (declare (type u64 seq))
  (dotimes (k (wv-seq-n seq)) (wv-push (mem-read 8 (+ (wv-seq-at seq) k))))
  nil)

(defun wv-same (a b)
  "the sequences A and B are of the same types"
  (declare (type u64 a b))
  (wv-need (= (wv-seq-n a) (wv-seq-n b)))
  (when (wv-okay)
    (dotimes (k (wv-seq-n a))
      (wv-need (= (mem-read 8 (+ (wv-seq-at a) k)) (mem-read 8 (+ (wv-seq-at b) k))))))
  nil)

(defun wv-open (label results params kind)
  "a block begins: its parameters are its first operands"
  (declare (type u64 label results params) (type u32 kind))
  (if (< (- *wv-fp* (min *wv-sp* *wv-fp*)) +wv-frame+)
      (wv-fail +wv-space+)
      (progn
        (setq *wv-fp* (- *wv-fp* +wv-frame+))
        (mem-write 64 *wv-fp* label)
        (mem-write 64 (+ *wv-fp* 8) results)
        (mem-write 64 (+ *wv-fp* 16) params)
        (mem-write 32 (+ *wv-fp* 24) *wv-sp*)
        (mem-write 32 (+ *wv-fp* 28) kind)
        (wv-push-seq params)))
  nil)

(defun wv-close ()
  "the operands are the block's results and nothing else -> the results"
  (let ((results (mem-read 64 (+ *wv-fp* 8))))
    (declare (type u64 results))
    (wv-pop-seq results)
    (wv-need (= *wv-sp* (mem-read 32 (+ *wv-fp* 24))))
    results))

(defun wv-else ()
  (wv-need (logbitp 0 (mem-read 32 (+ *wv-fp* 28))) +wv-malformed+)
  (wv-close)
  (mem-write 32 (+ *wv-fp* 28) 0)
  (setq *wv-sp* (mem-read 32 (+ *wv-fp* 24)))
  (wv-push-seq (mem-read 64 (+ *wv-fp* 16)))
  nil)

(defun wv-end ()
  "the innermost block ends; an if without its else gives back its parameters"
  (let ((results (wv-close)))
    (declare (type u64 results))
    (when (logbitp 0 (mem-read 32 (+ *wv-fp* 28))) (wv-same (mem-read 64 (+ *wv-fp* 16)) results))
    (setq *wv-fp* (+ *wv-fp* +wv-frame+))
    (when (< *wv-fp* *wv-frames*) (wv-push-seq results)))
  nil)

(defun wv-unreached ()
  "the rest of the block is not reached: its operands may be of any type"
  (setq *wv-sp* (mem-read 32 (+ *wv-fp* 24)))
  (mem-write 32 (+ *wv-fp* 28) (logior (mem-read 32 (+ *wv-fp* 28)) 2))
  nil)

(defun wv-label (l)
  "the types that a branch to label L takes"
  (declare (type u32 l))
  (if (>= l (floor (- *wv-frames* *wv-fp*) +wv-frame+))
      (progn (wv-fail +wv-invalid+) 0)
      (mem-read 64 (+ *wv-fp* (* +wv-frame+ l)))))

(defun wv-match-labels (labels seq)
  "a branch to each of LABELS takes the operands, as many as SEQ's"
  (declare (type u64 labels seq))
  (let ((after *wasm-at*) (n (wv-seq-n labels)))
    (declare (type u32 after n))
    (setq *wasm-at* (wv-seq-at labels))
    (loop while (and (> n 0) (wv-okay)) do
      (let ((types (wv-label (wv-u32))))
        (declare (type u64 types))
        (wv-need (= (wv-seq-n types) (wv-seq-n seq)))
        (when (wv-okay) (wv-match types))
        (setq n (1- n))))
    (when (wv-okay) (setq *wasm-at* after)))
  nil)

(defun wv-return ()
  "the function's results"
  (mem-read 64 (+ (- *wv-frames* +wv-frame+) 8)))

(defun wv-local (x)
  (declare (type u32 x))
  (if (< x *wv-nlocals*) (mem-read 8 (+ *wv-locals* x)) (progn (wv-fail +wv-invalid+) 0)))

(defun wv-global (x)
  "the type of global X"
  (declare (type u32 x))
  (when (= *wv-const* 1) (wv-need (< x *wv-seen*)))
  (wv-word (wv-space :global) x 0))

(defun wv-align (flags offset at bits exact)
  "a memory argument: the alignment at most the access's BITS (EXACT 1: equal), the offset an address of type AT"
  (declare (type u32 flags at bits exact) (type u64 offset))
  (let ((align (logand flags 63)) (most (- (integer-length bits) 4)))
    (declare (type u32 align most))
    (wv-need (if (= exact 1) (= align most) (<= align most)))
    (wv-need (or (= at (wv-byte :i64)) (< offset #x100000000))))
  nil)

(defun wv-lanes (at count)
  "the sixteen lane numbers at AT are below COUNT"
  (declare (type u32 at count))
  (dotimes (k 16) (wv-need (< (mem-read 8 (+ at k)) count)))
  nil)

;; a block type: 1 << 40 none, 1 << 41 and the address of one value type, or a type index
(defmacro define-wv-blocktype ()
  `(defun wv-blocktype ()
     (let ((b (wv-peek-u8)) (at *wasm-at*))
       (declare (type u32 b at))
       (if (not (wv-okay)) 0
           (cond ((= b #x40) (wv-u8) (ash 1 40))
                 ((<= 64 b 127) (wv-valtype) (logior (ash 1 41) at))
                 (t ,(if (wasm-has :wasm20)
                         '(let ((x (wv-leb 33 1)))
                            (declare (type u64 x))
                            (wv-need (not (logbitp 63 x)) +wv-malformed+)
                            (wrap 32 x))
                         '(progn (wv-fail +wv-malformed+) 0))))))))
(define-wv-blocktype)

(defun wv-block-seq (block k)
  "the parameters (K 0) or the results (1) of a block type"
  (declare (type u64 block) (type u32 k))
  (cond ((logbitp 40 block) 0)
        ((logbitp 41 block) (if (= k 0) 0 (wv-seq 1 (wrap 32 block))))
        (t (wv-type-seq (wrap 32 block) k))))

;;; ---- the instructions ----------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun wv-var (term) (intern (string-upcase (format nil "WV-~A" (symbol-name term)))))
  (defun wv-sequence-p (term)
    (and (keywordp term) (let ((n (symbol-name term))) (char= (char n (1- (length n))) #\*))))
  (defun wv-field (x) (if (eq x :m) 'memory (intern (format nil "F~D" x))))

  (defun wv-read-field (kind)
    "the form that reads an immediate of KIND"
    (ecase kind
      (:labels '(wv-labels)) (:types '(wv-types)) (:blocktype '(wv-blocktype)) (:heaptype '(wv-heaptype))
      (:i32 '(progn (wv-leb 32 1) 0)) (:i64 '(progn (wv-leb 64 1) 0))
      (:f32 '(progn (wv-skip 4) 0)) (:f64 '(progn (wv-skip 8) 0)) (:bytes '(progn (wv-skip 16) 0))
      (:lanes '(let ((at *wasm-at*)) (wv-skip 16) at))
      (:laneidx '(wv-u8))
      (:reserved '(progn (wv-need (= (wv-u8) 0) +wv-malformed+) 0))
      ((:typeidx :funcidx :tableidx :memidx :globalidx :localidx :labelidx :dataidx :elemidx) '(wv-u32))))

  (defun wv-type-form (term)
    "the byte of a type term"
    (cond ((consp term)
           (ecase (car term)
             (:ref (wv-field (second term)))
             (:valtype `(wv-single ,(wv-field (second term))))
             (:min `(if (= ,(wv-type-form (second term)) (wv-byte :i32)) (wv-byte :i32) ,(wv-type-form (third term))))))
          ((member term '(:i32 :i64 :f32 :f64 :v128 :funcref :externref)) `(wv-byte ,term))
          (t (wv-var term))))

  (defun wv-premise (premise fields)
    "the form that a premise of a typing rule stands for: it binds the rule's variables and refuses"
    (destructuring-bind (kind &optional x &rest rest) premise
      (flet ((bind (var form) `(setq ,(wv-var (if (consp var) (car var) var)) ,form)))
        (ecase kind
          (:mem (bind (first rest) `(wv-word (wv-space :mem) ,(wv-field x) 0)))
          (:table `(progn ,(bind (first rest) `(wv-word (wv-space :table) ,(wv-field x) 0))
                          ,(bind (second rest) `(wv-word (wv-space :table) ,(wv-field x) 1))))
          (:global `(progn ,(bind (first rest) `(wv-global ,(wv-field x)))
                           ,@(when (second rest)
                               `((wv-need (= (wv-word (wv-space :global) ,(wv-field x) 1)
                                             ,(ecase (second rest) (:mut 1) (:const 0))))))))
          (:local (bind (first rest) `(wv-local ,(wv-field x))))
          (:func (if rest
                     `(progn ,(bind (first rest) `(wv-func-seq ,(wv-field x) 0))
                             ,(bind (second rest) `(wv-func-seq ,(wv-field x) 1)))
                     `(wv-entry (wv-space :func) ,(wv-field x))))
          (:type `(progn ,(bind (first rest) `(wv-type-seq ,(wv-field x) 0))
                         ,(bind (second rest) `(wv-type-seq ,(wv-field x) 1))))
          ;; the grammar's own condition: such an instruction needs the data count section ([WASM3] 5.5.16)
          (:data `(progn (wv-need (/= (aref *wv-sec* ,(wv-section :datacnt)) 0) +wv-malformed+)
                         (wv-need (< ,(wv-field x) (aref *wv-n* +wv-datas+)))))
          (:elem (bind (first rest) `(wv-word +wv-elems+ ,(wv-field x) 0)))
          (:label (bind (first rest) `(wv-label ,(wv-field x))))
          (:return (bind x '(wv-return)))
          (:sub (if (wv-sequence-p x)
                    `(wv-same ,(wv-var x) ,(wv-var (first rest)))
                    `(wv-need (= ,(wv-type-form x) ,(wv-type-form (first rest))))))
          ((:align :align=)
           (assert (eq (nth x fields) :memarg))
           `(wv-align flags offset ,(wv-var (first rest)) ,(second rest) ,(if (eq kind :align) 0 1)))
          (:lane (if (eq (nth x fields) :lanes)
                     `(wv-lanes ,(wv-field x) ,(first rest))
                     `(wv-need (< ,(wv-field x) ,(first rest)))))
          (:numeric `(wv-need (not (wv-ref-p ,(wv-var x)))))
          (:declared `(if (= *wv-const* 1) (wv-declare-func ,(wv-field x))
                          (wv-need (= (wv-word (wv-space :func) ,(wv-field x) 1) 1))))
          (:block `(progn ,(bind (first rest) `(wv-block-seq ,(wv-field x) 0))
                          ,(bind (second rest) `(wv-block-seq ,(wv-field x) 1))))))))

  (defun wv-typing (fields typing const)
    "the forms that check an instruction of FIELDS and TYPING (a production's row)"
    (destructuring-bind (pops &optional pushes &rest premises) typing
      (let* ((bodies (remove :body premises :key #'car :test-not #'eq))
             (premises (remove :body premises :key #'car))
             ;; a premise on a vector of labels, or on a type that an operand gives, waits for the operands
             (labels (remove-if-not (lambda (p) (and (eq (car p) :label) (eq (nth (second p) fields) :labels))) premises))
             (late (remove :numeric premises :key #'car :test-not #'eq))
             (early (set-difference premises (append labels late)))
             (vars nil))
        (labels ((walk (x) (cond ((consp x) (mapc #'walk x))
                                 ((and (keywordp x) (or (wv-sequence-p x) (member x '(:t :at :at1 :at2 :rt :rt1 :rt2))))
                                  (pushnew x vars)))))
          (walk pops) (walk pushes)
          (dolist (p (append premises bodies)) (walk (cdr p))))
        `((let ,(loop for v in vars collect `(,(wv-var v) 0))
            (declare ,@(loop for v in vars collect `(type ,(if (wv-sequence-p v) 'u64 'u32) ,(wv-var v))))
            ,@(loop for p in premises when (member p early) collect (wv-premise p fields))
            ,@(when (consp const)
                `((when (= *wv-const* 1) ,@(loop for p in const collect (wv-premise p fields)))))
            (when (wv-okay)
              ,@(loop for term in (reverse pops)
                      append (cond ((wv-sequence-p term)
                                    (append (loop for (nil x seq) in labels when (eq seq term)
                                                  collect `(wv-match-labels ,(wv-field x) ,(wv-var seq)))
                                            `((wv-pop-seq ,(wv-var term)))))
                                   ((eq term :ref) '((let ((v (wv-pop 0)))
                                                       (declare (type u32 v))
                                                       (wv-need (or (= v 0) (wv-ref-p v))))))
                                   ((member term vars) `((setq ,(wv-var term) (wv-pop ,(wv-var term)))))
                                   (t `((wv-pop ,(wv-type-form term))))))
              ,@(loop for p in late collect (wv-premise p fields))
              ,@(cond (bodies
                       (destructuring-bind (params results) (cddr (find :block premises :key #'car))
                         `((wv-open ,(wv-var (second (first bodies))) ,(wv-var results) ,(wv-var params)
                                    ,(1- (length bodies))))))
                      ((equal pushes '(:any)) '((wv-unreached)))
                      (t (loop for term in pushes
                               collect (if (wv-sequence-p term) `(wv-push-seq ,(wv-var term))
                                           `(wv-push ,(wv-type-form term))))))))))))

  (defun wv-arm (fields typing const op)
    (case (caar typing)
      (:beyond '((wv-fail +wv-unsupported+)))
      (:delimiter (ecase op (:else '((wv-else))) (:end '((wv-end)))))
      (t (if (eq (first fields) :memarg)
             `((let* ((flags (wv-u32)) (memory (if (> flags 63) (wv-u32) 0)) (offset ,(if (wasm-has :wasm30) '(wv-u64) '(wv-u32)))
                      ,@(loop for k in (cdr fields) for i from 1 collect `(,(wv-field i) ,(wv-read-field k))))
                 (declare (type u32 flags memory) (type u64 offset))
                 (wv-need (< flags ,(if (wasm-has :wasm30) 128 64)) +wv-malformed+)
                 ,@(wv-typing fields typing const)))
             `((let* ,(loop for k in fields for i from 0 collect `(,(wv-field i) ,(wv-read-field k)))
                 (declare ,@(loop for k in fields for i from 0
                                  collect `(type ,(if (member k '(:labels :types :blocktype)) 'u64 'u32) ,(wv-field i))))
                 ,@(wv-typing fields typing const))))))))

(defun wv-single (seq)
  "the one type of a vector that must hold one"
  (declare (type u64 seq))
  (if (= (wv-seq-n seq) 1) (mem-read 8 (wv-seq-at seq)) (progn (wv-fail +wv-invalid+) 0)))

(defmacro define-wasm-valid ()
  (let ((groups nil) (rows (reverse *productions*)))
    (loop for (nil byte sub fields key typing const) in rows do
      (let* ((op (car key)) (same (list fields typing const (when (eq (caar typing) :delimiter) op)))
             (g (assoc same groups :test #'equal)))
        (if g (push (wasm-key byte sub) (cdr g)) (push (list same (wasm-key byte sub)) groups))))
    `(progn
       (defun wv-constant-p (word)
         "may the instruction stand in a constant expression?"
         (declare (type u64 word))
         (case word
           (,(loop for (nil byte sub nil key typing const) in rows
                   when (or (not (eq const :no)) (eq (car key) :end)) collect (wasm-key byte sub))
            t)
           (t nil)))
       (defun wv-fetch-word ()
         "a bounded instruction word: its leading byte and, after a prefix, the u32 that follows"
         (let ((byte (wv-u8)))
           (declare (type u64 byte))
           (if (and (wv-okay) (or ,@(loop for p in (sort (copy-list *prefixes*) #'<) collect `(= byte ,p))))
               (logior byte (ash (wrap 64 (wv-u32)) 8))
               byte)))
       (defun wv-instruction ()
         "check the instruction at the reader's place and pass it"
         (let ((word (wv-fetch-word)))
           (declare (type u64 word))
           (when (wv-okay)
             (when (= *wv-const* 1) (wv-need (or (wv-constant-p word) (not (wv-known-p word)))))
             (case word
               ,@(loop for ((fields typing const op) . words) in (reverse groups)
                       collect `(,(reverse words) ,@(wv-arm fields typing const op) nil))
               (t (wv-fail +wv-malformed+)))))
         nil)
       (defun wv-known-p (word)
         (declare (type u64 word))
         (case word (,(loop for (nil byte sub) in rows collect (wasm-key byte sub)) t) (t nil))))))

(define-wasm-valid)

(defun wv-expression (results const)
  "the expression at the reader's place gives RESULTS; CONST 1: it is constant"
  (declare (type u64 results) (type u32 const))
  (setq *wv-const* const *wv-sp* *wv-top* *wv-frames* *wv-room* *wv-fp* *wv-room*)
  (when (wv-okay)
    (wv-open results results 0 0)
    (loop while (and (wv-okay) (< *wv-fp* *wv-frames*)) do (wv-instruction)))
  (setq *wv-const* 0)
  nil)

(defun wv-constant (type)
  "a constant expression of TYPE"
  (declare (type u32 type))
  ;; the type's byte, where a sequence can name it
  (if (>= *wv-top* *wv-room*)
      (wv-fail +wv-space+)
      (let ((at *wv-top*))
        (declare (type u32 at))
        (mem-write 8 at type)
        (setq *wv-top* (1+ at))
        (wv-expression (wv-seq 1 at) 1)
        (setq *wv-top* at)))
  nil)

;;; ---- the module ----------------------------------------------------------------------------------------------

(defmacro each-of ((var count) &body body)
  "BODY for each VAR below COUNT until a refusal"
  (let ((n (gensym "N")))
    `(let ((,n ,count) (,var 0))
       (declare (type u32 ,n ,var))
       (loop while (and (< ,var ,n) (wv-okay)) do ,@body (setq ,var (+ ,var 1))))))

(defmacro in-section ((name) &body body)
  "BODY at the contents of section NAME, which it reads to their end; nothing when there is none"
  (let ((id (wv-section name)))
    `(when (and (wv-okay) (/= (aref *wv-sec* ,id) 0))
       (setq *wasm-at* (aref *wv-sec* ,id) *wv-end* (aref *wv-sec-end* ,id))
       ,@body
       (wv-need (= *wasm-at* *wv-end*) +wv-malformed+))))

(defmacro define-wv-sections ()
  ;; the sections of the build's edition, in a module's order
  (let ((known (loop for (name id) in (cdr (find :sections *formats* :key #'car)) for rank from 0
                     when (case name (:custom nil) (:datacnt (wasm-has :wasm20)) (:tag (wasm-has :wasm30)) (t t))
                       collect (list id rank))))
    `(defun wv-section-rank (id)
       "the place in a module's order of section ID; 0 for one there is not"
       (declare (type u32 id))
       (case id ,@known (t 0)))))
(define-wv-sections)

(defun wv-sections (size)
  "the sections' places; the custom ones' names"
  (declare (type u32 size))
  (let ((stop (wrap 32 (+ *wv-from* size))) (last 0))
    (declare (type u32 stop last))
    (dotimes (k 16) (setf (aref *wv-sec* k) 0 (aref *wv-sec-end* k) 0))
    (setq *wv-end* stop)
    (setq *wasm-at* *wv-from*)
    (wv-need (and (>= size 8) (= (wasm-fetch-fixed 8) +wasm-magic+)) +wv-malformed+)
    (loop while (and (wv-okay) (< *wasm-at* stop)) do
      (let* ((id (wv-u8)) (n (wv-count)) (from *wasm-at*) (rank (wv-section-rank id)))
        (declare (type u32 id n from rank))
        (when (wv-okay)
          (if (= id 0)
              (progn (setq *wv-end* (wrap 32 (+ from n))) (wv-name) (setq *wv-end* stop))
              (progn
                (wv-need (> rank last) +wv-malformed+)
                (when (wv-okay)
                  (setf last rank (aref *wv-sec* id) from (aref *wv-sec-end* id) (wrap 32 (+ from n))))))
          (setq *wasm-at* (wrap 32 (+ from n)))))))
  nil)

(defun wv-section-count (id)
  "the length of the vector that section ID begins with"
  (declare (type u32 id))
  (if (= (aref *wv-sec* id) 0) 0
      (progn (setq *wasm-at* (aref *wv-sec* id) *wv-end* (aref *wv-sec-end* id)) (wv-count))))

(defmacro define-wv-limits ()
  `(defun wv-limits (memoryp)
     "the limits of a memory (MEMORYP 1) or a table: their address type and range -> the address type's byte"
     (declare (type u32 memoryp))
     (let* ((flags (wv-u8)) (shared (logand flags ,(if (wasm-has :threads) 2 0))) (at 0) (maxp 0) (min 0) (max 0))
       (declare (type u32 flags shared at maxp) (type u64 min max))
       (case (logxor flags shared)
         ,@(loop for (byte at maxp) in (cdr (find :limits *formats* :key #'car))
                 when (or (eq at :i32) (wasm-has :wasm30)) collect `(,byte (setq at (wv-byte ,at) maxp ,maxp)))
         (t (wv-fail +wv-malformed+)))
       (wv-need (or (= shared 0) (= memoryp 1)) +wv-malformed+)
       (setq min ,(if (wasm-has :wasm30) '(wv-u64) '(wv-u32)))
       (setq max (if (= maxp 1) ,(if (wasm-has :wasm30) '(wv-u64) '(wv-u32)) min))
       ;; [WASM3] 3.2.18, 3.2.19: a memory's pages are the address type's bytes, a table's elements one fewer
       (let ((range (if (= memoryp 1) (if (= at (wv-byte :i32)) (ash 1 16) (ash 1 48))
                        (if (= at (wv-byte :i32)) #xFFFFFFFF #xFFFFFFFFFFFFFFFF))))
         (declare (type u64 range))
         (wv-need (and (<= min max) (<= max range)))
         (wv-need (or (= shared 0) (= maxp 1))))
       at)))
(define-wv-limits)

(defmacro wv-only-one (space edition)
  "before EDITION an instance has one of SPACE at most"
  (unless (wasm-has edition) `(wv-need (<= (aref *wv-n* (wv-space ,space)) 1))))

(defun wv-table () (let* ((rt (wv-reftype)) (at (wv-limits 0))) (wv-add (wv-space :table) at rt)))
(defun wv-memory () (wv-add (wv-space :mem) (wv-limits 1) 0))
(defun wv-global-type ()
  (let* ((type (wv-valtype)) (mut (wv-u8)))
    (declare (type u32 type mut))
    (wv-need (<= mut 1) +wv-malformed+)
    (wv-add (wv-space :global) type mut)
    type))
(defun wv-func ()
  (let ((x (wv-u32)))
    (declare (type u32 x))
    (wv-entry +wv-types+ x)
    (wv-add (wv-space :func) x 0)))

(defun wv-functype (k)
  "function type K"
  (declare (type u32 k))
  (let ((b (wv-u8)))
    (declare (type u32 b))
    (wv-form b)
    (when (wv-okay)
      (let ((params (wv-types)) (results (wv-types)) (e (wrap 32 (+ (aref *wv-base* +wv-types+) (* 16 k)))))
        (declare (type u64 params results) (type u32 e))
        (wv-results results)
        (mem-write 64 e params)
        (mem-write 64 (+ e 8) results)
        (setf (aref *wv-n* +wv-types+) (1+ k)))))
  nil)

(defun wv-segment-kind ()
  "an element kind: functions" (wv-need (= (wv-u8) 0) +wv-malformed+) (wv-byte :funcref))

(defun wv-element ()
  "an element segment ([WASM3] 5.5.12): bit 0 not active, bit 1 a table's index, or declared, bit 2 expressions"
  (let* ((flags (wv-u32)) (active (not (logbitp 0 flags))) (type (wv-byte :funcref)) (table 0))
    (declare (type u32 flags type table))
    (wv-need (wv-element-flags-p flags) +wv-malformed+)
    (when (and active (logbitp 1 flags)) (setq table (wv-u32)))
    (when (and active (wv-okay)) (wv-constant (wv-word (wv-space :table) table 0)))
    (when (/= (logand flags 3) 0) (setq type (if (logbitp 2 flags) (wv-reftype) (wv-segment-kind))))
    (each-of (k (wv-count)) (if (logbitp 2 flags) (wv-constant type) (wv-declare-func (wv-u32))))
    (when active (wv-need (= type (wv-word (wv-space :table) table 1))))
    (wv-add +wv-elems+ type 0)))

(defun wv-data ()
  "a data segment: 0 active in memory 0, 1 passive, 2 active in the memory it names"
  (let* ((flags (wv-u32)) (memory (if (= flags 2) (wv-u32) 0)))
    (declare (type u32 flags memory))
    (wv-need (wv-data-flags-p flags) +wv-malformed+)
    (when (and (wv-okay) (/= flags 1)) (wv-constant (wv-word (wv-space :mem) memory 0)))
    (wv-skip (wv-count))))

(defmacro define-wv-editions ()
  "what an edition without the later ones does not allow"
  `(progn
     (defun wv-form (b)
       "a type's leading byte is a function's"
       (declare (type u32 b))
       (unless (= b ,(wasm-format :composite :func))
         (case b
           ,@(when (wasm-has :wasm30)
               `((,(append (loop for (byte nil) in (cdr (find :composite *formats* :key #'car)) collect byte)
                           ;; a subtype, final or not, and a recursive group ([WASM3] 5.3.9)
                           '(#x4E #x4F #x50))
                  (wv-fail +wv-unsupported+))))
           (t (wv-fail +wv-malformed+))))
       nil)
     (defun wv-results (seq)
       (declare (type u64 seq))
       ,@(unless (wasm-has :wasm20) '((wv-need (<= (wv-seq-n seq) 1))))
       nil)
     ;; before 2.0 the number was the table's or the memory's, 0
     (defun wv-element-flags-p (flags) (declare (type u32 flags)) (<= flags ,(if (wasm-has :wasm20) 7 0)))
     (defun wv-data-flags-p (flags) (declare (type u32 flags)) (<= flags ,(if (wasm-has :wasm20) 2 0)))))
(define-wv-editions)

(defun wv-imports ()
  (in-section (:import)
    (each-of (k (wv-count))
      (wv-name) (wv-name)
      (let ((kind (wv-u8)))
        (declare (type u32 kind))
        (when (wv-okay)
          (cond ((= kind (wv-space :func)) (wv-func))
                ((= kind (wv-space :table)) (wv-table))
                ((= kind (wv-space :mem)) (wv-memory))
                ((= kind (wv-space :global)) (wv-global-type))
                (t (wv-fail (edition-case (:wasm30 (if (= kind (wv-space :tag)) +wv-unsupported+ +wv-malformed+))
                                          (t +wv-malformed+)))))))))
  nil)

(defun wv-exports ()
  "each export names what there is, and no two have one name"
  (in-section (:export)
    (let* ((n (wv-count)) (top *wv-top*) (names (wv-take n 8)))
      (declare (type u32 n top names))
      (each-of (k n)
        (let ((name (wv-name)))
          (declare (type u64 name))
          (mem-write 64 (+ names (* 8 k)) name)
          (dotimes (j k)
            (let ((other (mem-read 64 (+ names (* 8 j)))) (same 1))
              (declare (type u64 other) (type u32 same))
              (when (= (wv-seq-n name) (wv-seq-n other))
                (dotimes (i (wv-seq-n name))
                  (unless (= (mem-read 8 (+ (wv-seq-at name) i)) (mem-read 8 (+ (wv-seq-at other) i))) (setq same 0)))
                (wv-need (= same 0))))))
        (let ((kind (wv-u8)) (x (wv-u32)))
          (declare (type u32 kind x))
          (if (> kind (wv-space :global))
              (wv-fail (edition-case (:wasm30 (if (= kind (wv-space :tag)) +wv-unsupported+ +wv-malformed+))
                                     (t +wv-malformed+)))
              (wv-entry kind x))
          (when (and (wv-okay) (= kind (wv-space :func))) (wv-declare-func x))))
      (setq *wv-top* top)))
  nil)

(defun wv-body (x)
  "the code of function X: its size, its locals, its expression"
  (declare (type u32 x))
  (let* ((n (wv-count)) (stop (wrap 32 (+ *wasm-at* n))) (section *wv-end*) (top *wv-top*)
         (params (wv-func-seq x 0)) (total (wv-seq-n params)))
    (declare (type u32 n stop section top) (type u64 params total))
    (setq *wv-end* stop *wv-locals* top)
    (when (wv-okay)
      (wv-take (wv-seq-n params) 1)
      (when (wv-okay) (dotimes (k (wv-seq-n params)) (mem-write 8 (+ top k) (mem-read 8 (+ (wv-seq-at params) k)))))
      ;; the locals counted, all of them fewer than 2^32, then their types laid out
      (let ((groups (wv-count)) (from *wasm-at*))
        (declare (type u32 groups from))
        (each-of (k groups)
          (setq total (+ total (wv-u32)))
          (wv-valtype)
          (wv-need (< total #x100000000) +wv-malformed+))
        (when (wv-okay) (setq *wasm-at* from))
        (each-of (k groups)
          (let* ((count (wv-u32)) (type (wv-valtype)) (at (wv-take count 1)))
            (declare (type u32 count type at))
            (when (wv-okay) (dotimes (j count) (mem-write 8 (+ at j) type))))))
      (setq *wv-nlocals* (wrap 32 total))
      (wv-expression (wv-func-seq x 1) 0)
      (wv-need (= *wasm-at* stop) +wv-malformed+))
    (setq *wv-end* section *wv-top* top))
  nil)

(defun wasm-validate (at size work room)
  "the module of SIZE bytes at AT against [WASM3] 3 and 5.5, its tables in the ROOM bytes at WORK"
  (declare (type u32 at size work room))
  (setq *wv-why* 0 *wv-place* 0 *wv-from* at *wasm-at* at *wasm-bad* 0 *wv-const* 0
        *wv-top* work *wv-room* (wrap 32 (+ work room)))
  (dotimes (k 8) (setf (aref *wv-n* k) 0 (aref *wv-base* k) 0))
  (wv-sections size)
  (when (wv-okay)
    ;; an index space: the imports, as many as all of them could be, and the module's own
    (let ((imports (wv-section-count (wv-section-id :import))) (imported 0))
      (declare (type u32 imports imported))
      (wv-alloc +wv-types+ (wv-section-count (wv-section-id :type)) 16)
      (wv-alloc (wv-space :func) (wrap 32 (+ imports (wv-section-count (wv-section-id :func)))) 8)
      (wv-alloc (wv-space :table) (wrap 32 (+ imports (wv-section-count (wv-section-id :table)))) 8)
      (wv-alloc (wv-space :mem) (wrap 32 (+ imports (wv-section-count (wv-section-id :mem)))) 8)
      (wv-alloc (wv-space :global) (wrap 32 (+ imports (wv-section-count (wv-section-id :global)))) 8)
      (wv-alloc +wv-elems+ (wv-section-count (wv-section-id :elem)) 8)
      (in-section (:type) (each-of (k (wv-count)) (wv-functype k)))
      (wv-imports)
      (setq imported (aref *wv-n* (wv-space :func)) *wv-seen* (aref *wv-n* (wv-space :global)))
      (in-section (:func) (each-of (k (wv-count)) (wv-func)))
      (in-section (:table)
        (each-of (k (wv-count))
          (edition-case
            ;; a table with its first elements' expression ([WASM3] 5.5.7)
            (:wasm30 (if (= (wv-peek-u8) #x40)
                         (progn (wv-u8) (wv-need (= (wv-u8) 0) +wv-malformed+) (wv-table)
                                (when (wv-okay)
                                  (wv-constant (wv-word (wv-space :table) (- (aref *wv-n* (wv-space :table)) 1) 1))))
                         (wv-table)))
            (t (wv-table)))))
      (in-section (:mem) (each-of (k (wv-count)) (wv-memory)))
      (wv-only-one :table :wasm20)
      (wv-only-one :mem :wasm30)
      (when (/= (aref *wv-sec* (wv-section-id :tag)) 0) (wv-fail +wv-unsupported+))
      (in-section (:global)
        (each-of (k (wv-count))
          (let ((type (wv-global-type)))
            (declare (type u32 type))
            (wv-constant type)
            ;; from 3.0 a global's expression names those before it; until then the imported ones
            (edition-case (:wasm30 (setq *wv-seen* (aref *wv-n* (wv-space :global)))) (t nil)))))
      (wv-exports)
      (in-section (:start)
        (let ((x (wv-u32)))
          (declare (type u32 x))
          (wv-need (= (wv-seq-n (wv-func-seq x 0)) 0))
          (wv-need (= (wv-seq-n (wv-func-seq x 1)) 0))))
      (in-section (:elem) (each-of (k (wv-count)) (wv-element)))
      (when (wv-okay)
        (setf (aref *wv-n* +wv-datas+) (wv-section-count (wv-section-id :data))))
      (in-section (:datacnt) (wv-need (= (wv-u32) (aref *wv-n* +wv-datas+)) +wv-malformed+))
      ;; as many bodies as functions, also when there is no section of either
      (wv-need (= (wv-section-count (wv-section-id :code)) (- (aref *wv-n* (wv-space :func)) imported)) +wv-malformed+)
      (in-section (:code) (each-of (k (wv-count)) (wv-body (+ imported k))))
      (in-section (:data) (each-of (k (wv-count)) (wv-data)))))
  *wv-why*)
