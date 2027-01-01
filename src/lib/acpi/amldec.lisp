;;;; amldec.lisp - AML to nodes: the grammar of [ACPI66] 20.2, method calls resolved through the namespace.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A NameString in a TermArg is a MethodInvocation when it names a method, followed by as many TermArgs as the
;;;; method takes ([ACPI66] 20.2.5). A method can be called before the AML defines it, so the decoder runs twice:
;;;; the first pass, quiet, fills the namespace with the methods (a Method's PkgLength bounds it, so a call it
;;;; misreads does not hide the next definition); the second makes the nodes with every method known.
;;;; External ([ACPI66] 19.6.46, ExternalOp 15h) declares a method of another table with its argument count.
;;;;
;;;; In a SuperName, a Target, a DataRefObject and a PackageElement a NameString is a reference, never a call (as
;;;; ACPICA's disassembler reads them). A Buffer's ByteList is a resource template ([ACPI66] 6.4) when it is a
;;;; run of descriptors that ends with an End Tag at its last two bytes and each descriptor is one res.lisp knows.

(in-package :lib.acpi)

(declaim (type u32 *ad-pos* *ad-end*) (type u8 *ad-quiet*))
(defparameter *ad-pos* 0)
(defparameter *ad-end* 0)
(defparameter *ad-quiet* 0 "1 in the first pass: nothing is said")

(defmacro ad-fail (&rest items)
  "say ITEMS (string literals or forms) with the offset, once; mark the AML bad"
  `(progn
     (when (and (= *ad-quiet* 0) (= *aml-bad* 0))
       (host-write-string "acpi: AML at ") (put-hex *ad-pos*) (host-write-string ": ")
       ,@(mapcar (lambda (x) (if (stringp x) `(host-write-string ,x) x)) items)
       (host-newline))
     (setq *aml-bad* 1)))

(defun ad-u8 ()
  (if (< *ad-pos* *ad-end*)
      (let ((c (mem-read 8 *ad-pos*))) (setq *ad-pos* (+ *ad-pos* 1)) c)
      (progn (ad-fail "the AML ends inside an object") 0)))

(defun ad-le (n)
  (declare (type u32 n))
  (let ((v 0))
    (declare (type u64 v))
    (dotimes (k n) (setq v (logior v (ash (ad-u8) (* 8 k)))))
    v))

(defun ad-pkglength (node)
  "a PkgLength ([ACPI66] 20.2.4) at the cursor -> its value; its byte count noted in NODE's *AN-PL* (the encoder
   takes no fewer)"
  (declare (type u32 node))
  (let* ((b0 (ad-u8)) (n (ash b0 -6)) (v (if (= n 0) (logand b0 #x3F) (logand b0 #x0F))))
    (declare (type u8 b0 n) (type u32 v))
    (dotimes (k n) (setq v (logior v (ash (ad-u8) (+ 4 (* 8 k))))))
    (when (/= node 0) (setf (aref *an-pl* node) (1+ n)))
    v))

(defun ad-name ()
  "the NameString at the cursor -> its address (its length in *AD-NAME-LEN*), the cursor past it"
  (let ((n (name-length *ad-pos* *ad-end*)) (ea *ad-pos*))
    (declare (type u32 n ea))
    (when (= n 0) (ad-fail "not a NameString: " (put-hex (mem-read 8 *ad-pos*))))
    (setq *ad-name-len* n *ad-pos* (+ *ad-pos* n))
    ea))

(declaim (type u32 *ad-name-len*))
(defparameter *ad-name-len* 0)

(defun ad-nameref ()
  (let* ((ea (ad-name)) (i (an-new +k-nameref+)))
    (declare (type u32 ea i))
    (when (/= i 0) (setf (aref *an-ea* i) ea (aref *an-len* i) *ad-name-len*))
    i))

;;; ---- terms ------------------------------------------------------------------------------

(defconstant +mode-term+ 0)    ; a TermArg: a name may be a call
(defconstant +mode-super+ 1)   ; a SuperName or SimpleName
(defconstant +mode-target+ 2)  ; a Target: 00h is NullName
(defconstant +mode-data+ 3)    ; a DataRefObject or PackageElement

(defun ad-term (scope mode depth)
  "the object at the cursor -> its node (0 when it could not be read: said)"
  (declare (type u32 scope depth) (type u8 mode))
  (when (> depth 400) (ad-fail "the AML nests too deep"))
  (if (or (= *aml-bad* 1) (>= *ad-pos* *ad-end*))
      (progn (when (>= *ad-pos* *ad-end*) (ad-fail "an operand is missing")) 0)
      (let ((c (mem-read 8 *ad-pos*)))
        (declare (type u8 c))
        (cond ((and (= c 0) (= mode +mode-target+))
               (setq *ad-pos* (+ *ad-pos* 1))
               (an-new +k-nullname+))
              ((name-lead-p c) (ad-name-term scope mode depth))
              (t (ad-op scope depth))))))

(defun ad-name-term (scope mode depth)
  (declare (type u32 scope depth) (type u8 mode))
  (let* ((ea (ad-name)) (len *ad-name-len*)
         (argc (if (and (= mode +mode-term+) (= *aml-bad* 0)) (ns-method-argc scope ea) -1)))
    (declare (type u32 ea len) (type s32 argc))
    (if (<= argc 0)
        (let ((i (an-new +k-nameref+)))
          (declare (type u32 i))
          (when (/= i 0) (setf (aref *an-ea* i) ea (aref *an-len* i) len (aref *an-val* i) (if (= argc 0) 1 0)))
          i)
        (let ((i (an-new +k-call+)) (last 0))
          (declare (type u32 i last))
          (when (/= i 0)
            (setf (aref *an-ea* i) ea (aref *an-len* i) len)
            (dotimes (k argc) (setq last (an-append i last (ad-term scope +mode-term+ (1+ depth))))))
          i))))

(defun ad-string ()
  "a String's bytes up to its NUL (the cursor past the NUL) -> the node"
  (let ((i (an-new #x0D)) (ea *ad-pos*))
    (declare (type u32 i ea))
    (loop while (and (< *ad-pos* *ad-end*) (/= (mem-read 8 *ad-pos*) 0)) do (setq *ad-pos* (+ *ad-pos* 1)))
    (when (>= *ad-pos* *ad-end*) (ad-fail "a String has no NUL"))
    (when (/= i 0) (setf (aref *an-ea* i) ea (aref *an-len* i) (- *ad-pos* ea)))
    (setq *ad-pos* (+ *ad-pos* 1))
    i))

(defun ad-op (scope depth)
  "an opcode's object at the cursor"
  (declare (type u32 scope depth))
  (let* ((at *ad-pos*) (b (ad-u8)) (id (if (= b #x5B) (+ #x100 (ad-u8)) b)) (info (aml-op-info id)))
    (declare (type u32 at id) (type u8 b) (type u64 info))
    (cond ((= info 0)
           (setq *ad-pos* at)
           (ad-fail "unknown opcode " (put-hex id)) 0)
          ((or (= id #x0A) (= id #x0B) (= id #x0C) (= id #x0E))
           (let ((i (an-new id)))
             (declare (type u32 i))
             (when (/= i 0) (setf (aref *an-val* i) (ad-le (case id (#x0A 1) (#x0B 2) (#x0C 4) (t 8)))))
             i))
          ((= id #x0D) (ad-string))
          (t (ad-op-body id info scope depth)))))

(defun named-scope-p (id)
  "an opcode whose body is in the scope of its own name"
  (declare (type u32 id))
  (or (= id #x10) (= id #x14) (= id #x182) (= id #x183) (= id #x184) (= id #x185)))

(defun ad-op-body (id info scope depth)
  (declare (type u32 id scope depth) (type u64 info))
  (let* ((i (an-new id)) (body (op-body info)) (end *ad-end*) (last 0) (inner scope) (saved-end *ad-end*))
    (declare (type u32 i end last inner saved-end) (type u8 body))
    (when (/= body 0)
      (let ((p *ad-pos*) (len (ad-pkglength i)))
        (declare (type u32 p len))
        (setq end (+ p len))
        (when (> end *ad-end*) (ad-fail "a PkgLength runs past its parent's end") (setq end *ad-end*))
        (setq *ad-end* end)))
    (dotimes (k (op-nargs info))
      (let ((a (op-arg info k)))
        (declare (type u8 a))
        (cond ((= a +arg-name+)
               (let ((ea (ad-name)))
                 (declare (type u32 ea))
                 (when (/= i 0) (setf (aref *an-ea* i) ea (aref *an-len* i) *ad-name-len*))
                 (when (= *aml-bad* 0)
                   (let ((e (ns-resolve scope ea 1)))
                     (declare (type u32 e))
                     (unless (= e +ns-none+) (setq inner e))))))
              ((= a +arg-nref+) (setq last (an-append i last (ad-nameref))))
              ((or (= a +arg-byte+) (= a +arg-word+) (= a +arg-dword+) (= a +arg-qword+))
               (let ((r (an-new +k-raw+)) (w (case a (3 1) (4 2) (5 4) (t 8))))
                 (declare (type u32 r w))
                 (when (/= r 0) (setf (aref *an-val* r) (ad-le w) (aref *an-len* r) w))
                 (setq last (an-append i last r))))
              (t (setq last (an-append i last
                                       (ad-term scope
                                                (cond ((= a +arg-term+) +mode-term+)
                                                      ((= a +arg-target+) +mode-target+)
                                                      ((= a +arg-data+) +mode-data+)
                                                      (t +mode-super+))
                                                (1+ depth))))))))
    ;; what the namespace learns: a method's argument count, an External method's
    (when (and (/= inner scope) (= id #x14) (/= i 0))
      (setf (aref *ns-argc* inner) (+ 1 (logand (an-val (an-nth i 0)) 7))))
    (when (and (= id #x15) (/= i 0) (/= inner scope) (= (an-val (an-nth i 0)) 8))
      (setf (aref *ns-argc* inner) (+ 1 (logand (an-val (an-nth i 1)) 7))))
    (cond ((= body +body-terms+)
           (ad-term-list i last (if (named-scope-p id) inner scope) end depth))
          ((= body +body-fields+) (ad-field-list i last scope end))
          ((= body +body-bytes+)
           (let ((d (if (restpl-p *ad-pos* end) (ad-restpl end) (an-new +k-bytes+))))
             (declare (type u32 d))
             (when (and (/= d 0) (= (an-op d) +k-bytes+))
               (setf (aref *an-ea* d) *ad-pos* (aref *an-len* d) (- end *ad-pos*)))
             (an-append i last d)))
          ((= body +body-elements+)
           (loop while (and (< *ad-pos* end) (= *aml-bad* 0))
                 do (setq last (an-append i last (ad-term scope +mode-data+ (1+ depth)))))))
    (when (/= body 0)
      (setq *ad-pos* end *ad-end* saved-end)
      ;; the first pass goes on after what it could not read: the next definitions are what it is for
      (when (= *ad-quiet* 1) (setq *aml-bad* 0)))
    i))

(defun ad-term-list (parent last scope end depth)
  "the TermList up to END as PARENT's children after LAST"
  (declare (type u32 parent last scope end depth))
  (let ((l last))
    (declare (type u32 l))
    (loop while (and (< *ad-pos* end) (= *aml-bad* 0))
          do (setq l (an-append parent l (ad-term scope +mode-term+ (1+ depth)))))
    l))

;;; ---- field lists ([ACPI66] 20.2.5.2, FieldList) -------------------------------------------

(defun ad-field-value (node)
  "a field element's PkgLength-encoded bit count"
  (declare (type u32 node))
  (let* ((b0 (ad-u8)) (n (ash b0 -6)) (v (if (= n 0) (logand b0 #x3F) (logand b0 #x0F))))
    (declare (type u8 b0 n) (type u32 v))
    (dotimes (k n) (setq v (logior v (ash (ad-u8) (+ 4 (* 8 k))))))
    (when (/= node 0) (setf (aref *an-pl* node) (1+ n)))
    v))

(defun ad-field-list (parent last scope end)
  (declare (type u32 parent last scope end))
  (let ((l last))
    (declare (type u32 l))
    (loop while (and (< *ad-pos* end) (= *aml-bad* 0)) do
      (let ((c (mem-read 8 *ad-pos*)) (i 0))
        (declare (type u8 c) (type u32 i))
        (cond ((= c 0)
               (setq *ad-pos* (+ *ad-pos* 1) i (an-new +k-freserved+))
               (let ((v (ad-field-value i))) (declare (type u32 v)) (when (/= i 0) (setf (aref *an-val* i) v))))
              ((= c 1)
               (setq *ad-pos* (+ *ad-pos* 1) i (an-new +k-faccess+))
               (let* ((ty (ad-u8)) (at (ad-u8)))
                 (declare (type u8 ty at))
                 (when (/= i 0) (setf (aref *an-val* i) (logior ty (ash at 8))))))
              ((= c 2)
               (setq *ad-pos* (+ *ad-pos* 1) i (an-new +k-fconnect+))
               (when (/= i 0) (an-append i 0 (ad-term scope +mode-data+ 0))))
              ((= c 3)
               (setq *ad-pos* (+ *ad-pos* 1) i (an-new +k-fextaccess+))
               (let* ((ty (ad-u8)) (at (ad-u8)) (ln (ad-u8)))
                 (declare (type u8 ty at ln))
                 (when (/= i 0) (setf (aref *an-val* i) (logior ty (ash at 8) (ash ln 16))))))
              ((name-lead-p c)
               (setq i (an-new +k-fnamed+))
               (let ((seg (ad-le 4)))
                 (declare (type u64 seg))
                 (let ((v (ad-field-value i)))
                   (declare (type u32 v))
                   (when (/= i 0) (setf (aref *an-ea* i) seg (aref *an-val* i) v)))
                 (when (= *aml-bad* 0) (ns-add scope seg))))
              (t (ad-fail "not a field element: " (put-hex c))))
        (setq l (an-append parent l i))))
    l))

;;; ---- the whole --------------------------------------------------------------------------

(defun aml-reset (pool size)
  "no nodes, an empty namespace, the pool at POOL (SIZE bytes) for the bytes of nodes made from forms"
  (declare (type u32 pool size))
  (setq *an-count* 1 *aml-bad* 0 *pool-pos* pool *pool-end* (+ pool size))
  (ns-reset)
  nil)

(defun aml-decode-pass (ea len)
  (declare (type u32 ea len))
  (setq *an-count* 1 *ad-pos* ea *ad-end* (+ ea len))
  (let ((root (an-new +k-root+)))
    (declare (type u32 root))
    (ad-term-list root 0 0 (+ ea len) 0)
    root))

(defun aml-decode (ea len)
  "the LEN bytes of AML at EA (a DSDT's or SSDT's body) -> the root node, its children the TermList; *AML-BAD* 1
   when it could not be read whole (said). The namespace keeps what earlier tables defined (call AML-RESET
   first for a new set)."
  (declare (type u32 ea len))
  (let ((bad *aml-bad*))
    (declare (type u8 bad))
    (setq *ad-quiet* 1)
    (aml-decode-pass ea len)
    (setq *ad-quiet* 0 *aml-bad* bad)
    (aml-decode-pass ea len)))
