;;;; aml.lisp - AML as a tree of nodes, the namespace it names, and the pool their bytes are kept in.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A node is an opcode (amlop.lisp: the opcode's id, or a pseudo-opcode) with a value, the place and length of
;;;; its bytes (a NameString, a string, a ByteList), its first child and its next sibling. A node's children are
;;;; its operands in order (an opcode's :name operand is the node's own EA/LEN, not a child), then its body. The
;;;; decoder makes nodes from AML; a form makes them from the Lisp form; the encoder and the printers walk them.
;;;;
;;;; The namespace ([ACPI66] 5.3) is a tree of NameSegs, an entry for each name the AML defines, found by
;;;; (parent, NameSeg) in a hash table. Its only use here is to know, at a name in a TermArg, whether it is a
;;;; method and how many arguments it takes ([ACPI66] 20.2.5: a MethodInvocation is a NameString followed by
;;;; the arguments; the parser must know the method).

(in-package :lib.acpi)

(defconstant +aml-cap+ 262144)
(declaim (type (simple-array u16 (262144)) *an-op*)
         (type (simple-array u64 (262144)) *an-val*)
         (type (simple-array u32 (262144)) *an-ea* *an-len* *an-child* *an-next*)
         (type (simple-array u8 (262144)) *an-pl*))
(defparameter *an-op* (make-array +aml-cap+ :element-type 'u16 :initial-element 0))
(defparameter *an-val* (make-array +aml-cap+ :element-type 'u64 :initial-element 0))
(defparameter *an-ea* (make-array +aml-cap+ :element-type 'u32 :initial-element 0))
(defparameter *an-len* (make-array +aml-cap+ :element-type 'u32 :initial-element 0))
(defparameter *an-child* (make-array +aml-cap+ :element-type 'u32 :initial-element 0))
(defparameter *an-next* (make-array +aml-cap+ :element-type 'u32 :initial-element 0))
(defparameter *an-pl* (make-array +aml-cap+ :element-type 'u8 :initial-element 0)
  "the bytes of the node's PkgLength as decoded (0: the fewest), kept so that the AML encodes again the same")

(declaim (type u32 *an-count*) (type u8 *aml-bad*))
(defparameter *an-count* 1 "the nodes in use; node 0 is none")
(defparameter *aml-bad* 0 "1 once the AML or a form could not be made into nodes (said)")

(defun aml-node-count () *an-count*)

(defun an-op (i) (declare (type u32 i)) (aref *an-op* i))
(defun an-val (i) (declare (type u32 i)) (aref *an-val* i))
(defun an-ea (i) (declare (type u32 i)) (aref *an-ea* i))
(defun an-len (i) (declare (type u32 i)) (aref *an-len* i))
(defun an-child (i) (declare (type u32 i)) (aref *an-child* i))
(defun an-next (i) (declare (type u32 i)) (aref *an-next* i))

(defun an-new (op)
  "a new node of opcode OP, or 0 when there is no room (said once)"
  (declare (type u32 op))
  (if (>= *an-count* +aml-cap+)
      (progn (when (= *aml-bad* 0) (format t "acpi: too many AML nodes~%"))
             (setq *aml-bad* 1) 0)
      (let ((i *an-count*))
        (declare (type u32 i))
        (setq *an-count* (+ i 1))
        (setf (aref *an-op* i) op (aref *an-val* i) 0 (aref *an-ea* i) 0 (aref *an-len* i) 0
              (aref *an-child* i) 0 (aref *an-next* i) 0 (aref *an-pl* i) 0)
        i)))

(defun an-nth (i n)
  "child N (from 0) of node I, or 0"
  (declare (type u32 i n))
  (let ((c (an-child i)))
    (declare (type u32 c))
    (dotimes (k n) (unless (= c 0) (setq c (an-next c))))
    c))

;; children are appended through a per-parent last pointer the builder keeps
(defun an-append (parent last child)
  "CHILD after LAST among PARENT's children (LAST 0: the first) -> CHILD, the new last"
  (declare (type u32 parent last child))
  (unless (= child 0)
    (if (= last 0) (setf (aref *an-child* parent) child) (setf (aref *an-next* last) child)))
  (if (= child 0) last child))

;;; ---- the pool: bytes the nodes made from a form point to -------------------------------

(declaim (type u32 *pool-pos* *pool-end*))
(defparameter *pool-pos* 0)
(defparameter *pool-end* 0)

(defun pool-alloc (n)
  "N bytes of the pool -> their address, or 0 when it is full (said once)"
  (declare (type u32 n))
  (if (> (+ *pool-pos* n) *pool-end*)
      (progn (when (= *aml-bad* 0) (format t "acpi: the AML pool is full~%"))
             (setq *aml-bad* 1) 0)
      (let ((ea *pool-pos*))
        (declare (type u32 ea))
        (setq *pool-pos* (+ *pool-pos* n))
        ea)))

;;; ---- the namespace ----------------------------------------------------------------------

(defconstant +ns-cap+ 65536)
(defconstant +ns-hash+ 131072)
(defconstant +ns-none+ #xFFFFFFFF)
(declaim (type (simple-array u32 (65536)) *ns-parent* *ns-seg*)
         (type (simple-array u8 (65536)) *ns-argc*)
         (type (simple-array u32 (131072)) *ns-hash*))
(defparameter *ns-parent* (make-array +ns-cap+ :element-type 'u32 :initial-element 0))
(defparameter *ns-seg* (make-array +ns-cap+ :element-type 'u32 :initial-element 0))
(defparameter *ns-argc* (make-array +ns-cap+ :element-type 'u8 :initial-element 0)
  "a method's argument count plus 1; 0 for a name that is no method")
(defparameter *ns-hash* (make-array +ns-hash+ :element-type 'u32 :initial-element 0)
  "entry + 1 at the slot of (parent, seg), 0 empty")
(declaim (type u32 *ns-count*))
(defparameter *ns-count* 1 "entry 0 is the root")

(defun ns-reset ()
  (dotimes (k +ns-hash+) (setf (aref *ns-hash* k) 0))
  (setq *ns-count* 1)
  (setf (aref *ns-parent* 0) 0 (aref *ns-seg* 0) 0 (aref *ns-argc* 0) 0)
  nil)

(defun ns-slot (parent seg)
  (declare (type u32 parent seg))
  (logand (ash (wrap 32 (* (logxor seg (wrap 32 (* parent #x9E3779B1))) #x85EBCA6B)) -15) (- +ns-hash+ 1)))

(defun ns-find (parent seg)
  "the entry SEG under PARENT, or +NS-NONE+"
  (declare (type u32 parent seg))
  (let ((h (ns-slot parent seg)))
    (declare (type u32 h))
    (loop
      (let ((e (aref *ns-hash* h)))
        (declare (type u32 e))
        (cond ((= e 0) (return +ns-none+))
              ((and (= (aref *ns-parent* (- e 1)) parent) (= (aref *ns-seg* (- e 1)) seg)) (return (- e 1)))
              (t (setq h (logand (+ h 1) (- +ns-hash+ 1)))))))))

(defun ns-add (parent seg)
  "the entry SEG under PARENT, made when it is not there (+NS-NONE+ when the namespace is full)"
  (declare (type u32 parent seg))
  (let ((e (ns-find parent seg)))
    (declare (type u32 e))
    (cond ((/= e +ns-none+) e)
          ((>= *ns-count* (- +ns-cap+ 1))
           (when (= *aml-bad* 0) (format t "acpi: the namespace is full~%"))
           (setq *aml-bad* 1)
           +ns-none+)
          (t (let ((n *ns-count*) (h (ns-slot parent seg)))
               (declare (type u32 n h))
               (setq *ns-count* (+ n 1))
               (setf (aref *ns-parent* n) parent (aref *ns-seg* n) seg (aref *ns-argc* n) 0)
               (loop while (/= (aref *ns-hash* h) 0) do (setq h (logand (+ h 1) (- +ns-hash+ 1))))
               (setf (aref *ns-hash* h) (+ n 1))
               n)))))

;;; ---- NameStrings ([ACPI66] 20.2.2) ----------------------------------------------------

(defun name-lead-p (c)
  "C can start a NameString: a LeadNameChar, RootChar, ParentPrefixChar, DualNamePrefix or MultiNamePrefix"
  (declare (type u8 c))
  (or (and (>= c 65) (<= c 90)) (= c 95) (= c 92) (= c 94) (= c 46) (= c 47)))

(defun name-length (ea end)
  "the bytes of the NameString at EA (not past END), or 0 when it is not one"
  (declare (type u32 ea end))
  (let ((p ea))
    (declare (type u32 p))
    (if (and (< p end) (= (mem-read 8 p) 92))
        (setq p (+ p 1))
        (loop while (and (< p end) (= (mem-read 8 p) 94)) do (setq p (+ p 1))))
    (if (>= p end)
        0
        (let ((c (mem-read 8 p)))
          (declare (type u8 c))
          (let ((n (cond ((= c 0) 1)
                         ((= c 46) 9)
                         ((= c 47) (if (< (+ p 1) end) (+ 2 (* 4 (mem-read 8 (+ p 1)))) 0))
                         ((name-lead-p c) 4)
                         (t 0))))
            (declare (type u32 n))
            (if (or (= n 0) (> (+ p n) end)) 0 (- (+ p n) ea)))))))

(defun name-segs (ea)
  "of the NameString at EA: bit 0 root, bits 8-15 the parent prefixes, bits 16-23 the NameSegs, bits 32-63 the
   address of the first NameSeg"
  (declare (type u32 ea))
  (let ((p ea) (root 0) (up 0) (n 0))
    (declare (type u32 p root up n))
    (if (= (mem-read 8 p) 92)
        (setq root 1 p (+ p 1))
        (loop while (= (mem-read 8 p) 94) do (setq up (+ up 1) p (+ p 1))))
    (let ((c (mem-read 8 p)))
      (declare (type u8 c))
      (cond ((= c 0) (setq n 0 p (+ p 1)))
            ((= c 46) (setq n 2 p (+ p 1)))
            ((= c 47) (setq n (mem-read 8 (+ p 1)) p (+ p 2)))
            (t (setq n 1))))
    (logior root (ash (logand up #xFF) 8) (ash (logand n #xFF) 16) (ash p 32))))

(defun ns-resolve (scope ea create)
  "the entry the NameString at EA names from SCOPE: one NameSeg with no prefix is searched for in SCOPE and then
   its parents ([ACPI66] 5.3); CREATE 1 makes what is missing (a name being defined), else +NS-NONE+ for none"
  (declare (type u32 scope ea) (type u8 create))
  (let* ((s (name-segs ea)) (root (logand s 1)) (up (ldb (byte 8 8) s)) (n (ldb (byte 8 16) s))
         (seg (ldb (byte 32 32) s)) (p (if (= root 1) 0 scope)))
    (declare (type u64 s) (type u32 root up n seg p))
    (dotimes (k up) (setq p (aref *ns-parent* p)))
    (cond ((= n 0) p)
          ((and (= n 1) (= root 0) (= up 0))
           (let ((s2 p) (found +ns-none+) (v (le-read seg 4)))
             (declare (type u32 s2 found v))
             (loop
               (setq found (ns-find s2 v))
               (when (or (/= found +ns-none+) (= s2 0)) (return nil))
               (setq s2 (aref *ns-parent* s2)))
             (if (and (= found +ns-none+) (= create 1)) (ns-add p v) found)))
          (t (dotimes (k n)
               (unless (= p +ns-none+)
                 (let ((v (le-read (+ seg (* 4 k)) 4)))
                   (declare (type u32 v))
                   (setq p (if (= create 1) (ns-add p v) (ns-find p v))))))
             p))))

(defun ns-method-argc (scope ea)
  "the arguments the method that the NameString at EA names takes, or -1 when it is no method known"
  (declare (type u32 scope ea))
  (let ((e (ns-resolve scope ea 0)))
    (declare (type u32 e))
    (if (or (= e +ns-none+) (= (aref *ns-argc* e) 0)) -1 (- (aref *ns-argc* e) 1))))

(defun put-name (ea len lisp)
  "the NameString's LEN bytes at EA in ASL's form: \\ and ^ prefixes, NameSegs joined by `.', their trailing `_'
   dropped (ASL pads them again); LISP 1 for the form's symbol (its \\ escaped)"
  (declare (type u32 ea len) (type u8 lisp))
  (let* ((s (name-segs ea)) (n (ldb (byte 8 16) s)) (seg (ldb (byte 32 32) s)))
    (declare (type u64 s) (type u32 n seg))
    (when (= (logand s 1) 1) (host-write-char 92) (when (= lisp 1) (host-write-char 92)))
    (dotimes (k (ldb (byte 8 8) s)) (host-write-char 94))
    (dotimes (k n)
      (when (> k 0) (host-write-char 46))
      (let ((last 4) (a (+ seg (* 4 k))))
        (declare (type u32 last a))
        (loop while (and (> last 1) (= (mem-read 8 (+ a (- last 1))) 95)) do (setq last (- last 1)))
        (dotimes (j last) (host-write-char (mem-read 8 (+ a j))))))
    (when (and (= n 0) (= (logand s 1) 0) (= (ldb (byte 8 8) s) 0)) (host-write-string "\"\"")))
  nil)

(defun put-seg (v)
  "a NameSeg (as its u32) with its trailing `_' dropped"
  (declare (type u32 v))
  (let ((last 4))
    (declare (type u32 last))
    (loop while (and (> last 1) (= (ldb (byte 8 (* 8 (- last 1))) v) 95)) do (setq last (- last 1)))
    (dotimes (j last) (host-write-char (ldb (byte 8 (* 8 j)) v))))
  nil)
