;;;; tree.lisp - the devicetree in memory: nodes, properties, names, labels, phandles, reservations.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One tree at a time, as arrays by index (node 1 is the root, 0 is none), the bytes of names and values in an
;;;; arena of guest memory (the heap, from the staging area). The blob (dtb.lisp), the source (dts.lisp) and a
;;;; machine's builder (build.lisp) fill it; the blob's writer and the source's printer read it. The model is
;;;; [DTSPEC] chapter 2: a node has a name (with its unit address after @, 2.2.1), properties (2.2.4) and
;;;; children; a property is a name and a value of bytes.
;;;;
;;;; A node or a property that is deleted (/delete-node/, /delete-property/ of the source) keeps its place in its
;;;; list, marked: a later definition of the same name takes it again, at its old place, as dtc 1.7.1 does
;;;; ([DTC171], seen by running it: a property defined again after its deletion comes back at its first place).
;;;; A deleted node comes back empty.
;;;;
;;;; Every failure sets *FDT-ERR* (the first one stays) and says why on the console: a full table, a malformed
;;;; blob, a source error. A caller tests FDT-FAILED.

(in-package :lib.fdt)

;;; ---- errors -----------------------------------------------------------------------------

(defconstant fdt-e-format -1)       ; a blob that is not well formed
(defconstant fdt-e-syntax -2)       ; a source that does not parse
(defconstant fdt-e-full -3)         ; a table or the heap is full
(defconstant fdt-e-ref -4)          ; a reference to a label or path that is not there
(defconstant fdt-e-notfound -5)     ; a node or property asked for is not there
(defconstant fdt-e-value -6)        ; a value of the wrong form (a phandle of 0, cells of the wrong count)
(defconstant fdt-e-io -7)           ; a host file
(defconstant fdt-e-version -8)      ; a blob's version this reader does not take

(declaim (type (signed-byte 32) *fdt-err*))
(defparameter *fdt-err* 0)

(defun fdt-failed () (/= *fdt-err* 0))

(defun fdt-fail (code)
  "the error CODE, unless one is already set -> NIL"
  (declare (type (signed-byte 32) code))
  (when (= *fdt-err* 0) (setq *fdt-err* code))
  nil)

(defun fdt-say-bytes (ea len)
  "the LEN bytes at EA on the console, as text (the console's stream: stderr while it is an error's)"
  (declare (type u32 ea len))
  (dotimes (i len) (host-write-char (mem-read 8 (+ ea i))))
  nil)

(defun fdt-say-error-code (code)
  (declare (type (signed-byte 32) code))
  (case code
    (-1 (host-write-string "malformed blob"))
    (-2 (host-write-string "syntax error"))
    (-3 (host-write-string "a table is full"))
    (-4 (host-write-string "unresolved reference"))
    (-5 (host-write-string "not found"))
    (-6 (host-write-string "bad value"))
    (-7 (host-write-string "host file error"))
    (-8 (host-write-string "unsupported version"))
    (t (host-write-string "no error")))
  nil)

;;; ---- the arenas ------------------------------------------------------------------------

;; the heap: names and values. The output buffer (out.lisp) is the other arena.
(declaim (type u32 *fdt-heap* *fdt-heap-top* *fdt-heap-end* *fdt-heap-size* *fdt-out-size*))
(defparameter *fdt-heap* 0)
(defparameter *fdt-heap-top* 0)
(defparameter *fdt-heap-end* 0)
(defparameter *fdt-heap-size* 0)
(defparameter *fdt-out-size* 0)

(defun fdt-alloc (n)
  "N bytes of the heap -> their address, or 0 when it is full (said, FDT-E-FULL)"
  (declare (type u32 n))
  (if (> (+ *fdt-heap-top* n) *fdt-heap-end*)
      (progn (when (= *fdt-err* 0)
               (format t "fdt: the heap is full (~D bytes)~%" *fdt-heap-size*))
             (fdt-fail fdt-e-full)
             0)
      (let ((ea *fdt-heap-top*))
        (setq *fdt-heap-top* (+ *fdt-heap-top* n))
        ea)))

(defun fdt-copy (src n)
  "N bytes at SRC copied into the heap -> their address (0: full)"
  (declare (type u32 src n))
  (let ((ea (fdt-alloc n)))
    (declare (type u32 ea))
    (when (/= ea 0) (guest-move ea src n))
    ea))

(defun fdt-bytes-eq (a b n)
  (declare (type u32 a b n))
  (dotimes (i n t)
    (when (/= (mem-read 8 (+ a i)) (mem-read 8 (+ b i))) (return-from fdt-bytes-eq nil))))

;;; ---- the tables ------------------------------------------------------------------------

(defconstant +fdt-nodes+ 32768)
(defconstant +fdt-props+ 262144)
(defconstant +fdt-names+ 16384)
(defconstant +fdt-name-slots+ 32768)   ; the names' hash, a power of 2 above twice the names
(defconstant +fdt-labels+ 8192)
(defconstant +fdt-rsvs+ 256)
(defconstant +fdt-root+ 1)

;; a node's flags
(defconstant +nf-deleted+ 1)
(defconstant +nf-omit+ 2)          ; /omit-if-no-ref/
(defconstant +nf-referenced+ 4)
(defconstant +nf-local-refs+ 8)    ; a property refers to a node of the tree (__local_fixups__)
;; a property's flags
(defconstant +pf-deleted+ 1)

(declaim (type (simple-array u32 (32768)) *node-parent* *node-child* *node-last* *node-next* *node-prop*
               *node-plast* *node-name-ea* *node-name-len*)
         (type (simple-array u8 (32768)) *node-flags*)
         (type (simple-array u32 (262144)) *prop-next* *prop-name* *prop-val* *prop-len* *prop-node*
               *prop-ref0* *prop-refn*)
         (type (simple-array u8 (262144)) *prop-flags*)
         (type (simple-array u32 (16384)) *name-ea* *name-len* *name-str*)
         (type (simple-array u32 (32768)) *name-slot*)
         (type (simple-array u32 (8192)) *label-ea* *label-len* *label-node*)
         (type (simple-array u64 (256)) *fdt-rsv-addr* *fdt-rsv-size*)
         (type u32 *node-n* *prop-n* *name-n* *label-n* *fdt-rsv-n* *fdt-boot-cpu* *name-phandle*
               *name-linux-phandle* *fdt-next-phandle*)
         (type u8 *fdt-phandle-style*))
(defparameter *node-parent* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *node-child* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *node-last* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *node-next* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *node-prop* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *node-plast* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *node-name-ea* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *node-name-len* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *node-flags* (make-array 32768 :element-type 'u8 :initial-element 0))
(defparameter *prop-next* (make-array 262144 :element-type 'u32 :initial-element 0))
(defparameter *prop-name* (make-array 262144 :element-type 'u32 :initial-element 0))
(defparameter *prop-val* (make-array 262144 :element-type 'u32 :initial-element 0))
(defparameter *prop-len* (make-array 262144 :element-type 'u32 :initial-element 0))
(defparameter *prop-node* (make-array 262144 :element-type 'u32 :initial-element 0))
(defparameter *prop-ref0* (make-array 262144 :element-type 'u32 :initial-element 0))
(defparameter *prop-refn* (make-array 262144 :element-type 'u32 :initial-element 0))
(defparameter *prop-flags* (make-array 262144 :element-type 'u8 :initial-element 0))
(defparameter *name-ea* (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *name-len* (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *name-str* (make-array 16384 :element-type 'u32 :initial-element 0)) ; the blob's offset + 1
(defparameter *name-slot* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *label-ea* (make-array 8192 :element-type 'u32 :initial-element 0))
(defparameter *label-len* (make-array 8192 :element-type 'u32 :initial-element 0))
(defparameter *label-node* (make-array 8192 :element-type 'u32 :initial-element 0))
(defparameter *fdt-rsv-addr* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *fdt-rsv-size* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *node-n* 0)
(defparameter *prop-n* 0)
(defparameter *name-n* 0)
(defparameter *label-n* 0)
(defparameter *fdt-rsv-n* 0)
(defparameter *fdt-boot-cpu* 0)
(defparameter *name-phandle* 0)
(defparameter *name-linux-phandle* 0)
(defparameter *fdt-next-phandle* 1)
;; the properties a phandle given to a node makes: 0 "phandle" ([DTSPEC] 2.3.3), 1 "linux,phandle" (the older
;; form), 2 both, "linux,phandle" first (dtc's -H epapr, legacy, both: [DTC171-MANUAL])
(defparameter *fdt-phandle-style* 0)

(defun node-parent (n) (declare (type u32 n)) (aref *node-parent* n))
(defun node-child (n) (declare (type u32 n)) (aref *node-child* n))
(defun node-next (n) (declare (type u32 n)) (aref *node-next* n))
(defun node-prop (n) (declare (type u32 n)) (aref *node-prop* n))
(defun node-name-ea (n) (declare (type u32 n)) (aref *node-name-ea* n))
(defun node-name-len (n) (declare (type u32 n)) (aref *node-name-len* n))
(defun node-flags (n) (declare (type u32 n)) (aref *node-flags* n))
(defun prop-next (p) (declare (type u32 p)) (aref *prop-next* p))
(defun prop-name (p) (declare (type u32 p)) (aref *prop-name* p))
(defun prop-val (p) (declare (type u32 p)) (aref *prop-val* p))
(defun prop-len (p) (declare (type u32 p)) (aref *prop-len* p))
(defun prop-node (p) (declare (type u32 p)) (aref *prop-node* p))
(defun prop-flags (p) (declare (type u32 p)) (aref *prop-flags* p))
(defun fdt-name-ea (id) (declare (type u32 id)) (aref *name-ea* id))
(defun fdt-name-len (id) (declare (type u32 id)) (aref *name-len* id))
(defun fdt-node-count () (- *node-n* 1))
(defun fdt-prop-count () (- *prop-n* 1))

(defun fdt-full (what)
  "a table full: said once -> 0"
  (declare (type u8 what))
  (when (= *fdt-err* 0)
    (host-write-string "fdt: too many ")
    (case what
      (0 (format t "nodes (the most is ~D" (- +fdt-nodes+ 1)))
      (1 (format t "properties (the most is ~D" (- +fdt-props+ 1)))
      (2 (format t "distinct property names (the most is ~D" (- +fdt-names+ 1)))
      (3 (format t "labels (the most is ~D" +fdt-labels+))
      (t (format t "memory reservations (the most is ~D" +fdt-rsvs+)))
    (format t ")~%"))
  (fdt-fail fdt-e-full)
  0)

;;; ---- names ------------------------------------------------------------------------------

(defun fdt-hash (ea len)
  "FNV-1a of the LEN bytes at EA"
  (declare (type u32 ea len))
  (let ((h #x811C9DC5))
    (declare (type u32 h))
    (dotimes (i len h)
      (setq h (wrap 32 (* (logxor h (mem-read 8 (+ ea i))) #x01000193))))))

(defun fdt-name-intern (ea len)
  "the id of the property name of LEN bytes at EA (copied into the heap the first time) -> 0 when full"
  (declare (type u32 ea len))
  (let ((slot (logand (fdt-hash ea len) (- +fdt-name-slots+ 1))))
    (declare (type u32 slot))
    (loop
      (let ((id (aref *name-slot* slot)))
        (declare (type u32 id))
        (when (= id 0)
          (when (>= *name-n* +fdt-names+) (return-from fdt-name-intern (fdt-full 2)))
          (let ((copy (fdt-copy ea len)) (new *name-n*))
            (declare (type u32 copy new))
            (when (and (= copy 0) (> len 0)) (return-from fdt-name-intern 0))
            (setf (aref *name-ea* new) copy (aref *name-len* new) len (aref *name-str* new) 0
                  (aref *name-slot* slot) new)
            (setq *name-n* (+ *name-n* 1))
            (return-from fdt-name-intern new)))
        (when (and (= (aref *name-len* id) len) (fdt-bytes-eq (aref *name-ea* id) ea len))
          (return-from fdt-name-intern id))
        (setq slot (logand (+ slot 1) (- +fdt-name-slots+ 1)))))))

;; (fdt-name-lit "s"): the id of the literal name S
(defmacro fdt-name-lit (s)
  (let ((ea (gensym "EA")))
    `(let ((,ea (fdt-scratch ,(length s))))
       (declare (type u32 ,ea))
       (put-literal ,ea ,s)
       (fdt-name-intern ,ea ,(length s)))))

;; a small area for literals on their way into the heap: 4 KiB at the heap's end (fdt-init keeps it apart)
(declaim (type u32 *fdt-scratch*))
(defparameter *fdt-scratch* 0)
(defun fdt-scratch (n)
  (declare (type u32 n))
  (if (> n 4096) 0 *fdt-scratch*))

;; (fdt-scratch-lit "s"): the literal S in the scratch area -> its address (its length is S's)
(defmacro fdt-scratch-lit (s)
  (let ((ea (gensym "EA")))
    `(let ((,ea (fdt-scratch ,(length s))))
       (declare (type u32 ,ea))
       (put-literal ,ea ,s)
       ,ea)))

;;; ---- the state ----------------------------------------------------------------------------

(defun fdt-init (heap out)
  "the arenas taken from the staging area: HEAP bytes for names and values, OUT bytes for a blob or a text made
   (out.lisp) -> T, or NIL when the staging area has no room (said). Once; a later call keeps the first arenas."
  (declare (type u32 heap out))
  (when (/= *fdt-heap* 0) (return-from fdt-init t))
  (let ((h (stage-alloc (+ heap 4096))) (o (stage-alloc out)))
    (declare (type u32 h o))
    (when (or (= h 0) (= o 0))
      (format t "fdt: the staging area has no room for the tree's arenas~%")
      (fdt-fail fdt-e-full)
      (return-from fdt-init nil))
    (setq *fdt-scratch* (+ h heap) *fdt-heap* h *fdt-heap-size* heap *fdt-out-size* out)
    (out-setup o out)
    (fdt-reset)
    t))

(defun fdt-reset ()
  "an empty tree: the root alone, no reservations, no error"
  (setq *fdt-err* 0 *fdt-heap-top* *fdt-heap* *fdt-heap-end* (+ *fdt-heap* *fdt-heap-size*))
  (setq *node-n* 2 *prop-n* 1 *name-n* 1 *label-n* 0 *fdt-rsv-n* 0 *fdt-boot-cpu* 0 *fdt-next-phandle* 1)
  (dotimes (i +fdt-name-slots+) (setf (aref *name-slot* i) 0))
  (let ((r +fdt-root+))
    (setf (aref *node-parent* r) 0 (aref *node-child* r) 0 (aref *node-last* r) 0 (aref *node-next* r) 0
          (aref *node-prop* r) 0 (aref *node-plast* r) 0 (aref *node-name-ea* r) *fdt-heap*
          (aref *node-name-len* r) 0 (aref *node-flags* r) 0))
  (setq *name-phandle* (fdt-name-lit "phandle") *name-linux-phandle* (fdt-name-lit "linux,phandle"))
  (dts-reset)
  nil)

;;; ---- nodes --------------------------------------------------------------------------------

(defun fdt-node-add (parent ea len)
  "a new child of PARENT named by the LEN bytes at EA (copied), the last of its children -> its index, 0 when full"
  (declare (type u32 parent ea len))
  (when (>= *node-n* +fdt-nodes+) (return-from fdt-node-add (fdt-full 0)))
  (let ((name (fdt-copy ea len)) (n *node-n*))
    (declare (type u32 name n))
    (when (and (= name 0) (> len 0)) (return-from fdt-node-add 0))
    (setq *node-n* (+ n 1))
    (setf (aref *node-parent* n) parent (aref *node-child* n) 0 (aref *node-last* n) 0 (aref *node-next* n) 0
          (aref *node-prop* n) 0 (aref *node-plast* n) 0 (aref *node-name-ea* n) name
          (aref *node-name-len* n) len (aref *node-flags* n) 0)
    (if (= (aref *node-last* parent) 0)
        (setf (aref *node-child* parent) n)
        (setf (aref *node-next* (aref *node-last* parent)) n))
    (setf (aref *node-last* parent) n)
    n))

(defun node-name= (n ea len)
  (declare (type u32 n ea len))
  (and (= (aref *node-name-len* n) len) (fdt-bytes-eq (aref *node-name-ea* n) ea len)))

(defun fdt-child-any (parent ea len)
  "PARENT's child named by the LEN bytes at EA, deleted or not -> its index, or 0"
  (declare (type u32 parent ea len))
  (let ((c (aref *node-child* parent)))
    (declare (type u32 c))
    (loop while (/= c 0) do
      (when (node-name= c ea len) (return-from fdt-child-any c))
      (setq c (aref *node-next* c)))
    0))

(defun fdt-child (parent ea len)
  "PARENT's live child named by the LEN bytes at EA -> its index, or 0"
  (declare (type u32 parent ea len))
  (let ((c (fdt-child-any parent ea len)))
    (declare (type u32 c))
    (if (and (/= c 0) (= (logand (aref *node-flags* c) +nf-deleted+) 0)) c 0)))

(defun fdt-child-loose (parent ea len)
  "as FDT-CHILD, and a name without @ also names a child whose name is it then @ and a unit address (libfdt's
   lookup, [DTSPEC] 2.2.3: the unit address may be left out when the name is enough) -> the first such child"
  (declare (type u32 parent ea len))
  (let ((exact (fdt-child parent ea len)))
    (declare (type u32 exact))
    (when (/= exact 0) (return-from fdt-child-loose exact))
    (dotimes (i len) (when (= (mem-read 8 (+ ea i)) 64) (return-from fdt-child-loose 0)))
    (let ((c (aref *node-child* parent)))
      (declare (type u32 c))
      (loop while (/= c 0) do
        (when (and (= (logand (aref *node-flags* c) +nf-deleted+) 0) (> (aref *node-name-len* c) len)
                   (= (mem-read 8 (+ (aref *node-name-ea* c) len)) 64)
                   (fdt-bytes-eq (aref *node-name-ea* c) ea len))
          (return-from fdt-child-loose c))
        (setq c (aref *node-next* c)))
      0)))

(defun fdt-walk-next (n top)
  "the node after N in preorder within TOP's subtree (deleted ones too) -> 0 past its end"
  (declare (type u32 n top))
  (when (/= (aref *node-child* n) 0) (return-from fdt-walk-next (aref *node-child* n)))
  (let ((m n))
    (declare (type u32 m))
    (loop
      (when (= m top) (return-from fdt-walk-next 0))
      (when (/= (aref *node-next* m) 0) (return-from fdt-walk-next (aref *node-next* m)))
      (setq m (aref *node-parent* m)))))

(defun fdt-node-delete (n)
  "N, its properties and its subtree marked deleted (their labels with them)"
  (declare (type u32 n))
  (let ((m n))
    (declare (type u32 m))
    (loop while (/= m 0) do
      (setf (aref *node-flags* m) (logior (aref *node-flags* m) +nf-deleted+))
      (let ((p (aref *node-prop* m)))
        (declare (type u32 p))
        (loop while (/= p 0) do
          (setf (aref *prop-flags* p) (logior (aref *prop-flags* p) +pf-deleted+))
          (setq p (aref *prop-next* p))))
      (dotimes (l *label-n*)
        (when (= (aref *label-node* l) m) (setf (aref *label-node* l) 0)))
      (setq m (fdt-walk-next m n))))
  nil)

(defun fdt-node-live-p (n)
  "T when N and its ancestors are not deleted"
  (declare (type u32 n))
  (let ((m n))
    (declare (type u32 m))
    (loop while (/= m 0) do
      (when (/= (logand (aref *node-flags* m) +nf-deleted+) 0) (return-from fdt-node-live-p nil))
      (setq m (aref *node-parent* m)))
    (/= n 0)))

(defun fdt-node-depth (n)
  (declare (type u32 n))
  (let ((d 0) (m n))
    (declare (type u32 d m))
    (loop while (/= (aref *node-parent* m) 0) do (setq d (+ d 1) m (aref *node-parent* m)))
    d))

(defun fdt-node-path (n ea max)
  "N's full path ([DTSPEC] 2.2.3) written at EA, at most MAX bytes -> its length (0 when it does not fit)"
  (declare (type u32 n ea max))
  (when (= (aref *node-parent* n) 0)
    (when (< max 1) (return-from fdt-node-path 0))
    (mem-write 8 ea 47)
    (return-from fdt-node-path 1))
  ;; the length first, then each name from the end
  (let ((len 0) (m n))
    (declare (type u32 len m))
    (loop while (/= (aref *node-parent* m) 0) do
      (setq len (+ len 1 (aref *node-name-len* m)) m (aref *node-parent* m)))
    (when (> len max) (return-from fdt-node-path 0))
    (let ((end len))
      (declare (type u32 end))
      (setq m n)
      (loop while (/= (aref *node-parent* m) 0) do
        (let ((k (aref *node-name-len* m)))
          (declare (type u32 k))
          (setq end (- end k))
          (guest-move (+ ea end) (aref *node-name-ea* m) k)
          (setq end (- end 1))
          (mem-write 8 (+ ea end) 47)
          (setq m (aref *node-parent* m)))))
    len))

(defun fdt-say-path (n)
  "node N's path on the console"
  (declare (type u32 n))
  (let* ((ea *fdt-heap-top*) (k (fdt-node-path n ea (- *fdt-heap-end* ea))))
    (declare (type u32 ea k))
    (fdt-say-bytes ea k)))

(defun fdt-path-rest (n ea len i loose)
  "the node the names of the LEN bytes at EA from byte I on (/ between them) reach from node N -> 0 when none"
  (declare (type u32 n ea len i) (type u8 loose))
  (loop while (< i len) do
    (let ((j i))
      (declare (type u32 j))
      (loop while (and (< j len) (/= (mem-read 8 (+ ea j)) 47)) do (setq j (+ j 1)))
      (when (> j i)
        (setq n (if (= loose 1) (fdt-child-loose n (+ ea i) (- j i)) (fdt-child n (+ ea i) (- j i))))
        (when (= n 0) (return-from fdt-path-rest 0)))
      (setq i (+ j 1))))
  n)

(defun fdt-path-walk (ea len loose)
  (declare (type u32 ea len) (type u8 loose))
  (when (or (= len 0) (/= (mem-read 8 ea) 47)) (return-from fdt-path-walk 0))
  (fdt-path-rest +fdt-root+ ea len 1 loose))

(defun fdt-path-lookup (ea len)
  "the live node whose full path is the LEN bytes at EA, each name exact (dtc's &{/path}) -> 0 when none"
  (declare (type u32 ea len))
  (fdt-path-walk ea len 0))

(defun fdt-path-lookup-loose (ea len)
  "as FDT-PATH-LOOKUP, a name without @ taking the first child of that name with a unit address (libfdt's, what
   fdtget and fdtput take)"
  (declare (type u32 ea len))
  (fdt-path-walk ea len 1))

;;; ---- moving to the front (libfdt's places: fdtput) ------------------------------------------

(defun fdt-node-first (n)
  "N made its parent's first child"
  (declare (type u32 n))
  (let ((parent (aref *node-parent* n)))
    (declare (type u32 parent))
    (unless (= (aref *node-child* parent) n)
      (let ((prev (aref *node-child* parent)))
        (declare (type u32 prev))
        (loop while (/= (aref *node-next* prev) n) do (setq prev (aref *node-next* prev)))
        (setf (aref *node-next* prev) (aref *node-next* n))
        (when (= (aref *node-last* parent) n) (setf (aref *node-last* parent) prev))
        (setf (aref *node-next* n) (aref *node-child* parent) (aref *node-child* parent) n))))
  nil)

(defun fdt-prop-first (p)
  "P made its node's first property"
  (declare (type u32 p))
  (let ((n (aref *prop-node* p)))
    (declare (type u32 n))
    (unless (= (aref *node-prop* n) p)
      (let ((prev (aref *node-prop* n)))
        (declare (type u32 prev))
        (loop while (/= (aref *prop-next* prev) p) do (setq prev (aref *prop-next* prev)))
        (setf (aref *prop-next* prev) (aref *prop-next* p))
        (when (= (aref *node-plast* n) p) (setf (aref *node-plast* n) prev))
        (setf (aref *prop-next* p) (aref *node-prop* n) (aref *node-prop* n) p))))
  nil)

;;; ---- properties ---------------------------------------------------------------------------

(defun fdt-prop-find-any (n name)
  (declare (type u32 n name))
  (let ((p (aref *node-prop* n)))
    (declare (type u32 p))
    (loop while (/= p 0) do
      (when (= (aref *prop-name* p) name) (return-from fdt-prop-find-any p))
      (setq p (aref *prop-next* p)))
    0))

(defun fdt-prop-find (n name)
  "N's live property of name id NAME -> its index, or 0"
  (declare (type u32 n name))
  (let ((p (fdt-prop-find-any n name)))
    (declare (type u32 p))
    (if (and (/= p 0) (= (logand (aref *prop-flags* p) +pf-deleted+) 0)) p 0)))

(defun fdt-prop-live-p (p) (declare (type u32 p)) (= (logand (aref *prop-flags* p) +pf-deleted+) 0))

(defun fdt-prop-set (n name val len)
  "N's property NAME (an id) given the LEN bytes at VAL (in the heap, not copied): the one there (deleted or not)
   takes it at its place, else a new one comes last -> its index, 0 when full"
  (declare (type u32 n name val len))
  (let ((p (fdt-prop-find-any n name)))
    (declare (type u32 p))
    (when (= p 0)
      (when (>= *prop-n* +fdt-props+) (return-from fdt-prop-set (fdt-full 1)))
      (setq p *prop-n* *prop-n* (+ *prop-n* 1))
      (setf (aref *prop-next* p) 0 (aref *prop-name* p) name (aref *prop-node* p) n)
      (if (= (aref *node-plast* n) 0)
          (setf (aref *node-prop* n) p)
          (setf (aref *prop-next* (aref *node-plast* n)) p))
      (setf (aref *node-plast* n) p))
    (setf (aref *prop-val* p) val (aref *prop-len* p) len (aref *prop-flags* p) 0
          (aref *prop-ref0* p) 0 (aref *prop-refn* p) 0)
    p))

(defun fdt-prop-delete (n name)
  "N's property NAME marked deleted -> T when there was a live one"
  (declare (type u32 n name))
  (let ((p (fdt-prop-find n name)))
    (declare (type u32 p))
    (when (/= p 0) (setf (aref *prop-flags* p) (logior (aref *prop-flags* p) +pf-deleted+)))
    (/= p 0)))

(defun fdt-u32-at (ea) (declare (type u32 ea)) (mem-read 32 ea))

(defun fdt-prop-u32 (n name default)
  "N's property NAME read as one cell, DEFAULT when it is not there or not 4 bytes"
  (declare (type u32 n name default))
  (let ((p (fdt-prop-find n name)))
    (declare (type u32 p))
    (if (and (/= p 0) (= (aref *prop-len* p) 4)) (mem-read 32 (aref *prop-val* p)) default)))

;;; ---- values ------------------------------------------------------------------------------
;;; A value is made at the heap's top: FDT-VAL-OPEN, then its bytes, then FDT-VAL-CLOSE gives its length (its
;;; address is *FDT-VAL*). Nothing else may take heap between.

(declaim (type u32 *fdt-val*))
(defparameter *fdt-val* 0)

(defun fdt-val-open () (setq *fdt-val* *fdt-heap-top*) *fdt-val*)
(defun fdt-val-close () (- *fdt-heap-top* *fdt-val*))

(defun fdt-val-room (n)
  (declare (type u32 n))
  (/= (fdt-alloc n) 0))

(defun fdt-val-u8 (v)
  (declare (type u8 v))
  (let ((ea *fdt-heap-top*))
    (declare (type u32 ea))
    (when (fdt-val-room 1) (mem-write 8 ea v)))
  nil)

(defun fdt-val-u16 (v)
  (declare (type u16 v))
  (let ((ea *fdt-heap-top*))
    (declare (type u32 ea))
    (when (fdt-val-room 2) (mem-write 16 ea v)))
  nil)

(defun fdt-val-u32 (v)
  (declare (type u32 v))
  (let ((ea *fdt-heap-top*))
    (declare (type u32 ea))
    (when (fdt-val-room 4) (mem-write 32 ea v)))
  nil)

(defun fdt-val-u64 (v)
  (declare (type u64 v))
  (let ((ea *fdt-heap-top*))
    (declare (type u32 ea))
    (when (fdt-val-room 8) (mem-write 64 ea v)))
  nil)

(defun fdt-val-bytes (src n)
  (declare (type u32 src n))
  (let ((ea *fdt-heap-top*))
    (declare (type u32 ea))
    (when (fdt-val-room n) (guest-move ea src n)))
  nil)

;;; ---- labels -------------------------------------------------------------------------------

(defun fdt-node-before-p (a b)
  "T when node A comes before node B in the tree's order"
  (declare (type u32 a b))
  (let ((n +fdt-root+))
    (declare (type u32 n))
    (loop while (/= n 0) do
      (when (= n a) (return-from fdt-node-before-p t))
      (when (= n b) (return-from fdt-node-before-p nil))
      (setq n (fdt-walk-next n +fdt-root+))))
  nil)

(defun fdt-label-find (ea len)
  "the live node that the label of LEN bytes at EA names -> 0 when none; of two (a source's, before the one it
   will delete is gone), the first in the tree's order, as dtc 1.7.1 ([DTC171])"
  (declare (type u32 ea len))
  (let ((found 0))
    (declare (type u32 found))
    (dotimes (l *label-n*)
      (let ((n (aref *label-node* l)))
        (declare (type u32 n))
        (when (and (/= n 0) (/= n found) (= (aref *label-len* l) len) (fdt-bytes-eq (aref *label-ea* l) ea len)
                   (fdt-node-live-p n))
          (when (or (= found 0) (fdt-node-before-p n found)) (setq found n)))))
    found))

(defun fdt-label-put (ea len n)
  "the label of LEN bytes at EA (not copied) put on node N, whatever other node has it too -> NIL when the
   table is full"
  (declare (type u32 ea len n))
  (dotimes (l *label-n*)
    (when (and (= (aref *label-node* l) n) (= (aref *label-len* l) len) (fdt-bytes-eq (aref *label-ea* l) ea len))
      (return-from fdt-label-put t)))
  (when (>= *label-n* +fdt-labels+) (fdt-full 3) (return-from fdt-label-put nil))
  (setf (aref *label-ea* *label-n*) ea (aref *label-len* *label-n*) len (aref *label-node* *label-n*) n)
  (setq *label-n* (+ *label-n* 1))
  t)

(defun fdt-label-add (ea len n)
  "the label of LEN bytes at EA (not copied: the source's text) put on node N -> T, or NIL when it names another
   live node (the caller says where)"
  (declare (type u32 ea len n))
  (let ((old (fdt-label-find ea len)))
    (declare (type u32 old))
    (cond ((= old n) t)
          ((/= old 0) nil)
          (t (fdt-label-put ea len n)))))

;;; ---- phandles -----------------------------------------------------------------------------

(defun fdt-phandle-of (n name)
  "the value of N's property NAME as a phandle -> 0 when it has none, or when the value is a source's reference
   still to be filled (phandle = <&self>: dtc 1.7.1 gives the node a phandle as if it had none, [DTC171])"
  (declare (type u32 n name))
  (let ((p (fdt-prop-find n name)))
    (declare (type u32 p))
    (if (or (= p 0) (/= (aref *prop-len* p) 4) (/= (aref *prop-refn* p) 0))
        0
        (mem-read 32 (aref *prop-val* p)))))

(defun fdt-node-phandle (n)
  "N's phandle ([DTSPEC] 2.3.3: its phandle property, else linux,phandle) -> 0 when it has none"
  (declare (type u32 n))
  (let ((v (fdt-phandle-of n *name-phandle*)))
    (declare (type u32 v))
    (if (/= v 0) v (fdt-phandle-of n *name-linux-phandle*))))

(defun fdt-phandle-node (ph)
  "the live node whose phandle is PH -> 0 when none"
  (declare (type u32 ph))
  (when (= ph 0) (return-from fdt-phandle-node 0))
  (let ((n +fdt-root+))
    (declare (type u32 n))
    (loop while (/= n 0) do
      (when (and (= (logand (aref *node-flags* n) +nf-deleted+) 0) (= (fdt-node-phandle n) ph))
        (return-from fdt-phandle-node n))
      (setq n (fdt-walk-next n +fdt-root+)))
    0))

(defun fdt-phandle-prop (n name ph)
  (declare (type u32 n name ph))
  (fdt-val-open)
  (fdt-val-u32 ph)
  (fdt-prop-set n name *fdt-val* (fdt-val-close)))

(defun fdt-phandle-assign (n)
  "N's phandle, given one when it has none: the least value from 1 that no node has, in the properties
   *FDT-PHANDLE-STYLE* says, after N's others (dtc's numbering: [DTC171], seen by running it) -> 0 when full"
  (declare (type u32 n))
  (let ((old (fdt-node-phandle n)))
    (declare (type u32 old))
    (when (/= old 0) (return-from fdt-phandle-assign old))
    (loop while (/= (fdt-phandle-node *fdt-next-phandle*) 0) do
      (setq *fdt-next-phandle* (+ *fdt-next-phandle* 1)))
    (let ((ph *fdt-next-phandle*))
      (declare (type u32 ph))
      (setq *fdt-next-phandle* (+ ph 1))
      (when (/= *fdt-phandle-style* 0) (fdt-phandle-prop n *name-linux-phandle* ph))
      (when (/= *fdt-phandle-style* 1) (fdt-phandle-prop n *name-phandle* ph))
      (if (fdt-failed) 0 ph))))

;;; ---- the cells of addresses -----------------------------------------------------------------

(defun fdt-node-cells (n size)
  "the #address-cells (SIZE 0) or #size-cells (SIZE 1) that N gives its children: its own property, else 2 and 1
   ([DTSPEC] 2.3.5)"
  (declare (type u32 n) (type u8 size))
  (if (= size 0)
      (fdt-prop-u32 n (fdt-name-lit "#address-cells") 2)
      (fdt-prop-u32 n (fdt-name-lit "#size-cells") 1)))

;;; ---- the memory reservation block ---------------------------------------------------------

(defun fdt-rsv-add (addr size)
  "a reserved region ([DTSPEC] 5.3) -> T, NIL when the table is full"
  (declare (type u64 addr size))
  (if (>= *fdt-rsv-n* +fdt-rsvs+)
      (progn (fdt-full 4) nil)
      (progn (setf (aref *fdt-rsv-addr* *fdt-rsv-n*) addr (aref *fdt-rsv-size* *fdt-rsv-n*) size)
             (setq *fdt-rsv-n* (+ *fdt-rsv-n* 1))
             t)))
