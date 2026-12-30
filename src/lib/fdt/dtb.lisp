;;;; dtb.lisp - the flattened devicetree blob: read with every check, written as dtc lays it out.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The format is [DTSPEC] chapter 5: a header of 32-bit big-endian fields (5.2), the memory reservation block
;;;; (pairs of 64-bit address and size, ended by a pair of zeros, 8-byte aligned: 5.3), the structure block (tokens
;;;; FDT_BEGIN_NODE 1, FDT_END_NODE 2, FDT_PROP 3, FDT_NOP 4, FDT_END 9, each 4-byte aligned, padding zero: 5.4)
;;;; and the strings block (the property names, NUL-terminated: 5.5).
;;;;
;;;; FDT-DTB-PARSE takes a blob of version 16 or later whose last compatible version is 17 or less (5.1), and
;;;; refuses, with the offset and the reason, anything that is not well formed: a field outside the blob, a block
;;;; out of its alignment, a token outside the structure block, a name with no NUL, a property after a child node
;;;; (5.4.2), a name twice in one node, a node not closed, an FDT_END that is not the last token. It never reads
;;;; outside the SIZE bytes it is given.
;;;;
;;;; FDT-DTB-BUILD lays the tree out as dtc 1.7.1 does ([DTC171], seen by running it, -O dtb): the header (40
;;;; bytes), the reservations at 0x28 (then *FDT-RSV-EXTRA* empty entries, -R, then the terminating pair), the
;;;; structure block, the strings block right after it, then the padding (-p, -S) and the alignment of the total
;;;; size (-a). Names go into the strings block in the order the structure block first uses them, and a name that
;;;; is already the end of a string there (itself or a suffix of another, as "e" in "compatible") takes that
;;;; string's offset, the earliest one. Version 16 (-V 16) has the same layout with size_dt_struct 0.

(in-package :lib.fdt)

(defconstant +fdt-magic+ #xD00DFEED)
(defconstant +fdt-begin-node+ 1)
(defconstant +fdt-end-node+ 2)
(defconstant +fdt-prop+ 3)
(defconstant +fdt-nop+ 4)
(defconstant +fdt-end+ 9)
(defconstant +fdt-header-size+ 40)
(defconstant +fdt-max-depth+ 1024)

(declaim (type u32 *fdt-dtb-version* *fdt-dtb-last-comp* *fdt-version* *fdt-pad* *fdt-align* *fdt-min-size*
               *fdt-rsv-extra*))
(defparameter *fdt-dtb-version* 0)     ; the version of the blob read last
(defparameter *fdt-dtb-last-comp* 0)
;; what FDT-DTB-BUILD makes: the version (17 or 16: dtc's -V), padding after the blocks (-p), the least total size
;; (-S), the total size's alignment (-a, 0 or a power of 2), empty reservations added (-R)
(defparameter *fdt-version* 17)
(defparameter *fdt-pad* 0)
(defparameter *fdt-align* 0)
(defparameter *fdt-min-size* 0)
(defparameter *fdt-rsv-extra* 0)

;;; ---- reading --------------------------------------------------------------------------------

(defun dtb-bad (off)
  "the start of a refusal's message: the offset in the blob"
  (declare (type u32 off))
  (when (= *fdt-err* 0)
    (format t "fdt: malformed blob at offset 0x~1,'0X: " off))
  nil)

(defmacro dtb-refuse (fn off &rest say)
  "say why the blob is refused (the offset OFF, then the SAY items), set FDT-E-FORMAT, return NIL from FN"
  `(progn
     (when (= *fdt-err* 0)
       (dtb-bad ,off)
       ,@(mapcar (lambda (i) (if (stringp i) `(host-write-string ,i) i)) say)
       (host-newline))
     (fdt-fail fdt-e-format)
     (return-from ,fn nil)))

(defun dtb-hdr (blob off) (declare (type u32 blob off)) (mem-read 32 (+ blob off)))

(defun fdt-dtb-check-header (blob size)
  "T when the SIZE bytes at BLOB start with a header this reader takes (said otherwise); the version in
   *FDT-DTB-VERSION*"
  (declare (type u32 blob size))
  (when (< size 8)
    (dtb-refuse fdt-dtb-check-header 0 "the blob is " (host-write-udec size) " bytes, shorter than a header"))
  (when (/= (dtb-hdr blob 0) +fdt-magic+)
    (dtb-refuse fdt-dtb-check-header 0 "magic 0x" (host-write-hex (dtb-hdr blob 0) 8) ", not 0xD00DFEED"))
  (when (< size 28)
    (dtb-refuse fdt-dtb-check-header 0 "the blob is " (host-write-udec size) " bytes, shorter than a header"))
  (let ((version (dtb-hdr blob 20)) (last (dtb-hdr blob 24)) (total (dtb-hdr blob 4)))
    (declare (type u32 version last total))
    (setq *fdt-dtb-version* version *fdt-dtb-last-comp* last)
    (when (or (< version 16) (> last 17))
      (when (= *fdt-err* 0)
        (format t "fdt: blob version ~D (last compatible ~D): this reader takes version 16 and later versions ~
                  compatible with 17~%" version last))
      (fdt-fail fdt-e-version)
      (return-from fdt-dtb-check-header nil))
    (let ((hsize (if (>= version 17) 40 36)))
      (declare (type u32 hsize))
      (when (< size hsize)
        (dtb-refuse fdt-dtb-check-header 0 "the blob is " (host-write-udec size) " bytes, shorter than its header ("
                    (host-write-udec hsize) ")"))
      (when (or (> total size) (< total hsize))
        (dtb-refuse fdt-dtb-check-header 4 "totalsize " (host-write-udec total) " is outside " (host-write-udec hsize)
                    " to the " (host-write-udec size) " bytes given")))
    t))

(defun dtb-name-end (ea limit)
  "the offset of the NUL that ends the string at EA before LIMIT (an address) -> its length, or -1"
  (declare (type u32 ea limit))
  (let ((i ea))
    (declare (type u32 i))
    (loop while (< i limit) do
      (when (= (mem-read 8 i) 0) (return-from dtb-name-end (- i ea)))
      (setq i (+ i 1)))
    -1))

(declaim (type (simple-array u8 (1025)) *dtb-had-child*))
(defparameter *dtb-had-child* (make-array 1025 :element-type 'u8 :initial-element 0))

(defun fdt-dtb-parse (blob size)
  "the SIZE bytes at BLOB read into a fresh tree (FDT-RESET) -> T, or NIL after saying why it is refused"
  (declare (type u32 blob size))
  (fdt-reset)
  (unless (fdt-dtb-check-header blob size) (return-from fdt-dtb-parse nil))
  (let* ((total (dtb-hdr blob 4)) (off-struct (dtb-hdr blob 8)) (off-strings (dtb-hdr blob 12))
         (off-rsv (dtb-hdr blob 16)) (version (dtb-hdr blob 20))
         (size-strings (dtb-hdr blob 32))
         (size-struct (if (>= version 17) (dtb-hdr blob 36) 0))
         (struct-end total))
    (declare (type u32 total off-struct off-strings off-rsv version size-strings size-struct struct-end))
    (setq *fdt-boot-cpu* (dtb-hdr blob 28))
    ;; the blocks: inside the blob, aligned
    (when (or (/= (logand off-rsv 7) 0) (< off-rsv (if (>= version 17) 40 36)) (> (+ off-rsv 16) total))
      (dtb-refuse fdt-dtb-parse 16 "off_mem_rsvmap 0x" (host-write-hex off-rsv 1)
                  " is not an 8-byte aligned offset after the header with room for an entry"))
    (when (or (/= (logand off-struct 3) 0) (< off-struct (if (>= version 17) 40 36)) (> off-struct total))
      (dtb-refuse fdt-dtb-parse 8 "off_dt_struct 0x" (host-write-hex off-struct 1)
                  " is not a 4-byte aligned offset in the blob"))
    (when (>= version 17)
      (when (> (+ off-struct size-struct) total)
        (dtb-refuse fdt-dtb-parse 36 "the structure block (0x" (host-write-hex off-struct 1) " + 0x"
                    (host-write-hex size-struct 1) ") ends past totalsize 0x" (host-write-hex total 1)))
      (setq struct-end (+ off-struct size-struct)))
    (when (or (> off-strings total) (> (+ off-strings size-strings) total))
      (dtb-refuse fdt-dtb-parse 12 "the strings block (0x" (host-write-hex off-strings 1) " + 0x"
                  (host-write-hex size-strings 1) ") ends past totalsize 0x" (host-write-hex total 1)))
    ;; the reservations
    (let ((r off-rsv))
      (declare (type u32 r))
      (loop
        (when (> (+ r 16) total)
          (dtb-refuse fdt-dtb-parse r "the memory reservation block has no terminating entry"))
        (let ((addr (mem-read 64 (+ blob r))) (len (mem-read 64 (+ blob r 8))))
          (declare (type u64 addr len))
          (when (and (= addr 0) (= len 0)) (return))
          (unless (fdt-rsv-add addr len) (return-from fdt-dtb-parse nil))
          (setq r (+ r 16)))))
    ;; the structure block
    (let ((at off-struct) (depth 0) (node 0) (done 0) (strings (+ blob off-strings)))
      (declare (type u32 at depth node strings) (type u8 done))
      (loop
        (when (> (+ at 4) struct-end)
          (dtb-refuse fdt-dtb-parse at "the structure block ends with no FDT_END token"))
        (let ((tok (mem-read 32 (+ blob at))))
          (declare (type u32 tok))
          (cond
            ((= tok +fdt-nop+) (setq at (+ at 4)))
            ((= tok +fdt-begin-node+)
             (when (= done 1) (dtb-refuse fdt-dtb-parse at "a second root node"))
             (let ((len (dtb-name-end (+ blob at 4) (+ blob struct-end))))
               (declare (type (signed-byte 64) len))
               (when (< len 0) (dtb-refuse fdt-dtb-parse at "a node's name has no NUL in the structure block"))
               (if (= depth 0)
                   (progn
                     (when (/= len 0) (dtb-refuse fdt-dtb-parse at "the root node's name is not empty"))
                     (setq node +fdt-root+))
                   (progn
                     (when (= len 0) (dtb-refuse fdt-dtb-parse at "a node with an empty name"))
                     (dotimes (i len)
                       (when (= (mem-read 8 (+ blob at 4 i)) 47)
                         (dtb-refuse fdt-dtb-parse at "a node's name holds a /")))
                     (when (/= (fdt-child-any node (+ blob at 4) len) 0)
                       (dtb-refuse fdt-dtb-parse at "the node name \"" (fdt-say-bytes (+ blob at 4) len)
                                   "\" is twice in its parent"))
                     (setf (aref *dtb-had-child* depth) 1)
                     (setq node (fdt-node-add node (+ blob at 4) len))
                     (when (= node 0) (return-from fdt-dtb-parse nil))))
               (when (>= depth +fdt-max-depth+)
                 (dtb-refuse fdt-dtb-parse at "nodes nested deeper than " (host-write-udec +fdt-max-depth+)))
               (setq depth (+ depth 1))
               (setf (aref *dtb-had-child* depth) 0)
               (setq at (+ at 4 (* 4 (ceiling (+ len 1) 4))))))
            ((= tok +fdt-end-node+)
             (when (= depth 0) (dtb-refuse fdt-dtb-parse at "FDT_END_NODE outside every node"))
             (setq depth (- depth 1) node (aref *node-parent* node) at (+ at 4))
             (when (= depth 0) (setq done 1 node 0)))
            ((= tok +fdt-prop+)
             (when (= depth 0) (dtb-refuse fdt-dtb-parse at "FDT_PROP outside every node"))
             (when (> (+ at 12) struct-end) (dtb-refuse fdt-dtb-parse at "FDT_PROP's length and name past the block"))
             (when (= (aref *dtb-had-child* depth) 1)
               (dtb-refuse fdt-dtb-parse at "a property after a child node"))
             (let ((len (mem-read 32 (+ blob at 4))) (nameoff (mem-read 32 (+ blob at 8))))
               (declare (type u32 len nameoff))
               (when (> (+ at 12 len) struct-end)
                 (dtb-refuse fdt-dtb-parse at "a property's value (" (host-write-udec len)
                             " bytes) runs past the structure block"))
               (when (>= nameoff size-strings)
                 (dtb-refuse fdt-dtb-parse at "nameoff 0x" (host-write-hex nameoff 1)
                             " is outside the strings block (0x" (host-write-hex size-strings 1) " bytes)"))
               (let ((nlen (dtb-name-end (+ strings nameoff) (+ strings size-strings))))
                 (declare (type (signed-byte 64) nlen))
                 (when (< nlen 0)
                   (dtb-refuse fdt-dtb-parse at "the name at nameoff 0x" (host-write-hex nameoff 1)
                               " has no NUL in the strings block"))
                 (when (= nlen 0) (dtb-refuse fdt-dtb-parse at "a property with an empty name"))
                 (let ((name (fdt-name-intern (+ strings nameoff) nlen)))
                   (declare (type u32 name))
                   (when (fdt-failed) (return-from fdt-dtb-parse nil))
                   (when (/= (fdt-prop-find-any node name) 0)
                     (dtb-refuse fdt-dtb-parse at "the property \"" (fdt-say-bytes (+ strings nameoff) nlen)
                                 "\" is twice in its node"))
                   (let ((val (if (= len 0) *fdt-heap-top* (fdt-copy (+ blob at 12) len))))
                     (declare (type u32 val))
                     (when (fdt-failed) (return-from fdt-dtb-parse nil))
                     (when (= (fdt-prop-set node name val len) 0) (return-from fdt-dtb-parse nil)))))
               (setq at (+ at 12 (* 4 (ceiling len 4))))))
            ((= tok +fdt-end+)
             (when (or (/= depth 0) (= done 0))
               (dtb-refuse fdt-dtb-parse at "FDT_END inside a node, or before the root"))
             (when (and (>= version 17) (/= (+ at 4) struct-end))
               (dtb-refuse fdt-dtb-parse at "FDT_END is not the structure block's last token (size_dt_struct 0x"
                           (host-write-hex size-struct 1) ")"))
             (return))
            (t (dtb-refuse fdt-dtb-parse at "unknown token 0x" (host-write-hex tok 8)))))))
    t))

;;; ---- writing --------------------------------------------------------------------------------

(declaim (type u32 *dtb-strtab* *dtb-strlen*))
(defparameter *dtb-strtab* 0)      ; the strings block while it is made (heap)
(defparameter *dtb-strlen* 0)

(defun dtb-string-offset (name)
  "the strings block's offset for the name id NAME, put there the first time (a string already ending with it is
   taken: dtc's sharing)"
  (declare (type u32 name))
  (let ((have (aref *name-str* name)))
    (declare (type u32 have))
    (when (/= have 0) (return-from dtb-string-offset (- have 1)))
    (let ((ea (aref *name-ea* name)) (len (aref *name-len* name)) (found #xFFFFFFFF))
      (declare (type u32 ea len found))
      (when (< len *dtb-strlen*)
        (dotimes (p (- *dtb-strlen* len))
          (when (and (= (mem-read 8 (+ *dtb-strtab* p len)) 0) (fdt-bytes-eq (+ *dtb-strtab* p) ea len))
            (setq found p)
            (return))))
      (when (= found #xFFFFFFFF)
        (setq found *dtb-strlen*)
        (when (= (fdt-alloc (+ len 1)) 0) (return-from dtb-string-offset 0))
        (guest-move (+ *dtb-strtab* found) ea len)
        (mem-write 8 (+ *dtb-strtab* found len) 0)
        (setq *dtb-strlen* (+ *dtb-strlen* len 1)))
      (setf (aref *name-str* name) (+ found 1))
      found)))

(defun dtb-live-next (n)
  "the live node after N in preorder over the whole tree -> 0 past the end"
  (declare (type u32 n))
  ;; a deleted node's subtree is passed over whole
  (let ((m (if (/= (logand (aref *node-flags* n) +nf-deleted+) 0) 0 (aref *node-child* n))))
    (declare (type u32 m))
    (loop while (and (/= m 0) (/= (logand (aref *node-flags* m) +nf-deleted+) 0)) do (setq m (aref *node-next* m)))
    (when (/= m 0) (return-from dtb-live-next m))
    (setq m n)
    (loop
      (when (= m +fdt-root+) (return-from dtb-live-next 0))
      (let ((s (aref *node-next* m)))
        (declare (type u32 s))
        (loop while (and (/= s 0) (/= (logand (aref *node-flags* s) +nf-deleted+) 0)) do (setq s (aref *node-next* s)))
        (when (/= s 0) (return-from dtb-live-next s)))
      (setq m (aref *node-parent* m)))))

(defun dtb-closes (n next)
  "how many nodes end between N and NEXT (the next in preorder, 0 at the end)"
  (declare (type u32 n next))
  (if (= next 0)
      (+ (fdt-node-depth n) 1)
      (- (+ (fdt-node-depth n) 1) (fdt-node-depth next))))

(defun fdt-dtb-build ()
  "the tree as a blob at *FDT-OUT* (from its start), *FDT-OUT-LEN* bytes -> T, NIL when an arena is full"
  (out-reset)
  (let ((mark *fdt-heap-top*))
    (declare (type u32 mark))
    (dotimes (i *name-n*) (setf (aref *name-str* i) 0))
    (setq *dtb-strtab* *fdt-heap-top* *dtb-strlen* 0)
    ;; the header, filled in at the end
    (out-zeros +fdt-header-size+)
    (dotimes (i *fdt-rsv-n*)
      (out-u64 (aref *fdt-rsv-addr* i))
      (out-u64 (aref *fdt-rsv-size* i)))
    (out-zeros (* 16 (+ *fdt-rsv-extra* 1)))
    (let ((off-struct *fdt-out-len*) (n +fdt-root+))
      (declare (type u32 off-struct n))
      (loop while (/= n 0) do
        (out-u32 +fdt-begin-node+)
        (out-bytes (aref *node-name-ea* n) (aref *node-name-len* n))
        (out-zeros (- (* 4 (ceiling (+ (aref *node-name-len* n) 1) 4)) (aref *node-name-len* n)))
        (let ((p (aref *node-prop* n)))
          (declare (type u32 p))
          (loop while (/= p 0) do
            (when (= (logand (aref *prop-flags* p) +pf-deleted+) 0)
              (let ((len (aref *prop-len* p)))
                (declare (type u32 len))
                (out-u32 +fdt-prop+)
                (out-u32 len)
                (out-u32 (dtb-string-offset (aref *prop-name* p)))
                (out-bytes (aref *prop-val* p) len)
                (out-zeros (- (* 4 (ceiling len 4)) len))))
            (setq p (aref *prop-next* p))))
        (let ((next (dtb-live-next n)))
          (declare (type u32 next))
          (dotimes (i (dtb-closes n next)) (out-u32 +fdt-end-node+))
          (setq n next)))
      (out-u32 +fdt-end+)
      (let* ((off-strings *fdt-out-len*) (size-struct (- off-strings off-struct)) (size 0))
        (declare (type u32 off-strings size-struct size))
        (out-bytes *dtb-strtab* *dtb-strlen*)
        (setq size *fdt-out-len*)
        (let ((pad *fdt-pad*))
          (declare (type u32 pad))
          (when (> *fdt-min-size* (+ size pad)) (setq pad (- *fdt-min-size* size)))
          (when (> *fdt-align* 0)
            (setq pad (- (* *fdt-align* (ceiling (+ size pad) *fdt-align*)) size)))
          (out-zeros pad))
        (setq *fdt-heap-top* mark)
        (when (fdt-failed) (return-from fdt-dtb-build nil))
        (let ((h *fdt-out*))
          (declare (type u32 h))
          (mem-write 32 h +fdt-magic+)
          (mem-write 32 (+ h 4) *fdt-out-len*)
          (mem-write 32 (+ h 8) off-struct)
          (mem-write 32 (+ h 12) off-strings)
          (mem-write 32 (+ h 16) +fdt-header-size+)
          (mem-write 32 (+ h 20) *fdt-version*)
          (mem-write 32 (+ h 24) 16)
          (mem-write 32 (+ h 28) *fdt-boot-cpu*)
          (mem-write 32 (+ h 32) *dtb-strlen*)
          (mem-write 32 (+ h 36) (if (>= *fdt-version* 17) size-struct 0)))
        t))))
