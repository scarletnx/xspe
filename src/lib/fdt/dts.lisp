;;;; dts.lisp - the devicetree source language read into the tree.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The language is [DTSPEC] chapter 6 and dtc's own description of it ([DTC171-FORMAT], [DTC171-MANUAL] I.4);
;;;; where they leave a case open, the parser does what dtc 1.7.1 did when it was run on that case ([DTC171]):
;;;;   * /dts-v1/; first (a version 0 source is refused), then /plugin/;, /memreserve/ ADDR SIZE; and the tree:
;;;;     "/ { ... };", "&label { ... };" or "&{/path} { ... };" (a node defined again: its body merges in),
;;;;     /delete-node/ &label; and /omit-if-no-ref/ &label;.
;;;;   * In a node's body, properties and /delete-property/ NAME; come before child nodes and /delete-node/ NAME;
;;;;     ("Properties must precede subnodes"). A child or a property defined twice merges: a property takes the
;;;;     new value at its first place, a child gets the new body merged into the old one.
;;;;   * Labels "name:" before a node, a property, a /memreserve/ and anywhere among a value's parts, cells or bytes.
;;;;     A label is [A-Za-z_][A-Za-z0-9_]*. Only node labels name anything ([DTSPEC] 6.2).
;;;;   * Values: "strings" (C escapes, \x and octal), <cells> (32 bits, or /bits/ 8, 16, 32 or 64 before them),
;;;;     [bytes] (two hex digits each, spaces between optional), &label or &{/path} outside cells (the node's path,
;;;;     as a string), and inside 32-bit cells (the node's phandle, given one when it has none). Parts are joined by
;;;;     commas.
;;;;   * A cell is an integer literal (decimal, 0x hex, 0 octal, any of the suffixes U L UL LL ULL), a character
;;;;     literal ('a', '\n') or an expression in parentheses with C's operators and precedence ([DTSPEC] 6.3's
;;;;     list: + - * / % & | ^ ~ << >> && || ! < > <= >= == != ?:), computed in 64 bits without a sign. Division by
;;;;     zero is an error. A value wider than its cell is cut to the cell, with a warning unless the bits cut are
;;;;     all ones (a negative number). A shift of 64 or more gives 0 (C leaves it undefined; dtc 1.7.1 gives 0
;;;;     too, [DTC171]).
;;;;   * /include/ "file" anywhere a token may be, the file looked up beside the file that names it, then in the
;;;;     current folder, then in the folders FDT-DTS-INCLUDE-DIR gave (dtc's -i). #include is the C
;;;;     preprocessor's: run "cpp -nostdinc -undef -x assembler-with-cpp" first; its line markers
;;;;     (# LINE "file") are taken, so messages name the original files.
;;;;   * Comments /* */ and //.
;;;; After the whole source: /omit-if-no-ref/ nodes that nothing refers to are deleted, path references become the
;;;; node's path, phandle references the node's phandle (numbered in the tree's order of the references, from
;;;; the least free value); with *FDT-SYMBOLS* a __symbols__ node lists each node label's path (each labelled node
;;;; given a phandle, in an overlay too); in a /plugin/ source (or with *FDT-FIXUPS*) a reference to a label the source does not
;;;; define is kept as 0xffffffff and listed in __fixups__ ("path:property:offset"), the local ones in
;;;; __local_fixups__, and each top-level "&label { }" is an overlay fragment: fragment@N { target = <&label>;
;;;; __overlay__ { ... }; } (target-path = "/path" for &{/path}).

(in-package :lib.fdt)

;;; ---- the sources: the file read and the files it includes -----------------------------------

(defconstant +dts-srcs+ 32)
(declaim (type (simple-array u32 (32)) *src-base* *src-len* *src-pos* *src-line* *src-lstart* *src-name*
               *src-nlen*)
         (type u32 *src-top*))
(defparameter *src-base* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *src-len* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *src-pos* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *src-line* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *src-lstart* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *src-name* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *src-nlen* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *src-top* 0)

;; the include folders (-i), at most 8
(declaim (type (simple-array u32 (8)) *inc-ea* *inc-len*) (type u32 *inc-n*))
(defparameter *inc-ea* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *inc-len* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *inc-n* 0)

;; references: each one's place in its value, kind (0 phandle, 1 path), target (a label, or a path when
;; *REF-PATH* is 1: bytes of the source), where the source has it, and the phandle given its target before the
;; /omit-if-no-ref/ nodes went (*REF-PH*)
(defconstant +dts-refs+ 65536)
(declaim (type (simple-array u32 (65536)) *ref-off* *ref-ea* *ref-len* *ref-src* *ref-line* *ref-col* *ref-ph*)
         (type (simple-array u8 (65536)) *ref-kind* *ref-path*)
         (type u32 *ref-n*))
(defparameter *ref-off* (make-array 65536 :element-type 'u32 :initial-element 0))
(defparameter *ref-ea* (make-array 65536 :element-type 'u32 :initial-element 0))
(defparameter *ref-len* (make-array 65536 :element-type 'u32 :initial-element 0))
(defparameter *ref-src* (make-array 65536 :element-type 'u32 :initial-element 0))
(defparameter *ref-line* (make-array 65536 :element-type 'u32 :initial-element 0))
(defparameter *ref-col* (make-array 65536 :element-type 'u32 :initial-element 0))
(defparameter *ref-ph* (make-array 65536 :element-type 'u32 :initial-element 0))
(defparameter *ref-kind* (make-array 65536 :element-type 'u8 :initial-element 0))
(defparameter *ref-path* (make-array 65536 :element-type 'u8 :initial-element 0))
(defparameter *ref-n* 0)

;; the body (one { ... } of the source, counted from 1 in *DTS-BODY-N*) that last defined each node and
;; property. dtc 1.7.1 ([DTC171]) refuses a name twice in the body of a node the source makes there (the first
;; "/ {", a new child, a /plugin/'s fragment), and merges the second into the first in the body of one it
;; defines again (a later "/ {", "&label {", a child there before)
(declaim (type (simple-array u32 (32768)) *node-body*) (type (simple-array u32 (262144)) *prop-body*)
         (type u32 *dts-body-n*))
(defparameter *node-body* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *prop-body* (make-array 262144 :element-type 'u32 :initial-element 0))
(defparameter *dts-body-n* 0)

;; the labels of the statement being read
(declaim (type (simple-array u32 (64)) *lab-ea* *lab-len*) (type u32 *lab-n*))
(defparameter *lab-ea* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *lab-len* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *lab-n* 0)

(declaim (type u8 *fdt-plugin* *fdt-symbols* *fdt-fixups* *dts-seen-tree*)
         (type u32 *fdt-fragments* *tok-ea* *tok-len* *dts-warnings*))
(defparameter *fdt-plugin* 0)       ; the source said /plugin/
(defparameter *fdt-symbols* 0)      ; make __symbols__ (dtc's -@)
(defparameter *fdt-fixups* 0)       ; make __fixups__ and __local_fixups__ (dtc's -L; on for a plugin)
(defparameter *dts-seen-tree* 0)
(defparameter *dts-root-bodies* 0)
(declaim (type u32 *dts-root-bodies*))
(defparameter *fdt-fragments* 0)
(defparameter *tok-ea* 0)
(defparameter *tok-len* 0)
(defparameter *dts-warnings* 0)
(declaim (type u8 *fdt-quiet*))
(defparameter *fdt-quiet* 0)        ; no warnings said (dtc's -q)

(defun dts-reset ()
  (setq *src-top* 0 *ref-n* 0 *lab-n* 0 *fdt-plugin* 0 *dts-seen-tree* 0 *dts-root-bodies* 0 *fdt-fragments* 0 *dts-warnings* 0)
  nil)

(defun fdt-dts-include-dir (ea len)
  "a folder (the LEN bytes at EA, kept) where /include/ looks after the including file's own"
  (declare (type u32 ea len))
  (when (< *inc-n* 8)
    (setf (aref *inc-ea* *inc-n*) ea (aref *inc-len* *inc-n*) len)
    (setq *inc-n* (+ *inc-n* 1)))
  nil)

(defun src-push (base len name nlen)
  "the LEN bytes at BASE read next (the text of the file named by the NLEN bytes at NAME) -> NIL when nested too
   deep"
  (declare (type u32 base len name nlen))
  (when (>= *src-top* +dts-srcs+)
    (format t "fdt: /include/ nested deeper than ~D~%" +dts-srcs+)
    (fdt-fail fdt-e-syntax)
    (return-from src-push nil))
  (let ((s *src-top*))
    (declare (type u32 s))
    (setf (aref *src-base* s) base (aref *src-len* s) len (aref *src-pos* s) 0 (aref *src-line* s) 1
          (aref *src-lstart* s) 0 (aref *src-name* s) name (aref *src-nlen* s) nlen)
    (setq *src-top* (+ s 1))
    t))

(defun dts-load (path len)
  "the host file named by the LEN bytes at PATH, read whole into the staging area -> its address (its size in
   *TOK-LEN*), 0 when it cannot be read"
  (declare (type u32 path len))
  (let ((h (host-file-open path len)))
    (declare (type (signed-byte 32) h))
    (when (< h 0) (return-from dts-load 0))
    (let ((size (host-file-size (wrap 32 h))))
      (declare (type (signed-byte 64) size))
      (when (or (< size 0) (> size #x8000000))
        (host-file-close (wrap 32 h))
        (return-from dts-load 0))
      (let ((ea (stage-alloc (+ size 1))))
        (declare (type u32 ea))
        (when (or (= ea 0) (< (host-file-read (wrap 32 h) 0 ea size) size))
          (host-file-close (wrap 32 h))
          (return-from dts-load 0))
        (host-file-close (wrap 32 h))
        (setq *tok-len* size)
        ea))))

(defun fdt-dts-push-text (ea len name nlen)
  "the source text of LEN bytes at EA (kept), named by the NLEN bytes at NAME in messages, to be read -> NIL when
   sources are nested too deep"
  (declare (type u32 ea len name nlen))
  (src-push ea len name nlen))

(defun fdt-dts-push-file (path len)
  "the source file named by the LEN bytes at PATH (kept: messages name it) to be read -> T, NIL when it cannot be
   read (said)"
  (declare (type u32 path len))
  (let ((ea (dts-load path len)))
    (declare (type u32 ea))
    (when (= ea 0)
      (host-write-string "fdt: cannot read the source file ") (fdt-say-bytes path len) (host-newline)
      (fdt-fail fdt-e-io)
      (return-from fdt-dts-push-file nil))
    (src-push ea *tok-len* path len)))

;;; ---- characters ------------------------------------------------------------------------------

(defun lx-c ()
  "the byte at the current place, 256 at the end of the current file"
  (let ((s (- *src-top* 1)))
    (declare (type u32 s))
    (if (>= (aref *src-pos* s) (aref *src-len* s))
        256
        (mem-read 8 (+ (aref *src-base* s) (aref *src-pos* s))))))

(defun lx-c-at (k)
  "the byte K after the current place, 256 past the end of the current file"
  (declare (type u32 k))
  (let ((s (- *src-top* 1)))
    (declare (type u32 s))
    (if (>= (+ (aref *src-pos* s) k) (aref *src-len* s))
        256
        (mem-read 8 (+ (aref *src-base* s) (aref *src-pos* s) k)))))

(defun lx-ea ()
  "the address of the current place"
  (let ((s (- *src-top* 1)))
    (declare (type u32 s))
    (+ (aref *src-base* s) (aref *src-pos* s))))

(defun lx-adv (n)
  "N bytes passed, the lines counted"
  (declare (type u32 n))
  (let ((s (- *src-top* 1)))
    (declare (type u32 s))
    (dotimes (i n)
      (when (< (aref *src-pos* s) (aref *src-len* s))
        (when (= (mem-read 8 (+ (aref *src-base* s) (aref *src-pos* s))) 10)
          (setf (aref *src-line* s) (+ (aref *src-line* s) 1) (aref *src-lstart* s) (+ (aref *src-pos* s) 1)))
        (setf (aref *src-pos* s) (+ (aref *src-pos* s) 1)))))
  nil)

;; (lx-at "text"): T when the bytes at the current place are TEXT
(defmacro lx-at (s)
  `(and ,@(loop for c across s for k from 0 collect `(= (lx-c-at ,k) ,(char-code c)))))

(defun ch-digit-p (c) (declare (type (unsigned-byte 16) c)) (and (>= c 48) (<= c 57)))
(defun ch-alpha-p (c)
  (declare (type (unsigned-byte 16) c))
  (or (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122))))
(defun ch-label-p (c) (declare (type (unsigned-byte 16) c)) (or (ch-alpha-p c) (ch-digit-p c) (= c 95)))
(defun ch-hex (c)
  "the value of the hex digit C, 16 when it is none"
  (declare (type (unsigned-byte 16) c))
  (cond ((ch-digit-p c) (- c 48))
        ((and (>= c 97) (<= c 102)) (- c 87))
        ((and (>= c 65) (<= c 70)) (- c 55))
        (t 16)))
(defun ch-name-p (c)
  "a byte of a node or property name ([DTSPEC] 2.2.1 and 2.2.4's sets, together with @, as dtc reads them)"
  (declare (type (unsigned-byte 16) c))
  (or (ch-label-p c) (= c 44) (= c 46) (= c 43) (= c 45) (= c 42) (= c 35) (= c 63) (= c 64)))

;;; ---- messages ---------------------------------------------------------------------------------

(defun dts-where ()
  "file:line:col: of the current place"
  (let ((s (- *src-top* 1)))
    (declare (type u32 s))
    (fdt-say-bytes (aref *src-name* s) (aref *src-nlen* s))
    (format t ":~D:~D: " (aref *src-line* s) (+ 1 (- (aref *src-pos* s) (aref *src-lstart* s)))))
  nil)

;; (dts-error fn value item...): an error at the current place: said (the items: string literals or forms), the
;; error set, FN returns VALUE
(defmacro dts-error (fn value &rest say)
  `(progn
     (when (= *fdt-err* 0)
       (dts-where) (host-write-string "error: ")
       ,@(mapcar (lambda (i) (if (stringp i) `(host-write-string ,i) i)) say)
       (host-newline))
     (fdt-fail fdt-e-syntax)
     (return-from ,fn ,value)))

;; (dts-check fn value): FN returns VALUE when an error is set
(defmacro dts-check (fn value)
  `(when (/= *fdt-err* 0) (return-from ,fn ,value)))

(defun dts-say-token ()
  (host-write-string "\"")
  (fdt-say-bytes *tok-ea* *tok-len*)
  (host-write-string "\""))

;;; ---- spaces, comments, includes, line markers ---------------------------------------------------

(defun lx-line-marker ()
  "a line marker of the C preprocessor at the current place (# LINE \"file\" ...): taken -> T; NIL when it is not one"
  (let ((k 1))
    (declare (type u32 k))
    (when (and (= (lx-c-at 1) 108) (= (lx-c-at 2) 105) (= (lx-c-at 3) 110) (= (lx-c-at 4) 101)) (setq k 5))
    (unless (or (= (lx-c-at k) 32) (= (lx-c-at k) 9)) (return-from lx-line-marker nil))
    (loop while (or (= (lx-c-at k) 32) (= (lx-c-at k) 9)) do (setq k (+ k 1)))
    (unless (ch-digit-p (lx-c-at k)) (return-from lx-line-marker nil))
    (let ((line 0) (s (- *src-top* 1)))
      (declare (type u32 line s))
      (loop while (ch-digit-p (lx-c-at k)) do
        (setq line (min #xFFFFFF (+ (* line 10) (- (lx-c-at k) 48))) k (+ k 1)))
      (loop while (or (= (lx-c-at k) 32) (= (lx-c-at k) 9)) do (setq k (+ k 1)))
      (when (= (lx-c-at k) 34)
        (let ((start (+ (lx-ea) k 1)) (n 0))
          (declare (type u32 start n))
          (setq k (+ k 1))
          (loop while (and (/= (lx-c-at k) 34) (/= (lx-c-at k) 10) (/= (lx-c-at k) 256)) do
            (setq k (+ k 1) n (+ n 1)))
          (setf (aref *src-name* s) start (aref *src-nlen* s) n)))
      (loop while (and (/= (lx-c) 10) (/= (lx-c) 256)) do (lx-adv 1))
      (lx-adv 1)
      ;; the line after the marker is LINE
      (setf (aref *src-line* s) line)
      t)))

(defun dts-include ()
  "/include/ \"file\" at the current place: the file read next -> NIL after an error"
  (lx-adv 9)
  (loop while (or (= (lx-c) 32) (= (lx-c) 9)) do (lx-adv 1))
  (unless (= (lx-c) 34) (dts-error dts-include nil "/include/ needs a file name in quotes"))
  (lx-adv 1)
  (let ((start (lx-ea)) (n 0))
    (declare (type u32 start n))
    (loop while (and (/= (lx-c) 34) (/= (lx-c) 10) (/= (lx-c) 256)) do (lx-adv 1) (setq n (+ n 1)))
    (unless (= (lx-c) 34) (dts-error dts-include nil "/include/'s file name has no closing quote"))
    (lx-adv 1)
    ;; beside the including file, then as given, then in each include folder
    (let* ((s (- *src-top* 1)) (dir (aref *src-name* s)) (dlen (path-name-start dir (aref *src-nlen* s)))
           (buf (stage-alloc (+ 1024 n))) (ea 0) (plen 0))
      (declare (type u32 s dir dlen buf ea plen))
      (setq dlen (- dlen dir))
      (when (= buf 0) (dts-error dts-include nil "no staging room for an include's path"))
      (dotimes (try (+ 2 *inc-n*))
        (let ((pre (cond ((= try 0) dir) ((= try 1) 0) (t (aref *inc-ea* (- try 2)))))
              (plen0 (cond ((= try 0) dlen) ((= try 1) 0) (t (aref *inc-len* (- try 2))))))
          (declare (type u32 pre plen0))
          (when (and (= (mem-read 8 start) 47) (/= try 1)) (setq plen0 0))
          (when (<= plen0 1000)
            (guest-move buf pre plen0)
            (setq plen plen0)
            (when (and (> plen 0) (/= (mem-read 8 (+ buf plen -1)) 47) (>= try 2))
              (mem-write 8 (+ buf plen) 47)
              (setq plen (+ plen 1)))
            (guest-move (+ buf plen) start n)
            (setq plen (+ plen n))
            (setq ea (dts-load buf plen))
            (when (/= ea 0) (return)))))
      (when (= ea 0)
        (setq *tok-ea* start *tok-len* n)
        (dts-error dts-include nil "cannot read the included file " (dts-say-token)))
      (src-push ea *tok-len* buf plen))))

(defun lx-skip ()
  "past spaces, comments, line markers and /include/s (each file read in its turn) -> NIL after an error"
  (loop
    (let ((c (lx-c)))
      (declare (type (unsigned-byte 16) c))
      (cond
        ((and (= c 256) (> *src-top* 1)) (setq *src-top* (- *src-top* 1)))
        ((or (= c 32) (= c 9) (= c 10) (= c 13) (= c 12) (= c 11)) (lx-adv 1))
        ((and (= c 47) (= (lx-c-at 1) 42))
         (lx-adv 2)
         (loop
           (when (= (lx-c) 256) (dts-error lx-skip nil "a /* comment is not closed"))
           (when (and (= (lx-c) 42) (= (lx-c-at 1) 47)) (lx-adv 2) (return))
           (lx-adv 1)))
        ((and (= c 47) (= (lx-c-at 1) 47))
         (loop while (and (/= (lx-c) 10) (/= (lx-c) 256)) do (lx-adv 1)))
        ((and (= c 35) (= (aref *src-pos* (- *src-top* 1)) (aref *src-lstart* (- *src-top* 1))) (lx-line-marker)))
        ((and (= c 35) (lx-at "#include"))
         (dts-error lx-skip nil "#include is the C preprocessor's: run cpp -nostdinc -undef -x assembler-with-cpp "
                    "on the source first (/include/ \"file\" is the source's own)"))
        ((and (= c 47) (lx-at "/include/"))
         (unless (dts-include) (return-from lx-skip nil)))
        (t (return-from lx-skip t))))))

(defun lx-word ()
  "the name at the current place (bytes of names and labels) taken: *TOK-EA*, *TOK-LEN* -> its length"
  (setq *tok-ea* (lx-ea) *tok-len* 0)
  (loop while (ch-name-p (lx-c)) do (lx-adv 1) (setq *tok-len* (+ *tok-len* 1)))
  *tok-len*)

(defun tok-label-p ()
  "T when the token is a label's name"
  (and (> *tok-len* 0) (not (ch-digit-p (mem-read 8 *tok-ea*)))
       (dotimes (i *tok-len* t)
         (unless (ch-label-p (mem-read 8 (+ *tok-ea* i))) (return nil)))))

(defun lx-expect (c)
  "past spaces to the byte C, taken -> NIL after an error (said)"
  (declare (type u8 c))
  (unless (lx-skip) (return-from lx-expect nil))
  (unless (= (lx-c) c)
    (dts-error lx-expect nil "expected '" (host-write-char c) "'"))
  (lx-adv 1)
  t)

(defun dts-labels ()
  "the labels (name:) at the current place, taken into *LAB-EA*; the name after them in *TOK-EA* (its length 0
   when none) -> NIL after an error"
  (setq *lab-n* 0)
  (loop
    (unless (lx-skip) (return-from dts-labels nil))
    (lx-word)
    (if (and (= (lx-c) 58) (tok-label-p))
        (progn
          (lx-adv 1)
          (when (< *lab-n* 64)
            (setf (aref *lab-ea* *lab-n*) *tok-ea* (aref *lab-len* *lab-n*) *tok-len*)
            (setq *lab-n* (+ *lab-n* 1))))
        (return-from dts-labels t))))

(defun dts-put-labels (n)
  "the statement's labels put on node N -> NIL after an error"
  (declare (type u32 n))
  ;; a label another node has too is taken: a source may delete that one later (dtc 1.7.1 refuses two live ones
  ;; only once the tree is read, DTS-LABELS-ONCE)
  (dotimes (i *lab-n* t)
    (unless (fdt-label-put (aref *lab-ea* i) (aref *lab-len* i) n) (return-from dts-put-labels nil))))

(defun dts-labels-once ()
  "-> T when no label is on two live nodes, else NIL after saying which"
  (dotimes (i *label-n* t)
    (let ((a (aref *label-node* i)))
      (declare (type u32 a))
      (when (and (/= a 0) (fdt-node-live-p a))
        (loop for j from (+ i 1) below *label-n* do
          (let ((b (aref *label-node* j)))
            (declare (type u32 b))
            (when (and (/= b 0) (/= b a) (= (aref *label-len* j) (aref *label-len* i))
                       (fdt-bytes-eq (aref *label-ea* j) (aref *label-ea* i) (aref *label-len* i))
                       (fdt-node-live-p b))
              (when (= *fdt-err* 0)
                (host-write-string "fdt: the label ") (fdt-say-bytes (aref *label-ea* i) (aref *label-len* i))
                (host-write-string " is on two nodes: ") (fdt-say-path a) (host-write-string " and ")
                (fdt-say-path b) (host-newline))
              (fdt-fail fdt-e-syntax)
              (return-from dts-labels-once nil))))))))

(defun dts-value-labels (in-bytes)
  "labels among a value's parts, passed -> NIL after an error. IN-BYTES 1: in [ ], where a name with no : after
   it is hex digits (dc 2f), left to be read as bytes"
  (declare (type u8 in-bytes))
  (loop
    (unless (lx-skip) (return-from dts-value-labels nil))
    (unless (or (ch-alpha-p (lx-c)) (= (lx-c) 95)) (return-from dts-value-labels t))
    (lx-word)
    (unless (and (= (lx-c) 58) (tok-label-p))
      (when (= in-bytes 1)
        ;; a name does not span lines: its bytes given back leave the line count as it was
        (let ((s (- *src-top* 1)))
          (declare (type u32 s))
          (setf (aref *src-pos* s) (- (aref *src-pos* s) *tok-len*)))
        (return-from dts-value-labels t))
      (dts-error dts-value-labels nil "expected a value, found " (dts-say-token)))
    (lx-adv 1)))

;;; ---- numbers and expressions ------------------------------------------------------------------

(defun dts-literal ()
  "an integer literal at the current place -> its value (0 after an error)"
  (let ((base 10) (v 0) (any 0))
    (declare (type u8 base any) (type u64 v))
    (cond ((and (= (lx-c) 48) (or (= (lx-c-at 1) 120) (= (lx-c-at 1) 88))) (setq base 16) (lx-adv 2))
          ((= (lx-c) 48) (setq base 8)))
    (loop
      (let* ((c (lx-c)) (d (ch-hex c)))
        (declare (type (unsigned-byte 16) c) (type u8 d))
        (when (if (= base 16) (> d 15) (not (ch-digit-p c))) (return))
        (when (>= d base) (dts-error dts-literal 0 "the digit " (host-write-char c) " in an octal number"))
        (when (> (+ (* v base) d) #xFFFFFFFFFFFFFFFF)
          (dts-error dts-literal 0 "an integer literal larger than 64 bits"))
        (setq v (+ (* v base) d) any 1)
        (lx-adv 1)))
    (when (and (= base 16) (= any 0)) (dts-error dts-literal 0 "0x with no hex digit"))
    ;; the suffixes U, L, UL, LL, ULL, in either case
    (dotimes (i 3) (when (or (= (lx-c) 85) (= (lx-c) 117) (= (lx-c) 76) (= (lx-c) 108)) (lx-adv 1)))
    (when (ch-label-p (lx-c))
      (dts-error dts-literal 0 "a number followed by " (host-write-char (lx-c))))
    v))

(defun dts-escape ()
  "the character after a backslash (the backslash passed) -> its byte (256 after an error)"
  (let ((c (lx-c)))
    (declare (type (unsigned-byte 16) c))
    (when (= c 256) (dts-error dts-escape 256 "a backslash at the end of the file"))
    (lx-adv 1)
    (case c
      (110 10) (116 9) (114 13) (97 7) (98 8) (102 12) (118 11)
      (120 (let ((v 0) (k 0))
             (declare (type u32 v k))
             (loop while (and (< k 2) (< (ch-hex (lx-c)) 16)) do
               (setq v (+ (* v 16) (ch-hex (lx-c))) k (+ k 1))
               (lx-adv 1))
             (when (= k 0) (dts-error dts-escape 256 "\\x with no hex digit"))
             v))
      (t (if (and (>= c 48) (<= c 55))
             (let ((v (- c 48)) (k 1))
               (declare (type u32 v k))
               (loop while (and (< k 3) (>= (lx-c) 48) (<= (lx-c) 55)) do
                 (setq v (+ (* v 8) (- (lx-c) 48)) k (+ k 1))
                 (lx-adv 1))
               (logand v 255))
             c)))))

(defun dts-char ()
  "a character literal 'c' at the current place -> its value (0 after an error)"
  (lx-adv 1)
  (let ((v (lx-c)))
    (declare (type (unsigned-byte 16) v))
    (cond ((or (= v 39) (= v 10) (= v 256)) (dts-error dts-char 0 "an empty character literal"))
          ((= v 92) (lx-adv 1) (setq v (dts-escape)) (dts-check dts-char 0))
          (t (lx-adv 1)))
    (unless (= (lx-c) 39) (dts-error dts-char 0 "a character literal of more than one character"))
    (lx-adv 1)
    v))

(defun dts-prim ()
  "a literal, a character or an expression in parentheses -> its value (0 after an error)"
  (unless (lx-skip) (return-from dts-prim 0))
  (let ((c (lx-c)))
    (declare (type (unsigned-byte 16) c))
    (cond ((ch-digit-p c) (dts-literal))
          ((= c 39) (dts-char))
          ((= c 40)
           (lx-adv 1)
           (let ((v (dts-expr)))
             (declare (type u64 v))
             (dts-check dts-prim 0)
             (unless (lx-expect 41) (return-from dts-prim 0))
             v))
          (t (dts-error dts-prim 0 "expected a number, a character or (")))))

(defun dts-unary ()
  (unless (lx-skip) (return-from dts-unary 0))
  (let ((c (lx-c)))
    (declare (type (unsigned-byte 16) c))
    (cond ((= c 45) (lx-adv 1) (wrap 64 (- 0 (dts-unary))))
          ((= c 126) (lx-adv 1) (wrap 64 (lognot (dts-unary))))
          ((and (= c 33) (/= (lx-c-at 1) 61)) (lx-adv 1) (if (= (dts-unary) 0) 1 0))
          (t (dts-prim)))))

;; the binary operators: code, precedence (C's), length
(defun dts-binop ()
  "the binary operator at the current place -> its code (0 none); its precedence is DTS-PREC's"
  (let ((c (lx-c)) (d (lx-c-at 1)))
    (declare (type (unsigned-byte 16) c d))
    (case c
      (124 (if (= d 124) 1 3))                        ; || |
      (38 (if (= d 38) 2 5))                          ; && &
      (94 4)                                          ; ^
      (61 (if (= d 61) 6 0))                          ; ==
      (33 (if (= d 61) 7 0))                          ; !=
      (60 (cond ((= d 60) 12) ((= d 61) 10) (t 8)))   ; << <= <
      (62 (cond ((= d 62) 13) ((= d 61) 11) (t 9)))   ; >> >= >
      (43 14) (45 15) (42 16) (47 17) (37 18)         ; + - * / %
      (t 0))))

(defun dts-prec (op)
  (declare (type u8 op))
  (case op (1 1) (2 2) (3 3) (4 4) (5 5) ((6 7) 6) ((8 9 10 11) 7) ((12 13) 8) ((14 15) 9) (t 10)))

(defun dts-oplen (op)
  (declare (type u8 op))
  (case op ((1 2 6 7 10 11 12 13) 2) (t 1)))

(defun dts-apply (op a b)
  (declare (type u8 op) (type u64 a b))
  (case op
    (1 (if (or (/= a 0) (/= b 0)) 1 0))
    (2 (if (and (/= a 0) (/= b 0)) 1 0))
    (3 (logior a b)) (4 (logxor a b)) (5 (logand a b))
    (6 (if (= a b) 1 0)) (7 (if (/= a b) 1 0))
    (8 (if (< a b) 1 0)) (9 (if (> a b) 1 0)) (10 (if (<= a b) 1 0)) (11 (if (>= a b) 1 0))
    (12 (if (>= b 64) 0 (wrap 64 (ash a (logand b 63)))))
    (13 (if (>= b 64) 0 (ash a (- 0 (logand b 63)))))
    (14 (wrap 64 (+ a b))) (15 (wrap 64 (- a b))) (16 (wrap 64 (* a b)))
    (17 (if (= b 0) (dts-error dts-apply 0 "division by zero") (floor a b)))
    (t (if (= b 0) (dts-error dts-apply 0 "division by zero") (mod a b)))))

(defun dts-binary (minprec)
  "the operators of precedence MINPREC and more, left to right -> the value"
  (declare (type u8 minprec))
  (let ((lhs (dts-unary)))
    (declare (type u64 lhs))
    (loop
      (dts-check dts-binary 0)
      (unless (lx-skip) (return-from dts-binary 0))
      (let ((op (dts-binop)))
        (declare (type u8 op))
        (when (or (= op 0) (< (dts-prec op) minprec)) (return-from dts-binary lhs))
        (lx-adv (dts-oplen op))
        (let ((rhs (dts-binary (+ (dts-prec op) 1))))
          (declare (type u64 rhs))
          (dts-check dts-binary 0)
          (setq lhs (dts-apply op lhs rhs)))))))

(defun dts-expr ()
  "an expression, ?: the loosest -> its value (0 after an error)"
  (let ((c (dts-binary 1)))
    (declare (type u64 c))
    (dts-check dts-expr 0)
    (unless (lx-skip) (return-from dts-expr 0))
    (if (= (lx-c) 63)
        (progn
          (lx-adv 1)
          (let ((a (dts-expr)))
            (declare (type u64 a))
            (dts-check dts-expr 0)
            (unless (lx-expect 58) (return-from dts-expr 0))
            (let ((b (dts-expr)))
              (declare (type u64 b))
              (dts-check dts-expr 0)
              (if (/= c 0) a b))))
        c)))

;;; ---- values ------------------------------------------------------------------------------------

(defun dts-ref (kind)
  "a reference after & at the current place (&label or &{/path}), recorded at the value's current offset as KIND
   (0 phandle, 1 path) -> NIL after an error"
  (declare (type u8 kind))
  (lx-adv 1)
  (let ((path 0))
    (declare (type u8 path))
    (if (= (lx-c) 123)
        (progn
          (lx-adv 1)
          (setq *tok-ea* (lx-ea) *tok-len* 0 path 1)
          (loop while (and (/= (lx-c) 125) (/= (lx-c) 256) (/= (lx-c) 10)) do
            (lx-adv 1) (setq *tok-len* (+ *tok-len* 1)))
          (unless (= (lx-c) 125) (dts-error dts-ref nil "&{ with no closing }"))
          (lx-adv 1))
        (progn
          (setq *tok-ea* (lx-ea) *tok-len* 0)
          (loop while (ch-label-p (lx-c)) do (lx-adv 1) (setq *tok-len* (+ *tok-len* 1)))
          (unless (tok-label-p) (dts-error dts-ref nil "& is not followed by a label or {path}"))))
    (when (>= *ref-n* +dts-refs+) (dts-error dts-ref nil "more than " (host-write-udec +dts-refs+) " references"))
    (let ((r *ref-n*) (s (- *src-top* 1)))
      (declare (type u32 r s))
      (setf (aref *ref-off* r) (fdt-val-close) (aref *ref-kind* r) kind (aref *ref-ph* r) 0 (aref *ref-path* r) path
            (aref *ref-ea* r) *tok-ea* (aref *ref-len* r) *tok-len* (aref *ref-src* r) s
            (aref *ref-line* r) (aref *src-line* s)
            (aref *ref-col* r) (+ 1 (- (aref *src-pos* s) (aref *src-lstart* s))))
      (setq *ref-n* (+ r 1)))
    t))

(defun dts-cells (bits)
  "<...> after the < at the current place, of BITS-bit cells -> NIL after an error"
  (declare (type u8 bits))
  (lx-adv 1)
  (loop
    (unless (dts-value-labels 0) (return-from dts-cells nil))
    (let ((c (lx-c)))
      (declare (type (unsigned-byte 16) c))
      (cond
        ((= c 62) (lx-adv 1) (return-from dts-cells t))
        ((= c 38)
         (unless (= bits 32) (dts-error dts-cells nil "a reference in cells of " (host-write-udec bits) " bits"))
         (unless (dts-ref 0) (return-from dts-cells nil))
         (fdt-val-u32 #xFFFFFFFF))
        ((= c 256) (dts-error dts-cells nil "the file ends inside < >"))
        (t
         (let ((v (dts-prim)) (mask (case bits (8 #xFF) (16 #xFFFF) (32 #xFFFFFFFF) (t #xFFFFFFFFFFFFFFFF))))
           (declare (type u64 v mask))
           (dts-check dts-cells nil)
           (when (and (> v mask) (> (wrap 64 (lognot v)) mask))
             (setq *dts-warnings* (+ *dts-warnings* 1))
             (when (= *fdt-quiet* 0)
               (dts-where) (format t "warning: the value 0x~16,'0X is cut to ~D bits, 0x~1,'0X~%" v bits
                                     (logand v mask))))
           (case bits
             (8 (fdt-val-u8 (logand v #xFF)))
             (16 (fdt-val-u16 (logand v #xFFFF)))
             (32 (fdt-val-u32 (logand v #xFFFFFFFF)))
             (t (fdt-val-u64 v)))))))
    (dts-check dts-cells nil)))

(defun dts-string ()
  "a \"string\" at the current place, its bytes and a NUL into the value -> NIL after an error"
  (lx-adv 1)
  (loop
    (let ((c (lx-c)))
      (declare (type (unsigned-byte 16) c))
      (cond ((= c 34) (lx-adv 1) (fdt-val-u8 0) (return-from dts-string t))
            ((or (= c 256) (= c 10)) (dts-error dts-string nil "a string is not closed on its line"))
            ((= c 92) (lx-adv 1)
             (let ((e (dts-escape)))
               (declare (type (unsigned-byte 16) e))
               (dts-check dts-string nil)
               (fdt-val-u8 (logand e 255))))
            (t (lx-adv 1) (fdt-val-u8 c))))
    (dts-check dts-string nil)))

(defun dts-bytes ()
  "[bytes] after the [ at the current place -> NIL after an error"
  (lx-adv 1)
  (loop
    (unless (dts-value-labels 1) (return-from dts-bytes nil))
    (let ((c (lx-c)))
      (declare (type (unsigned-byte 16) c))
      (when (= c 93) (lx-adv 1) (return-from dts-bytes t))
      (let ((hi (ch-hex c)) (lo (ch-hex (lx-c-at 1))))
        (declare (type u8 hi lo))
        (when (or (> hi 15) (> lo 15)) (dts-error dts-bytes nil "a byte of [ ] is two hex digits"))
        (lx-adv 2)
        (fdt-val-u8 (+ (* hi 16) lo))
        (dts-check dts-bytes nil)))))

(defun dts-value (node name)
  "the value after = at the current place, as property NAME (an id) of NODE -> NIL after an error"
  (declare (type u32 node name))
  (let ((ref0 *ref-n*))
    (declare (type u32 ref0))
    (fdt-val-open)
    (loop
      (unless (dts-value-labels 0) (return-from dts-value nil))
      (let ((c (lx-c)))
        (declare (type (unsigned-byte 16) c))
        (cond ((= c 34) (dts-string))
              ((= c 60) (dts-cells 32))
              ((= c 91) (dts-bytes))
              ((= c 38) (when (dts-ref 1) nil))
              ((lx-at "/bits/")
               (lx-adv 6)
               (let ((bits (dts-prim)))
                 (declare (type u64 bits))
                 (dts-check dts-value nil)
                 (unless (or (= bits 8) (= bits 16) (= bits 32) (= bits 64))
                   (dts-error dts-value nil "/bits/ is 8, 16, 32 or 64, not " (host-write-udec bits)))
                 (unless (lx-skip) (return-from dts-value nil))
                 (unless (= (lx-c) 60) (dts-error dts-value nil "expected < after /bits/"))
                 (dts-cells bits)))
              (t (dts-error dts-value nil "expected a value: \"string\", <cells>, [bytes] or &reference"))))
      (dts-check dts-value nil)
      (unless (dts-value-labels 0) (return-from dts-value nil))
      (cond ((= (lx-c) 44) (lx-adv 1))
            ((= (lx-c) 59) (lx-adv 1) (return))
            (t (dts-error dts-value nil "expected , or ; after a value"))))
    (let* ((len (fdt-val-close)) (p (fdt-prop-set node name *fdt-val* len)))
      (declare (type u32 len p))
      (when (= p 0) (return-from dts-value nil))
      (setf (aref *prop-ref0* p) ref0 (aref *prop-refn* p) (- *ref-n* ref0))
      t)))

;;; ---- nodes ---------------------------------------------------------------------------------

(defun dts-node-target ()
  "a reference &label or &{/path} at the current place (outside a value) -> the live node, 0 when it is not
   there (the reference's text in *TOK-EA*, *TOK-LEN*)"
  (let ((mark *ref-n*))
    (declare (type u32 mark))
    (unless (dts-ref 0) (return-from dts-node-target 0))
    (setq *ref-n* mark)
    (if (= (aref *ref-path* mark) 1)
        (dts-path-target *tok-ea* *tok-len*)
        (fdt-label-find *tok-ea* *tok-len*))))

(defun dts-child (node omit body)
  "a child NAME (in *TOK-EA*) of NODE, the { passed, its body read: a new one, or the one there taken again ->
   NIL after an error. BODY: the body of NODE it is in"
  (declare (type u32 node body) (type u8 omit))
  (let ((c (fdt-child-any node *tok-ea* *tok-len*)))
    (declare (type u32 c))
    (when (and (/= c 0) (/= body 0) (= (aref *node-body* c) body))
      (dts-error dts-child nil "the node " (dts-say-token) " is twice in one body"))
    (let ((fresh (if (= c 0) 1 0)))
      (declare (type u8 fresh))
      (if (= c 0)
          (setq c (fdt-node-add node *tok-ea* *tok-len*))
          (setf (aref *node-flags* c) (logand (aref *node-flags* c) (lognot +nf-deleted+))))
      (when (= c 0) (return-from dts-child nil))
      (setf (aref *node-body* c) body)
      (unless (dts-put-labels c) (return-from dts-child nil))
      (when (= omit 1) (setf (aref *node-flags* c) (logior (aref *node-flags* c) +nf-omit+)))
      (dts-body c fresh))))

(defun dts-body (node fresh)
  "a node's body after its {, to its }; -> NIL after an error. FRESH 1: the source makes the node here, and a
   name twice in the body is refused"
  (declare (type u32 node) (type u8 fresh))
  (let ((children 0) (body (if (= fresh 1) (setq *dts-body-n* (+ *dts-body-n* 1)) 0)))
    (declare (type u8 children) (type u32 body))
    (loop
      (unless (lx-skip) (return-from dts-body nil))
      (let ((c (lx-c)) (omit 0))
        (declare (type (unsigned-byte 16) c) (type u8 omit))
        (cond
          ((= c 125)
           (lx-adv 1)
           (return-from dts-body (lx-expect 59)))
          ((= c 256) (dts-error dts-body nil "the file ends inside a node"))
          ((lx-at "/delete-property/")
           (when (= children 1) (dts-error dts-body nil "properties must precede subnodes"))
           (lx-adv 17)
           (unless (lx-skip) (return-from dts-body nil))
           (when (= (lx-word) 0) (dts-error dts-body nil "/delete-property/ needs a name"))
           (let ((name (fdt-name-intern *tok-ea* *tok-len*)))
             (declare (type u32 name))
             (dts-check dts-body nil)
             (fdt-prop-delete node name))
           (unless (lx-expect 59) (return-from dts-body nil)))
          ((lx-at "/delete-node/")
           (setq children 1)
           (lx-adv 13)
           (unless (lx-skip) (return-from dts-body nil))
           (if (= (lx-c) 38)
               (let ((n (dts-node-target)))
                 (declare (type u32 n))
                 (dts-check dts-body nil)
                 (when (= n 0) (dts-error dts-body nil "/delete-node/: no node " (dts-say-token)))
                 (fdt-node-delete n))
               (progn
                 (when (= (lx-word) 0) (dts-error dts-body nil "/delete-node/ needs a name"))
                 (let ((n (fdt-child node *tok-ea* *tok-len*)))
                   (declare (type u32 n))
                   (when (/= n 0) (fdt-node-delete n)))))
           (unless (lx-expect 59) (return-from dts-body nil)))
          (t
           (when (lx-at "/omit-if-no-ref/")
             (lx-adv 16)
             (setq omit 1))
           (unless (dts-labels) (return-from dts-body nil))
           (when (= *tok-len* 0) (dts-error dts-body nil "expected a property or a node"))
           (let ((name-ea *tok-ea*) (name-len *tok-len*))
             (declare (type u32 name-ea name-len))
             (unless (lx-skip) (return-from dts-body nil))
             (setq *tok-ea* name-ea *tok-len* name-len)
             (case (lx-c)
               (123 (lx-adv 1)
                (setq children 1)
                (unless (dts-child node omit body) (return-from dts-body nil)))
               ((61 59)
                (when (= children 1) (dts-error dts-body nil "properties must precede subnodes"))
                (when (= omit 1) (dts-error dts-body nil "/omit-if-no-ref/ is for a node"))
                (let* ((name (fdt-name-intern name-ea name-len)) (old (fdt-prop-find-any node name)))
                  (declare (type u32 name old))
                  (dts-check dts-body nil)
                  (when (and (/= old 0) (/= body 0) (= (aref *prop-body* old) body))
                    (dts-error dts-body nil "the property " (dts-say-token) " is twice in one body"))
                  (if (= (lx-c) 59)
                      (progn (lx-adv 1)
                             (fdt-val-open)
                             (when (= (fdt-prop-set node name *fdt-val* 0) 0) (return-from dts-body nil)))
                      (progn (lx-adv 1)
                             (unless (dts-value node name) (return-from dts-body nil))))
                  (setf (aref *prop-body* (fdt-prop-find-any node name)) body)))
               (t (dts-error dts-body nil "expected {, = or ; after " (dts-say-token)))))))))))

;;; ---- the top level ---------------------------------------------------------------------------

(defun dts-fragment (path)
  "a plugin's \"&label {\" or \"&{/path} {\" (the reference in *TOK-EA*, PATH 1 for a path): its fragment@N
   made under the root, its __overlay__ node -> 0 after an error"
  (declare (type u8 path))
  (let* ((ea (aref *ref-ea* *ref-n*)) (len (aref *ref-len* *ref-n*))
         (buf (fdt-scratch 32)) (k (put-literal buf "fragment@")))
    (declare (type u32 ea len buf k))
    ;; the number in decimal
    (let ((v *fdt-fragments*) (digits 1) (p 10))
      (declare (type u32 v digits p))
      (loop while (<= p v) do (setq digits (+ digits 1) p (* p 10)))
      (dotimes (i digits)
        (mem-write 8 (+ buf k (- digits i 1)) (+ 48 (mod v 10)))
        (setq v (floor v 10)))
      (setq k (+ k digits)))
    (setq *fdt-fragments* (+ *fdt-fragments* 1))
    (let ((frag (fdt-node-add +fdt-root+ buf k)))
      (declare (type u32 frag))
      (when (= frag 0) (return-from dts-fragment 0))
      (if (= path 1)
          (let ((name (fdt-name-lit "target-path")))
            (declare (type u32 name))
            (fdt-val-open) (fdt-val-bytes ea len) (fdt-val-u8 0)
            (fdt-prop-set frag name *fdt-val* (fdt-val-close)))
          (let ((name (fdt-name-lit "target")) (r *ref-n*))
            (declare (type u32 name r))
            (fdt-val-open)
            (setf (aref *ref-off* r) 0)
            (setq *ref-n* (+ r 1))
            (fdt-val-u32 #xFFFFFFFF)
            (let ((p (fdt-prop-set frag name *fdt-val* (fdt-val-close))))
              (declare (type u32 p))
              (when (/= p 0) (setf (aref *prop-ref0* p) r (aref *prop-refn* p) 1)))))
      (dts-check dts-fragment 0)
      (put-literal buf "__overlay__")
      (fdt-node-add frag buf 11))))

(defun dts-top ()
  "the statements after /dts-v1/; to the end of the source -> NIL after an error"
  (loop
    (unless (lx-skip) (return-from dts-top nil))
    (when (= (lx-c) 256) (return-from dts-top t))
    (cond
      ((lx-at "/plugin/")
       (lx-adv 8) (setq *fdt-plugin* 1 *fdt-fixups* 1)
       (unless (lx-expect 59) (return-from dts-top nil)))
      ((lx-at "/delete-node/")
       (lx-adv 13)
       (unless (lx-skip) (return-from dts-top nil))
       (unless (= (lx-c) 38) (dts-error dts-top nil "/delete-node/ outside a node needs &label or &{/path}"))
       (let ((n (dts-node-target)))
         (declare (type u32 n))
         (dts-check dts-top nil)
         (when (= n 0) (dts-error dts-top nil "/delete-node/: no node " (dts-say-token)))
         (fdt-node-delete n))
       (unless (lx-expect 59) (return-from dts-top nil)))
      ((lx-at "/omit-if-no-ref/")
       (lx-adv 16)
       (unless (lx-skip) (return-from dts-top nil))
       (unless (= (lx-c) 38) (dts-error dts-top nil "/omit-if-no-ref/ outside a node needs &label or &{/path}"))
       (let ((n (dts-node-target)))
         (declare (type u32 n))
         (dts-check dts-top nil)
         (when (= n 0) (dts-error dts-top nil "/omit-if-no-ref/: no node " (dts-say-token)))
         (setf (aref *node-flags* n) (logior (aref *node-flags* n) +nf-omit+)))
       (unless (lx-expect 59) (return-from dts-top nil)))
      (t
       (unless (dts-labels) (return-from dts-top nil))
       (when (> *tok-len* 0) (dts-error dts-top nil "unexpected " (dts-say-token)))
       (unless (lx-skip) (return-from dts-top nil))
       (cond
         ((lx-at "/memreserve/")
          (when (= *dts-seen-tree* 1) (dts-error dts-top nil "/memreserve/ after the tree"))
          (lx-adv 12)
          (let ((addr (dts-prim)))
            (declare (type u64 addr))
            (dts-check dts-top nil)
            (let ((size (dts-prim)))
              (declare (type u64 size))
              (dts-check dts-top nil)
              (unless (fdt-rsv-add addr size) (return-from dts-top nil))))
          (unless (lx-expect 59) (return-from dts-top nil)))
         ((= (lx-c) 47)
          (lx-adv 1)
          (unless (lx-expect 123) (return-from dts-top nil))
          (setq *dts-seen-tree* 1)
          (unless (dts-put-labels +fdt-root+) (return-from dts-top nil))
          (setq *dts-root-bodies* (+ *dts-root-bodies* 1))
          (unless (dts-body +fdt-root+ (if (= *dts-root-bodies* 1) 1 0)) (return-from dts-top nil)))
         ((= (lx-c) 38)
          (setq *dts-seen-tree* 1)
          (let ((labs *lab-n*) (n 0))
            (declare (type u32 labs n))
            (if (= *fdt-plugin* 1)
                (let ((mark *ref-n*))
                  (declare (type u32 mark))
                  (unless (dts-ref 0) (return-from dts-top nil))
                  (setq *ref-n* mark)
                  (setq n (dts-fragment (aref *ref-path* mark))))
                (progn
                  (setq n (dts-node-target))
                  (dts-check dts-top nil)
                  (when (= n 0) (dts-error dts-top nil "no node " (dts-say-token)))))
            (dts-check dts-top nil)
            (setq *lab-n* labs)
            (unless (dts-put-labels n) (return-from dts-top nil))
            (unless (lx-expect 123) (return-from dts-top nil))
            (unless (dts-body n *fdt-plugin*) (return-from dts-top nil))))
         (t (dts-error dts-top nil "expected /, &label, /memreserve/ or a directive")))))))

;;; ---- after the source: references, symbols, fixups ---------------------------------------------

(defun ref-where (r)
  (declare (type u32 r))
  (let ((s (aref *ref-src* r)))
    (declare (type u32 s))
    (fdt-say-bytes (aref *src-name* s) (aref *src-nlen* s))
    (format t ":~D:~D: " (aref *ref-line* r) (aref *ref-col* r)))
  nil)

(defun dts-path-target (ea len)
  "the live node &{...}'s LEN bytes at EA name: a full path, or a label and a path below its node
   (&{label/child}, which dtc 1.7.1 takes) -> 0 when none"
  (declare (type u32 ea len))
  (if (and (> len 0) (= (mem-read 8 ea) 47))
      (fdt-path-lookup ea len)
      (let ((cut 0))
        (declare (type u32 cut))
        (loop while (and (< cut len) (/= (mem-read 8 (+ ea cut)) 47)) do (setq cut (+ cut 1)))
        (let ((n (fdt-label-find ea cut)))
          (declare (type u32 n))
          (if (= n 0) 0 (fdt-path-rest n ea len (+ cut 1) 0))))))

(defun ref-target (r)
  "the live node reference R names -> 0 when none"
  (declare (type u32 r))
  (if (= (aref *ref-path* r) 1)
      (dts-path-target (aref *ref-ea* r) (aref *ref-len* r))
      (fdt-label-find (aref *ref-ea* r) (aref *ref-len* r))))

(defun ref-unresolved (r)
  "R names no node: said -> NIL"
  (declare (type u32 r))
  (when (= *fdt-err* 0)
    (ref-where r) (format t "error: reference to ~A" (if (= (aref *ref-path* r) 1) "the path " "the label "))
    (fdt-say-bytes (aref *ref-ea* r) (aref *ref-len* r))
    (format t ", which no node has~%"))
  (fdt-fail fdt-e-ref)
  nil)

(defun dts-omit ()
  "the /omit-if-no-ref/ nodes no live reference names, deleted; with -@ (*FDT-SYMBOLS*) a label is a reference
   too: __symbols__ will name the node"
  (when (= *fdt-symbols* 1)
    (dotimes (l *label-n*)
      (let ((n (aref *label-node* l)))
        (declare (type u32 n))
        (when (/= n 0) (setf (aref *node-flags* n) (logior (aref *node-flags* n) +nf-referenced+))))))
  (let ((p 1))
    (declare (type u32 p))
    (loop while (< p *prop-n*) do
      (when (and (fdt-prop-live-p p) (fdt-node-live-p (aref *prop-node* p)))
        (dotimes (i (aref *prop-refn* p))
          (let ((n (ref-target (+ (aref *prop-ref0* p) i))))
            (declare (type u32 n))
            (when (/= n 0) (setf (aref *node-flags* n) (logior (aref *node-flags* n) +nf-referenced+))))))
      (setq p (+ p 1))))
  (let ((n +fdt-root+))
    (declare (type u32 n))
    (loop while (/= n 0) do
      (when (and (/= (logand (aref *node-flags* n) +nf-omit+) 0)
                 (= (logand (aref *node-flags* n) +nf-referenced+) 0))
        (fdt-node-delete n))
      (setq n (dtb-live-next n))))
  nil)

(defun dts-path-refs (p)
  "property P's path references replaced by the paths (a new value), its phandle references moved with them ->
   NIL after an error"
  (declare (type u32 p))
  (let ((r0 (aref *prop-ref0* p)) (rn (aref *prop-refn* p)) (any 0))
    (declare (type u32 r0 rn) (type u8 any))
    (dotimes (i rn) (when (= (aref *ref-kind* (+ r0 i)) 1) (setq any 1)))
    (when (= any 0) (return-from dts-path-refs t))
    ;; the paths first (they take the heap), then the value from them
    (let ((old (aref *prop-val* p)) (len (aref *prop-len* p)) (last 0))
      (declare (type u32 old len last))
      (fdt-val-open)
      (dotimes (i rn)
        (let* ((r (+ r0 i)) (off (aref *ref-off* r)))
          (declare (type u32 r off))
          (fdt-val-bytes (+ old last) (- off last))
          (setq last off)
          (setf (aref *ref-off* r) (fdt-val-close))
          (when (= (aref *ref-kind* r) 1)
            (let ((n (ref-target r)))
              (declare (type u32 n))
              (when (= n 0) (return-from dts-path-refs (ref-unresolved r)))
              (let ((k (fdt-node-path n *fdt-heap-top* (- *fdt-heap-end* *fdt-heap-top*))))
                (declare (type u32 k))
                (when (or (= k 0) (= (fdt-alloc (+ k 1)) 0))
                  (fdt-alloc #xFFFFFFFF)
                  (return-from dts-path-refs nil))
                (mem-write 8 (+ *fdt-heap-top* -1) 0))))))
      (fdt-val-bytes (+ old last) (- len last))
      (when (fdt-failed) (return-from dts-path-refs nil))
      (setf (aref *prop-val* p) *fdt-val* (aref *prop-len* p) (fdt-val-close))
      t)))

;; the fixups: for each label no node has, its uses "path:prop:offset" (made in the heap, one after another)
(declaim (type (simple-array u32 (4096)) *fix-label* *fix-ea* *fix-len* *fix-first*)
         (type (simple-array u32 (65536)) *fix-next* *fix-use-ea* *fix-use-len*)
         (type u32 *fix-n* *fix-uses*))
(defparameter *fix-label* (make-array 4096 :element-type 'u32 :initial-element 0))  ; a reference naming it
(defparameter *fix-ea* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *fix-len* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *fix-first* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *fix-next* (make-array 65536 :element-type 'u32 :initial-element 0))
(defparameter *fix-use-ea* (make-array 65536 :element-type 'u32 :initial-element 0))
(defparameter *fix-use-len* (make-array 65536 :element-type 'u32 :initial-element 0))
(defparameter *fix-n* 0)
(defparameter *fix-uses* 1)

(defun dts-fixup-use (r n p off)
  "an unresolved phandle reference R in property P of node N at OFF, kept for __fixups__ -> NIL when full"
  (declare (type u32 r n p off))
  (let ((f 0) (found 0))
    (declare (type u32 f) (type u8 found))
    (dotimes (i *fix-n*)
      (when (and (= (aref *fix-len* i) (aref *ref-len* r)) (fdt-bytes-eq (aref *fix-ea* i) (aref *ref-ea* r) (aref *ref-len* r)))
        (setq f i found 1)
        (return)))
    (when (= found 0)
      (when (>= *fix-n* 4096) (fdt-full 3) (return-from dts-fixup-use nil))
      (setq f *fix-n* *fix-n* (+ *fix-n* 1))
      (setf (aref *fix-ea* f) (aref *ref-ea* r) (aref *fix-len* f) (aref *ref-len* r) (aref *fix-first* f) 0))
    (when (>= *fix-uses* 65536) (fdt-full 3) (return-from dts-fixup-use nil))
    ;; the use's text: path:prop:offset
    (let* ((u *fix-uses*) (ea *fdt-heap-top*) (k (fdt-node-path n ea (- *fdt-heap-end* ea))))
      (declare (type u32 u ea k))
      (when (or (= k 0) (= (fdt-alloc k) 0)) (fdt-alloc #xFFFFFFFF) (return-from dts-fixup-use nil))
      (fdt-val-open)
      (fdt-val-u8 58)
      (let ((name (aref *prop-name* p)))
        (declare (type u32 name))
        (fdt-val-bytes (aref *name-ea* name) (aref *name-len* name)))
      (fdt-val-u8 58)
      ;; the offset in decimal
      (let ((digits 1) (pw 10))
        (declare (type u32 digits) (type u64 pw))
        (loop while (<= pw off) do (setq digits (+ digits 1) pw (* pw 10)))
        (let ((at *fdt-heap-top*) (v off))
          (declare (type u32 at v))
          (when (= (fdt-alloc digits) 0) (return-from dts-fixup-use nil))
          (dotimes (i digits)
            (mem-write 8 (+ at (- digits i 1)) (+ 48 (mod v 10)))
            (setq v (floor v 10)))))
      (setq *fix-uses* (+ u 1))
      (setf (aref *fix-use-ea* u) ea (aref *fix-use-len* u) (- *fdt-heap-top* ea) (aref *fix-next* u) 0)
      ;; at the end of the label's list
      (if (= (aref *fix-first* f) 0)
          (setf (aref *fix-first* f) u)
          (let ((x (aref *fix-first* f)))
            (declare (type u32 x))
            (loop while (/= (aref *fix-next* x) 0) do (setq x (aref *fix-next* x)))
            (setf (aref *fix-next* x) u)))
      t)))

(defun dts-local-fixup (n p off)
  "a resolved phandle reference in property P of node N at OFF: its offset appended to the property of the same
   name in /__local_fixups__'s copy of N's path -> NIL after an error"
  (declare (type u32 n p off))
  (let ((m (fdt-child-any +fdt-root+ (fdt-scratch 32) (put-literal (fdt-scratch 32) "__local_fixups__"))))
    (declare (type u32 m))
    (when (= m 0) (setq m (fdt-node-add +fdt-root+ (fdt-scratch 32) 16)))
    (when (= m 0) (return-from dts-local-fixup nil))
    ;; the path's names, from the root down: each found or made under M
    (let ((depth (fdt-node-depth n)))
      (declare (type u32 depth))
      (dotimes (i depth)
        (let ((a n))
          (declare (type u32 a))
          (dotimes (j (- depth i 1)) (setq a (aref *node-parent* a)))
          (let ((c (fdt-child m (aref *node-name-ea* a) (aref *node-name-len* a))))
            (declare (type u32 c))
            (when (= c 0) (setq c (fdt-node-add m (aref *node-name-ea* a) (aref *node-name-len* a))))
            (when (= c 0) (return-from dts-local-fixup nil))
            (setq m c)))))
    ;; the offsets: a new value, the old offsets then this one
    (let* ((name (aref *prop-name* p)) (q (fdt-prop-find m name)))
      (declare (type u32 name q))
      (fdt-val-open)
      (when (/= q 0) (fdt-val-bytes (aref *prop-val* q) (aref *prop-len* q)))
      (fdt-val-u32 off)
      (when (fdt-failed) (return-from dts-local-fixup nil))
      (/= (fdt-prop-set m name *fdt-val* (fdt-val-close)) 0))))

(defun dts-phandle-give ()
  "phandles given to the targets of every live property's phandle references, in the tree's order, before the
   /omit-if-no-ref/ nodes go: dtc 1.7.1 numbers them so, the references of a node it then omits counted too
   ([DTC171]) -> NIL after an error"
  (let ((n +fdt-root+))
    (declare (type u32 n))
    (loop while (/= n 0) do
      (let ((p (aref *node-prop* n)))
        (declare (type u32 p))
        (loop while (/= p 0) do
          (when (fdt-prop-live-p p)
            (dotimes (i (aref *prop-refn* p))
              (let ((r (+ (aref *prop-ref0* p) i)))
                (declare (type u32 r))
                (when (= (aref *ref-kind* r) 0)
                  (let ((target (ref-target r)))
                    (declare (type u32 target))
                    (cond ((/= target 0)
                           (setf (aref *ref-ph* r) (fdt-phandle-assign target))
                           (when (fdt-failed) (return-from dts-phandle-give nil)))
                          ((= *fdt-fixups* 1))
                          (t (return-from dts-phandle-give (ref-unresolved r)))))))))
          (setq p (aref *prop-next* p))))
      (setq n (dtb-live-next n))))
  t)

(defun dts-phandle-refs ()
  "each live property's phandle references, in the tree's order: the node's phandle written (given one when it
   has none), or kept for __fixups__ -> NIL after an error"
  (setq *fix-n* 0 *fix-uses* 1)
  (let ((n +fdt-root+))
    (declare (type u32 n))
    (loop while (/= n 0) do
      (let ((p (aref *node-prop* n)))
        (declare (type u32 p))
        (loop while (/= p 0) do
          (when (fdt-prop-live-p p)
            (dotimes (i (aref *prop-refn* p))
              (let ((r (+ (aref *prop-ref0* p) i)))
                (declare (type u32 r))
                (when (= (aref *ref-kind* r) 0)
                  (let ((target (ref-target r)) (off (aref *ref-off* r)))
                    (declare (type u32 target off))
                    (cond
                      ((/= target 0)
                       (let ((ph (fdt-phandle-assign target)))
                         (declare (type u32 ph))
                         (when (fdt-failed) (return-from dts-phandle-refs nil))
                         (mem-write 32 (+ (aref *prop-val* p) off) ph)
                         (when (= *fdt-fixups* 1) (setf (aref *node-flags* n) (logior (aref *node-flags* n) +nf-local-refs+)))))
                      ;; a node omitted under its label: the phandle it had, as dtc 1.7.1 leaves it ([DTC171])
                      ((/= (aref *ref-ph* r) 0) (mem-write 32 (+ (aref *prop-val* p) off) (aref *ref-ph* r)))
                      ((and (= *fdt-fixups* 1) (= (aref *ref-path* r) 0))
                       (unless (dts-fixup-use r n p off) (return-from dts-phandle-refs nil)))
                      (t (return-from dts-phandle-refs (ref-unresolved r)))))))))
          (setq p (aref *prop-next* p))))
      (setq n (dtb-live-next n))))
  t)

(defun dts-local-fixups ()
  "__local_fixups__ from the resolved phandle references (the nodes DTS-PHANDLE-REFS marked) -> NIL after an
   error"
  (let ((last *node-n*) (n +fdt-root+))
    (declare (type u32 last n))
    (loop while (and (/= n 0) (< n last)) do
      (when (/= (logand (aref *node-flags* n) +nf-local-refs+) 0)
        (let ((p (aref *node-prop* n)))
          (declare (type u32 p))
          (loop while (/= p 0) do
            (when (fdt-prop-live-p p)
              (dotimes (i (aref *prop-refn* p))
                (let ((r (+ (aref *prop-ref0* p) i)))
                  (declare (type u32 r))
                  (when (and (= (aref *ref-kind* r) 0) (/= (ref-target r) 0))
                    (unless (dts-local-fixup n p (aref *ref-off* r)) (return-from dts-local-fixups nil))))))
            (setq p (aref *prop-next* p)))))
      (setq n (dtb-live-next n))))
  t)

(defun dts-fixups-node ()
  "__fixups__: a property for each label no node has, its uses as a string list -> NIL after an error"
  (when (= *fix-n* 0) (return-from dts-fixups-node t))
  (let ((m (fdt-node-add +fdt-root+ (fdt-scratch 32) (put-literal (fdt-scratch 32) "__fixups__"))))
    (declare (type u32 m))
    (when (= m 0) (return-from dts-fixups-node nil))
    (dotimes (f *fix-n*)
      (let ((name (fdt-name-intern (aref *fix-ea* f) (aref *fix-len* f))) (u (aref *fix-first* f)))
        (declare (type u32 name u))
        (fdt-val-open)
        (loop while (/= u 0) do
          (fdt-val-bytes (aref *fix-use-ea* u) (aref *fix-use-len* u))
          (fdt-val-u8 0)
          (setq u (aref *fix-next* u)))
        (when (fdt-failed) (return-from dts-fixups-node nil))
        (when (= (fdt-prop-set m name *fdt-val* (fdt-val-close)) 0) (return-from dts-fixups-node nil))))
    t))

(defun dts-symbols ()
  "__symbols__ under the root: each live node label's path, in the tree's order, the node given a phandle ->
   NIL after an error. No label, no __symbols__ (as dtc 1.7.1)"
  (let ((m (fdt-child +fdt-root+ (fdt-scratch 32) (put-literal (fdt-scratch 32) "__symbols__"))) (any 0))
    (declare (type u32 m) (type u8 any))
    (dotimes (l *label-n*) (when (and (/= (aref *label-node* l) 0) (fdt-node-live-p (aref *label-node* l))) (setq any 1)))
    (when (= any 0) (return-from dts-symbols t))
    (when (= m 0) (setq m (fdt-node-add +fdt-root+ (fdt-scratch 32) (put-literal (fdt-scratch 32) "__symbols__"))))
    (when (= m 0) (return-from dts-symbols nil))
    (let ((n +fdt-root+))
      (declare (type u32 n))
      (loop while (/= n 0) do
        (dotimes (l *label-n*)
          (when (= (aref *label-node* l) n)
            (let ((name (fdt-name-intern (aref *label-ea* l) (aref *label-len* l))))
              (declare (type u32 name))
              (when (= (fdt-phandle-assign n) 0) (return-from dts-symbols nil))
              (let* ((ea *fdt-heap-top*) (k (fdt-node-path n ea (- *fdt-heap-end* ea))))
                (declare (type u32 ea k))
                (when (or (= k 0) (= (fdt-alloc (+ k 1)) 0)) (fdt-alloc #xFFFFFFFF) (return-from dts-symbols nil))
                (mem-write 8 (+ ea k) 0)
                (when (= (fdt-prop-set m name ea (+ k 1)) 0) (return-from dts-symbols nil))))))
        (setq n (dtb-live-next n))))
    t))

(defun fdt-name-props ()
  "the name properties dtc 1.7.1 takes out of a tree it reads, source or blob ([DTC171]): each must be one string,
   the node's name without its unit address, and is deleted -> T, or NIL after saying which is not"
  (let ((n +fdt-root+) (id (fdt-name-lit "name")))
    (declare (type u32 n id))
    (loop while (/= n 0) do
      (let ((p (fdt-prop-find n id)))
        (declare (type u32 p))
        (when (/= p 0)
          (let* ((val (aref *prop-val* p)) (len (aref *prop-len* p)) (ea (aref *node-name-ea* n))
                 (base (aref *node-name-len* n)) (ok 1))
            (declare (type u32 val len ea base) (type u8 ok))
            (dotimes (i base) (when (= (mem-read 8 (+ ea i)) 64) (setq base i) (return)))
            (if (or (= len 0) (/= (mem-read 8 (+ val (- len 1))) 0)
                    (dotimes (i (- len 1) nil) (when (= (mem-read 8 (+ val i)) 0) (return t))))
                (setq ok 0)
                (unless (and (= (- len 1) base) (fdt-bytes-eq val ea base)) (setq ok 2)))
            (when (/= ok 1)
              (when (= *fdt-err* 0)
                (host-write-string "fdt: the name property of ") (fdt-say-path n)
                (format t "~A~%" (if (= ok 0) " is not one string" " is not the node's name without its unit address")))
              (fdt-fail fdt-e-value)
              (return-from fdt-name-props nil))
            (fdt-prop-delete n id))))
      (setq n (dtb-live-next n))))
  t)

(defun dts-finish ()
  "the references resolved, the generated nodes made -> NIL after an error"
  (unless (dts-labels-once) (return-from dts-finish nil))
  (unless (dts-phandle-give) (return-from dts-finish nil))
  (dts-omit)
  (let ((p 1))
    (declare (type u32 p))
    (loop while (< p *prop-n*) do
      (when (and (fdt-prop-live-p p) (> (aref *prop-refn* p) 0) (fdt-node-live-p (aref *prop-node* p)))
        (unless (dts-path-refs p) (return-from dts-finish nil)))
      (setq p (+ p 1))))
  (unless (dts-phandle-refs) (return-from dts-finish nil))
  (when (= *fdt-symbols* 1) (unless (dts-symbols) (return-from dts-finish nil)))
  (when (= *fdt-fixups* 1)
    (unless (dts-fixups-node) (return-from dts-finish nil))
    (unless (dts-local-fixups) (return-from dts-finish nil)))
  (fdt-name-props))

(defun fdt-dts-parse ()
  "the sources pushed (FDT-DTS-PUSH-FILE, or a text with SRC-PUSH) read into the tree, then resolved -> T, or NIL
   after saying why"
  (unless (lx-skip) (return-from fdt-dts-parse nil))
  (unless (lx-at "/dts-v1/")
    (dts-error fdt-dts-parse nil "the source does not start with /dts-v1/; (version 0 sources are not taken)"))
  (loop while (lx-at "/dts-v1/") do
    (lx-adv 8)
    (unless (lx-expect 59) (return-from fdt-dts-parse nil))
    (unless (lx-skip) (return-from fdt-dts-parse nil)))
  (unless (dts-top) (return-from fdt-dts-parse nil))
  (and (dts-finish) (dts-boot-cpu)))

(defun dts-boot-cpu ()
  "the blob's boot_cpuid_phys as dtc 1.7.1 takes it from a source ([DTC171]): the reg of /cpus's first child when
   that is one cell, else 0; a first child deleted (/delete-node/) still counts, its reg gone with it -> T"
  (setq *fdt-boot-cpu* 0)
  (let ((cpus (fdt-child +fdt-root+ (fdt-scratch-lit "cpus") 4)))
    (declare (type u32 cpus))
    (when (/= cpus 0)
      (let ((c (aref *node-child* cpus)))
        (declare (type u32 c))
        (when (/= c 0)
          (let ((p (fdt-prop-find c (fdt-name-lit "reg"))))
            (declare (type u32 p))
            (when (and (/= p 0) (= (aref *prop-len* p) 4))
              (setq *fdt-boot-cpu* (mem-read 32 (aref *prop-val* p)))))))))
  t)

(defun fdt-dts-parse-text (ea len name nlen)
  "the source text of LEN bytes at EA (named by the NLEN bytes at NAME in messages) read into a fresh tree -> T,
   or NIL after saying why"
  (declare (type u32 ea len name nlen))
  (fdt-reset)
  (unless (src-push ea len name nlen) (return-from fdt-dts-parse-text nil))
  (fdt-dts-parse))
