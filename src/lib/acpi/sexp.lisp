;;;; sexp.lisp - the Lisp form's text read at run time: lists, symbols, keywords, strings, integers, slots.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The tools read a description from a file, and the ACPI-FORM macro (form.lisp) hands its form over as text,
;;;; so one reader and one interpreter serve both. The syntax is the Common Lisp reader's for what a form holds:
;;;; `(' and `)'; `;' comments to the line's end and `#| |#' blocks; "strings" with \\ and \" (and \xNN, a byte,
;;;; which CL's reader does not have: the printers write it for a byte that is not printable ASCII); integers in
;;;; decimal or after #x, #o, #b, with an optional `-'; :keywords; symbols, upper-cased except after \ or
;;;; between | |; `$N', the macro's slot N (a value computed at run time). A quote is skipped.
;;;;
;;;; The nodes are kept in arrays by index (0 is none); a symbol's or a string's text is copied (upper-cased,
;;;; escapes resolved) to a pool in guest memory.

(in-package :lib.acpi)

(defconstant +sx-cap+ 262144)
(defconstant +sx-int+ 1)
(defconstant +sx-sym+ 2)
(defconstant +sx-key+ 3)
(defconstant +sx-str+ 4)
(defconstant +sx-list+ 5)
(defconstant +sx-slot+ 6)

(declaim (type (simple-array u8 (262144)) *sx-kind*)
         (type (simple-array u64 (262144)) *sx-val*)
         (type (simple-array u32 (262144)) *sx-ea* *sx-len* *sx-first* *sx-next*
               *sx-line*))
(defparameter *sx-kind* (make-array +sx-cap+ :element-type 'u8 :initial-element 0))
(defparameter *sx-val* (make-array +sx-cap+ :element-type 'u64 :initial-element 0))
(defparameter *sx-ea* (make-array +sx-cap+ :element-type 'u32 :initial-element 0))
(defparameter *sx-len* (make-array +sx-cap+ :element-type 'u32 :initial-element 0))
(defparameter *sx-first* (make-array +sx-cap+ :element-type 'u32 :initial-element 0))
(defparameter *sx-next* (make-array +sx-cap+ :element-type 'u32 :initial-element 0))
(defparameter *sx-line* (make-array +sx-cap+ :element-type 'u32 :initial-element 0))
(declaim (type (simple-array u8 (262144)) *sx-prefix*))
(defparameter *sx-prefix* (make-array +sx-cap+ :element-type 'u8 :initial-element 0)
  "1 for an integer written as a number in ASL: its AML is a prefix and the bytes (0x01 is not One), as iasl
   writes it with its optimizations off")

(declaim (type u32 *sx-count* *sx-pos* *sx-end* *sx-pool* *sx-line-now*) (type u8 *sx-bad*))
(defparameter *sx-count* 1 "the nodes in use (node 0 is none)")
(defparameter *sx-pos* 0)
(defparameter *sx-end* 0)
(defparameter *sx-pool* 0 "where the next symbol's or string's bytes go")
(defparameter *sx-line-now* 1)
(defparameter *sx-bad* 0 "1 once the text could not be read")
(declaim (type u8 *sx-number-ok* *form-bad*))
(defparameter *sx-number-ok* 0 "1 when SX-NUMBER read a number")
(defparameter *form-bad* 0 "1 once a form was refused (said)")

;; the slots' values (ACPI-FORM's run-time values), set before the text is read
(defconstant +sx-slots+ 64)
(declaim (type (simple-array u64 (64)) *sx-slots*))
(defparameter *sx-slots* (make-array 64 :element-type 'u64 :initial-element 0))

(defun sx-kind (i) (declare (type u32 i)) (aref *sx-kind* i))
(defun sx-ea (i) (declare (type u32 i)) (aref *sx-ea* i))
(defun sx-len (i) (declare (type u32 i)) (aref *sx-len* i))
(defun sx-first (i) (declare (type u32 i)) (aref *sx-first* i))
(defun sx-next (i) (declare (type u32 i)) (aref *sx-next* i))
(defun sx-line (i) (declare (type u32 i)) (aref *sx-line* i))

(defun sx-int-p (i)
  "T when node I is a number (an integer or a slot)"
  (declare (type u32 i))
  (and (/= i 0) (or (= (sx-kind i) +sx-int+) (= (sx-kind i) +sx-slot+))))

(defun sx-value (i)
  "the integer node I holds, a slot's through *SX-SLOTS*"
  (declare (type u32 i))
  (if (= (sx-kind i) +sx-slot+)
      (aref *sx-slots* (logand (aref *sx-val* i) 63))
      (aref *sx-val* i)))

(defun sx-nth (i n)
  "the Nth element (from 0) of list I, or 0"
  (declare (type u32 i n))
  (let ((e (sx-first i)))
    (declare (type u32 e))
    (dotimes (k n) (unless (= e 0) (setq e (sx-next e))))
    e))

(defun sx-count (i)
  "the elements of list I"
  (declare (type u32 i))
  (let ((e (sx-first i)) (n 0))
    (declare (type u32 e n))
    (loop while (/= e 0) do (setq n (+ n 1) e (sx-next e)))
    n))

(defmacro sx-sym= (i s)
  "node I is the symbol S (a literal, in upper case)"
  (let ((v (gensym "I")))
    `(let ((,v ,i))
       (and (/= ,v 0) (= (sx-kind ,v) +sx-sym+) (tok= (sx-ea ,v) (sx-len ,v) ,s)))))

(defmacro sx-key= (i s)
  (let ((v (gensym "I")))
    `(let ((,v ,i))
       (and (/= ,v 0) (= (sx-kind ,v) +sx-key+) (tok= (sx-ea ,v) (sx-len ,v) ,s)))))

(defun sx-head (i)
  "a list's first element when it is a symbol, else 0"
  (declare (type u32 i))
  (if (and (/= i 0) (= (sx-kind i) +sx-list+) (/= (sx-first i) 0) (= (sx-kind (sx-first i)) +sx-sym+))
      (sx-first i)
      0))

(defun sx-put-text (i)
  "a symbol's or string's text as it was read (for messages)"
  (declare (type u32 i))
  (cond ((= i 0) (host-write-string "(nothing)"))
        ((= (sx-kind i) +sx-list+) (host-write-string "a list"))
        ((sx-int-p i) (put-hex (sx-value i)))
        (t (when (= (sx-kind i) +sx-key+) (host-write-char 58))
           (put-chars (sx-ea i) (sx-len i))))
  nil)

(defmacro sx-fail (i &rest items)
  "say ITEMS (SAY's) about node I with its line, and mark the form bad"
  `(progn (host-write-string "acpi: line ") (host-write-dec (sx-line ,i)) (host-write-string ": ")
          ,@(mapcar (lambda (x) (if (stringp x) `(host-write-string ,x) x)) items)
          (host-write-string " (") (sx-put-text ,i) (format t ")~%")
          (setq *form-bad* 1)))

;;; ---- the reader ---------------------------------------------------------------------------------

(defun sx-new (kind)
  (declare (type u8 kind))
  (if (>= *sx-count* +sx-cap+)
      (progn (when (= *sx-bad* 0) (format t "acpi: the form has too many nodes~%"))
             (setq *sx-bad* 1) 0)
      (let ((i *sx-count*))
        (declare (type u32 i))
        (setq *sx-count* (+ i 1))
        (setf (aref *sx-kind* i) kind (aref *sx-val* i) 0 (aref *sx-ea* i) 0 (aref *sx-len* i) 0
              (aref *sx-first* i) 0 (aref *sx-next* i) 0 (aref *sx-line* i) *sx-line-now* (aref *sx-prefix* i) 0)
        i)))

(defun sx-peek ()
  (if (< *sx-pos* *sx-end*) (mem-read 8 *sx-pos*) 0))

(defun sx-skip-blank ()
  "past white space and comments"
  (loop
    (when (>= *sx-pos* *sx-end*) (return nil))
    (let ((c (mem-read 8 *sx-pos*)))
      (declare (type u8 c))
      (cond ((= c 10) (setq *sx-line-now* (+ *sx-line-now* 1) *sx-pos* (+ *sx-pos* 1)))
            ((or (= c 32) (= c 9) (= c 13) (= c 12) (= c 39)) (setq *sx-pos* (+ *sx-pos* 1)))
            ((= c 59)
             (loop while (and (< *sx-pos* *sx-end*) (/= (mem-read 8 *sx-pos*) 10))
                   do (setq *sx-pos* (+ *sx-pos* 1))))
            ((and (= c 35) (< (+ *sx-pos* 1) *sx-end*) (= (mem-read 8 (+ *sx-pos* 1)) 124))
             (setq *sx-pos* (+ *sx-pos* 2))
             (loop while (and (< (+ *sx-pos* 1) *sx-end*)
                              (not (and (= (mem-read 8 *sx-pos*) 124) (= (mem-read 8 (+ *sx-pos* 1)) 35))))
                   do (when (= (mem-read 8 *sx-pos*) 10) (setq *sx-line-now* (+ *sx-line-now* 1)))
                      (setq *sx-pos* (+ *sx-pos* 1)))
             (setq *sx-pos* (min *sx-end* (+ *sx-pos* 2))))
            (t (return nil))))))

(defun sx-delim-p (c)
  (declare (type u8 c))
  (or (= c 32) (= c 9) (= c 10) (= c 13) (= c 12) (= c 40) (= c 41) (= c 34) (= c 59)))

(defun hex-digit (c)
  "the value of hex digit C, or 255"
  (declare (type u8 c))
  (cond ((and (>= c 48) (<= c 57)) (- c 48))
        ((and (>= c 65) (<= c 70)) (- c 55))
        ((and (>= c 97) (<= c 102)) (- c 87))
        (t 255)))

(defun sx-pool-put (c)
  (declare (type u8 c))
  (mem-write 8 *sx-pool* c)
  (setq *sx-pool* (+ *sx-pool* 1))
  nil)

(defun sx-read-string ()
  "a string, the opening quote read"
  (let ((i (sx-new +sx-str+)) (start *sx-pool*))
    (declare (type u32 i start))
    (setq *sx-pos* (+ *sx-pos* 1))
    (loop
      (when (>= *sx-pos* *sx-end*)
        (sx-fail i "a string has no end") (setq *sx-bad* 1) (return nil))
      (let ((c (mem-read 8 *sx-pos*)))
        (declare (type u8 c))
        (setq *sx-pos* (+ *sx-pos* 1))
        (cond ((= c 34) (return nil))
              ((and (= c 92) (< *sx-pos* *sx-end*))
               (let ((e (mem-read 8 *sx-pos*)))
                 (declare (type u8 e))
                 (setq *sx-pos* (+ *sx-pos* 1))
                 (if (and (= e 120) (< (+ *sx-pos* 1) *sx-end*)
                          (/= (hex-digit (mem-read 8 *sx-pos*)) 255)
                          (/= (hex-digit (mem-read 8 (+ *sx-pos* 1))) 255))
                     (progn (sx-pool-put (logior (ash (hex-digit (mem-read 8 *sx-pos*)) 4)
                                                 (hex-digit (mem-read 8 (+ *sx-pos* 1)))))
                            (setq *sx-pos* (+ *sx-pos* 2)))
                     (sx-pool-put e))))
              (t (when (= c 10) (setq *sx-line-now* (+ *sx-line-now* 1)))
                 (sx-pool-put c)))))
    (when (/= i 0)
      (setf (aref *sx-ea* i) start (aref *sx-len* i) (- *sx-pool* start)))
    i))

(defun sx-number (ea len)
  "the integer the token of LEN bytes at EA spells (#x, #o, #b, decimal, a `-' first), or -1 for none (as u64 all
   ones and *SX-NUMBER-OK* 0)"
  (declare (type u32 ea len))
  (let ((k 0) (radix 10) (neg 0) (v 0) (digits 0))
    (declare (type u32 k digits) (type u8 radix neg) (type u64 v))
    (setq *sx-number-ok* 0)
    (when (and (> len 0) (= (mem-read 8 ea) 45)) (setq neg 1 k 1))
    (when (and (>= len (+ k 2)) (= (mem-read 8 (+ ea k)) 35))
      (let ((r (upcase8 (mem-read 8 (+ ea k 1)))))
        (declare (type u8 r))
        (setq radix (cond ((= r 88) 16) ((= r 79) 8) ((= r 66) 2) (t 0)) k (+ k 2))))
    (block digits
      (when (= radix 0) (return-from digits nil))
      (loop while (< k len) do
        (let ((d (hex-digit (mem-read 8 (+ ea k)))))
          (declare (type u8 d))
          (when (>= d radix) (return-from digits nil))
          (setq v (wrap 64 (+ (wrap 64 (* v radix)) d)) k (+ k 1) digits (+ digits 1))))
      (when (> digits 0) (setq *sx-number-ok* 1)))
    (if (= neg 1) (wrap 64 (- 0 v)) v)))

(defun sx-read-atom ()
  "a symbol, keyword, integer or slot"
  (let ((start *sx-pos*) (pool *sx-pool*) (bar 0))
    (declare (type u32 start pool) (type u8 bar))
    (loop
      (when (>= *sx-pos* *sx-end*) (return nil))
      (let ((c (mem-read 8 *sx-pos*)))
        (declare (type u8 c))
        (cond ((= c 124) (setq bar (logxor bar 1) *sx-pos* (+ *sx-pos* 1)))
              ((= bar 1) (sx-pool-put c) (setq *sx-pos* (+ *sx-pos* 1)))
              ((sx-delim-p c) (return nil))
              ((and (= c 92) (< (+ *sx-pos* 1) *sx-end*))
               (sx-pool-put (mem-read 8 (+ *sx-pos* 1))) (setq *sx-pos* (+ *sx-pos* 2)))
              (t (sx-pool-put (upcase8 c)) (setq *sx-pos* (+ *sx-pos* 1))))))
    (let ((len (- *sx-pool* pool)) (raw (- *sx-pos* start)))
      (declare (type u32 len raw))
      (cond ((and (> raw 1) (= (mem-read 8 start) 36))
             (let ((i (sx-new +sx-slot+)) (v (sx-number (+ start 1) (- raw 1))))
               (declare (type u32 i) (type u64 v))
               (when (/= i 0) (setf (aref *sx-val* i) v))
               (when (or (= *sx-number-ok* 0) (>= v +sx-slots+)) (sx-fail i "not a slot"))
               i))
            ((and (> len 0) (progn (sx-number pool len) (= *sx-number-ok* 1)))
             (let ((i (sx-new +sx-int+)))
               (declare (type u32 i))
               (when (/= i 0) (setf (aref *sx-val* i) (sx-number pool len)))
               (setq *sx-pool* pool)
               i))
            ((and (> len 1) (= (mem-read 8 start) 58))
             (let ((i (sx-new +sx-key+)))
               (declare (type u32 i))
               (when (/= i 0) (setf (aref *sx-ea* i) (+ pool 1) (aref *sx-len* i) (- len 1)))
               i))
            (t
             (let ((i (sx-new +sx-sym+)))
               (declare (type u32 i))
               (when (/= i 0) (setf (aref *sx-ea* i) pool (aref *sx-len* i) len))
               i))))))

(defun sx-read-one (depth)
  "the next node, or 0 at the end or at a `)' (left for the list)"
  (declare (type u32 depth))
  (sx-skip-blank)
  (let ((c (sx-peek)))
    (declare (type u8 c))
    (cond ((or (>= *sx-pos* *sx-end*) (= *sx-bad* 1)) 0)
          ((= c 41) 0)
          ((= c 34) (sx-read-string))
          ((= c 40)
           (let ((i (sx-new +sx-list+)) (last 0))
             (declare (type u32 i last))
             (setq *sx-pos* (+ *sx-pos* 1))
             (when (> depth 200) (sx-fail i "the form nests too deep") (setq *sx-bad* 1))
             (loop
               (when (= *sx-bad* 1) (return nil))
               (let ((e (sx-read-one (+ depth 1))))
                 (declare (type u32 e))
                 (when (= e 0)
                   (sx-skip-blank)
                   (if (= (sx-peek) 41)
                       (setq *sx-pos* (+ *sx-pos* 1))
                       (progn (sx-fail i "a list has no end") (setq *sx-bad* 1)))
                   (return nil))
                 (if (= last 0) (setf (aref *sx-first* i) e) (setf (aref *sx-next* last) e))
                 (setq last e)))
             i))
          (t (sx-read-atom)))))

(defun sx-read (ea len pool)
  "read the LEN bytes of text at EA, its symbols' and strings' bytes kept at POOL (LEN bytes of room) -> a list
   node of the forms in it (0 when the text could not be read: said)"
  (declare (type u32 ea len pool))
  (setq *sx-count* 1 *sx-pos* ea *sx-end* (+ ea len) *sx-pool* pool *sx-line-now* 1 *sx-bad* 0)
  (let ((top (sx-new +sx-list+)) (last 0))
    (declare (type u32 top last))
    (loop
      (let ((e (sx-read-one 0)))
        (declare (type u32 e))
        (when (= e 0)
          (sx-skip-blank)
          (when (and (= *sx-bad* 0) (< *sx-pos* *sx-end*))
            (sx-fail top "a `)' too many") (setq *sx-bad* 1))
          (return nil))
        (if (= last 0) (setf (aref *sx-first* top) e) (setf (aref *sx-next* last) e))
        (setq last e)))
    (if (= *sx-bad* 1) 0 top)))
