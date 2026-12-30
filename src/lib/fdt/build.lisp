;;;; build.lisp - a machine's devicetree made from Lisp: nodes, properties, reg/ranges/interrupts, the blob
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine that boots a kernel with a devicetree (arm64, riscv64 and Power boards; Linux on the Switch's T210)
;;;; makes its tree when it starts, since some values are the run's (the memory's size, the command line):
;;;;
;;;;   (fdt-init #x10000 #x10000)                         ; once: 64 KiB of heap and of output
;;;;   (fdt-reset)
;;;;   (let* ((root +fdt-root+) (cpus (fdt-node root "cpus")) ...)
;;;;     (fdt-prop-cells root "#address-cells" 2)
;;;;     (fdt-prop-str (fdt-node-at root "memory" ram) "device_type" "memory")
;;;;     (fdt-reg (fdt-node-at root "memory" ram) ram ram-size)   ; 2 + 2 cells: the root's
;;;;     ...)
;;;;   (fdt-blob)                                         ; -> the size; the blob at *FDT-OUT*
;;;;
;;;; Names and string values are literals (they are put in the heap at run time); a value the run computes as text
;;;; is FDT-PROP-TEXT's (guest bytes). The forms that take addresses encode them in the cells the node's bus says
;;;; ([DTSPEC] 2.3.5: #address-cells and #size-cells of the parent, 2 and 1 when it says nothing): FDT-REG,
;;;; FDT-RANGES (2.3.8: the child's address in the node's own cells, the parent's in its parent's), and an address
;;;; that does not fit its cells is refused, named. FDT-INTERRUPTS checks the specifier's length against the
;;;; #interrupt-cells of the interrupt domain's root (2.4: the interrupt parent, explicit or the devicetree parent,
;;;; followed until a node with interrupt-controller or interrupt-map). The README of this folder has a whole
;;;; arm64 virt-like tree.

(in-package :lib.fdt)

;; (fdt-node parent "name"): PARENT's child NAME, made the last child when it is not there
(defmacro fdt-node (parent name)
  (let ((p (gensym "P")) (ea (gensym "EA")))
    `(let ((,p ,parent) (,ea (fdt-scratch-lit ,name)))
       (declare (type u32 ,p ,ea))
       (fdt-node-get ,p ,ea ,(length name)))))

(defun fdt-node-get (parent ea len)
  (declare (type u32 parent ea len))
  (let ((c (fdt-child parent ea len)))
    (declare (type u32 c))
    (if (/= c 0) c (fdt-node-add parent ea len))))

;; (fdt-node-at parent "name" addr): PARENT's child "name@ADDR", the unit address in lower-case hex without
;; leading zeros ([DTSPEC] 2.2.1: the first address of the node's reg)
(defmacro fdt-node-at (parent name addr)
  (let ((p (gensym "P")) (ea (gensym "EA")))
    `(let ((,p ,parent) (,ea (fdt-scratch-lit ,name)))
       (declare (type u32 ,p ,ea))
       (fdt-node-get ,p ,ea (fdt-unit-address (+ ,ea ,(length name)) ,addr)))))

(defun fdt-unit-address (at addr)
  "@ and ADDR in hex written at AT -> the name's whole length (from the scratch area's start)"
  (declare (type u32 at) (type u64 addr))
  (mem-write 8 at 64)
  (let ((digits 1) (x (ash addr -4)))
    (declare (type u32 digits) (type u64 x))
    (loop while (/= x 0) do (setq digits (+ digits 1) x (ash x -4)))
    (dotimes (i digits)
      (let ((d (ldb (byte 4 (* 4 (- digits i 1))) addr)))
        (declare (type u8 d))
        (mem-write 8 (+ at 1 i) (if (< d 10) (+ 48 d) (+ 87 d)))))
    (+ (- at *fdt-scratch*) 1 digits)))

(defun fdt-set (node name len)
  "the value just made (FDT-VAL-OPEN, LEN bytes) as NODE's property NAME (an id) -> the property, 0 on error"
  (declare (type u32 node name len))
  (if (fdt-failed) 0 (fdt-prop-set node name *fdt-val* len)))

(defmacro fdt-prop-empty (node name)
  (let ((id (gensym "ID")) (n (gensym "N")))
    `(let ((,n ,node) (,id (fdt-name-lit ,name)))
       (declare (type u32 ,id ,n))
       (fdt-val-open)
       (fdt-set ,n ,id 0))))

;; (fdt-prop-str node "name" "value"), (fdt-prop-strs node "name" "a" "b" ...): a string, a string list
(defmacro fdt-prop-strs (node name &rest strings)
  (let ((id (gensym "ID")) (n (gensym "N")))
    `(let ((,n ,node) (,id (fdt-name-lit ,name)))
       (declare (type u32 ,id ,n))
       (fdt-val-open)
       ,@(loop for s in strings
               collect `(progn ,@(loop for c across s collect `(fdt-val-u8 ,(char-code c))) (fdt-val-u8 0)))
       (fdt-set ,n ,id (fdt-val-close)))))

(defmacro fdt-prop-str (node name string)
  `(fdt-prop-strs ,node ,name ,string))

;; (fdt-prop-text node "name" ea len): the LEN guest bytes at EA and a NUL (a command line the run was given)
(defmacro fdt-prop-text (node name ea len)
  (let ((id (gensym "ID")) (n (gensym "N")) (e (gensym "E")) (l (gensym "L")))
    `(let ((,n ,node) (,e ,ea) (,l ,len) (,id (fdt-name-lit ,name)))
       (declare (type u32 ,id ,n ,e ,l))
       (fdt-val-open)
       (fdt-val-bytes ,e ,l)
       (fdt-val-u8 0)
       (fdt-set ,n ,id (fdt-val-close)))))

;; (fdt-prop-cells node "name" v...): 32-bit cells
(defmacro fdt-prop-cells (node name &rest cells)
  (let ((vs (loop for c in cells collect (gensym "C"))) (id (gensym "ID")) (n (gensym "N")))
    `(let ((,n ,node) ,@(mapcar #'list vs cells) (,id (fdt-name-lit ,name)))
       (declare (type u32 ,id ,n ,@vs))
       (fdt-val-open)
       ,@(mapcar (lambda (v) `(fdt-val-u32 ,v)) vs)
       (fdt-set ,n ,id (fdt-val-close)))))

(defmacro fdt-prop-u32-set (node name v) `(fdt-prop-cells ,node ,name ,v))

;; (fdt-prop-u64-set node "name" v): a 64-bit value, two cells ([DTSPEC] 2.2.4's <u64>)
(defmacro fdt-prop-u64-set (node name v)
  (let ((id (gensym "ID")) (n (gensym "N")) (x (gensym "X")))
    `(let ((,n ,node) (,x ,v) (,id (fdt-name-lit ,name)))
       (declare (type u32 ,id ,n) (type u64 ,x))
       (fdt-val-open)
       (fdt-val-u64 ,x)
       (fdt-set ,n ,id (fdt-val-close)))))

;; (fdt-prop-phandle node "name" target): <&target>, TARGET given a phandle when it has none
(defmacro fdt-prop-phandle (node name target)
  (let ((id (gensym "ID")) (n (gensym "N")) (ph (gensym "PH")))
    `(let ((,n ,node) (,ph (fdt-phandle-assign ,target)) (,id (fdt-name-lit ,name)))
       (declare (type u32 ,id ,n ,ph))
       (fdt-val-open)
       (fdt-val-u32 ,ph)
       (fdt-set ,n ,id (fdt-val-close)))))

(defun fdt-val-cells (v n node)
  "V as N cells, the high ones first; a V that does not fit N cells is refused (NODE named)"
  (declare (type u64 v) (type u32 n node))
  (when (or (and (= n 0) (/= v 0)) (and (= n 1) (> v #xFFFFFFFF)))
    (when (= *fdt-err* 0)
      (format t "fdt: the value 0x~1,'0X of node " v)
      (fdt-say-bytes (aref *node-name-ea* node) (aref *node-name-len* node))
      (format t " does not fit ~D cells~%" n))
    (fdt-fail fdt-e-value)
    (return-from fdt-val-cells nil))
  (dotimes (i n)
    (let ((k (- n i 1)))
      (declare (type u32 k))
      (fdt-val-u32 (cond ((= k 0) (ldb (byte 32 0) v)) ((= k 1) (ldb (byte 32 32) v)) (t 0)))))
  nil)

;; (fdt-reg node addr size ...): reg, each pair in the cells of NODE's parent; a last address alone has size 0
;; (the size of no cells, a CPU's reg under #size-cells 0)
(defmacro fdt-reg (node &rest pairs)
  (let ((vs (loop for p in pairs collect (gensym "V"))) (n (gensym "N")) (id (gensym "ID")) (ac (gensym "AC"))
        (sc (gensym "SC")))
    `(let ((,n ,node) ,@(mapcar #'list vs pairs))
       (declare (type u32 ,n) (type u64 ,@vs))
       (let ((,id (fdt-name-lit "reg")) (,ac (fdt-node-cells (aref *node-parent* ,n) 0))
             (,sc (fdt-node-cells (aref *node-parent* ,n) 1)))
         (declare (type u32 ,id ,ac ,sc))
         (fdt-val-open)
         ,@(loop for (a s) on vs by #'cddr collect `(progn (fdt-val-cells ,a ,ac ,n) (fdt-val-cells ,(or s 0) ,sc ,n)))
         (fdt-set ,n ,id (fdt-val-close))))))

;; (fdt-ranges node child parent size ...): ranges ([DTSPEC] 2.3.8), each triple: the child bus's address in
;; NODE's #address-cells, the parent bus's in its parent's, the size in NODE's #size-cells. (fdt-ranges node)
;; alone is the empty ranges: the same address space.
(defmacro fdt-ranges (node &rest triples)
  (let ((vs (loop for p in triples collect (gensym "V"))) (n (gensym "N")) (id (gensym "ID")) (cac (gensym "CAC"))
        (csc (gensym "CSC")) (pac (gensym "PAC")))
    `(let ((,n ,node) ,@(mapcar #'list vs triples))
       (declare (type u32 ,n) (type u64 ,@vs))
       (let ((,id (fdt-name-lit "ranges")) (,cac (fdt-node-cells ,n 0)) (,csc (fdt-node-cells ,n 1))
             (,pac (fdt-node-cells (aref *node-parent* ,n) 0)))
         (declare (type u32 ,id ,cac ,csc ,pac))
         (fdt-val-open)
         ,@(loop for (c p s) on vs by #'cdddr
                 collect `(progn (fdt-val-cells ,c ,cac ,n) (fdt-val-cells ,p ,pac ,n) (fdt-val-cells ,s ,csc ,n)))
         (fdt-set ,n ,id (fdt-val-close))))))

(defun fdt-interrupt-parent (n)
  "the root of N's interrupt domain ([DTSPEC] 2.4): N's interrupt parent (its interrupt-parent's phandle, else
   its devicetree parent), followed until a node with interrupt-controller or interrupt-map -> 0 when none"
  (declare (type u32 n))
  (let ((ip (fdt-name-lit "interrupt-parent")) (ic (fdt-name-lit "interrupt-controller"))
        (im (fdt-name-lit "interrupt-map")) (m n))
    (declare (type u32 ip ic im m))
    (dotimes (step 256)
      (let ((p (fdt-prop-find m ip)))
        (declare (type u32 p))
        (setq m (if (and (/= p 0) (= (aref *prop-len* p) 4))
                    (fdt-phandle-node (mem-read 32 (aref *prop-val* p)))
                    (aref *node-parent* m))))
      (when (= m 0) (return-from fdt-interrupt-parent 0))
      (when (or (/= (fdt-prop-find m ic) 0) (/= (fdt-prop-find m im) 0))
        (return-from fdt-interrupt-parent m)))
    0))

;; (fdt-interrupts node v...): interrupts, one or more specifiers of the domain's #interrupt-cells each
(defmacro fdt-interrupts (node &rest cells)
  (let ((vs (loop for c in cells collect (gensym "C"))) (n (gensym "N")) (id (gensym "ID")) (root (gensym "ROOT"))
        (per (gensym "PER")))
    `(let ((,n ,node) ,@(mapcar #'list vs cells))
       (declare (type u32 ,n ,@vs))
       (let* ((,id (fdt-name-lit "interrupts")) (,root (fdt-interrupt-parent ,n))
              (,per (if (= ,root 0) 0 (fdt-prop-u32 ,root (fdt-name-lit "#interrupt-cells") 0))))
         (declare (type u32 ,id ,root ,per))
         (if (or (= ,per 0) (/= (mod ,(length cells) ,per) 0))
             (fdt-interrupts-bad ,n ,(length cells) ,per)
             (progn
               (fdt-val-open)
               ,@(mapcar (lambda (v) `(fdt-val-u32 ,v)) vs)
               (fdt-set ,n ,id (fdt-val-close))))))))

(defun fdt-interrupts-bad (n count per)
  (declare (type u32 n count per))
  (when (= *fdt-err* 0)
    (host-write-string "fdt: interrupts of node ")
    (fdt-say-bytes (aref *node-name-ea* n) (aref *node-name-len* n))
    (format t ": ~D cells, and its interrupt domain's #interrupt-cells is ~D~%" count per))
  (fdt-fail fdt-e-value)
  0)

(defun fdt-memreserve (addr size)
  "a region the client program must not use ([DTSPEC] 5.3) -> T, NIL when the table is full"
  (declare (type u64 addr size))
  (fdt-rsv-add addr size))

(defun fdt-blob ()
  "the tree as a version 17 blob at *FDT-OUT* -> its size, 0 after an error (said)"
  (setq *fdt-version* 17 *fdt-pad* 0 *fdt-align* 0 *fdt-min-size* 0 *fdt-rsv-extra* 0)
  (if (and (not (fdt-failed)) (fdt-dtb-build)) *fdt-out-len* 0))
