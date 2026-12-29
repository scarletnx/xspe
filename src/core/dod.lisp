;;;; dod.lisp - Data-Oriented cons pools (#5939) and zero-cost lowerable Lisp idioms (#5940).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Build-time abstractions that expand to flat, statically typed arrays, inline shifts/masks,
;;;; switch jump tables, and tight typed loops with zero heap allocation, zero closures, and
;;;; zero runtime abstraction cost in lowered C99:
;;;;
;;;;   - DEFINE-CONS-POOL: per-pool typed DoD cons cells (0 = NIL / empty / overflow sentinel),
;;;;     automatic index width (u8 <= 255, u16 <= 65535, u32 > 65535), single-word packed backing
;;;;     array whenever (car-bits + idx-bits) <= 64 (1 load per hop) with split fallback > 64 bits,
;;;;     bump-first allocation with intrusive cdr-threaded freelist, explicit overflow latch,
;;;;     O(1) arena reset, O(1) cell free / tail-splice list free, in-place nreverse, materializing
;;;;     reverse, tailp, ldiff, and all 28 standard c[ad]{2,4}r 1-line inline macros.
;;;;
;;;;   - DEFINE-SOA / WITH-SOA-SLOTS: Structure-of-Arrays tables with flat contiguous per-field
;;;;     arrays (0 = invalid convention), zero-cost inline field accessors, and build-time slot
;;;;     substitution that lowers to the exact same C as hand-written parallel arrays.
;;;;
;;;;   - DO-BITS: iterate set bits of an integer mask via ctz + (m & (m - 1)), UB-free across
;;;;     all 64 bits including bit 63.
;;;;
;;;;   - MATCH-CASE / LET-UNPACK: zero-consing structural dispatch (tagged integer C switch,
;;;;     SoA tagged-node dispatch with per-arm lazy field loads, multi-scalar tuple dispatch)
;;;;     and fixed-arity destructuring over arrays, bitfields, SoA entries, and multiple values.
;;;;
;;;;   - Bitset set ops (1 instruction per u64 word + SIMD-friendly multi-word array ops):
;;;;     BITSET-UNION, BITSET-INTERSECTION, BITSET-DIFFERENCE, BITSET-EXCLUSIVE-OR,
;;;;     BITSET-SUBSET-P, BITSET-DISJOINT-P, BITSET-COUNT, BITSET-TEST, BITSET-SET, BITSET-CLEAR,
;;;;     plus multi-word BITSET-*-INTO, BITSET-SUBSET-WORDS-P, BITSET-DISJOINT-WORDS-P,
;;;;     BITSET-COUNT-WORDS, and DO-BITSET-WORDS.
;;;;
;;;; This file is no plan search's: areas that use it load XSPE_CORE_DOD (src/files.cmake).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-cons-pool *dod-cons-pools* find-cons-pool
            define-soa with-soa-slots *dod-soa-tables* find-soa-table
            do-bits
            match-case let-unpack
            bitset-union bitset-intersection bitset-difference bitset-exclusive-or
            bitset-subset-p bitset-disjoint-p bitset-count
            bitset-test bitset-set bitset-clear
            bitset-union-into bitset-intersection-into bitset-difference-into bitset-exclusive-or-into
            bitset-subset-words-p bitset-disjoint-words-p bitset-count-words do-bitset-words))

  ;;; ---- shared compile-time utilities ---------------------------------------------------------------

  (defvar *dod-cons-pools* nil
    "((key . plist) ...): metadata for pools declared with DEFINE-CONS-POOL.")

  (defvar *dod-soa-tables* nil
    "((key . plist) ...): metadata for SoA tables declared with DEFINE-SOA.")

  (defun dod-sym-key (sym)
    "Canonical registry key string for symbol SYM."
    (cond ((symbolp sym)
           (let ((pkg (symbol-package sym)))
             (if pkg
                 (format nil "~A::~A" (package-name pkg) (symbol-name sym))
                 (symbol-name sym))))
          ((stringp sym) (string-upcase sym))
          (t (error "dod: invalid registry key ~S" sym))))

  (defun dod-find-entry (table key)
    "Look up KEY in registry TABLE.
     Symbols match strictly by their home package and name (PKG::NAME);
     strings match PKG::NAME directly or, if unqualified, current package first then a unique bare name."
    (cond
      ((symbolp key)
       (cdr (assoc (dod-sym-key key) table :test #'string=)))
      ((stringp key)
       (let ((up (string-upcase key)))
         (or (cdr (assoc up table :test #'string=))
             (unless (search "::" up)
               (or (cdr (assoc (format nil "~A::~A" (package-name *package*) up) table :test #'string=))
                   (let ((hits (loop for (k . v) in table
                                     when (or (string= k up)
                                              (let ((pos (search "::" k)))
                                                (and pos (string= (subseq k (+ pos 2)) up))))
                                       collect v)))
                     (when (and hits (null (cdr hits)))
                       (car hits))))))))
      (t (error "dod: invalid registry key ~S" key))))

  (defun find-cons-pool (name)
    "Return metadata plist for cons pool NAME, or NIL."
    (dod-find-entry *dod-cons-pools* name))

  (defun find-soa-table (name)
    "Return metadata plist for SoA table NAME, or NIL."
    (dod-find-entry *dod-soa-tables* name))

  (defun dod-register-cons-pool (name plist)
    (let ((k (dod-sym-key name)))
      (setq *dod-cons-pools*
            (cons (cons k plist)
                  (remove k *dod-cons-pools* :key #'car :test #'string=)))
      k))

  (defun dod-register-soa-table (name plist)
    (let ((k (dod-sym-key name)))
      (setq *dod-soa-tables*
            (cons (cons k plist)
                  (remove k *dod-soa-tables* :key #'car :test #'string=)))
      k))

  (defun dod-resolve-cap (cap who)
    "Resolve capacity CAP (positive integer literal or defconstant symbol)."
    (let ((n (cond ((integerp cap) cap)
                   ((and (symbolp cap) (boundp cap)) (symbol-value cap))
                   (t (error "~A: capacity ~S must be a compile-time positive integer" who cap)))))
      (unless (and (integerp n) (>= n 1) (<= n #xFFFFFFFF))
        (error "~A: capacity ~S out of range 1..#xFFFFFFFF" who n))
      n))

  (defun dod-idx-bits (cap)
    "Smallest standard unsigned index bit width holding 0..CAP (0 = NIL sentinel)."
    (cond ((<= cap 255) 8)
          ((<= cap 65535) 16)
          (t 32)))

  (defun dod-type-info (type)
    "Return (values bits signed-p float-p canonical-type zero-init) for scalar type TYPE.
     BITS is NIL when TYPE is not a fixed-width packable integer (<= 64 bits)."
    (cond
      ((symbolp type)
       (let ((nm (symbol-name type)))
         (cond
           ((string= nm "U1")  (values 1  nil nil '(unsigned-byte 1)  0))
           ((string= nm "U2")  (values 2  nil nil '(unsigned-byte 2)  0))
           ((string= nm "U3")  (values 3  nil nil '(unsigned-byte 3)  0))
           ((string= nm "U4")  (values 4  nil nil '(unsigned-byte 4)  0))
           ((string= nm "U5")  (values 5  nil nil '(unsigned-byte 5)  0))
           ((string= nm "U6")  (values 6  nil nil '(unsigned-byte 6)  0))
           ((string= nm "U7")  (values 7  nil nil '(unsigned-byte 7)  0))
           ((string= nm "U8")  (values 8  nil nil '(unsigned-byte 8)  0))
           ((string= nm "U16") (values 16 nil nil '(unsigned-byte 16) 0))
           ((string= nm "U24") (values 24 nil nil '(unsigned-byte 24) 0))
           ((string= nm "U32") (values 32 nil nil '(unsigned-byte 32) 0))
           ((string= nm "U64") (values 64 nil nil '(unsigned-byte 64) 0))
           ((string= nm "S8")  (values 8  t   nil '(signed-byte 8)    0))
           ((string= nm "S16") (values 16 t   nil '(signed-byte 16)   0))
           ((string= nm "S32") (values 32 t   nil '(signed-byte 32)   0))
           ((string= nm "S64") (values 64 t   nil '(signed-byte 64)   0))
           ((or (string= nm "F32") (string= nm "SINGLE-FLOAT"))
            (values nil nil t 'single-float 0.0f0))
           ((or (string= nm "F64") (string= nm "DOUBLE-FLOAT"))
            (values nil nil t 'double-float 0.0d0))
           (t (values nil nil nil type 0)))))
      ((and (consp type) (symbolp (car type)) (consp (cdr type)) (integerp (cadr type)))
       (let ((head (symbol-name (car type)))
             (w (cadr type)))
         (cond
           ((and (string= head "UNSIGNED-BYTE") (>= w 1) (<= w 64))
            (values w nil nil (list 'unsigned-byte w) 0))
           ((and (string= head "SIGNED-BYTE") (>= w 1) (<= w 64))
            (values w t nil (list 'signed-byte w) 0))
           (t (values nil nil nil type 0)))))
      (t (values nil nil nil type 0))))

  (defun dod-word-bits (total-bits)
    "Smallest standard unsigned backing word width (8, 16, 32, or 64) holding TOTAL-BITS."
    (cond ((<= total-bits 8) 8)
          ((<= total-bits 16) 16)
          ((<= total-bits 32) 32)
          ((<= total-bits 64) 64)
          (t nil)))

  (defun dod-split-decls (body)
    "Split leading (DECLARE ...) forms from BODY -> (values decls forms)."
    (let ((decls nil) (rest body))
      (loop while (and (consp rest) (consp (car rest)) (eq (caar rest) 'declare))
            do (push (car rest) decls)
               (setq rest (cdr rest)))
      (values (nreverse decls) rest)))

  (defun dod-wildcard-p (sym)
    "True when SYM is a wildcard marker (_, OTHERWISE, or T)."
    (and (symbolp sym)
         (or (string= (symbol-name sym) "_")
             (eq sym 'otherwise)
             (eq sym t))))

  (defun dod-underscore-p (sym)
    "True when SYM is the discard wildcard _."
    (and (symbolp sym) (string= (symbol-name sym) "_")))

  (defun dod-const-name-p (sym)
    "True when SYM uses +CONSTANT+ earmuff naming (length >= 3, starts and ends with '+')."
    (and (symbolp sym)
         (let* ((s (symbol-name sym))
                (n (length s)))
           (and (>= n 3)
                (char= (char s 0) #\+)
                (char= (char s (- n 1)) #\+)))))

  (defun dod-binder-var-p (sym)
    "True when SYM is a valid lexical pattern variable (non-NIL, non-T, non-keyword, non-constant, non-+CONST+)."
    (and (symbolp sym)
         (not (null sym))
         (not (eq sym t))
         (not (keywordp sym))
         (not (constantp sym))
         (not (dod-const-name-p sym))))

  (defun dod-const-int (form)
    "If FORM is a compile-time integer constant (literal or defconstant), return (values val t)."
    (cond
      ((integerp form) (values form t))
      ((and (symbolp form) (not (keywordp form)) (constantp form) (boundp form))
       (let ((v (symbol-value form)))
         (if (integerp v) (values v t) (values nil nil))))
      (t (values nil nil))))

  (defun dod-intern (pkg fmt &rest args)
    (intern (apply #'format nil fmt args) pkg))

  (defun dod-maybe-bind (expr prefix)
    "If EXPR is a plain symbol, use it directly without a binding; otherwise bind a gensym."
    (if (symbolp expr)
        (values expr nil)
        (let ((g (gensym prefix)))
          (values g (list (list g expr))))))

  (defun dod-progn (forms)
    (cond ((null forms) nil)
          ((null (cdr forms)) (car forms))
          (t (cons 'progn forms))))

  (defun dod-pool-extract-car (w-expr car-bits idx-bits car-signed car-type)
    (let ((raw `(ldb (byte ,car-bits ,idx-bits) ,w-expr)))
      (if car-signed `(sext ,car-bits ,raw) `(the ,car-type ,raw))))

  (defun dod-expand-pool-set-car (cells-var cell val idx-type car-type word-bits word-type car-bits idx-bits cdr-mask)
    (let ((cg (gensym "C")) (vg (gensym "V")))
      `(let ((,cg ,cell) (,vg ,val))
         (declare (type ,idx-type ,cg) (type ,car-type ,vg))
         (when (/= ,cg 0)
           (setf (aref ,cells-var ,cg)
                 (ldb (byte ,word-bits 0)
                      (logior (logand (aref ,cells-var ,cg) ,cdr-mask)
                              (ash (the ,word-type (ldb (byte ,car-bits 0) ,vg))
                                   ,idx-bits)))))
         ,vg)))

  (defun dod-expand-pool-set-cdr (cells-var cell nxt idx-type word-bits idx-bits car-only-mask)
    (let ((cg (gensym "C")) (ng (gensym "N")))
      `(let ((,cg ,cell) (,ng ,nxt))
         (declare (type ,idx-type ,cg ,ng))
         (when (/= ,cg 0)
           (setf (aref ,cells-var ,cg)
                 (ldb (byte ,word-bits 0)
                      (logior (logand (aref ,cells-var ,cg) ,car-only-mask)
                              (ldb (byte ,idx-bits 0) ,ng)))))
         ,ng)))

  (defun dod-expand-pool-set-field (arr-var cell val idx-type val-type)
    (let ((cg (gensym "C")) (vg (gensym "V")))
      `(let ((,cg ,cell) (,vg ,val))
         (declare (type ,idx-type ,cg) (type ,val-type ,vg))
         (when (/= ,cg 0)
           (setf (aref ,arr-var ,cg) ,vg))
         ,vg)))

  (defun dod-expand-pool-push (fn-cons idx-type val head-place env)
    (multiple-value-bind (temps vals stores setter getter)
        (get-setf-expansion head-place env)
      (let ((vg (gensym "VAL"))
            (cg (gensym "CELL")))
        `(let* ((,vg ,val)
                ,@(mapcar #'list temps vals)
                (,cg (,fn-cons ,vg ,getter)))
           (declare (type ,idx-type ,cg))
           (when (/= ,cg 0)
             (let ((,(car stores) ,cg))
               ,setter))
           ,cg))))

  (defun dod-expand-pool-pop (fn-free packed-p cells-var car-var cdr-var
                              idx-type idx-bits car-type car-bits car-signed car-init word-type
                              head-place env)
    (multiple-value-bind (temps vals stores setter getter)
        (get-setf-expansion head-place env)
      (let ((cg (gensym "CELL")) (vg (gensym "VAL")) (ng (gensym "NXT")) (wg (gensym "W")))
        `(let* (,@(mapcar #'list temps vals)
                (,cg ,getter))
           (declare (type ,idx-type ,cg))
           (if (= ,cg 0)
               ,car-init
               ,(if packed-p
                    `(let* ((,wg (aref ,cells-var ,cg))
                            (,ng (the ,idx-type (ldb (byte ,idx-bits 0) ,wg)))
                            (,vg ,(dod-pool-extract-car wg car-bits idx-bits car-signed car-type)))
                       (declare (type ,word-type ,wg) (type ,idx-type ,ng) (type ,car-type ,vg))
                       (let ((,(car stores) ,ng)) ,setter)
                       (,fn-free ,cg)
                       ,vg)
                    `(let ((,vg (aref ,car-var ,cg))
                           (,ng (aref ,cdr-var ,cg)))
                       (declare (type ,car-type ,vg) (type ,idx-type ,ng))
                       (let ((,(car stores) ,ng)) ,setter)
                       (,fn-free ,cg)
                       ,vg)))))))

  (defun dod-expand-pool-dolist (packed-p cells-var car-var cdr-var
                                 idx-type idx-bits car-type car-bits car-signed word-type
                                 var head result body)
    (multiple-value-bind (decls forms) (dod-split-decls body)
      (let ((cur (gensym "CUR")) (nxt (gensym "NXT")) (wg (gensym "W")) (lbl (gensym "NEXT")))
        `(let ((,cur ,head))
           (declare (type ,idx-type ,cur))
           (block nil
             (tagbody
               ,lbl
               (when (= ,cur 0) (return ,result))
               ,(if packed-p
                    `(let* ((,wg (aref ,cells-var ,cur))
                            (,nxt (the ,idx-type (ldb (byte ,idx-bits 0) ,wg)))
                            (,var ,(dod-pool-extract-car wg car-bits idx-bits car-signed car-type)))
                       (declare (type ,word-type ,wg) (type ,idx-type ,nxt) (type ,car-type ,var))
                       ,@decls
                       (setq ,cur ,nxt)
                       ,@forms)
                    `(let ((,nxt (aref ,cdr-var ,cur))
                           (,var (aref ,car-var ,cur)))
                       (declare (type ,idx-type ,nxt) (type ,car-type ,var))
                       ,@decls
                       (setq ,cur ,nxt)
                       ,@forms))
               (go ,lbl)))))))

  (defparameter *dod-cxr-paths*
    '("AA" "AD" "DA" "DD"
      "AAA" "AAD" "ADA" "ADD" "DAA" "DAD" "DDA" "DDD"
      "AAAA" "AAAD" "AADA" "AADD" "ADAA" "ADAD" "ADDA" "ADDD"
      "DAAA" "DAAD" "DADA" "DADD" "DDAA" "DDAD" "DDDA" "DDDD"))

  (defun dod-expand-cxr (path mac-car mac-cdr cell)
    "Expand composite c[ad]{2,4}r access from right to left."
    (let ((form cell))
      (loop for i from (- (length path) 1) downto 0
            do (setq form (list (if (char= (char path i) #\A) mac-car mac-cdr) form)))
      form)))

;;; ====================================================================================================
;;; 1. DEFINE-CONS-POOL (#5939): Packed DoD cons cells with freelist and O(1) arena reset
;;; ====================================================================================================

(defmacro define-cons-pool (name &key car cap conc-name)
  "Declare a typed Data-Oriented cons pool NAME with element type CAR and capacity CAP.

   Slot 0 is NIL / empty / overflow sentinel; valid cell indices are 1..CAP.
   Index width is chosen automatically from CAP: u8 (<= 255), u16 (<= 65535), u32 (> 65535).
   When (car-bits + idx-bits) <= 64, car and cdr are packed into ONE single-word array
   (cdr in low idx-bits, car in high car-bits) for 1 memory load per list hop; wider or
   non-integer car types fall back cleanly to split car[] / cdr[] arrays.

   Emits:
     +<name>-cap+                 capacity constant
     (<p>cons car cdr)            shared defun: freelist-first, else bump, else ovf=1 & return 0
     (<p>free cell)               shared defun: O(1) push cell onto freelist
     (<p>free-list head)          shared defun: tail-splice list onto freelist (1 link write)
     (<p>nreverse head)           shared defun: O(N) in-place list reversal (0 allocations)
     (<p>reverse head)            shared defun: materializing non-destructive reversal (frees partial list and returns 0 on overflow)
     (<p>tailp sub list)          shared defun: zero-alloc integer-equality tail check
     (<p>ldiff list sub)          shared defun: single-pass prefix copy up to SUB (frees partial list and returns 0 on overflow)
     (<p>reset)                   shared defun: O(1) arena reset (next=0, free-head=0, ovf=0)
     (<p>null-p cell)             inline macro: (= cell 0)
     (<p>car cell) / (<p>cdr c)   inline macros: read car / cdr
     (<p>c[ad]{2,4}r cell)        inline macros: all 28 standard composite car/cdr accessors
     (<p>set-car c v) / set-cdr   inline macros: update car / cdr in place (no-op on cell 0)
     (<p>push val head-place)     inline macro: cons onto head-place (preserves head and returns 0 on overflow)
     (<p>pop head-place)          inline macro: unlink + free head cell, return car
     (do-<name>-list (v hd [res]) body...)  inline macro: 1-load-per-hop list walk
     (<p>used) / (<p>overflow-p)  inline macros: bump watermark / overflow latch"
  (unless car (error "define-cons-pool ~S: :car type is required" name))
  (unless cap (error "define-cons-pool ~S: :cap capacity is required" name))
  (let* ((pkg *package*)
         (n (dod-resolve-cap cap (format nil "define-cons-pool ~S" name)))
         (arr-len (+ n 1))
         (idx-bits (dod-idx-bits n))
         (idx-type (list 'unsigned-byte idx-bits))
         (pfx (if conc-name (string-upcase (string conc-name)) (format nil "~A-" (symbol-name name))))
         (cap-const   (dod-intern pkg "+~A-CAP+" (symbol-name name)))
         (next-var    (dod-intern pkg "*~ANEXT*" pfx))
         (free-var    (dod-intern pkg "*~AFREE-HEAD*" pfx))
         (ovf-var     (dod-intern pkg "*~AOVF*" pfx))
         (cells-var   (dod-intern pkg "*~ACELLS*" pfx))
         (car-var     (dod-intern pkg "*~ACAR*" pfx))
         (cdr-var     (dod-intern pkg "*~ACDR*" pfx))
         (fn-cons     (dod-intern pkg "~ACONS" pfx))
         (fn-free     (dod-intern pkg "~AFREE" pfx))
         (fn-freelist (dod-intern pkg "~AFREE-LIST" pfx))
         (fn-nrev     (dod-intern pkg "~ANREVERSE" pfx))
         (fn-rev      (dod-intern pkg "~AREVERSE" pfx))
         (fn-tailp    (dod-intern pkg "~ATAILP" pfx))
         (fn-ldiff    (dod-intern pkg "~ALDIFF" pfx))
         (fn-reset    (dod-intern pkg "~ARESET" pfx))
         (mac-nullp   (dod-intern pkg "~ANULL-P" pfx))
         (mac-car     (dod-intern pkg "~ACAR" pfx))
         (mac-cdr     (dod-intern pkg "~ACDR" pfx))
         (mac-scar    (dod-intern pkg "~ASET-CAR" pfx))
         (mac-scdr    (dod-intern pkg "~ASET-CDR" pfx))
         (mac-push    (dod-intern pkg "~APUSH" pfx))
         (mac-pop     (dod-intern pkg "~APOP" pfx))
         (mac-used    (dod-intern pkg "~AUSED" pfx))
         (mac-ovfp    (dod-intern pkg "~AOVERFLOW-P" pfx))
         (mac-dolist  (dod-intern pkg "DO-~A-LIST" (symbol-name name))))
    (multiple-value-bind (car-bits car-signed car-float car-type car-init)
        (dod-type-info car)
      (declare (ignore car-float))
      (let* ((packed-p (and (integerp car-bits) (<= (+ car-bits idx-bits) 64)))
             (word-bits (when packed-p (dod-word-bits (+ car-bits idx-bits))))
             (word-type (when packed-p (list 'unsigned-byte word-bits)))
             (cdr-mask (when packed-p (1- (ash 1 idx-bits))))
             (car-only-mask (when packed-p (ash (1- (ash 1 car-bits)) idx-bits))))
        (flet ((pack-word (v-expr tail-expr)
                 `(ldb (byte ,word-bits 0)
                       (logior (ldb (byte ,idx-bits 0) ,tail-expr)
                               (ash (the ,word-type (ldb (byte ,car-bits 0) ,v-expr)) ,idx-bits)))))
          `(progn
             (eval-when (:compile-toplevel :load-toplevel :execute)
               (dod-register-cons-pool
                ',name
                (list :name ',name :cap ,n :idx-bits ,idx-bits :idx-type ',idx-type
                      :car-type ',car-type :car-bits ,car-bits :car-signed ,car-signed
                      :packed-p ,packed-p :word-bits ,word-bits)))

             (defconstant ,cap-const ,n)

             ,@(if packed-p
                   `((declaim (type (simple-array ,word-type (,arr-len)) ,cells-var))
                     (defvar ,cells-var (make-array ,arr-len :element-type ',word-type :initial-element 0)))
                   `((declaim (type (simple-array ,car-type (,arr-len)) ,car-var)
                              (type (simple-array ,idx-type (,arr-len)) ,cdr-var))
                     (defvar ,car-var (make-array ,arr-len :element-type ',car-type :initial-element ,car-init))
                     (defvar ,cdr-var (make-array ,arr-len :element-type ',idx-type :initial-element 0))))

             (declaim (type ,idx-type ,next-var ,free-var)
                      (type (unsigned-byte 8) ,ovf-var))
             (defvar ,next-var 0)
             (defvar ,free-var 0)
             (defvar ,ovf-var 0)

             ;; 1-line inline macros (zero call-site bloat)
             (defmacro ,mac-nullp (cell) (list '= cell 0))
             (defmacro ,mac-used () ',next-var)
             (defmacro ,mac-ovfp () (list '/= ',ovf-var 0))

             ,@(if packed-p
                   `((defmacro ,mac-car (cell)
                       (dod-pool-extract-car (list 'aref ',cells-var cell)
                                             ,car-bits ,idx-bits ,car-signed ',car-type))
                     (defmacro ,mac-cdr (cell)
                       (list 'the ',idx-type (list 'ldb (list 'byte ,idx-bits 0) (list 'aref ',cells-var cell))))
                     (defmacro ,mac-scar (cell val)
                       (dod-expand-pool-set-car ',cells-var cell val ',idx-type ',car-type
                                                ,word-bits ',word-type ,car-bits ,idx-bits ,cdr-mask))
                     (defmacro ,mac-scdr (cell nxt)
                       (dod-expand-pool-set-cdr ',cells-var cell nxt ',idx-type
                                                ,word-bits ,idx-bits ,car-only-mask)))
                   `((defmacro ,mac-car (cell) (list 'aref ',car-var cell))
                     (defmacro ,mac-cdr (cell) (list 'aref ',cdr-var cell))
                     (defmacro ,mac-scar (cell val)
                       (dod-expand-pool-set-field ',car-var cell val ',idx-type ',car-type))
                     (defmacro ,mac-scdr (cell nxt)
                       (dod-expand-pool-set-field ',cdr-var cell nxt ',idx-type ',idx-type))))

             ;; All 28 standard c[ad]{2,4}r 1-line inline macros (zero C output unless called)
             ,@(loop for path in *dod-cxr-paths*
                     collect `(defmacro ,(dod-intern pkg "~AC~AR" pfx path) (cell)
                                (dod-expand-cxr ,path ',mac-car ',mac-cdr cell)))

             ;; Shared small defuns (one copy per pool)
             (defun ,fn-reset ()
               (setq ,next-var 0 ,free-var 0 ,ovf-var 0)
               nil)

             (defun ,fn-cons (v tail)
               (declare (type ,car-type v) (type ,idx-type tail))
               (let ((cell 0))
                 (declare (type ,idx-type cell))
                 (cond
                   ((/= ,free-var 0)
                    (setq cell ,free-var)
                    (setq ,free-var (,mac-cdr cell)))
                   ((< ,next-var ,cap-const)
                    (setq ,next-var (ldb (byte ,idx-bits 0) (+ ,next-var 1)))
                    (setq cell ,next-var))
                   (t
                    (setq ,ovf-var 1)
                    (return-from ,fn-cons (the ,idx-type 0))))
                 ,(if packed-p
                      `(setf (aref ,cells-var cell) ,(pack-word 'v 'tail))
                      `(progn (setf (aref ,car-var cell) v)
                              (setf (aref ,cdr-var cell) tail)))
                 cell))

             (defun ,fn-free (cell)
               (declare (type ,idx-type cell))
               (when (/= cell 0)
                 (,mac-scdr cell ,free-var)
                 (setq ,free-var cell))
               nil)

             (defun ,fn-freelist (head)
               (declare (type ,idx-type head))
               (when (/= head 0)
                 (let ((cur head))
                   (declare (type ,idx-type cur))
                   (loop
                     (let ((nxt (,mac-cdr cur)))
                       (declare (type ,idx-type nxt))
                       (when (= nxt 0)
                         (,mac-scdr cur ,free-var)
                         (setq ,free-var head)
                         (return))
                       (setq cur nxt)))))
               nil)

             (defun ,fn-nrev (head)
               (declare (type ,idx-type head))
               (let ((prev 0) (cur head))
                 (declare (type ,idx-type prev cur))
                 (loop while (/= cur 0)
                       do (let ((nxt (,mac-cdr cur)))
                            (declare (type ,idx-type nxt))
                            (,mac-scdr cur prev)
                            (setq prev cur cur nxt)))
                 prev))

             (defun ,fn-rev (head)
               (declare (type ,idx-type head))
               (let ((cur head) (acc 0))
                 (declare (type ,idx-type cur acc))
                 (loop while (/= cur 0)
                       do (let ((cell (,fn-cons (,mac-car cur) acc)))
                            (declare (type ,idx-type cell))
                            (when (= cell 0)
                              (,fn-freelist acc)
                              (return-from ,fn-rev (the ,idx-type 0)))
                            (setq acc cell cur (,mac-cdr cur))))
                 acc))

             (defun ,fn-tailp (sub head)
               (declare (type ,idx-type sub head))
               (let ((cur head))
                 (declare (type ,idx-type cur))
                 (loop
                   (when (= cur sub) (return t))
                   (when (= cur 0) (return nil))
                   (setq cur (,mac-cdr cur)))))

             (defun ,fn-ldiff (head sub)
               (declare (type ,idx-type head sub))
               (let ((cur head) (out-hd 0) (out-tl 0))
                 (declare (type ,idx-type cur out-hd out-tl))
                 (loop while (and (/= cur 0) (/= cur sub))
                       do (let ((cell (,fn-cons (,mac-car cur) 0)))
                            (declare (type ,idx-type cell))
                            (when (= cell 0)
                              (,fn-freelist out-hd)
                              (return-from ,fn-ldiff (the ,idx-type 0)))
                            (if (= out-tl 0)
                                (setq out-hd cell)
                                (,mac-scdr out-tl cell))
                            (setq out-tl cell cur (,mac-cdr cur))))
                 out-hd))

             (defmacro ,mac-push (val head-place &environment env)
               (dod-expand-pool-push ',fn-cons ',idx-type val head-place env))

             (defmacro ,mac-pop (head-place &environment env)
               (dod-expand-pool-pop ',fn-free ,packed-p ',cells-var ',car-var ',cdr-var
                                    ',idx-type ,idx-bits ',car-type ,car-bits ,car-signed ,car-init ',word-type
                                    head-place env))

             (defmacro ,mac-dolist ((var head &optional result) &body body)
               (dod-expand-pool-dolist ,packed-p ',cells-var ',car-var ',cdr-var
                                       ',idx-type ,idx-bits ',car-type ,car-bits ,car-signed ',word-type
                                       var head result body))))))))

;;; ====================================================================================================
;;; 2. DEFINE-SOA & WITH-SOA-SLOTS (#5940): Contiguous per-field arrays with zero-cost slot syntax
;;; ====================================================================================================

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dod-drop-bindings (subst names)
    "Return SUBST with every symbol in NAMES removed (lexical shadowing)."
    (if (null names)
        subst
        (remove-if (lambda (pair) (member (car pair) names :test #'eq)) subst)))

  (defun dod-lambda-param-names (ll)
    "Collect every variable name bound by a normal or destructuring lambda list LL."
    (let ((out nil))
      (labels ((walk (x)
                 (cond
                   ((null x) nil)
                   ((symbolp x)
                    (unless (member x '(&optional &rest &body &key &aux &whole
                                        &allow-other-keys &environment))
                      (push x out)))
                   ((consp x)
                    (let ((p x) (state nil))
                      (loop while (consp p)
                            do (let ((e (car p)))
                                 (cond
                                   ((member e '(&optional &key &aux))
                                    (setq state e))
                                   ((member e '(&rest &body &whole &environment &allow-other-keys))
                                    nil)
                                   ((and (consp e) (member state '(&optional &key &aux)))
                                    (let ((v (car e)))
                                      (if (and (eq state '&key) (consp v))
                                          (walk (cadr v))
                                          (walk v)))
                                    (when (cddr e) (walk (caddr e))))
                                   (t (walk e))))
                               (setq p (cdr p)))
                      (when (and p (symbolp p))
                        (push p out)))))))
        (walk ll)
        out)))

  (defun dod-mentions-subst-p (form subst)
    "Return the first slot symbol in SUBST that appears anywhere inside FORM, or NIL."
    (cond
      ((symbolp form) (and (assoc form subst :test #'eq) form))
      ((consp form) (or (dod-mentions-subst-p (car form) subst)
                        (dod-mentions-subst-p (cdr form) subst)))
      (t nil)))

  (defparameter *dod-soa-reserved-fields*
    '("COUNT" "OVF" "ALLOC" "RESET" "OVERFLOW-P"))

  (defparameter *dod-loop-keywords*
    '("WHILE" "UNTIL" "DO" "REPEAT" "WHEN" "UNLESS" "AND" "ELSE" "END"
      "FINALLY" "INITIALLY" "FOR" "AS" "FROM" "TO" "BELOW" "ABOVE"
      "DOWNTO" "UPTO" "BY" "=" "THEN" "IN" "ON" "ACROSS" "COLLECT"
      "SUM" "COUNT" "MAXIMIZE" "MINIMIZE" "INTO" "WITH" "RETURN"
      "ALWAYS" "NEVER" "THEREIS" "APPEND" "NCONC"))

  (defparameter *dod-pass-through-ops*
    '(if when unless and or progn prog1 prog2 return values
      multiple-value-call multiple-value-prog1 multiple-value-list nth-value
      catch throw unwind-protect progv))

  (defun dod-subst-place (place subst &optional env local-macros (depth 0))
    "Substitute slot references inside a SETF/INCF/DECF target place."
    (cond
      ((symbolp place)
       (let ((hit (assoc place subst :test #'eq)))
         (if hit (cdr hit) place)))
      ((consp place)
       (cons (car place)
             (mapcar (lambda (x) (dod-subst-form x subst env local-macros depth)) (cdr place))))
      (t place)))

  (defun dod-subst-form (form subst &optional env local-macros (depth 0))
    "Walk FORM and replace unshadowed slot symbols in SUBST with their backing (AREF ...) forms.
     Handles CL special operators and standard binding forms directly, macroexpands other macros
     via MACROEXPAND-1 so their lexical bindings shadow slots accurately, and refuses local
     macrolets or unknown special operators that mention a bound slot."
    (cond
      ((null subst) form)
      ((symbolp form)
       (let ((hit (assoc form subst :test #'eq)))
         (if hit (cdr hit) form)))
      ((atom form) form)
      ((consp (car form))
       (cons (dod-subst-form (car form) subst env local-macros depth)
             (mapcar (lambda (x) (dod-subst-form x subst env local-macros depth)) (cdr form))))
      (t
       (let ((op (car form)) (args (cdr form)))
         (cond
           ((member op '(quote declare go load-time-value) :test #'eq) form)
           ((eq op 'function)
            (if (and (consp args) (consp (car args)) (eq (caar args) 'lambda))
                (list 'function (dod-subst-form (car args) subst env local-macros depth))
                form))
           ((eq op 'the)
            (list 'the (car args) (dod-subst-form (cadr args) subst env local-macros depth)))
           ((eq op 'locally)
            (multiple-value-bind (decls body) (dod-split-decls args)
              `(locally ,@decls
                 ,@(mapcar (lambda (f) (dod-subst-form f subst env local-macros depth)) body))))
           ((eq op 'eval-when)
            `(eval-when ,(car args)
               ,@(mapcar (lambda (f) (dod-subst-form f subst env local-macros depth)) (cdr args))))
           ((eq op 'setq)
            (let ((out nil) (p args))
              (loop while (consp p)
                    do (let* ((v (car p))
                              (e (dod-subst-form (cadr p) subst env local-macros depth))
                              (hit (assoc v subst :test #'eq)))
                         (push (if hit (list 'setf (cdr hit) e) (list 'setq v e)) out)
                         (setq p (cddr p))))
              (dod-progn (nreverse out))))
           ((eq op 'psetq)
            (let ((pairs nil) (any-slot nil) (p args))
              (loop while (consp p)
                    do (let ((v (car p))
                             (e (dod-subst-form (cadr p) subst env local-macros depth)))
                         (when (assoc v subst :test #'eq) (setq any-slot t))
                         (push (cons v e) pairs)
                         (setq p (cddr p))))
              (setq pairs (nreverse pairs))
              (if (not any-slot)
                  (cons 'psetq (loop for (v . e) in pairs collect v collect e))
                  (let ((binds nil) (sets nil))
                    (dolist (pr pairs)
                      (let* ((v (car pr))
                             (e (cdr pr))
                             (g (gensym "PSQ"))
                             (hit (assoc v subst :test #'eq)))
                        (push (list g e) binds)
                        (push (if hit (list 'setf (cdr hit) g) (list 'setq v g)) sets)))
                    `(let ,(nreverse binds) ,@(nreverse sets) nil)))))
           ((member op '(setf psetf) :test #'eq)
            (let ((pairs nil) (p args))
              (loop while (consp p)
                    do (push (dod-subst-place (car p) subst env local-macros depth) pairs)
                       (push (dod-subst-form (cadr p) subst env local-macros depth) pairs)
                       (setq p (cddr p)))
              (cons op (nreverse pairs))))
           ((member op '(incf decf) :test #'eq)
            (list* op (dod-subst-place (car args) subst env local-macros depth)
                   (mapcar (lambda (x) (dod-subst-form x subst env local-macros depth)) (cdr args))))
           ((eq op 'rotatef)
            (cons 'rotatef (mapcar (lambda (p) (dod-subst-place p subst env local-macros depth)) args)))
           ((eq op 'shiftf)
            (let ((places (butlast args))
                  (val (car (last args))))
              `(shiftf ,@(mapcar (lambda (p) (dod-subst-place p subst env local-macros depth)) places)
                       ,(dod-subst-form val subst env local-macros depth))))
           ((eq op 'let)
            (let* ((binds (car args))
                   (new-binds (mapcar (lambda (b)
                                        (if (consp b)
                                            (list (car b) (dod-subst-form (cadr b) subst env local-macros depth))
                                            b))
                                      binds))
                   (names (mapcar (lambda (b) (if (consp b) (car b) b)) binds))
                   (inner (dod-drop-bindings subst names)))
              (multiple-value-bind (decls body) (dod-split-decls (cdr args))
                `(let ,new-binds ,@decls
                   ,@(mapcar (lambda (f) (dod-subst-form f inner env local-macros depth)) body)))))
           ((eq op 'let*)
            (let ((cur subst) (new-binds nil))
              (dolist (b (car args))
                (if (consp b)
                    (progn
                      (push (list (car b) (dod-subst-form (cadr b) cur env local-macros depth)) new-binds)
                      (setq cur (dod-drop-bindings cur (list (car b)))))
                    (progn
                      (push b new-binds)
                      (setq cur (dod-drop-bindings cur (list b))))))
              (multiple-value-bind (decls body) (dod-split-decls (cdr args))
                `(let* ,(nreverse new-binds) ,@decls
                   ,@(mapcar (lambda (f) (dod-subst-form f cur env local-macros depth)) body)))))
           ((eq op 'do)
            (let* ((specs (car args))
                   (end-cl (cadr args))
                   (names (mapcar (lambda (s) (if (consp s) (car s) s)) specs))
                   (inner (dod-drop-bindings subst names))
                   (new-specs (mapcar (lambda (s)
                                        (if (consp s)
                                            (let ((v (car s))
                                                  (init (when (cdr s)
                                                          (list (dod-subst-form (cadr s) subst env local-macros depth))))
                                                  (step (when (cddr s)
                                                          (list (dod-subst-form (caddr s) inner env local-macros depth)))))
                                              `(,v ,@init ,@step))
                                            s))
                                      specs))
                   (new-end (mapcar (lambda (f) (dod-subst-form f inner env local-macros depth)) end-cl)))
              (multiple-value-bind (decls body) (dod-split-decls (cddr args))
                `(do ,new-specs ,new-end ,@decls
                   ,@(mapcar (lambda (f) (dod-subst-form f inner env local-macros depth)) body)))))
           ((eq op 'do*)
            (let* ((specs (car args))
                   (end-cl (cadr args))
                   (cur subst)
                   (inited nil))
              (dolist (s specs)
                (if (consp s)
                    (let ((v (car s))
                          (init (when (cdr s)
                                  (list (dod-subst-form (cadr s) cur env local-macros depth)))))
                      (push (list v init (cddr s)) inited)
                      (setq cur (dod-drop-bindings cur (list v))))
                    (progn
                      (push (list s nil nil) inited)
                      (setq cur (dod-drop-bindings cur (list s))))))
              (let ((new-specs (mapcar (lambda (item)
                                         (let ((v (first item))
                                               (init (second item))
                                               (step-rest (third item)))
                                           (if (or init step-rest)
                                               `(,v ,@init
                                                 ,@(when step-rest
                                                     (list (dod-subst-form (car step-rest) cur env local-macros depth))))
                                               v)))
                                       (nreverse inited)))
                    (new-end (mapcar (lambda (f) (dod-subst-form f cur env local-macros depth)) end-cl)))
                (multiple-value-bind (decls body) (dod-split-decls (cddr args))
                  `(do* ,new-specs ,new-end ,@decls
                     ,@(mapcar (lambda (f) (dod-subst-form f cur env local-macros depth)) body))))))
           ((member op '(dotimes dolist do-bits) :test #'eq)
            (let* ((spec (car args))
                   (var (car spec))
                   (expr (dod-subst-form (cadr spec) subst env local-macros depth))
                   (inner (dod-drop-bindings subst (list var)))
                   (res (when (cddr spec) (list (dod-subst-form (caddr spec) inner env local-macros depth)))))
              (multiple-value-bind (decls body) (dod-split-decls (cdr args))
                `(,op (,var ,expr ,@res) ,@decls
                   ,@(mapcar (lambda (f) (dod-subst-form f inner env local-macros depth)) body)))))
           ((eq op 'do-bitset-words)
            (let* ((spec (car args))
                   (var (car spec))
                   (arr (dod-subst-form (cadr spec) subst env local-macros depth))
                   (nw  (dod-subst-form (caddr spec) subst env local-macros depth))
                   (inner (dod-drop-bindings subst (list var)))
                   (res (when (cdddr spec) (list (dod-subst-form (cadddr spec) inner env local-macros depth)))))
              (multiple-value-bind (decls body) (dod-split-decls (cdr args))
                `(do-bitset-words (,var ,arr ,nw ,@res) ,@decls
                   ,@(mapcar (lambda (f) (dod-subst-form f inner env local-macros depth)) body)))))
           ((eq op 'multiple-value-bind)
            (let* ((vars (car args))
                   (expr (dod-subst-form (cadr args) subst env local-macros depth))
                   (inner (dod-drop-bindings subst vars)))
              (multiple-value-bind (decls body) (dod-split-decls (cddr args))
                `(multiple-value-bind ,vars ,expr ,@decls
                   ,@(mapcar (lambda (f) (dod-subst-form f inner env local-macros depth)) body)))))
           ((eq op 'multiple-value-setq)
            (let* ((vars (car args))
                   (expr (dod-subst-form (cadr args) subst env local-macros depth)))
              (if (some (lambda (v) (assoc v subst :test #'eq)) vars)
                  (let* ((gs (mapcar (lambda (v) (declare (ignore v)) (gensym "MV")) vars))
                         (sets (mapcar (lambda (v g)
                                         (let ((hit (assoc v subst :test #'eq)))
                                           (if hit (list 'setf (cdr hit) g) (list 'setq v g))))
                                       vars gs)))
                    `(multiple-value-bind ,gs ,expr ,@sets ,(car gs)))
                  `(multiple-value-setq ,vars ,expr))))
           ((eq op 'destructuring-bind)
            (let* ((ll (car args))
                   (expr (dod-subst-form (cadr args) subst env local-macros depth))
                   (inner (dod-drop-bindings subst (dod-lambda-param-names ll))))
              (multiple-value-bind (decls body) (dod-split-decls (cddr args))
                `(destructuring-bind ,ll ,expr ,@decls
                   ,@(mapcar (lambda (f) (dod-subst-form f inner env local-macros depth)) body)))))
           ((member op '(case ecase ccase) :test #'eq)
            `(,op ,(dod-subst-form (car args) subst env local-macros depth)
                  ,@(mapcar (lambda (cl)
                              (cons (car cl)
                                    (mapcar (lambda (f) (dod-subst-form f subst env local-macros depth)) (cdr cl))))
                            (cdr args))))
           ((eq op 'cond)
            `(cond ,@(mapcar (lambda (cl)
                               (mapcar (lambda (f) (dod-subst-form f subst env local-macros depth)) cl))
                             args)))
           ((member op '(block return-from) :test #'eq)
            `(,op ,(car args)
                  ,@(mapcar (lambda (f) (dod-subst-form f subst env local-macros depth)) (cdr args))))
           ((eq op 'tagbody)
            `(tagbody ,@(mapcar (lambda (x)
                                  (if (consp x) (dod-subst-form x subst env local-macros depth) x))
                                args)))
           ((eq op 'lambda)
            (let ((inner (dod-drop-bindings subst (dod-lambda-param-names (car args)))))
              (multiple-value-bind (decls body) (dod-split-decls (cdr args))
                `(lambda ,(car args) ,@decls
                   ,@(mapcar (lambda (f) (dod-subst-form f inner env local-macros depth)) body)))))
           ((member op '(flet labels) :test #'eq)
            (let ((defs (mapcar (lambda (d)
                                  (let ((inner (dod-drop-bindings subst (dod-lambda-param-names (cadr d)))))
                                    (multiple-value-bind (decls body) (dod-split-decls (cddr d))
                                      `(,(car d) ,(cadr d) ,@decls
                                         ,@(mapcar (lambda (f) (dod-subst-form f inner env local-macros depth)) body)))))
                                (car args))))
              (multiple-value-bind (decls body) (dod-split-decls (cdr args))
                `(,op ,defs ,@decls
                   ,@(mapcar (lambda (f) (dod-subst-form f subst env local-macros depth)) body)))))
           ((eq op 'symbol-macrolet)
            (let* ((snames (mapcar #'car (car args)))
                   (inner (dod-drop-bindings subst snames)))
              (multiple-value-bind (decls body) (dod-split-decls (cdr args))
                `(symbol-macrolet ,(car args) ,@decls
                   ,@(mapcar (lambda (f) (dod-subst-form f inner env local-macros depth)) body)))))
           ((eq op 'macrolet)
            (let ((mnames (append (mapcar #'car (car args)) local-macros)))
              (multiple-value-bind (decls body) (dod-split-decls (cdr args))
                `(macrolet ,(car args) ,@decls
                   ,@(mapcar (lambda (f) (dod-subst-form f subst env mnames depth)) body)))))
           ((eq op 'with-soa-slots)
            (let* ((specs (car args))
                   (target (cadr args))
                   (locals (mapcar (lambda (s) (if (consp s) (car s) s)) specs))
                   (inner (dod-drop-bindings subst locals)))
              `(with-soa-slots ,specs (,(car target) ,(dod-subst-form (cadr target) subst env local-macros depth))
                 ,@(mapcar (lambda (f) (dod-subst-form f inner env local-macros depth)) (cddr args)))))
           ((eq op 'loop)
            (let ((cur subst) (out nil) (expect-bind nil))
              (dolist (item args)
                (cond
                  (expect-bind
                   (setq expect-bind nil)
                   (when (symbolp item)
                     (setq cur (dod-drop-bindings cur (list item))))
                   (push item out))
                  ((and (symbolp item) (member (symbol-name item) *dod-loop-keywords* :test #'string=))
                   (when (member (symbol-name item) '("FOR" "AS" "WITH" "INTO") :test #'string=)
                     (setq expect-bind t))
                   (push item out))
                  (t (push (dod-subst-form item cur env local-macros depth) out))))
              (cons 'loop (nreverse out))))
           ((member op *dod-pass-through-ops* :test #'eq)
            (cons op (mapcar (lambda (x) (dod-subst-form x subst env local-macros depth)) args)))
           ((member op local-macros :test #'eq)
            (let ((hit (dod-mentions-subst-p args subst)))
              (if hit
                  (error "with-soa-slots: cannot safely substitute slot ~S inside local macrolet ~S" hit op)
                  form)))
           ((and (symbolp op) (macro-function op env))
            (when (>= depth 64)
              (error "with-soa-slots: macroexpansion depth limit exceeded for ~S" op))
            (multiple-value-bind (exp expanded-p) (macroexpand-1 form env)
              (if expanded-p
                  (dod-subst-form exp subst env local-macros (+ depth 1))
                  (cons op (mapcar (lambda (x) (dod-subst-form x subst env local-macros depth)) args)))))
           ((and (symbolp op) (special-operator-p op))
            (let ((hit (dod-mentions-subst-p args subst)))
              (if hit
                  (error "with-soa-slots: unsupported special operator ~S referencing slot ~S" op hit)
                  form)))
           (t
            (cons op (mapcar (lambda (x) (dod-subst-form x subst env local-macros depth)) args)))))))))

(defmacro define-soa (name-or-spec cap &rest fields)
  "Declare a Structure-of-Arrays table with flat contiguous per-field arrays and 0 = invalid sentinel.

   Syntax:
     (define-soa NAME CAP (field1 type1 [init1]) (field2 type2 [init2]) ...)
     (define-soa (NAME &key conc-name (zero-invalid t)) CAP (field type [init]) ...)

   Emits:
     +<name>-cap+             capacity constant
     *<p><field>*             flat (simple-array type (len)) per field
     (<p><field> idx)         inline macro -> (aref *<p><field>* idx) (works with SETF/INCF/DECF)
     (<p>alloc)               shared defun: bump allocation (1..cap when zero-invalid, else 0..cap-1)
     (<p>reset)               shared defun: O(1) arena reset (resets count and overflow latch
                              without zeroing backing field arrays; callers initialize fields
                              after (<p>alloc))
     (<p>count)               inline macro: allocated entry count
     (<p>overflow-p)          inline macro: non-nil when overflow latched"
  (let* ((pkg *package*)
         (spec-p (consp name-or-spec))
         (name (if spec-p (car name-or-spec) name-or-spec))
         (opts (if spec-p (cdr name-or-spec) nil))
         (conc-opt (getf opts :conc-name))
         (zero-inv (getf opts :zero-invalid t))
         (n (dod-resolve-cap cap (format nil "define-soa ~S" name)))
         (arr-len (if zero-inv (+ n 1) n))
         (idx-bits (dod-idx-bits (if zero-inv n (max 1 (- n 1)))))
         (idx-type (list 'unsigned-byte idx-bits))
         (cnt-bits (dod-idx-bits n))
         (cnt-type (list 'unsigned-byte cnt-bits))
         (pfx (if conc-opt (string-upcase (string conc-opt)) (format nil "~A-" (symbol-name name))))
         (cap-const (dod-intern pkg "+~A-CAP+" (symbol-name name)))
         (cnt-var   (dod-intern pkg "*~ACOUNT*" pfx))
         (ovf-var   (dod-intern pkg "*~AOVF*" pfx))
         (fn-alloc  (dod-intern pkg "~AALLOC" pfx))
         (fn-reset  (dod-intern pkg "~ARESET" pfx))
         (mac-cnt   (dod-intern pkg "~ACOUNT" pfx))
         (mac-ovfp  (dod-intern pkg "~AOVERFLOW-P" pfx))
         (field-meta nil)
         (field-forms nil))
    (dolist (f fields)
      (unless (and (consp f) (>= (length f) 2))
        (error "define-soa ~S: field spec ~S must be (name type [init])" name f))
      (let* ((fname (car f))
             (ftype-raw (cadr f))
             (has-init (cddr f)))
        (unless (symbolp fname)
          (error "define-soa ~S: field name ~S must be a symbol" name fname))
        (when (member (symbol-name fname) *dod-soa-reserved-fields* :test #'string=)
          (error "define-soa ~S: field name ~S is reserved (collides with table metadata/ops)" name fname))
        (when (find (symbol-name fname) field-meta :key (lambda (e) (symbol-name (car e))) :test #'string=)
          (error "define-soa ~S: duplicate field name ~S" name fname))
        (multiple-value-bind (bits signed flt ctype zero-init)
            (dod-type-info ftype-raw)
          (declare (ignore bits signed flt))
          (let ((init (if has-init (caddr f) zero-init))
                (avar (dod-intern pkg "*~A~A*" pfx (symbol-name fname)))
                (acc  (dod-intern pkg "~A~A" pfx (symbol-name fname))))
            (push (list fname avar ctype init acc) field-meta)
            (push `(declaim (type (simple-array ,ctype (,arr-len)) ,avar)) field-forms)
            (push `(defvar ,avar (make-array ,arr-len :element-type ',ctype :initial-element ,init)) field-forms)
            (push `(defmacro ,acc (idx) (list 'aref ',avar idx)) field-forms)))))
    (setq field-meta (nreverse field-meta)
          field-forms (nreverse field-forms))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (dod-register-soa-table
          ',name
          (list :name ',name :cap ,n :arr-len ,arr-len :zero-invalid ,zero-inv
                :idx-bits ,idx-bits :idx-type ',idx-type :conc ,pfx
                :fields ',field-meta)))
       (defconstant ,cap-const ,n)
       ,@field-forms
       (declaim (type ,cnt-type ,cnt-var)
                (type (unsigned-byte 8) ,ovf-var))
       (defvar ,cnt-var 0)
       (defvar ,ovf-var 0)
       (defmacro ,mac-cnt () ',cnt-var)
       (defmacro ,mac-ovfp () (list '/= ',ovf-var 0))
       (defun ,fn-reset ()
         "Reset allocation cursor and overflow latch without zeroing backing field arrays."
         (setq ,cnt-var 0 ,ovf-var 0)
         nil)
       (defun ,fn-alloc ()
         (cond
           ((< ,cnt-var ,cap-const)
            ,(if zero-inv
                 `(progn
                    (setq ,cnt-var (ldb (byte ,cnt-bits 0) (+ ,cnt-var 1)))
                    (the ,idx-type ,cnt-var))
                 `(let ((slot (the ,idx-type ,cnt-var)))
                    (declare (type ,idx-type slot))
                    (setq ,cnt-var (ldb (byte ,cnt-bits 0) (+ ,cnt-var 1)))
                    slot)))
           (t
            (setq ,ovf-var 1)
            (the ,idx-type 0)))))))

(defmacro with-soa-slots (slot-specs (soa-name index-expr) &body body &environment env)
  "Bind SoA fields of SOA-NAME at INDEX-EXPR as direct places via build-time substitution.
   INDEX-EXPR is evaluated once. Each slot-spec is FIELD or (LOCAL-VAR FIELD).
   Reads, SETF, SETQ, PSETQ, INCF, and DECF expand directly to (AREF *<soa>-<field>* idx) with zero overhead."
  (let ((meta (find-soa-table soa-name)))
    (unless meta
      (error "with-soa-slots: unknown SoA table ~S" soa-name))
    (let* ((fields (getf meta :fields))
           (idx-type (getf meta :idx-type))
           (idx-g (gensym "IDX"))
           (subst nil))
      (dolist (spec slot-specs)
        (let* ((local (if (consp spec) (car spec) spec))
               (fname (if (consp spec) (cadr spec) spec))
               (fentry (find (symbol-name fname) fields
                             :key (lambda (e) (symbol-name (car e)))
                             :test #'string=)))
          (unless fentry
            (error "with-soa-slots ~S: unknown field ~S" soa-name fname))
          (push (cons local `(aref ,(second fentry) ,idx-g)) subst)))
      (setq subst (nreverse subst))
      (multiple-value-bind (decls forms) (dod-split-decls body)
        `(let ((,idx-g ,index-expr))
           (declare (type ,idx-type ,idx-g))
           ,@decls
           ,@(mapcar (lambda (f) (dod-subst-form f subst env)) forms))))))

;;; ====================================================================================================
;;; 3. DO-BITS (#5940): Zero-overhead set-bit iteration via ctz + (m & (m - 1))
;;; ====================================================================================================

(defmacro do-bits ((bit-var mask-expr &optional result) &body body)
  "Execute BODY once for each set bit index BIT-VAR (0..63, ascending) in MASK-EXPR.
   Expands to unsigned 64-bit ctz + lowest-set-bit clear (m & (m - 1)), UB-free for all 64 bits."
  (multiple-value-bind (decls forms) (dod-split-decls body)
    (let ((mg (gensym "MASK")) (lbl (gensym "NEXT")))
      `(let ((,mg (ldb (byte 64 0) ,mask-expr)))
         (declare (type (unsigned-byte 64) ,mg))
         (block nil
           (tagbody
             ,lbl
             (when (= ,mg 0) (return ,result))
             (let ((,bit-var (the (unsigned-byte 8)
                                  (1- (integer-length (ldb (byte 64 0) (logand ,mg (- ,mg))))))))
               (declare (type (unsigned-byte 8) ,bit-var))
               ,@decls
               (setq ,mg (ldb (byte 64 0) (logand ,mg (1- ,mg))))
               ,@forms)
             (go ,lbl)))))))

;;; ====================================================================================================
;;; 4. MATCH-CASE & LET-UNPACK (#5940): Zero-consing structural dispatch and destructuring
;;; ====================================================================================================

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dod-resolve-case-keys (pat who)
    "Resolve a scalar/list-of-constants pattern PAT to a CASE key or list of integer keys, or :DEFAULT."
    (cond
      ((dod-wildcard-p pat) :default)
      ((consp pat)
       (mapcar (lambda (k)
                 (multiple-value-bind (v ok) (dod-const-int k)
                   (unless ok
                     (error "~A: pattern key ~S is not a compile-time integer constant" who k))
                   v))
               pat))
      (t
       (multiple-value-bind (v ok) (dod-const-int pat)
         (unless ok
           (error "~A: pattern key ~S is not a compile-time integer constant" who pat))
         v))))

  (defun dod-match-scalar (key-expr clauses)
    "Lower scalar MATCH-CASE to CASE (C switch) when unguarded, or flat LET+COND when guarded.
     Unguarded bare symbols must be wildcards (_, OTHERWISE, T) or defined integer constants;
     guarded variable bindings must use (var :when guard ...) and may not use +CONST+ earmuffs."
    (let ((has-guard nil))
      (dolist (cl clauses)
        (let* ((pat (car cl))
               (guarded (and (consp (cdr cl)) (eq (cadr cl) :when))))
          (when guarded (setq has-guard t))
          (cond
            ((dod-wildcard-p pat) nil)
            ((consp pat) (dod-resolve-case-keys pat "match-case"))
            ((nth-value 1 (dod-const-int pat)) nil)
            ((and guarded (dod-binder-var-p pat)) nil)
            ((and (symbolp pat) (not (null pat)) (not (keywordp pat)))
             (error "match-case: unknown constant ~S (use _ / otherwise for default, or (var :when guard ...) for a guarded binding)"
                    pat))
            (t
             (error "match-case: pattern key ~S is not a compile-time integer constant" pat)))))
      (if (not has-guard)
          `(case ,key-expr
             ,@(mapcar (lambda (cl)
                         (let ((k (dod-resolve-case-keys (car cl) "match-case")))
                           (if (eq k :default)
                               `(otherwise ,@(cdr cl))
                               `(,k ,@(cdr cl)))))
                       clauses))
          (let ((kg (gensym "KEY")))
            `(let ((,kg ,key-expr))
               (cond
                 ,@(mapcar (lambda (cl)
                             (let* ((pat (car cl))
                                    (guarded (and (consp (cdr cl)) (eq (cadr cl) :when)))
                                    (guard (when guarded (caddr cl)))
                                    (body (if guarded (cdddr cl) (cdr cl))))
                               (cond
                                 ((dod-wildcard-p pat)
                                  (if guarded
                                      `(,guard ,@body)
                                      `(t ,@body)))
                                 ((consp pat)
                                  (let* ((ks (dod-resolve-case-keys pat "match-case"))
                                         (test `(or ,@(mapcar (lambda (v) `(= ,kg ,v)) ks))))
                                    `(,(if guarded `(and ,test ,guard) test) ,@body)))
                                 (t
                                  (multiple-value-bind (v ok) (dod-const-int pat)
                                    (if ok
                                        `(,(if guarded `(and (= ,kg ,v) ,guard) `(= ,kg ,v)) ,@body)
                                        `((let ((,pat ,kg)) ,guard) (let ((,pat ,kg)) ,@body))))))))
                           clauses)))))))

  (defun dod-match-soa (soa-name idx-expr tag-field clauses)
    "Lower (MATCH-CASE (:SOA soa idx tag-field) (tag-pat (binds...) body...) ...) to LET + CASE."
    (let ((meta (find-soa-table soa-name)))
      (unless meta
        (error "match-case :soa: unknown SoA table ~S" soa-name))
      (let* ((fields (getf meta :fields))
             (idx-type (getf meta :idx-type))
             (tag-entry (find (symbol-name tag-field) fields
                              :key (lambda (e) (symbol-name (car e)))
                              :test #'string=))
             (idx-g (gensym "IDX")))
        (unless tag-entry
          (error "match-case :soa ~S: unknown tag field ~S" soa-name tag-field))
        (flet ((wrap-binds (bs body)
                 (let ((let-binds nil) (decls nil))
                   (dolist (b bs)
                     (unless (dod-underscore-p b)
                       (let* ((local (if (consp b) (car b) b))
                              (fname (if (consp b) (cadr b) b))
                              (fe (find (symbol-name fname) fields
                                        :key (lambda (e) (symbol-name (car e)))
                                        :test #'string=)))
                         (unless fe
                           (error "match-case :soa ~S: unknown field ~S" soa-name fname))
                         (push `(,local (aref ,(second fe) ,idx-g)) let-binds)
                         (push `(type ,(third fe) ,local) decls))))
                   (if let-binds
                       `((let ,(nreverse let-binds)
                           (declare ,@(nreverse decls))
                           ,@body))
                       body))))
          `(let ((,idx-g ,idx-expr))
             (declare (type ,idx-type ,idx-g))
             (case (aref ,(second tag-entry) ,idx-g)
               ,@(mapcar (lambda (cl)
                           (let ((k (dod-resolve-case-keys (car cl) "match-case :soa")))
                             (if (eq k :default)
                                 (cond
                                   ((and (consp (cdr cl)) (eq (cadr cl) :fields))
                                    (unless (and (consp (cddr cl)) (listp (caddr cl)))
                                      (error "match-case :soa ~S: default :fields expects a field binding list" soa-name))
                                    `(otherwise ,@(wrap-binds (caddr cl) (cdddr cl))))
                                   ((and (consp (cdr cl)) (null (cadr cl)) (cddr cl))
                                    `(otherwise ,@(cddr cl)))
                                   (t
                                    `(otherwise ,@(cdr cl))))
                                 (progn
                                   (unless (and (consp (cdr cl)) (listp (cadr cl)))
                                     (error "match-case :soa ~S: arm ~S requires a field binding list" soa-name (car cl)))
                                   `(,k ,@(wrap-binds (cadr cl) (cddr cl)))))))
                         clauses)))))))

  (defun dod-match-vals (exprs clauses)
    "Lower (MATCH-CASE (:VALS e0 e1 ...) ((p0 p1 ...) [:when g] body...) ...) with zero consing."
    (let* ((n (length exprs))
           (gs (loop for i below n collect (gensym (format nil "V~D-" i)))))
      `(let ,(mapcar #'list gs exprs)
         (cond
           ,@(mapcar
              (lambda (cl)
                (let* ((pat (car cl))
                       (guarded (and (consp (cdr cl)) (eq (cadr cl) :when)))
                       (guard (when guarded (caddr cl)))
                       (body (if guarded (cdddr cl) (cdr cl))))
                  (cond
                    ((dod-wildcard-p pat)
                     (if guarded `(,guard ,@body) `(t ,@body)))
                    ((and (consp pat) (= (length pat) n))
                     (let ((tests nil) (binds nil))
                       (loop for p in pat for g in gs
                             do (cond
                                  ((dod-wildcard-p p) nil)
                                  ((and (consp p) (eq (car p) 'or))
                                   (let ((ks (dod-resolve-case-keys (cdr p) "match-case :vals")))
                                     (push `(or ,@(mapcar (lambda (v) `(= ,g ,v)) ks)) tests)))
                                  (t
                                   (multiple-value-bind (v ok) (dod-const-int p)
                                     (cond
                                       (ok (push `(= ,g ,v) tests))
                                       ((dod-const-name-p p)
                                        (error "match-case :vals: undefined constant ~S" p))
                                       ((dod-binder-var-p p)
                                        (when (assoc p binds :test #'eq)
                                          (error "match-case :vals: duplicate pattern variable ~S in ~S" p pat))
                                        (push `(,p ,g) binds))
                                       (t
                                        (error "match-case :vals: invalid sub-pattern ~S" p)))))))
                       (setq tests (nreverse tests) binds (nreverse binds))
                       (let* ((base-test (cond ((null tests) t)
                                               ((null (cdr tests)) (car tests))
                                               (t `(and ,@tests))))
                              (full-test (if guarded
                                             (let ((gcheck (if binds `(let ,binds ,guard) guard)))
                                               (if (eq base-test t) gcheck `(and ,base-test ,gcheck)))
                                             base-test))
                              (arm-body (if binds `((let ,binds ,@body)) body)))
                         `(,full-test ,@arm-body))))
                    (t (error "match-case :vals: expected ~D patterns, got ~S" n pat)))))
              clauses))))))

(defmacro match-case (target &body clauses)
  "Zero-consing structural dispatch lowering to C99 switch jump tables and flat typed lets.

   Three forms:
     1. Tagged integer switch (with optional guarded variable arms):
          (match-case tag-expr (0 ...) ((1 2) ...) (+const+ ...) (v :when (< v 0) ...) (_ ...))
     2. SoA tagged-node dispatch (loads tag once, loads arm fields only in taken arm;
        default arm takes body directly, or :fields (f ...) body... to bind fields):
          (match-case (:soa soa-name idx tag-field)
            (+op-add+ (a b) ...)
            (+op-neg+ ((x a)) ...)
            (_ :fields (a) ...)
            (_ ...))
     3. Multi-scalar tuple dispatch (supports literals, constants, (or ...), var binds, :when):
          (match-case (:vals e1 e2 ...)
            ((0 0) ...)
            ((1 y) :when (> y 3) ...)
            (_ ...))"
  (cond
    ((and (consp target) (eq (car target) :soa))
     (destructuring-bind (kw soa-name idx-expr tag-field) target
       (declare (ignore kw))
       (dod-match-soa soa-name idx-expr tag-field clauses)))
    ((and (consp target) (eq (car target) :vals))
     (dod-match-vals (cdr target) clauses))
    (t (dod-match-scalar target clauses))))

(defmacro let-unpack (vars source &body body)
  "Zero-consing fixed-arity destructuring into typed lexical locals (_ discards a slot).

   Sources:
     (:aref arr base)                       -> v_k = (aref arr (+ base k))
     (:fields word (w0 p0) (w1 p1) ...)     -> v_k = (ldb (byte w_k p_k) word)
     (:values expr)                         -> (multiple-value-bind vars expr ...)
     (:soa soa-name idx field0 field1 ...)  -> v_k = (aref *<soa>-<field_k>* idx)"
  (unless (and (consp source) (keywordp (car source)))
    (error "let-unpack: source ~S must start with :aref, :fields, :values, or :soa" source))
  (multiple-value-bind (decls forms) (dod-split-decls body)
    (case (car source)
      (:aref
       (destructuring-bind (kw arr base) source
         (declare (ignore kw))
         (multiple-value-bind (ag abind) (dod-maybe-bind arr "ARR")
           (let ((bg (gensym "BASE")) (binds nil))
             (loop for v in vars for k from 0
                   unless (dod-underscore-p v)
                     do (push `(,v (aref ,ag ,(if (= k 0) bg `(+ ,bg ,k)))) binds))
             `(let* (,@abind (,bg ,base))
                (let ,(nreverse binds)
                  ,@decls
                  ,@forms))))))
      (:fields
       (let ((word-expr (cadr source))
             (specs (cddr source))
             (wg (gensym "WORD"))
             (binds nil))
         (unless (= (length vars) (length specs))
           (error "let-unpack :fields: ~D vars for ~D field specs" (length vars) (length specs)))
         (loop for v in vars for sp in specs
               unless (dod-underscore-p v)
                 do (push `(,v (ldb (byte ,(car sp) ,(cadr sp)) ,wg)) binds))
         `(let ((,wg ,word-expr))
            (let ,(nreverse binds)
              ,@decls
              ,@forms))))
      (:values
       (let ((expr (cadr source))
             (mv-vars nil)
             (ignores nil))
         (dolist (v vars)
           (if (dod-underscore-p v)
               (let ((ig (gensym "IGN")))
                 (push ig mv-vars)
                 (push ig ignores))
               (push v mv-vars)))
         `(multiple-value-bind ,(nreverse mv-vars) ,expr
            ,@(when ignores `((declare (ignore ,@(nreverse ignores)))))
            ,@decls
            ,@forms)))
      (:soa
       (let* ((soa-name (cadr source))
              (idx-expr (caddr source))
              (fnames (cdddr source))
              (meta (find-soa-table soa-name)))
         (unless meta (error "let-unpack :soa: unknown SoA table ~S" soa-name))
         (unless (= (length vars) (length fnames))
           (error "let-unpack :soa: ~D vars for ~D fields" (length vars) (length fnames)))
         (let ((fields (getf meta :fields))
               (idx-type (getf meta :idx-type))
               (idx-g (gensym "IDX"))
               (binds nil)
               (tdecls nil))
           (loop for v in vars for fn in fnames
                 unless (dod-underscore-p v)
                   do (let ((fe (find (symbol-name fn) fields
                                      :key (lambda (e) (symbol-name (car e)))
                                      :test #'string=)))
                        (unless fe (error "let-unpack :soa ~S: unknown field ~S" soa-name fn))
                        (push `(,v (aref ,(second fe) ,idx-g)) binds)
                        (push `(type ,(third fe) ,v) tdecls)))
           `(let ((,idx-g ,idx-expr))
              (declare (type ,idx-type ,idx-g))
              (let ,(nreverse binds)
                (declare ,@(nreverse tdecls))
                ,@decls
                ,@forms)))))
      (otherwise (error "let-unpack: unknown source kind ~S" (car source))))))

;;; ====================================================================================================
;;; 5. Bitset Set Operations (#5940): 1 instruction per u64 word + SIMD-friendly multi-word array ops
;;; ====================================================================================================

(defmacro bitset-union (a b)
  "Set union of two 64-bit masks (1 OR instruction)."
  `(ldb (byte 64 0) (logior ,a ,b)))

(defmacro bitset-intersection (a b)
  "Set intersection of two 64-bit masks (1 AND instruction)."
  `(ldb (byte 64 0) (logand ,a ,b)))

(defmacro bitset-difference (a b)
  "Set difference A \\ B of two 64-bit masks (A & ~B)."
  `(ldb (byte 64 0) (logand ,a (lognot ,b))))

(defmacro bitset-exclusive-or (a b)
  "Symmetric difference (CL SET-EXCLUSIVE-OR) of two 64-bit masks (1 XOR instruction)."
  `(ldb (byte 64 0) (logxor ,a ,b)))

(defmacro bitset-subset-p (a b)
  "True when every bit set in A is also set in B ((A & ~B) == 0)."
  `(= (ldb (byte 64 0) (logand ,a (lognot ,b))) 0))

(defmacro bitset-disjoint-p (a b)
  "True when A and B share no set bits ((A & B) == 0)."
  `(= (ldb (byte 64 0) (logand ,a ,b)) 0))

(defmacro bitset-count (a)
  "Population count of a 64-bit mask."
  `(logcount (ldb (byte 64 0) ,a)))

(defmacro bitset-test (a bit)
  "True when bit BIT (0..63) is set in 64-bit mask A."
  (let ((ag (gensym "A")) (bg (gensym "BIT")))
    `(let* ((,ag (ldb (byte 64 0) ,a))
            (,bg ,bit))
       (declare (type (unsigned-byte 64) ,ag))
       (logbitp ,bg ,ag))))

(defmacro bitset-set (a bit)
  "Return 64-bit mask A with bit BIT (0..63) set."
  `(ldb (byte 64 0) (logior ,a (ash (the (unsigned-byte 64) 1) ,bit))))

(defmacro bitset-clear (a bit)
  "Return 64-bit mask A with bit BIT (0..63) cleared."
  `(ldb (byte 64 0) (logand ,a (lognot (ash (the (unsigned-byte 64) 1) ,bit)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dod-expand-bitset-binop-into (op dst a b nwords)
    (multiple-value-bind (dg dbind) (dod-maybe-bind dst "DST")
      (multiple-value-bind (ag abind) (dod-maybe-bind a "A")
        (multiple-value-bind (bg bbind) (dod-maybe-bind b "B")
          (let ((nw (gensym "NW")) (i (gensym "I")))
            `(let (,@dbind ,@abind ,@bbind (,nw ,nwords))
               (declare (type (unsigned-byte 32) ,nw))
               (dotimes (,i ,nw)
                 (declare (independent :lanes))
                 (setf (aref ,dg ,i) (,op (aref ,ag ,i) (aref ,bg ,i))))
               nil)))))))

(defmacro bitset-union-into (dst a b nwords)
  "Word-wise union DST[i] = A[i] | B[i] for 0 <= i < NWORDS (independent :lanes)."
  (dod-expand-bitset-binop-into 'bitset-union dst a b nwords))

(defmacro bitset-intersection-into (dst a b nwords)
  "Word-wise intersection DST[i] = A[i] & B[i] for 0 <= i < NWORDS (independent :lanes)."
  (dod-expand-bitset-binop-into 'bitset-intersection dst a b nwords))

(defmacro bitset-difference-into (dst a b nwords)
  "Word-wise difference DST[i] = A[i] & ~B[i] for 0 <= i < NWORDS (independent :lanes)."
  (dod-expand-bitset-binop-into 'bitset-difference dst a b nwords))

(defmacro bitset-exclusive-or-into (dst a b nwords)
  "Word-wise symmetric difference DST[i] = A[i] ^ B[i] for 0 <= i < NWORDS (independent :lanes)."
  (dod-expand-bitset-binop-into 'bitset-exclusive-or dst a b nwords))

(defmacro bitset-subset-words-p (a b nwords)
  "True when multi-word bitset A is a subset of B across NWORDS 64-bit words."
  (multiple-value-bind (ag abind) (dod-maybe-bind a "A")
    (multiple-value-bind (bg bbind) (dod-maybe-bind b "B")
      (let ((nw (gensym "NW")) (i (gensym "I")) (blk (gensym "SUB")))
        `(let (,@abind ,@bbind (,nw ,nwords))
           (declare (type (unsigned-byte 32) ,nw))
           (block ,blk
             (dotimes (,i ,nw t)
               (unless (bitset-subset-p (aref ,ag ,i) (aref ,bg ,i))
                 (return-from ,blk nil)))))))))

(defmacro bitset-disjoint-words-p (a b nwords)
  "True when multi-word bitsets A and B share no set bits across NWORDS 64-bit words."
  (multiple-value-bind (ag abind) (dod-maybe-bind a "A")
    (multiple-value-bind (bg bbind) (dod-maybe-bind b "B")
      (let ((nw (gensym "NW")) (i (gensym "I")) (blk (gensym "DISJ")))
        `(let (,@abind ,@bbind (,nw ,nwords))
           (declare (type (unsigned-byte 32) ,nw))
           (block ,blk
             (dotimes (,i ,nw t)
               (unless (bitset-disjoint-p (aref ,ag ,i) (aref ,bg ,i))
                 (return-from ,blk nil)))))))))

(defmacro bitset-count-words (a nwords)
  "Total set-bit population count across NWORDS 64-bit words of bitset array A."
  (multiple-value-bind (ag abind) (dod-maybe-bind a "A")
    (let ((nw (gensym "NW")) (i (gensym "I")) (acc (gensym "CNT")))
      `(let (,@abind (,nw ,nwords) (,acc 0))
         (declare (type (unsigned-byte 32) ,nw ,acc))
         (dotimes (,i ,nw ,acc)
           (setq ,acc (ldb (byte 32 0) (+ ,acc (bitset-count (aref ,ag ,i))))))))))

(defmacro do-bitset-words ((bit-var arr nwords &optional result) &body body)
  "Iterate every set bit index BIT-VAR (u32, ascending) across NWORDS 64-bit words of ARR."
  (multiple-value-bind (decls forms) (dod-split-decls body)
    (multiple-value-bind (ag abind) (dod-maybe-bind arr "ARR")
      (let ((nw (gensym "NW")) (wi (gensym "WI")) (w (gensym "W")) (b (gensym "B"))
            (wlbl (gensym "WORD")) (blbl (gensym "BIT")) (bdone (gensym "BDONE")))
        `(let (,@abind (,nw ,nwords) (,wi 0))
           (declare (type (unsigned-byte 32) ,nw ,wi))
           (block nil
             (tagbody
               ,wlbl
               (when (>= ,wi ,nw) (return ,result))
               (let ((,w (aref ,ag ,wi)))
                 (declare (type (unsigned-byte 64) ,w))
                 (when (/= ,w 0)
                   (tagbody
                     ,blbl
                     (when (= ,w 0) (go ,bdone))
                     (let* ((,b (the (unsigned-byte 8)
                                     (1- (integer-length (ldb (byte 64 0) (logand ,w (- ,w)))))))
                            (,bit-var (ldb (byte 32 0) (+ (ash ,wi 6) ,b))))
                       (declare (type (unsigned-byte 8) ,b) (type (unsigned-byte 32) ,bit-var))
                       ,@decls
                       (setq ,w (ldb (byte 64 0) (logand ,w (1- ,w))))
                       ,@forms)
                     (go ,blbl)
                     ,bdone)))
               (setq ,wi (ldb (byte 32 0) (+ ,wi 1)))
               (go ,wlbl))))))))
