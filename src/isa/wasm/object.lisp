;;;; object.lisp - references, aggregate storage and table operations [WASM3] sections 4.2-4.3.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.wasm)

;; Tagged handles leave zero for null. The low 31 bits of an i31 are its
;; payload. A heap header holds the type index, array bit and element count.
(defun wasm-has-type (cpu ref ty nullable)
  (declare (type wasm cpu) (type u32 ref ty) (type u8 nullable))
  (cond ((= ref 0) nullable)
        ((= ty #xffffffef) 1)
        ((>= ref #x80000000) (b2i (or (= ty #xffffffec) (= ty #xffffffed) (= ty #xffffffee))))
        ((>= ref #x40000000) (b2i (= ty #xfffffff0)))
        ((>= ref (wasm-free cpu)) 0)
        (t (let ((tag (aref (wasm-heap cpu) ref)))
             (b2i (or (= ty (wrap 8 tag)) (= ty #xffffffed) (= ty #xffffffee)
                      (= ty (if (logbitp 8 tag) #xffffffea #xffffffeb))))))))

(defun wasm-field-value (cpu ty value)
  (declare (type wasm cpu) (type u32 ty) (type v128 value))
  (case (aref (wasm-packed cpu) (wrap 8 ty))
    (8 (wrap 8 value)) (16 (wrap 16 value)) (t value)))

(defun wasm-segment (cpu elem src i bytes)
  (declare (type wasm cpu) (type u8 elem) (type u32 src i bytes))
  (with-isa (wasm)
    (if (= elem 1) (aref (wasm-elems cpu) (+ src i))
        (let ((v 0))
          (declare (type v128 v))
          (dotimes (j bytes v)
            (setq v (wrap 128 (logior v (ash (mem 8 (wrap 32 (+ (wasm-data-base cpu) src (* bytes i) j)))
                                              (* 8 j))))))))))

(defun wasm-segment-width (cpu ty)
  (declare (type wasm cpu) (type u32 ty))
  (let ((w (aref (wasm-packed cpu) (wrap 8 ty))))
    (if (= w 0) 4 (ash w -3))))

;; A constructor consumes either N fields, a repeated initial value, no
;; values (default), or the start and length of a passive segment.
(defun wasm-allocate (cpu ty n array mode)
  (declare (type wasm cpu) (type u32 ty n) (type u8 array mode))
  (with-isa (wasm)
    (let* ((p (wasm-free cpu)) (heap (wasm-heap cpu))
           (take (case mode (0 n) (1 0) (2 1) (t 2)))
           (bytes (wasm-segment-width cpu ty)))
      (cond ((>= ty 256) (raise :instance))
            ((or (< (reg sp) take) (>= (- (reg sp) take) 1024)) (raise :stack))
            ((> (+ p n 2) 8192) (raise :heap))
            (t (let* ((base (- (reg sp) take)) (src (if (> take 0) (wrap 32 (reg slot base)) 0)))
                 (if (or (and (= mode 4) (> (+ src (* bytes n)) (wasm-data-size cpu)))
                         (and (= mode 5) (> (+ src n) (wasm-elem-size cpu))))
                     (raise :bound)
                     (progn
                       (setf (aref heap p) (+ ty (* 256 array)) (aref heap (1+ p)) n)
                       (dotimes (i n)
                         (setf (aref heap (+ p 2 i))
                               (wasm-field-value cpu ty
                                 (case mode
                                   (0 (reg slot (+ base i))) (3 (reg slot base))
                                   ((4 5) (wasm-segment cpu (b2i (= mode 5)) src i bytes))
                                   (t 0)))))
                       (setf (wasm-free cpu) (wrap 32 (+ p 2 n)))
                       (set-reg slot base p)
                       (set-reg sp (wrap 32 (1+ base)))))))))))

(defun wasm-range (cpu ref start n)
  (declare (type wasm cpu) (type u32 ref start n))
  (and (> ref 0) (< ref (wasm-free cpu))
       (<= (+ start n) (aref (wasm-heap cpu) (1+ ref)))))

(defun wasm-array-bulk (cpu ref dst other src n mode)
  (declare (type wasm cpu) (type u32 ref dst src n) (type v128 other) (type u8 mode))
  (with-isa (wasm)
    (let* ((heap (wasm-heap cpu)) (ty (wrap 8 (aref heap (wrap 13 ref))))
           (bytes (wasm-segment-width cpu ty)) (from (wrap 32 other)))
      (cond ((or (= ref 0) (and (= mode 1) (= from 0))) (raise :null))
            ((or (not (wasm-range cpu ref dst n))
                 (and (= mode 1) (not (wasm-range cpu from src n)))
                 (and (= mode 2) (> (+ src (* n bytes)) (wasm-data-size cpu)))
                 (and (= mode 3) (> (+ src n) (wasm-elem-size cpu)))) (raise :bound))
            (t (dotimes (i n)
                 (let ((j (if (and (= mode 1) (= from ref) (> dst src)) (- n 1 i) i)))
                   (setf (aref heap (+ ref 2 dst j))
                         (case mode
                           (0 (wasm-field-value cpu ty other))
                           (1 (aref heap (+ from 2 src j)))
                           (t (wasm-segment cpu (b2i (= mode 3)) src j bytes)))))))))))

;; Before 2.0 an instance has one table, before 3.0 its indexes are of 32 bits (as the memories': memory.lisp).
(defmacro table-address (k value)
  "the operand VALUE as an index of table K"
  `(feature-case (:wasm30 (if (= (aref (wasm-table64 cpu) ,k) 1) (wrap 64 ,value) (wrap 32 ,value))) (t (wrap 32 ,value))))

(defmacro with-table ((k index &optional (other '(raise :instance))) &body body)
  "BODY with K the table of INDEX, or OTHER when the state does not hold it"
  (if (wasm-has :wasm20)
      `(let ((,k ,index)) (if (>= ,k +wasm-tables+) ,other (progn ,@body)))
      `(let ((,k 0)) ,@body)))

(defmacro table-size (k) `(aref (wasm-size cpu) ,k))
(defmacro table-element (k i) `(aref (wasm-table cpu) (+ (* +wasm-table-room+ ,k) ,i)))

(defun wasm-table-bulk (cpu dt dst st val n mode)
  "N elements to DST of table DT: VAL (MODE 0), those at VAL of table ST (1) or of the element segment (2)"
  (declare (type wasm cpu) (type u32 dt st) (type u64 dst val n) (type u8 mode))
  (with-isa (wasm)
    (if (or (> (+ dst n) (table-size dt)) (and (= mode 1) (> (+ val n) (table-size st)))
            (and (= mode 2) (> (+ val n) (wasm-elem-size cpu))))
        (raise :bound)
        (dotimes (i n)
          (let ((j (if (and (= mode 1) (> dst val)) (- n i 1) i)))
            (setf (table-element dt (+ dst j))
                  (case mode (0 (wrap 32 val)) (1 (table-element st (+ val j))) (t (aref (wasm-elems cpu) (+ val j))))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun wasm-aggregate (key)
    (let* ((op (first key)) (array (member op '(:array.get :array.set)))
           (store (member op '(:array.set :struct.set))) (index (if array '(wrap 32 b) '(reg idx))))
      `(effect (a ,@(when array '(b)) ,@(when store '(v))) ,@(when store '(:void))
         (let ((ref (wrap 32 a)) (i ,index))
           (cond ((= ref 0) (trap-value :null))
                 ((not (wasm-range cpu ref i 1)) (trap-value :bound))
                 (t (let ((p (+ ref i 2)))
                      ,(cond (store '(setf (aref (wasm-heap cpu) p) (wasm-field-value cpu (wrap 8 (reg imm)) v)))
                             ((eq (second key) :s)
                              '(let ((x (aref (wasm-heap cpu) p)))
                                 (wrap 32 (if (= 8 (aref (wasm-packed cpu) (wrap 8 (reg imm))))
                                              (sext 8 x) (sext 16 x)))))
                             (t '(aref (wasm-heap cpu) p))))))))))

  (defun wasm-object (key)
    (let ((op (first key)))
      (ecase op
        (:ref.null '(effect () 0))
        (:ref.func '(effect () (logior #x40000000 (wrap 30 (reg imm)))))
        (:ref.is_null '(effect (a) (b2i (= a 0))))
        (:ref.as_non_null '(effect (a) (if (= a 0) (trap-value :null) a)))
        (:ref.eq '(effect (a b) (b2i (= a b))))
        ((:any.convert_extern :extern.convert_any) '(effect (a) a))
        (:ref.i31 '(effect (a) (logior #x80000000 (wrap 31 a))))
        (:i31.get `(effect (a) (if (= a 0) (trap-value :null)
                                   ,(if (eq (second key) :s) '(wrap 32 (sext 31 a)) '(wrap 31 a)))))
        ((:ref.test :ref.cast)
         `(effect (a)
            (let ((match (wasm-has-type cpu (wrap 32 a) (wrap 32 (reg imm)) ,(if (third key) 1 0))))
              ,(if (eq op :ref.test) 'match '(if (= match 1) a (trap-value :cast))))))
        ((:struct.new :struct.new_default)
         `(wasm-allocate cpu (wrap 32 (reg imm)) (aref (wasm-fields cpu) (wrap 8 (reg imm))) 0
                         ,(if (eq op :struct.new) 0 1)))
        (:array.new_fixed '(wasm-allocate cpu (wrap 32 (reg imm)) (reg idx) 1 0))
        ((:array.new :array.new_default :array.new_data :array.new_elem)
         `(if (= (reg sp) 0) (raise :stack)
              (wasm-allocate cpu (wrap 32 (reg imm)) (wrap 32 (reg slot (1- (reg sp)))) 1
                             ,(ecase op (:array.new 3) (:array.new_default 2) (:array.new_data 4) (:array.new_elem 5)))))
        ((:array.get :array.set :struct.get :struct.set) (wasm-aggregate key))
        (:array.len '(effect (a) (if (= a 0) (trap-value :null) (aref (wasm-heap cpu) (1+ (wrap 13 a))))))
        (:array.copy '(effect (a b c d n) :void
                       (wasm-array-bulk cpu (wrap 32 a) (wrap 32 b) c (wrap 32 d) (wrap 32 n) 1)))
        ((:array.fill :array.init_data :array.init_elem)
         `(effect (a b c n) :void
            (wasm-array-bulk cpu (wrap 32 a) (wrap 32 b) c (wrap 32 c) (wrap 32 n)
                             ,(ecase op (:array.fill 0) (:array.init_data 2) (:array.init_elem 3)))))
        (:table.get '(effect (a)
                       (with-table (k (wrap 32 (reg imm)) (trap-value :instance))
                         (let ((i (table-address k a)))
                           (if (< i (table-size k)) (table-element k i) (trap-value :bound))))))
        (:table.set '(effect (a b) :void
                       (with-table (k (wrap 32 (reg imm)))
                         (let ((i (table-address k a)))
                           (if (< i (table-size k)) (setf (table-element k i) (wrap 32 b)) (raise :bound))))))
        (:table.size '(effect () (with-table (k (wrap 32 (reg imm)) (trap-value :instance)) (table-size k))))
        (:table.grow '(effect (a b)
                       (with-table (k (wrap 32 (reg imm)) (trap-value :instance))
                         (let ((old (table-size k)) (n (table-address k b)))
                           (if (> (+ old n) +wasm-table-room+) (table-address k #xffffffffffffffff)
                               (progn (setf (table-size k) (wrap 32 (+ old n)))
                                      (wasm-table-bulk cpu k old k (wrap 32 a) n 0) old))))))
        (:table.fill '(effect (a b n) :void
                        (with-table (k (wrap 32 (reg imm)))
                          (wasm-table-bulk cpu k (table-address k a) k (wrap 32 b) (table-address k n) 0))))
        ;; the count has the smaller of the two index types
        (:table.copy '(effect (a b n) :void
                        (with-table (k (wrap 32 (reg imm)))
                          (with-table (s (reg idx))
                            (wasm-table-bulk cpu k (table-address k a) s (table-address s b)
                                             (table-address k (table-address s n)) 1)))))
        (:table.init '(effect (a b n) :void
                        (with-table (k (reg idx))
                          (wasm-table-bulk cpu k (table-address k a) k (wrap 32 b) (wrap 32 n) 2))))
        (:elem.drop '(setf (wasm-elem-size cpu) 0))))))
