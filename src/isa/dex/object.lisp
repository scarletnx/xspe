;;;; object.lisp - Dalvik objects, arrays, monitors and resolved field slots [DEX039].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dex)

(defun dex-allocate (cpu ty n)
  (declare (type dex cpu) (type u16 ty) (type u32 n))
  (with-isa (dex)
    (let ((p (dex-free cpu)) (heap (dex-heap cpu)))
      (cond ((logbitp 31 n) (raise :negative-size) 0)
            ((or (> p 16381) (> n (- 16381 p))) (raise :heap) 0)
            (t (setf (aref heap p) ty (aref heap (+ p 1)) n
                     (dex-free cpu) (wrap 32 (+ p n 3)))
               p)))))

(defun dex-is-a (cpu ref ty)
  (declare (type dex cpu) (type u32 ref) (type u16 ty))
  ;; Parents are stored as index + 1 so type zero remains available.
  (let ((tag (wrap 32 (1+ (aref (dex-heap cpu) ref)))))
    (declare (type u32 tag))
    (loop while (and (/= tag 0) (/= tag (1+ ty))) do
      (setq tag (aref (dex-parents cpu) (1- tag))))
    (b2i (/= tag 0))))

(defmacro dex-object (ref &body body)
  `(let ((handle ,ref))
     (cond ((= handle 0) (raise :null))
           ((>= handle (dex-free cpu)) (raise :instance))
           (t ,@body))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dex-narrow (kind x)
    (case kind (:byte `(sext 8 ,x)) (:boolean `(wrap 1 ,x))
          (:short `(sext 16 ,x)) (:char `(wrap 16 ,x)) (t x)))

  (defun dex-field (op kind)
    (let* ((static (member op '(:sget :sput))) (wide (dex-wide kind))
           (slot (if static '(aref (dex-statics cpu) b) '(aref (dex-heap cpu) (+ handle 3 index))))
           (access (if (member op '(:aget :iget :sget))
                       `(dex-set a ,(dex-narrow kind slot) ,wide)
                       `(setf ,slot (wrap 64 ,(dex-narrow kind (dex-source kind 'a)))))))
      (if static access
          `(dex-object (reg v b)
             (let ((index ,(if (member op '(:aget :aput)) '(reg v c) '(aref (dex-offsets cpu) c))))
               (if (< index (aref (dex-heap cpu) (1+ handle))) ,access (raise :bounds)))))))

  (defun dex-arguments (key fmt)
    (let ((range (member :range key)) (filled (eq (car key) :filled)))
      `(if ,(if range '(> (+ c a) 65536) '(> a 5)) (raise :illegal)
           (progn
             (setf (dex-argc cpu) a (dex-pool-index cpu) b
                   (dex-proto cpu) ,(if (member fmt '(:45cc :4rcc)) 'h 0))
             (dotimes (i a)
               (setf (aref (dex-argv cpu) i)
                     (reg v ,(if range '(+ c i) '(case i (0 c) (1 d) (2 e) (3 f) (t g))))))
             ,(cond
                (filled
                 '(let ((ref (dex-allocate cpu b a)))
                    (unless (= ref 0)
                      (dotimes (i a)
                        (setf (aref (dex-heap cpu) (+ ref 3 i)) (aref (dex-argv cpu) i)))
                      (set-reg result (wrap 64 ref)))))
                ((member (second key) '(:static :custom)) '(raise :invoke))
                (t '(cond ((= a 0) (raise :illegal))
                          ((= (aref (dex-argv cpu) 0) 0) (raise :null))
                          (t (raise :invoke)))))))))

  (defun dex-reference (key fmt)
    (destructuring-bind (op &optional kind &rest more) key
      (declare (ignore more))
      (ecase op
        ((:iget :iput :sget :sput :aget :aput) (dex-field op kind))
        ((:invoke :filled) (dex-arguments key fmt))
        (:new
         `(let ((ref ,(if (eq kind :array) '(dex-allocate cpu c (reg v b))
                         '(dex-allocate cpu b (aref (dex-sizes cpu) b)))))
            (unless (= ref 0) (set-reg v a (wrap 32 ref)))))
        (:array '(dex-object (reg v b) (set-reg v a (wrap 32 (aref (dex-heap cpu) (1+ handle))))))
        (:instance '(if (= (reg v b) 0) (set-reg v a 0)
                        (dex-object (reg v b) (set-reg v a (wrap 32 (dex-is-a cpu handle c))))))
        (:check '(unless (= (reg v a) 0)
                   (dex-object (reg v a) (when (= (dex-is-a cpu handle b) 0) (raise :cast)))))
        (:monitor
         `(dex-object (reg v a)
            (let ((depth (aref (dex-heap cpu) (+ handle 2))))
              ,(if (eq kind :enter)
                   '(setf (aref (dex-heap cpu) (+ handle 2)) (wrap 64 (1+ depth)))
                   '(if (= depth 0) (raise :monitor)
                        (setf (aref (dex-heap cpu) (+ handle 2)) (wrap 64 (1- depth))))))))))))
