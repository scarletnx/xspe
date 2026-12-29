;;;; one.lisp - run one instruction from a given state and check what it left: the tests of single instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (t1 NAME FORM STATE WANT &key model): FORM assembled at #x1000 (or a list of its halfwords, or its
;;;; word as an integer with :len), one step of the model from STATE, then each item of WANT compared.
;;;; Items of STATE and WANT: (:g R V) (:f R V) (:ar R V) (:cr R V) (:cc V) (:pm V) (:fpc V) (:am V)
;;;; (:m BITS ADDRESS V) (:psw V) (:key ADDRESS V) (:px V) (:tod V) (:ext V) (:teid V), and in WANT also (:exc CODE) (:dxc V) (:pc V) (:stop V). With no :exc in WANT
;;;; the instruction must end without an exception.

(in-package :isa.s390)

(defvar *t1-fails* 0)
(defvar *t1-count* 0)

(defun t1-item (cpu item)
  "the value in CPU that ITEM names"
  (let ((k (first item)))
    (case k
      (:g (aref (s390-g cpu) (second item)))
      (:f (aref (s390-f cpu) (second item)))
      (:ar (aref (s390-ar cpu) (second item)))
      (:cr (aref (s390-cr cpu) (second item)))
      (:cc (s390-cc cpu))
      (:pm (s390-pm cpu))
      (:fpc (s390-fpc cpu))
      (:am (s390-amode cpu))
      (:psw (s390-psw-hi cpu))
      (:exc (s390-exc cpu))
      (:dxc (s390-dxc cpu))
      (:pc (s390-pc cpu))
      (:stop (s390-stop cpu))
      (:key (z-key (second item)))
      (:px (s390-px cpu))
      (:tod (s390-tod cpu))
      (:ext (s390-extpend cpu))
      (:teid (s390-teid cpu))
      (:ilc (s390-ilc cpu))
      (:m (ecase (second item)
            (8 (s390-load 8 (third item))) (16 (s390-load 16 (third item)))
            (32 (s390-load 32 (third item))) (64 (s390-load 64 (third item)))
            (128 (logior (ash (s390-load 64 (third item)) 64) (s390-load 64 (+ (third item) 8)))))))))

(defun t1-set (cpu item)
  (let ((k (first item)) (v (car (last item))))
    (case k
      (:g (setf (aref (s390-g cpu) (second item)) v))
      (:f (setf (aref (s390-f cpu) (second item)) v))
      (:ar (setf (aref (s390-ar cpu) (second item)) v))
      (:cr (setf (aref (s390-cr cpu) (second item)) v))
      (:cc (setf (s390-cc cpu) v))
      (:pm (setf (s390-pm cpu) v))
      (:fpc (setf (s390-fpc cpu) v))
      (:am (setf (s390-amode cpu) v))
      (:psw (setf (s390-psw-hi cpu) v))
      (:key (z-set-key (second item) v))
      (:px (setf (s390-px cpu) v))
      (:tod (setf (s390-tod cpu) v))
      (:ext (setf (s390-extpend cpu) v))
      (:m (ecase (second item)
            (8 (s390-store 8 (third item) v)) (16 (s390-store 16 (third item) v))
            (32 (s390-store 32 (third item) v)) (64 (s390-store 64 (third item) v))
            (128 (s390-store 64 (third item) (ash v -64))
             (s390-store 64 (+ (third item) 8) (logand v #xFFFFFFFFFFFFFFFF))))))))

(defun t1-run (form state model steps)
  "a CPU of MODEL after STEPS steps of FORM (or of the forms, when FORM is a list of lists) from STATE"
  (let ((cpu (make-s390)))
    (s390-write-code #x1000 (s390-assemble (if (consp (first form)) form (list form)) #x1000))
    (ecase model
      (:zarch (zarch-start cpu #x1000))
      (:esa390 (esa390-start cpu #x1000))
      (:s370xa (s370xa-start cpu #x1000)))
    (dolist (i state) (t1-set cpu i))
    (dotimes (k steps)
      (ecase model (:zarch (zarch-step cpu)) (:esa390 (esa390-step cpu)) (:s370xa (s370xa-step cpu))))
    cpu))

(defun t1 (name form state want &key (model :zarch) (steps 1))
  (let ((cpu (t1-run form state model steps)))
    (incf *t1-count*)
    (dolist (w (if (assoc :exc want) want (append want '((:exc 0)))))
      (let ((got (t1-item cpu w)) (v (car (last w))))
        (unless (eql got v)
          (incf *t1-fails*)
          (format t "FAIL ~A ~S: got ~X want ~X~%" name (butlast w) got v))))
    cpu))

(defun t1-end (name)
  (when (> *t1-fails* 0) (error "~A: ~D of ~D checks failed" name *t1-fails* *t1-count*))
  (format t "PASS ~(~A~)~%" name))
