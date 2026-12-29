;;;; uxntiles.lisp - Uxn's derived tiles, each against the interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every tile of (uxn-tiles) is run as its instruction on an ISA.UXN processor, the operands at their
;;;; offsets below the stack's pointer: the pointer's change and the value on top must be the tile body's.

(in-package :isel)

(defparameter *uxntl-samples* '(0 1 2 3 #x0F #x10 #x7F #x80 #xFF #x100 #x7FFF #x8000 #xFFFF #x1234 #xABCD))

(defun uxntl-run (tl vals)
  "-> (got want) of tile TL with operand values VALS"
  (let* ((insn (find-insn 'isa.uxn::uxn (getf tl :insn)))
         (cpu (isa.uxn::make-uxn))
         (rsp (string= (getf tl :stack) "RSP"))
         (word (insn-match insn))
         (env nil) (top 16))
    (setf (isa.uxn::uxn-wsp cpu) top (isa.uxn::uxn-rsp cpu) top)
    (loop for p in (getf tl :params) for k in (getf tl :okinds) for v in vals
          do (if (consp k)
                 (let ((f (find p (insn-fields insn) :key #'first)))
                   (setq word (dpb v (byte (third f) (second f)) word))
                   (push (list p (ldb (byte (third f) 0) v)) env))
                 (let* ((n (symbol-name p))
                        (off (- (parse-integer n :start 1 :junk-allowed t)))
                        (wide (eq k :i16))
                        (val (ldb (byte (if wide 16 8) 0) v)))
                   (flet ((put (o b) (if rsp
                                         (isa.uxn::uxn-set-rst8 (+ top o) b)
                                         (isa.uxn::uxn-set-wst8 (+ top o) b))))
                     (cond (wide (put off (ash val -8)) (put (1+ off) (ldb (byte 8 0) val)))
                           (t (put off val))))
                   (push (list p val) env))))
    (isa.uxn::uxn-execute cpu word)
    (let* ((p (if rsp (isa.uxn::uxn-rsp cpu) (isa.uxn::uxn-wsp cpu)))
           (at (lambda (o) (if rsp (isa.uxn::uxn-rst8 (+ p o)) (isa.uxn::uxn-wst8 (+ p o))))))
      (list (list (- p top) (if (eq (getf tl :rkind) :i16)
                                (logior (ash (funcall at -2) 8) (funcall at -1))
                                (funcall at -1)))
            (list (getf tl :delta) (eval `(let ,(mapcar (lambda (e) (list (first e) (second e))) env)
                                            ,(getf tl :body))))))))

(let ((tiles (uxn-tiles 'isa.uxn::uxn)) (runs 0) (bad nil) (seed 5))
  (dolist (tl tiles)
    (dotimes (s 40)
      (let ((vals (loop repeat (length (getf tl :params))
                        collect (progn (setq seed (mod (+ (* seed 1103515245) 12345) 2147483648))
                                       (nth (mod (ash seed -16) (length *uxntl-samples*)) *uxntl-samples*)))))
        (incf runs)
        (destructuring-bind (got want) (uxntl-run tl vals)
          (unless (equal got want) (pushnew (list (getf tl :op) vals got want) bad :key #'first))))))
  (format t "uxn tiles: ~D, ~D runs~@[; differ: ~S~]~%" (length tiles) runs bad)
  (dolist (tl tiles)
    (format t "  ~(~A~) ~(~A~) ~D ~(~S~)~%" (getf tl :op) (getf tl :rkind) (getf tl :delta) (getf tl :body)))
  ;; the table by name, as every host's: a cover through it
  (multiple-value-bind (cost plan)
      (with-isel-host ((uxn-host 'isa.uxn::uxn))
        (cover (canon '(wrap 16 (+ (:reg a) (:reg b)))) :i16 nil (make-hash-table :test 'equal)))
    (format t "uxn cover of a 16-bit sum: ~S ~S~%" cost (and plan (plan-ops plan)))))
