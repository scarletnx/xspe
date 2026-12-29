;;;; bytecontrol.lisp - a byte shuffle by a control register in its parts (src/core/bytecontrol.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shuffles as a guest's text has them: of two registers by one bit of the control byte, with numbers for some of its
;;;; values (the SPU's) and without (VMX's), of one register, and with its numbers where the gather's own 0 cannot stand.
;;;; Each: the parts, proved equal; the x86-64 cover of the map, its forms, proved. And maps with no such parts.

(in-package :isel)

(defun shuffle (name e)
  (let ((e (simp e)) (*print-pretty* nil) (*package* (find-package :core))) ; the parts name core's symbols
    (with-isel-host ((isel-host :x86))
      (let* ((*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :reg) 128))) (leaves '((:reg 1) (:reg 2) (:reg 3)))
             (parts (byte-control-forms e)))
        (if (null parts)
            (format t "~A: no parts~%" name)
            (dolist (p parts) (format t "~A: ~(~S~); ~(~A~)~%" name p (car (prove-same e p :reg-width 128)))))
        (multiple-value-bind (c p) (cover e :v128 leaves (make-hash-table :test 'equal))
          (if (null c)
              (format t "  no cover~%")
              (let* ((ssa (first (writes-ssa (list (cons '(:v128) p)) (lambda (x) (declare (ignore x)) :v128))))
                     (h (catch 'unprovable (host-plan-expr p (isel-host :x86)))))
                (format t "  ~D forms: ~(~{~A~^ ~}~); ~(~A~)~%" (length ssa)
                        (mapcar (lambda (o) (isa.x86::x86-mnemonic (isa.x86:find-x86-form (second o)))) ssa)
                        (if (and (consp h) (eq (car h) :unsupported)) h (car (prove-same e `(wrap 128 ,h) :reg-width 128)))))))))))

(flet ((two (at) `(if (logbitp 4 c) (lane-le 8 (:reg 2) ,at) (lane-le 8 (:reg 1) ,at)))
       (map8 (body) `(vmap 8 (lambda (c) ,body) (:reg 3))))
  (let ((be '(- 15 (bit-field c 0 4))) (le '(bit-field c 0 4)))
    (let ((spu `(cond ((= (bit-field c 6 2) 2) 0) ((= (bit-field c 5 3) 6) #xFF) ((= (bit-field c 5 3) 7) #x80) (t ,(two be)))))
      (shuffle "two registers and three numbers" (map8 spu))
      ;; as the SPU's and VMX's texts have it: over the lanes' places, the control byte read at the lane's own
      (shuffle "the same over the lanes' places" `(vmap 8 (lambda (i) (let ((c (lane-le 8 (:reg 3) (- 15 i)))) ,spu))
                                                        #x000102030405060708090A0B0C0D0E0F)))
    (shuffle "two registers, places from the top" (map8 (two be)))
    (shuffle "two registers, places from the bottom" (map8 (two le)))
    (shuffle "one register and 0" (map8 `(if (logbitp 7 c) 0 (lane-le 8 (:reg 1) ,be))))
    (shuffle "one register, 0 where the top bit is clear" (map8 `(if (logbitp 7 c) (lane-le 8 (:reg 1) ,le) 0)))
    ;; no parts: a register by two bits of the control, a place no turned index gives, numbers in bit 6's half, and a
    ;; control byte that is not the lane's own
    (shuffle "the register by two bits" (map8 `(if (= (bit-field c 4 2) 1) (lane-le 8 (:reg 2) ,le) (lane-le 8 (:reg 1) ,le))))
    (shuffle "twice the place" (map8 '(lane-le 8 (:reg 1) (logand (* c 2) 15))))
    (shuffle "0 by bit 6" (map8 `(if (logbitp 6 c) 0 (lane-le 8 (:reg 1) ,le))))
    (shuffle "the control byte of another place" `(vmap 8 (lambda (i) (let ((c (lane-le 8 (:reg 3) i))) ,(two be))) #x000102030405060708090A0B0C0D0E0F))))
