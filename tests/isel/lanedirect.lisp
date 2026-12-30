;;;; lanedirect.lisp - a lane that one instruction of the host computes gets no longer spelling (isel_lanedirect).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; LANE-VALUE-ALTERNATIVES spells a word's leading zeros and an unsigned word's conversion to a single through the
;;;; signed conversion, for a host that has neither instruction. Each host's own lane tiles are asked here, a line
;;;; for each host and lane: the instruction whose tile matches it, or none, and how many of the other spellings go
;;;; through the signed conversion. The x86-64 host is the test's own (every feature, and Zen 3's: tests.cmake). VMX's
;;;; VCFUX and the SPU's CUFLT convert and scale, and no tile of theirs is the conversion alone, so those two hosts
;;;; have none for it.
;;;;
;;;; The third lane is the half that the conversion's own spelling converts, whose top bit is 0. It is offered as
;;;; its own signed conversion and not by a half again: with a half for it too, the cover of the PPU's VCFUX onto
;;;; A64 asked for the half of the half, each form twice the one before, and did not end in half an hour.

(in-package :isel)

(let ((*print-pretty* nil) (*lane-leaves* '(x)) (*uwidth-leaf* (lambda (v) (and (eq v 'x) 32))))
  (labels ((signed-p (x)
             (and (consp x) (or (and (eq (car x) 'int-to-f) (consp (fourth x)) (eq (car (fourth x)) 'sext))
                                (some #'signed-p x))))
           (halves (x) (if (consp x) (+ (if (equal (last x) '(8388608)) 1 0) (reduce #'+ (mapcar #'halves x))) 0)))
    (dolist (host (list (list "x86-64" (x86-vec-width-tiles 32) #'x86-lane-alternatives)
                        (list "A64" (a64-vec-width-tiles 32) #'a64-lane-alternatives)
                        (list "SPU" (spu-vec-width-tiles 32) #'cell-lane-alternatives)
                        (list "VMX" (vmx-vec-width-tiles 32) (lambda (e k) (cell-lane-alternatives e k :vmx)))))
      (destructuring-bind (name tiles alternatives) host
        (dolist (lane '((clz 32 x) (int-to-f :f32 :rne x) (int-to-f :f32 :rne (logior (ash x -1) (logand x 1)))))
          (let* ((*tile-source* (lambda () tiles)) (direct (tile-matches lane :lane32))
                 (spelled (remove-if-not #'signed-p (funcall alternatives lane :lane32)))
                 (n (length spelled)))
            (format t "~A ~(~S~): ~:[no tile~;~:*~(~A~)~], ~D through the signed conversion, ~D by a half~:[~; WRONG~]~%"
                    name lane (and direct (getf (car (first direct)) :op)) n (reduce #'+ (mapcar #'halves spelled))
                    (if direct (/= n 0) (= n 0)))))))))
