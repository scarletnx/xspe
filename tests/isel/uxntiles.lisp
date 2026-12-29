;;;; uxntiles.lisp - Uxn's derived tiles, each against the interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every tile of (uxn-tiles) is run as its instruction on an ISA.UXN processor with its stack's pointer at
;;;; each of its 256 values, the operands at their offsets below it and a pattern in every other byte: the
;;;; pointer must be top + delta, the value on top the tile body's (and its pre-simplification :raw's), and no
;;;; other byte of either stack may change. Then what is no tile, what a cover takes and what the tile builder
;;;; refuses.

(in-package :isel)

(defparameter *uxntl-samples* '(0 1 2 3 #x0F #x10 #x7F #x80 #xFF #x100 #x7FFF #x8000 #xFFFF #x1234 #xABCD))

(defun uxntl-run (tl vals top scan)
  "run tile TL with operand values VALS, its pointer at TOP, looking for changed bytes at the offsets below SCAN
   each side of TOP -> what differs, or nil"
  (let* ((insn (find-insn 'isa.uxn::uxn (getf tl :insn)))
         (cpu (isa.uxn::make-uxn))
         (rsp (string= (getf tl :stack) "RSP"))
         (word (insn-match insn))
         (n (if (eq (getf tl :rkind) :i16) 2 1))
         (other (wrap 8 (+ top 77)))
         (env nil))
    (flet ((get8 (own i) (if (eq own rsp) (isa.uxn::uxn-rst8 i) (isa.uxn::uxn-wst8 i)))
           (put8 (own i b) (if (eq own rsp) (isa.uxn::uxn-set-rst8 i b) (isa.uxn::uxn-set-wst8 i b)))
           (fill-of (own i) (wrap 8 (+ (* i 7) (if own 3 101)))))
      (setf (isa.uxn::uxn-wsp cpu) (if rsp other top) (isa.uxn::uxn-rsp cpu) (if rsp top other))
      (dolist (own '(t nil))
        (dotimes (k (* 2 scan)) (put8 own (wrap 8 (+ top k (- scan))) (fill-of own (wrap 8 (+ top k (- scan)))))))
      (loop for p in (getf tl :params) for k in (getf tl :okinds) for v in vals
            do (if (consp k)
                   (let ((f (find p (insn-fields insn) :key #'first)))
                     (setq word (dpb v (byte (third f) (second f)) word))
                     (push (list p (ldb (byte (third f) 0) v)) env))
                   (let ((off (- (parse-integer (symbol-name p) :start 1 :junk-allowed t)))
                         (val (ldb (byte (if (eq k :i16) 16 8) 0) v)))
                     (cond ((eq k :i16)
                            (put8 t (wrap 8 (+ top off)) (ash val -8))
                            (put8 t (wrap 8 (+ top off 1)) (ldb (byte 8 0) val)))
                           (t (put8 t (wrap 8 (+ top off)) val)))
                     (push (list p val) env))))
      ;; what the stacks hold before: the operands over the pattern
      (let ((before (loop for own in '(t nil)
                          collect (loop for k below (* 2 scan) collect (get8 own (wrap 8 (+ top k (- scan))))))))
        (isa.uxn::uxn-execute cpu word)
        (let* ((p (if rsp (isa.uxn::uxn-rsp cpu) (isa.uxn::uxn-wsp cpu)))
               (at (lambda (o) (get8 t (wrap 8 (+ p o)))))
               (value (lambda (form) (eval `(let ,env ,form))))
               (got (list p (if (= n 2) (logior (ash (funcall at -2) 8) (funcall at -1)) (funcall at -1))))
               (want (list (wrap 8 (+ top (getf tl :delta))) (funcall value (getf tl :body))))
               (changed (loop for own in '(t nil) for old in before
                              append (loop for k below (* 2 scan) for was in old
                                           for i = (wrap 8 (+ top k (- scan)))
                                           unless (or (and own (< (wrap 8 (- i (- p n))) n))
                                                      (= (get8 own i) was))
                                             collect (list own i)))))
          (cond ((not (equal got want)) (list :got got :want want))
                ((/= (funcall value (getf tl :raw)) (second want)) (list :raw (getf tl :raw)))
                (changed (list :changed changed))
                ((/= (if rsp (isa.uxn::uxn-wsp cpu) (isa.uxn::uxn-rsp cpu)) other) (list :other-pointer))))))))

(defun uxntl-removed-read-p (tl)
  "does TL read exactly the bytes it removes, when it removes any?"
  (let ((removed (- (if (eq (getf tl :rkind) :i16) 2 1) (getf tl :delta))))
    (or (= removed 0)
        (= removed (loop for k in (getf tl :okinds) sum (case k (:i8 1) (:i16 2) (t 0)))))))

(let ((tiles (uxn-tiles 'isa.uxn::uxn)) (runs 0) (bad nil) (seed 5))
  (dolist (tl tiles)
    (dotimes (top 256)
      (let ((vals (loop repeat (length (getf tl :params))
                        collect (progn (setq seed (mod (+ (* seed 1103515245) 12345) 2147483648))
                                       (nth (mod (ash seed -16) (length *uxntl-samples*)) *uxntl-samples*)))))
        (incf runs)
        ;; the whole stacks at the ends of the pointer's range, the bytes about the operands elsewhere
        (let ((d (uxntl-run tl vals top (if (member top '(0 1 255)) 128 8))))
          (when d (pushnew (list (getf tl :op) top vals d) bad :key #'first))))))
  (format t "uxn tiles: ~D, ~D runs~@[; differ: ~S~]~%" (length tiles) runs bad)
  (format t "tiles that remove a byte they do not read: ~D~%" (count-if-not #'uxntl-removed-read-p tiles))
  (dolist (tl tiles)
    (format t "  ~(~A~) ~(~A~) ~D ~(~S~)~%" (getf tl :op) (getf tl :rkind) (getf tl :delta) (getf tl :body))))

(flet ((named (tiles name) (find name tiles :key (lambda (tl) (string (getf tl :op))) :test #'string-equal)))
  (let* ((all (uxn-tiles 'isa.uxn::uxn))
         (host (uxn-host 'isa.uxn::uxn))
         (taken (funcall (getf host :tiles))))
    ;; no tile: a removed byte that is not read, several results, the other stack, memory, a jump
    (format t "no tile:~{ ~A~}~%"
            (remove-if (lambda (n) (named all n)) '("NIP" "NIP2" "NIPr" "NIP2r" "POP" "DUP" "SWP" "OVR" "STH" "LDZ" "JMP")))
    (format t "slot accessors of a byte stack:~{ ~(~A~)~}~%"
            (remove-if-not #'fboundp '(uxn-why-not uxn-insn-result uxn-guest-result uxn-moves uxn-gpr-width
                                       uxn-stack-normal)))
    (format t "by name: ~{~(~A~)~^ ~}~%"
            (loop for tl in all
                  when (member (string (getf tl :op)) '("ADD2" "ADD2r" "LIT") :test #'string-equal)
                    collect (string (getf (uxn-tile-of 'isa.uxn::uxn (getf tl :op)) :op))))
    (format t "a cover takes ~D: the return stack's ~D, keeping ones ~D, add2 ~:[no~;yes~], lit ~:[no~;yes~]~%"
            (length taken) (count "RSP" taken :key (lambda (tl) (getf tl :stack)) :test #'string=)
            (count-if (lambda (tl) (getf tl :keep)) taken) (named taken "ADD2") (named taken "LIT"))
    (multiple-value-bind (cost plan)
        (with-isel-host (host)
          (cover (canon '(wrap 16 (+ (:reg a) (:reg b)))) :i16 nil (make-hash-table :test 'equal)))
      (format t "uxn cover of a 16-bit sum: ~S ~S~%" cost (and plan (plan-ops plan))))))

;; the builder on writes made by hand: a byte on the working stack, its pointer moved by DELTA
(labels ((at (k) `(+ +uxn-wst+ (wrap 8 (+ (:rf wsp) ,k))))
         (below (k) `(mem-read 8 ,(at k)))
         (tile (delta value)
           (byte-stack-tile '(("WSP" "+UXN-WST+")) :made
                            (list (cons '(:place (:rf wsp)) `(wrap 8 (+ (:rf wsp) ,delta)))
                                  (cons '(:effect mem-write 0) `(mem-write 8 ,(at (- delta 1)) ,value)))
                            nil nil :isel #'reads-other-state-p (lambda (x widths) (declare (ignore widths)) (simp x)))))
  (format t "offsets: ~S ~S ~S~%" (byte-stack-offset '(+ (:rf wsp) 255) "WSP")
          (byte-stack-offset '(wrap 8 (- (:rf wsp) 2)) "WSP") (byte-stack-offset '(+ (:rf wsp) 130) "WSP"))
  (format t "read at 255 above the pointer: ~S~%" (getf (tile 0 (below 255)) :body))
  (format t "an unknown byte: ~S~%" (tile 1 :unknown))
  (format t "another register: ~S~%" (tile 1 '(:rf rsp)))
  (format t "a byte above the pointer: ~S~%" (tile 1 (below 0)))
  (format t "a removed byte not read: ~S~%" (tile -1 (below -1)))
  (let ((tl (tile 0 `(+ ,(below -1) 0))))
    (format t "raw ~(~S~), body ~(~S~)~%" (getf tl :raw) (getf tl :body))))
