;; An instruction isel covers whose plans the register map cannot hold is
;; left to the interpreter: where the emitters are generated a line must say
;; so, with what the plans need and what the map gives (src/rec/gen.lisp's
;; rec-unfit-line). The map here has one XMM temporary (unfitm.lisp).
(in-package :rec)

;; no spill area, as a guest's state without one: the lines of what stays interpreted (rec_spill has the
;; spill's)
(setq *rec-gen-spill-slots* 0)

(defun op-node (op &rest children)
  (let ((tile (or (isel::x86-tile-of op) (error "no x86 tile ~S" op))))
    (list* :op op (getf tile :rkind) (getf tile :okinds) children)))

(let* ((insn (find-insn 'isa.spu::spu 'isa.spu::a))
       ;; (ra + rb) & (ra - rb): two XMM values held at once, then a third for neither
       (wide (list 0 nil
                   (list (cons '(:gpr isa.spu::rt)
                               (op-node 'isa.x86::pand.xmm.xmm/m128
                                        (op-node 'isa.x86::paddd.xmm.xmm/m128
                                                 '(:leaf (:reg isa.spu::ra)) '(:leaf (:reg isa.spu::rb)))
                                        (op-node 'isa.x86::psubd.xmm.xmm/m128
                                                 '(:leaf (:reg isa.spu::rb)) '(:leaf (:reg isa.spu::ra))))))
                   nil))
       ;; rt = ra: one XMM value
       (narrow (list 0 nil (list (cons '(:gpr isa.spu::rt) '(:leaf (:reg isa.spu::ra)))) nil)))
  (format t "the map's scratch XMM: ~D~%" +rec-nvscratch+)
  (format t "a plan too wide: ~A~%" (rec-unfit-line insn (list wide)))
  (format t "a plan that fits: ~A~%" (rec-unfit-line insn (list narrow)))
  (format t "a wide and a fitting variant: ~A~%" (rec-unfit-line insn (list wide narrow)))
  (format t "a wide and a fitting variant, what is left out: ~A~%" (rec-left-out-line insn (list wide narrow)))
  (format t "every variant fits, or none, what is left out: ~A ~A~%"
          (rec-left-out-line insn (list narrow narrow)) (rec-left-out-line insn (list wide wide)))
  ;; a choice of the instruction's fields that is as wide as its wider side, beside a variant that fits: taken apart,
  ;; its narrow side has its place and the wide one alone is left out
  (let* ((choice (list 0 nil
                       (list (cons '(:gpr isa.spu::rt)
                                   (list :static '(= isa.spu::rb 0) (cdr (first (third narrow))) (cdr (first (third wide))))))
                       nil))
         (parts (variants-fitted (list choice narrow) (fits-on 'isa.spu::spu))))
    (format t "a choice beside a fitting variant: ~A~%" (rec-left-out-line insn (list choice narrow)))
    (format t "its parts, the guards of each and whether it fits:~:{ ~S ~A~}~%"
            (mapcar (lambda (v) (list (second v) (and (funcall (fits-on 'isa.spu::spu) v) t))) parts))
    (format t "and what is left out: ~A~%" (rec-left-out-line insn parts)))
  ;; a second choice on the side that has its place: that side is good as it is and stays one part
  (let ((v (list 0 nil
                 (list (cons '(:gpr isa.spu::rt)
                             (list :static '(= isa.spu::rb 0) (cdr (first (third wide)))
                                   (list :static '(= isa.spu::ra 0) '(:leaf 5) (cdr (first (third narrow)))))))
                 nil)))
    (format t "a choice under a choice, the guards of its parts:~{ ~S~}~%  of each part there is:~{ ~S~}~%"
            (mapcar #'second (variants-fitted (list v) (fits-on 'isa.spu::spu)))
            (mapcar #'second (variants-static-split (list v)))))
  (let ((*rec-fit-tally* (list 0 0 0)))
    (dolist (vs (list (list narrow) (list wide) (list wide narrow) nil)) (rec-say-unfit insn vs (constantly nil)))
    (format t "summed up: ~A~%" (rec-fit-summary 'isa.spu::spu)))
  (format t "no variant (isel does not cover it): ~A~%" (rec-unfit-line insn nil))
  (format t "said where the emitters are generated, and the instruction left out: ~A~%"
          (rec-say-unfit insn (list wide))))

;; (ra & c0 & ... & c23) read four times, each xored with a constant of its own, the four or'ed: as trees the
;; chain is computed again at each reader, 3 XMM and 100 reads of the pool (each, as WRITES-FIT-P takes trees,
;; a value of its own); shared, 4 XMM and 28 values read once each. Neither fits, and the line says the shared
;; plans', the nearer to fitting: the SPU's fa holds 13 XMM and reads the pool 49926 times as trees, 22 and 142
;; shared
(let* ((insn (find-insn 'isa.spu::spu 'isa.spu::a))
       (x (let ((x '(:leaf (:reg isa.spu::ra))))
            (dotimes (i 24 x) (setq x (op-node 'isa.x86::pand.xmm.xmm/m128 x (list :leaf (+ #x10000 i)))))))
       (r (reduce (lambda (a b) (op-node 'isa.x86::por.xmm.xmm/m128 a b))
                  (loop for j from 0 below 4
                        collect (op-node 'isa.x86::pxor.xmm.xmm/m128 x (list :leaf (+ #x20000 j))))))
       (deep (list 0 nil (list (cons '(:gpr isa.spu::rt) r)) nil)))
  (format t "trees far past the pool, shared plans nearer: ~A~%" (rec-unfit-line insn (list deep))))

;; a choice of the instruction's fields whose cases are one computation over another operand: the choice goes down to
;; that operand, and the operations are written once. Two constants are one; where nothing but the choice's own place
;; is left, or the difference is an immediate, the variant is as it was
(let* ((ra '(:leaf (:reg isa.spu::ra))) (rb '(:leaf (:reg isa.spu::rb))) (test '(= isa.spu::rb 0)))
  (flet ((both (x) (op-node 'isa.x86::pand.xmm.xmm/m128 (op-node 'isa.x86::paddd.xmm.xmm/m128 x ra)
                            (op-node 'isa.x86::psubd.xmm.xmm/m128 ra x)))
         (shifted (n) (op-node 'isa.x86::pslld.xmm.imm8 ra (list :leaf n)))
         (say (what a b)
           (let* ((v (list 0 nil (list (cons '(:gpr isa.spu::rt) (list :static test a b))) nil)) (l (variant-choices-lowered v)))
             (labels ((show (p) (case (car p)
                                  (:leaf (second p))
                                  (:static (list :static (second p) (show (third p)) (show (fourth p))))
                                  (t (cons (second p) (mapcar #'show (cddddr p)))))))
               (format t "~A: ~:[~S~;as it was~]~%" what (eq l v) (show (cdr (first (third l)))))))))
    (say "a constant or a register" (both '(:leaf 5)) (both rb))
    (say "two constants" (both '(:leaf 5)) (both '(:leaf 7)))
    (say "another operation" (both rb) (op-node 'isa.x86::paddd.xmm.xmm/m128 ra rb))
    (say "another immediate" (shifted 3) (shifted 4))))
