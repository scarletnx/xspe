;;;; A64 host tiles derived directly from src/isa/a64 DEFINSNs (src/isel/a64.lisp):
;;;; checks semantic soundness (:body == :raw on concrete samples) and encoding round-trip
;;;; (every field assigned, encoded word decodes back to its exact DEFINSN as most-specific match).
(in-package :isel)

(defun a64-tile-sample-word (tl)
  (let* ((insn (find-insn 'isa.a64::a64 (getf tl :insn)))
         (w (insn-match insn))
         (fields (getf tl :fields))
         (fixed (getf tl :fixed))
         (same (getf tl :same))
         (exprs (getf tl :exprs))
         (bits (getf tl :bits))
         (vals (loop for k in (getf tl :okinds) for idx from 1
                     collect (if (consp k) 1 (+ 2 idx))))
         (by-field (loop for f in fields for v in vals collect (cons f v)))
         (set-fields nil))
    (flet ((put-field (f v)
             (let ((fi (find (symbol-name f) (insn-fields insn)
                             :key (lambda (x) (symbol-name (first x))) :test #'string=)))
               (unless fi (error "tile ~A: ~S has no field ~S" (getf tl :op) (getf tl :insn) f))
               (setq w (logior w (ash (logand v (1- (ash 1 (third fi)))) (second fi))))
               (push (symbol-name f) set-fields))))
      (put-field 'isa.a64::rd 1)
      (loop for (f . v) in by-field
            unless (string= (symbol-name f) "RD")
              do (unless (find (symbol-name f) exprs :key (lambda (e) (symbol-name (car e))) :test #'string=)
                   (when (find (symbol-name f) (insn-fields insn)
                               :key (lambda (x) (symbol-name (first x))) :test #'string=)
                     (put-field f v))))
      (dolist (f (rest same))
        (put-field f (cdr (assoc (first same) by-field))))
      (dolist (e exprs)
        (put-field (car e) (eval (sublis by-field (cdr e)))))
      (loop for (f . v) in fixed do (put-field f v))
      (loop for (b . v) in bits
            do (setq w (logior (logandc2 w (ash 1 b)) (ash v b))))
      (dolist (fi (insn-fields insn))
        (unless (member (symbol-name (first fi)) set-fields :test #'string=)
          (error "tile ~A: unset field ~S on ~S" (getf tl :op) (first fi) (getf tl :insn))))
      w)))

(let* ((ts (a64-tiles))
       (forms (a64-insn-tiles))
       (all (isa-insn-list 'isa.a64::a64))
       (samples '(0 1 2 7 15 31 32 63 #x7FFFFFFF #x80000000 #xFFFFFFFF
                  #x123456789ABCDEF0 #x7FFFFFFFFFFFFFFF #x8000000000000000 #xFFFFFFFFFFFFFFFF))
       (sem-bad 0)
       (enc-bad 0))
  (loop for tl in forms for idx from 1
        do (let* ((params (getf tl :params))
                  (okinds (getf tl :okinds))
                  (raw-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap 64 ,(getf tl :raw)))))
                  (body-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap 64 ,(getf tl :body))))))
             (dotimes (trial 8)
               (let* ((vals (loop for k in okinds for j from 0
                                  collect (let ((v (nth (mod (+ trial (* 3 j) idx) (length samples)) samples)))
                                            (if (consp k) (logand v (1- (ash 1 (second k)))) v))))
                      (r1 (apply raw-fn vals))
                      (r2 (apply body-fn vals)))
                 (unless (= r1 r2)
                   (incf sem-bad)
                   (format t "SEM MISMATCH ~A vals=~S raw=~X body=~X~%" (getf tl :op) vals r1 r2)))))
           (let* ((word (a64-tile-sample-word tl))
                  (want (getf tl :insn))
                  (matches (loop for i in all
                                 when (= (logand word (insn-mask i)) (insn-match i))
                                   collect i))
                  (best-pop (loop for i in matches maximize (logcount (insn-mask i))))
                  (winners (loop for i in matches
                                 when (= (logcount (insn-mask i)) best-pop)
                                   collect (insn-name i))))
             (unless (and (= (length winners) 1) (eq (first winners) want))
               (incf enc-bad)
               (format t "ENC MISMATCH ~A word=~8,'0X want=~S winners=~S~%" (getf tl :op) word want winners))))
  (format t "A64 tiles: ~D total (~D derived form tiles), gpr-width ~D~%"
          (length ts) (length forms) (host-gpr-width 'isa.a64::a64))
  (format t "soundness: ~D semantic mismatches, ~D encode/decode mismatches~%" sem-bad enc-bad)
  (dolist (op '("add-addsub-shift-64" "sub-addsub-shift-64/rn31" "orn-log-shift-64/rn31"
                "add-addsub-ext-64/opt6" "madd-64/ra31" "smaddl/ra31" "umaddl/ra31"
                "movk-64/hw0" "rev-32" "rev-64" "rbit-int-64" "cls-int-64"
                "ubfm-64/ext32" "sbfm-64/ext32" "extr-64/ror" "extr-64/rol"))
    (let ((tl (a64-tile-of op)))
      (format t "  ~A insn=~(~A~) tied=~S bits=~S body=~S~%"
              op (getf tl :insn) (getf tl :tied) (getf tl :bits) (getf tl :body)))))
