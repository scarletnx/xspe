;;;; deftile.lisp - Tilera generated encodings and DEFTILEGX / DEFTILEPRO wrappers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tile)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *tile-encodings* nil "((name arch mnem pipes) ...), last defined first")

  (defun tile-encoding-entry (name)
    (or (assoc name *tile-encodings*)
        (error "no Tilera encoding ~S in src/isa/tile/gen/" name)))

  (defun tile-encoding-pipes (name)
    (fourth (tile-encoding-entry name)))

  (defun tile-encodings (&optional arch)
    (let ((all (reverse *tile-encodings*)))
      (if arch
          (remove-if-not (lambda (e) (eq (second e) arch)) all)
          all)))

  (defun tile-pipe-isa (pipe-sym)
    (ecase pipe-sym
      (x0 'tile-x0) (x1 'tile-x1) (y0 'tile-y0) (y1 'tile-y1) (y2 'tile-y2)))

  (defun tile-enc-has-field-p (enc fname)
    (not (null (search (concatenate 'string fname ":") enc)))))

(defmacro deftileenc (name &key arch mnem pipes)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *tile-encodings*
           (cons (list ',name ,arch ,mnem ',pipes)
                 (remove ',name *tile-encodings* :key #'first)))
     ',name))

(defmacro deftilegx (name &rest options-and-body)
  "Define a TILE-Gx instruction across every VLIW pipe listed in gen/tilegx.lisp."
  (let ((pipes (tile-encoding-pipes name)))
    `(progn
       ,@(loop for (psym enc) in pipes
               collect `(definsn ,(tile-pipe-isa psym) ,name ,enc (:feature :tilegx)
                          ,@options-and-body)))))

(defmacro deftilepro (name &rest options-and-body)
  "Define a TILEPro instruction across every VLIW pipe listed in gen/tilepro.lisp.
   Automatically ignores folded static-network bit SN and assembles split Y2 RA1:RA0."
  (let* ((pipes (tile-encoding-pipes name))
         (opts nil)
         (body options-and-body))
    (loop while (and body (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    `(progn
       ,@(loop for (psym enc) in pipes
               for has-sn = (tile-enc-has-field-p enc "sn")
               for split-ra = (tile-enc-has-field-p enc "ra1")
               collect `(definsn ,(tile-pipe-isa psym) ,name ,enc (:feature :tilepro)
                          ,@opts
                          ,@(when has-sn '((declare (ignore sn))))
                          ,(if split-ra
                               `(let ((ra (logior (ash ra1 1) ra0)))
                                  ,@body)
                               `(progn ,@body)))))))
