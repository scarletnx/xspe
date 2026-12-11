;; SPDX-License-Identifier: GPL-3.0-or-later
;; an EQUAL hash table's key that is a DAG: a form whose parts are one object at many places (isel's forms,
;; a LET's value at each of its reads). Its hash reads a bounded part of it, not the tree it unfolds to
;; (2^100 conses here), so the table finds it at once (and against ECL under XSPE_ECL_ORACLE)
(defun dag (n leaf)
  "a form N deep, each level reading the one under it twice"
  (let ((x (list leaf)))
    (dotimes (i n x)
      (setq x (list 'f x x)))))
(let ((tab (make-hash-table :test 'equal))
      (a (dag 100 'a))
      (b (dag 3 'b)))
  (setf (gethash a tab) 1
        (gethash b tab) 2
        (gethash (dag 3 'c) tab) 3)
  (format t "~S~%" (list (gethash a tab) (gethash b tab) (gethash (dag 3 'b) tab) (gethash (dag 3 'c) tab)
                         (gethash (dag 3 'd) tab) (hash-table-count tab))))
;; keys alike in their first parts and unlike past them: told apart (EQUAL), each found
(let ((tab (make-hash-table :test 'equal))
      (keys (loop for i below 40 collect (append (make-list 300 :initial-element 'x) (list i)))))
  (loop for k in keys for i from 0 do (setf (gethash k tab) i))
  (format t "~S~%" (list (hash-table-count tab)
                         (loop for i below 40 always (eql (gethash (append (make-list 300 :initial-element 'x) (list i)) tab) i))
                         (gethash (append (make-list 300 :initial-element 'x) (list 40)) tab))))
