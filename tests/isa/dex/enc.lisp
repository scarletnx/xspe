;;;; enc.lisp - DEX checks [DEX039].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dex)

(unless (= (length *dex-rows*) 224) (error "incorrect DEX count"))
(loop for (name code fmt) in (reverse *dex-rows*) for i from 0 do
  (let* ((info (find-insn 'dex (dex-name name)))
         (args (loop for (field pos width) in (insn-fields info)
                     append (list (intern (symbol-name field) :keyword) (wrap width (+ pos code 3)))))
         (units (coerce (apply #'dex-assemble name args) 'vector)))
    (multiple-value-bind (actual fields end word) (dex-read units)
      (unless (and (equal name actual) (equal args fields) (= end (dex-length fmt))
                   (= i (dex-decode word)) (= code (wrap 8 word)))
        (error "DEX round trip ~A ~S" name args)))))

(defun check-units (units name &rest fields)
  (unless (equal units (apply #'dex-assemble name fields))
    (error "DEX format ~A expected ~S" name units)))

;; Raw code units from the Android field diagrams [DEX039].
(check-units '(#xf312) "const/4" :a 3 :b -1)
(check-units '(#x0003 #x1234 #xfedc) "move/16" :a #x1234 :b #xfedc)
(check-units '(#x0718 #xcdef #x89ab #x4567 #x0123) "const-wide" :a 7 :b #x0123456789abcdef)
(check-units '(#x05d8 #xf703) "add-int/lit8" :a 5 :b 3 :c -9)
(check-units '(#x55fa #x3456 #x4321 #x789a) "invoke-polymorphic" :a 5 :b #x3456
             :c 1 :d 2 :e 3 :f 4 :g 5 :h #x789a)
(check-units '(#x08fb #x1234 #x0100 #x4567) "invoke-polymorphic/range"
             :a 8 :b #x1234 :c #x100 :h #x4567)
(check-units '(#x011b #x3210 #x7654) "const-string/jumbo" :a 1 :b #x76543210)
(check-units '(#xfe28) "goto" :a -2)
(dolist (word '(#x3e #x73 #x79 #x7a #xe3 #xf9 #x100 #x200 #x300 #x10e))
  (unless (= -1 (dex-decode word)) (error "reserved word accepted ~X" word)))
