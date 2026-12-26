;;;; simd.lisp - lane operations and deterministic relaxed SIMD choices [WASM3] 4.2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.wasm)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun wasm-wide-lane (key)
    (destructuring-bind (kind ty sep count src sep2 count2 op &rest flags) key
      (declare (ignore sep count sep2 count2))
      (let* ((w (wasm-width ty)) (sw (wasm-width src)) (n (floor 128 w))
             (signed (or (member :s flags) (eq kind :vextternop)))
             (j (if (member :high flags) `(+ i ,n) 'i)))
        (labels ((part (v index)
                   (let ((p `(lane-le ,sw ,v ,index))) (if signed `(sext ,sw ,p) p)))
                 (pair (size products)
                   `(+ ,@(loop for k below size for index = `(+ (* i ,size) ,k)
                               collect (if products `(* ,(part 'a index) ,(part 'b index)) (part 'a index))))))
          (ecase kind
            (:vnarrow
             `(effect (a b)
                (vlanes-le ,w ,n (i)
                  ,(wasm-clamp-form w (eq op :s)
                     `(sext ,sw (lane-le ,sw (if (< i ,(floor n 2)) a b) (mod i ,(floor n 2))))))))
            (:vcvtop
             `(effect (a)
                (vlanes-le ,w ,(min n (floor 128 sw)) (i)
                  (let ((x (lane-le ,sw a ,j))) ,(wasm-convert ty src op flags)))))
            (:vextunop `(effect (a) (vlanes-le ,w ,n (i) ,(pair 2 nil))))
            (:vextbinop
             `(effect (a b) (vlanes-le ,w ,n (i)
                               ,(ecase op
                                  (:extmul `(* ,(part 'a j) ,(part 'b j)))
                                  ((:dot :relaxed_dot) (pair 2 t))))))
            ;; the products are paired in lanes of twice the source's width, which wrap, then widened and paired
            (:vextternop
             `(effect (a b c)
                (vlanes-le ,w ,n (i)
                  (+ (lane-le ,w c i)
                     ,@(loop for h below 2
                             collect `(sext ,(* 2 sw)
                                            (+ ,@(loop for k below 2 for index = `(+ (* i 4) ,(+ (* 2 h) k))
                                                       collect `(* ,(part 'a index) ,(part 'b index)))))))))))))))

  (defun wasm-simd (key)
    (let* ((kind (first key)) (ty (second key)) (w (wasm-width ty)) (n (floor 128 w))
           (op (if (= w 128) (third key) (fifth key))) (mode (sixth key)))
      (case kind
        ((:vnarrow :vcvtop :vextunop :vextbinop :vextternop) (wasm-wide-lane key))
        (:vsplat `(effect (a) (vsplat ,w (wrap ,w a))))
        (:vextract_lane
         `(effect (a) (let ((x (lane-le ,w a (reg lane-id))))
                        ,(if (eq op :s) `(wrap 32 (sext ,w x)) 'x))))
        (:vreplace_lane `(effect (a b) (set-lane-le ,w a (reg lane-id) b)))
        (:vshuffle '(effect (a b)
                      (vlanes-le 8 16 (i)
                        (let ((j (lane-le 8 (reg imm) i)))
                          (lane-le 8 (if (< j 16) a b) (logand j 15))))))
        (:vswizzlop '(effect (a b)
                       (vlanes-le 8 16 (i)
                         (let ((j (lane-le 8 b i))) (if (< j 16) (lane-le 8 a j) 0)))))
        (:vvtestop '(effect (a) (b2i (/= a 0))))
        (:vtestop `(effect (a) (b2i (and ,@(loop for i below n collect `(/= 0 (lane-le ,w a ,i)))))))
        (:vbitmask `(effect (a) (vlanes-le 1 ,n (i) (bit-at (lane-le ,w a i) ,(1- w)))))
        (t
         (let* ((vars (ecase kind ((:vunop :vvunop) '(a))
                                  ((:vbinop :vvbinop :vrelop :vshiftop) '(a b))
                                  ((:vternop :vvternop) '(a b c))))
                (expr (wasm-scalar ty op mode)))
           (if (member kind '(:vvunop :vvbinop :vvternop))
               ;; the 128 bits as one
               `(effect ,vars (let ,(mapcar #'list '(x y z) vars) ,expr))
               `(effect ,vars
                  (vlanes-le ,w ,n (i)
                    (let ,(loop for var in vars for lane in '(x y z)
                                collect (list lane (if (and (eq var 'b) (eq kind :vshiftop))
                                                       '(wrap 32 b) `(lane-le ,w ,var i))))
                      ,(if (eq kind :vrelop) `(- ,expr) expr)))))))))))
