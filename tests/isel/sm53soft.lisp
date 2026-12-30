;;;; sm53soft.lisp - Maxwell float operations that a device has no exact mode for, in integers: none refused, none approximated.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each program on two translators of the exact hosts: one of a device that declares NaNs alone, neither denormal mode
;;;; nor a fused FFMA, and one of a device that declares all. The first multiplies, adds and compares in integers what may
;;;; not be flushed; the second takes its own operation, but toward zero, or where one program flushes and does not.
;;;; That the integer forms are right is isel_grvexp's.

(in-package :isel)

(defmacro soft53-define (name hosts modes)
  `(define-spv-translator ,name :isa isa.nvsass::sm53 :hosts ,hosts :device-modes ,modes
     :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
     :combine isa.nvsass::*sm53-modifier-sets*
     :io (:in isa.nvsass::ain :out isa.nvsass::aout)
     :names (isa.nvsass::exit isa.nvsass::fmul-r isa.nvsass::fadd-r isa.nvsass::ffma-r isa.nvsass::ipa
             isa.nvsass::ast isa.nvsass::mufu isa.nvsass::fsetp-r isa.nvsass::fset-r isa.nvsass::fmnmx-r
             isa.nvsass::fcmp-r isa.nvsass::f2f-r isa.nvsass::f2i-r isa.nvsass::i2f-r isa.nvsass::rro-r)))

(soft53-define sm53soft (:spv-float-flush :spv-float) (:nan-preserve))
(soft53-define sm53sofa (:spv-float-flush-fma :spv-float-fma) (:nan-preserve :denorm-preserve :denorm-flush :fma :fma64))
;; a device with shaderFloat64 but no VK_KHR_shader_fma: FFMA goes through binary64 round to odd
(soft53-define sm53f64 (:spv-float-flush :spv-float)
  (:nan-preserve :denorm-preserve :denorm-flush :float64))

(defun soft53-ops (words n)
  "WORDS[0..N)'s operations that compute with floats, and all its instructions"
  (let ((float 0) (all 0) (at 5)
        (ops (list (isa.spirv::spv-opcode isa.spirv::OpFAdd) (isa.spirv::spv-opcode isa.spirv::OpFSub)
                   (isa.spirv::spv-opcode isa.spirv::OpFMul) (isa.spirv::spv-opcode isa.spirv::OpFDiv)
                   (isa.spirv::spv-opcode isa.spirv::OpFmaKHR))))
    (loop while (< at n)
          do (incf all)
             (when (member (logand (aref words at) #xFFFF) ops) (incf float))
             (incf at (ash (aref words at) -16)))
    (values float all)))

(defmacro soft53-run (name x items harness)
  "translate ITEMS: a line's part, the host taken and the module's operations"
  (flet ((s (n) (intern (format nil "~A-~A" name n) :isel)))
    `(let ((words (isa.nvsass:sm53-program (append ,items '((isa.nvsass::exit))))))
       (dotimes (i (length words)) (setf (aref (,(s "CODE") ,x) i) (aref words i)))
       (let ((m (,(s "TRANSLATE") ,x (length words) 0 ,harness)))
         (if (= m 0)
             (format t " refused (why ~D)" (,(s "WHY") ,x))
             (multiple-value-bind (float all) (soft53-ops (,(s "WORDS") ,x) m)
               (format t " host ~D, approximated ~D, ~D float of ~D" (,(s "ENV") ,x) (,(s "RELAXED") ,x) float all)))))))

(defvar *sm53soft* (make-sm53soft-xl))
(defvar *sm53sofa* (make-sm53sofa-xl))
(defvar *sm53f64* (make-sm53f64-xl))

(defmacro soft53-io (name x)
  "a vertex program's attribute 0 and position"
  (flet ((s (n) (intern (format nil "~A-~A" name n) :isel)))
    `(let ((iface (,(s "IFACE") ,x)))
       (shade-iface-reset iface (gfx-code shade-stage vertex))
       (shade-iface-input iface 0 (gfx-code shade-slot attribute) 0 0)
       (shade-iface-output iface 0 (gfx-code shade-slot position) 0)
       (dotimes (c 4)
         (setf (aref (,(s "IN-MAP") ,x) (+ 32 c)) (+ 1 c) (aref (,(s "OUT-WORD") ,x) c) (+ 1 28 c))))))

(soft53-io sm53soft *sm53soft*)
(soft53-io sm53sofa *sm53sofa*)
(soft53-io sm53f64 *sm53f64*)

(dolist (c '(("fmul.ftz" (fmul-r :rd 4 :ra 6 :rb 7 :fmz 1))
             ("fmul" (fmul-r :rd 4 :ra 6 :rb 7))
             ("fmul.fmz" (fmul-r :rd 4 :ra 6 :rb 7 :fmz 2))
             ("fmul neg" (fmul-r :rd 4 :ra 6 :rb 7 :neg-b 1))
             ("fmul.sat" (fmul-r :rd 4 :ra 6 :rb 7 :sat 1))
             ("fmul neg sat" (fmul-r :rd 4 :ra 6 :rb 7 :neg-b 1 :sat 1))
             ("fmul.d2" (fmul-r :rd 4 :ra 6 :rb 7 :scale 1))
             ("fmul.rz" (fmul-r :rd 4 :ra 6 :rb 7 :rnd 3))
             ("fmul.rm" (fmul-r :rd 4 :ra 6 :rb 7 :rnd 1))
             ("fmul.rp" (fmul-r :rd 4 :ra 6 :rb 7 :rnd 2))
             ("fmul.ftz.rz" (fmul-r :rd 4 :ra 6 :rb 7 :fmz 1 :rnd 3))
             ("fmul.rz neg" (fmul-r :rd 4 :ra 6 :rb 7 :rnd 3 :neg-b 1))
             ("fadd.ftz" (fadd-r :rd 4 :ra 6 :rb 7 :ftz 1))
             ("fadd" (fadd-r :rd 4 :ra 6 :rb 7))
             ("fadd neg-b" (fadd-r :rd 4 :ra 6 :rb 7 :neg-b 1))
             ("fadd abs-a" (fadd-r :rd 4 :ra 6 :rb 7 :abs-a 1))
             ("fadd.sat" (fadd-r :rd 4 :ra 6 :rb 7 :sat 1))
             ("fadd.rz" (fadd-r :rd 4 :ra 6 :rb 7 :rnd 3))
             ("fadd.ftz.rz" (fadd-r :rd 4 :ra 6 :rb 7 :rnd 3 :ftz 1))
             ("ffma.ftz" (ffma-r :rd 4 :ra 6 :rb 7 :rc 8 :fmz 1))
             ("ffma" (ffma-r :rd 4 :ra 6 :rb 7 :rc 8))
             ("ffma neg-c" (ffma-r :rd 4 :ra 6 :rb 7 :rc 8 :neg-c 1))
             ("ffma.sat" (ffma-r :rd 4 :ra 6 :rb 7 :rc 8 :sat 1))
             ("ffma.rz" (ffma-r :rd 4 :ra 6 :rb 7 :rc 8 :rnd 3))
             ("ffma.ftz.rz" (ffma-r :rd 4 :ra 6 :rb 7 :rc 8 :rnd 3 :fmz 1))
             ("ipa.mul" (ipa :rd 7 :ra 255 :rb 255 :rc 255 :attr #x84 :mode 0 :pred-d 7) 
              (ipa :rd 4 :ra 255 :rb 7 :rc 255 :attr #x80 :mode 1 :pred-d 7) (ast :rd 4 :ra 255 :offset #x70 :size 0 :rc 255))
             ("ipa.mul.sat" (ipa :rd 7 :ra 255 :rb 255 :rc 255 :attr #x84 :mode 0 :pred-d 7) 
              (ipa :rd 4 :ra 255 :rb 7 :rc 255 :attr #x80 :mode 1 :pred-d 7 :sat 1) (ast :rd 4 :ra 255 :offset #x70 :size 0 :rc 255))
             ("rcp" (mufu :rd 4 :ra 6 :fn 4))
             ("rcp.sat" (mufu :rd 4 :ra 6 :fn 4 :sat 1))
             ("cos" (mufu :rd 4 :ra 6 :fn 0))
             ("sin" (mufu :rd 4 :ra 6 :fn 1))
             ("ex2" (mufu :rd 4 :ra 6 :fn 2))
             ("lg2" (mufu :rd 4 :ra 6 :fn 3))
             ("rsq" (mufu :rd 4 :ra 6 :fn 5))
             ("sqrt" (mufu :rd 4 :ra 6 :fn 8))
             ("fsetp lt" (fsetp-r :pred-d 0 :pred-dn 7 :ra 6 :rb 7 :cmp 1 :pred-s 7))
             ("fsetp.ftz lt" (fsetp-r :pred-d 0 :pred-dn 7 :ra 6 :rb 7 :cmp 1 :pred-s 7 :ftz 1))
             ("fset lt" (fset-r :rd 4 :ra 6 :rb 7 :cmp 1 :pred-s 7))
             ("fset.bf ne" (fset-r :rd 4 :ra 6 :rb 7 :cmp 13 :pred-s 7 :bf 1))
             ("fmnmx" (fmnmx-r :rd 4 :ra 6 :rb 7 :pred-s 7))
             ("fmnmx.ftz" (fmnmx-r :rd 4 :ra 6 :rb 7 :pred-s 7 :ftz 1))
             ("fcmp" (fcmp-r :rd 4 :ra 6 :rb 7 :rc 8 :cmp 1))
             ("f2f" (f2f-r :rd 4 :rb 7 :src-fmt 2 :dst-fmt 2))
             ("f2f.floor" (f2f-r :rd 4 :rb 7 :src-fmt 2 :dst-fmt 2 :int-rnd 1 :rnd 1))
             ("f2f.sat" (f2f-r :rd 4 :rb 7 :src-fmt 2 :dst-fmt 2 :sat 1))
             ("f2f.f16" (f2f-r :rd 4 :rb 7 :src-fmt 2 :dst-fmt 1))
             ("f2i.trunc" (f2i-r :rd 4 :rb 7 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 3))
             ("f2i.floor" (f2i-r :rd 4 :rb 7 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 1))
             ("i2f" (i2f-r :rd 4 :rb 7 :src-fmt 2 :dst-fmt 2 :signed 1))
             ("rro" (rro-r :rd 4 :rb 7))
             ("fmul.ftz, fmul" (fmul-r :rd 4 :ra 6 :rb 7 :fmz 1) (fmul-r :rd 5 :ra 6 :rb 4))
             ("fadd.ftz, ffma, fmul.rz" (fadd-r :rd 4 :ra 6 :rb 7 :ftz 1) (ffma-r :rd 5 :ra 6 :rb 4 :rc 8)
              (fmul-r :rd 9 :ra 6 :rb 5 :rnd 3))))
  (format t "~A: no mode" (first c))
  (soft53-run sm53soft *sm53soft* (rest c) (if (eql 0 (search "ipa" (first c))) 0 1))
  (format t "; every mode")
  (soft53-run sm53sofa *sm53sofa* (rest c) (if (eql 0 (search "ipa" (first c))) 0 1))
  (format t "; f64")
  (soft53-run sm53f64 *sm53f64* (rest c) (if (eql 0 (search "ipa" (first c))) 0 1))
  (format t "~%"))
