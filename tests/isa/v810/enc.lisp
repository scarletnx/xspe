;;;; enc.lisp - NEC V810 / VUE 100% encoding coverage, manual checks and encoder round-trips.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.v810)

;; 1. Verify all 91 generated encodings are defined with semantics on v810vue
(let* ((all (v810-encodings))
       (defined (isa-insn-list 'v810))
       (missing (remove-if (lambda (e) (find (first e) defined :key #'insn-name)) all)))
  (when missing
    (error "v810vue missing generated encodings: ~S" (mapcar #'first missing)))
  (unless (= (length all) 91)
    (error "expected 91 generated V810/VUE encodings, got ~D" (length all)))
  (format t "generated ~D defined ~D~%" (length all) (length defined)))

;; 2. Verify exact 16-bit & 32-bit encodings against NEC V810 Architecture Manual [V810UM]
(defparameter *v810-enc-cases*
  '(((mov 1 2)             (#x0041))
    ((add 1 2)             (#x0441))
    ((sub 1 2)             (#x0841))
    ((jmp 31)              (#x181F)) ; jmp [lp]
    ((mul 1 2)             (#x2041))
    ((movi -1 2)           (#x405F))
    ((setf 2 3)            (#x4862)) ; setf e, r3
    ((ei)                  (#x5800))
    ((di)                  (#x7800))
    ((reti)                (#x6400))
    ((halt)                (#x6800))
    ((trap 5)              (#x6005))
    ((ldsr 2 5)            (#x7045)) ; ldsr r2, PSW
    ((stsr 5 2)            (#x7445)) ; stsr PSW, r2
    ((movbsu)              (#x7C0B))
    ((sch1bsu)             (#x7C02))
    ((bne -4)              (#x95FC)) ; 100 1010 111111100
    ((br 6)                (#x8A06))
    ((nop)                 (#x9A00))
    ((movea -8 3 3)        (#xA063 #xFFF8))
    ((movhi #x1234 0 1)    (#xBC20 #x1234))
    ((ori #x5678 1 1)      (#xB021 #x5678))
    ((jal 16)              (#xAC00 #x0010))
    ((ldw 8 3 1)           (#xCC23 #x0008))
    ((stw 1 -4 3)          (#xDC23 #xFFFC))
    ((caxi 0 1 2)          (#xE841 #x0000))
    ((addf.s 1 2)          (#xF841 #x1000))
    ((trnc.sw 1 2)         (#xF841 #x2C00))
    ((xb 0 2)              (#xF840 #x2000))
    ((xh 0 2)              (#xF840 #x2400))
    ((rev 1 2)             (#xF841 #x2800))
    ((mpyhw 1 2)           (#xF841 #x3000))))

(let ((n 0))
  (dolist (c *v810-enc-cases*)
    (let ((got (v810-assemble (list (first c)) 0))
          (want (second c)))
      (unless (equal got want)
        (error "encoding mismatch for ~S: got ~S want ~S" (first c) got want))
      (incf n)))
  (format t "manual-enc ~D/~D OK~%" n (length *v810-enc-cases*)))

;; 3. Run-time encoder round-trip for every single one of the 91 encodings
(let ((rt 0))
  (dolist (i (isa-insn-list 'v810))
    (let* ((fn (symbol-function (v810-encoder-name (insn-name i))))
           (args (mapcar (lambda (f) (logand #x15555555 (1- (ash 1 (third f))))) (insn-fields i)))
           (word (apply fn args))
           (idx (v810-decode word)))
      (unless (= idx (insn-index i))
        (error "encoder round-trip failed for ~A: word #x~8,'0X decoded ~D want ~D"
               (insn-name i) word idx (insn-index i)))
      (incf rt)))
  (format t "encoders ~D/~D OK~%" rt (length (isa-insn-list 'v810))))
