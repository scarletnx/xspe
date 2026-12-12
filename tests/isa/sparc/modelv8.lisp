;;;; modelv8.lisp - 32-bit SPARC v8 model tests (32-bit wrap, PSR/WIM/TBR, SAVE/RESTORE/RETT, v9 excluded).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sparc)

(defun check (tag got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" tag got want)))

;; 1. Verify active encodings for sparcv8 (:v7, :v8, :v8-only) and v9 exclusion
(let* ((all (sparc-encodings))
       (active (remove-if (lambda (e) (eq (third e) :v9)) all))
       (defined (isa-insn-list 'sparc))
       (missing (remove-if (lambda (e) (find (first e) defined :key #'insn-name)) active)))
  (when missing
    (error "sparcv8 missing generated encodings: ~S" (mapcar #'first missing)))
  (when (find 'mulx-r defined :key #'insn-name)
    (error "sparcv8 should not include v9 instruction mulx-r"))
  (unless (find 'rdpsr defined :key #'insn-name)
    (error "sparcv8 should include v8-only instruction rdpsr"))
  (format t "v8-defined ~D~%" (length defined)))

;; 2. 32-bit arithmetic wrapping, PSR/WIM/TBR, SAVE decrements CWP (0 -> 7), WIM overflow trap, RETT
(let ((cpu (make-sparc)))
  (let ((end (sparc-load-program
              '((addi 0 -1 1)           ; %g1 = 0xFFFFFFFF (32-bit!)
                (sethi 4 14)            ; %sp = 0x1000
                (ori 0 77 8)            ; %o0 = 77
                (savei 14 -64 14)       ; v8: CWP 0 -> 7, caller %o0 -> callee %i0
                (addi 24 23 24)         ; %i0 = 100
                (rdpsr 2)               ; %g2 = PSR (CWP=7)
                (restore 0 0 0)         ; v8: CWP 7 -> 0, %o0 = 100
                (wrwimi 0 #x80)         ; WIM = bit 7 (mark window 7 invalid)
                (rdwim 3))              ; %g3 = 0x80
              #x10000)))
    (sparc-reset-pc cpu #x10000)
    (sparc-run cpu end 200))
  (check "v8-32bit" (sparc-rget cpu 1) #xFFFFFFFF)
  (check "v8-psr-cwp" (logand (sparc-rget cpu 2) #x1F) 7)
  (check "v8-win-val" (sparc-rget cpu 8) 100)
  (check "v8-cwp-0" (sparc-cwp cpu) 0)
  (check "v8-wim" (sparc-rget cpu 3) #x80)
  ;; SAVE into invalid window 7 raises :window-overflow!
  (let ((end (sparc-load-program '((save 0 0 0)) #x10200)))
    (sparc-reset-pc cpu #x10200)
    (sparc-run cpu end 10))
  (check "v8-wim-overflow" (sparc-exc cpu) +exc-window-overflow+))

;; 3. v8 MULScc 32x32 multiply step (6 * 7 = 42)
(let ((cpu (make-sparc)))
  (let ((end (sparc-load-program
              '((wrasri 0 6 0)          ; %y = 6
                (ori 0 7 2)             ; %g2 = 7
                (andcc 0 0 1)           ; %g1 = 0, clear ICC
                (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1)
                (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1)
                (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1)
                (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1)
                (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1)
                (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1)
                (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1)
                (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1) (mulscc 1 2 1)
                (mulscc 1 0 1)          ; 33rd step shifts final bit into Y
                (rdasr 0 3))            ; %g3 = %y = low 32 bits of 6*7 = 42
              #x10300)))
    (sparc-reset-pc cpu #x10300)
    (sparc-run cpu end 100))
  (check "v8-mulscc-hi" (sparc-rget cpu 1) 0)
  (check "v8-mulscc-lo" (sparc-rget cpu 3) 42))

(format t "sparc_v8 OK~%")
