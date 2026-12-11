;;;; dec.lisp - unit tests for VAX CVTPS, CVTSP, CVTPT, CVTTP, and EDITPC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vax)

(defvar *dec-checks* 0)
(defvar *dec-wrong* 0)

(defun dec-check (label got want)
  (incf *dec-checks*)
  (unless (equal got want)
    (incf *dec-wrong*)
    (format t "FAIL ~A: got ~S want ~S~%" label got want)))

(defun mem-bytes (addr n)
  (loop for i from 0 below n collect (mem-read 8 (+ addr i))))

(defun put-bytes (addr bytes)
  (loop for i from 0 for b in bytes do (mem-write 8 (+ addr i) b)))

(defun run-vax (prog)
  (let* ((bytes (vax-assemble prog #x1000))
         (cpu (make-vax)))
    (loop for i from 0 for b in bytes do (mem-write 8 (+ #x1000 i) b))
    (vax-reset cpu #x1000 #x5000)
    (vax780-run cpu 500)
    cpu))

;; 1. CVTPS: packed -1234 (#x01 #x23 #x4D, len 4) -> leading separate "-1234" (5 bytes)
(put-bytes #x2000 '(#x01 #x23 #x4D))
(let ((cpu (run-vax '((cvtps 4 (abs #x2000) 4 (abs #x2100)) (halt)))))
  (dec-check "cvtps bytes" (mem-bytes #x2100 5) '(#x2D #x31 #x32 #x33 #x34))
  (dec-check "cvtps psl N=1 Z=0 V=0 C=0" (logand (vax-psl cpu) #xF) #x8)
  (dec-check "cvtps R0..R3" (list (aref (vax-r cpu) 0) (aref (vax-r cpu) 1)
                                  (aref (vax-r cpu) 2) (aref (vax-r cpu) 3))
             '(0 #x2000 0 #x2100)))

;; CVTPS overflow: 12345 into len 3 -> "+345", V=1
(put-bytes #x2000 '(#x12 #x34 #x5C))
(let ((cpu (run-vax '((cvtps 5 (abs #x2000) 3 (abs #x2100)) (halt)))))
  (dec-check "cvtps ovf bytes" (mem-bytes #x2100 4) '(#x2B #x33 #x34 #x35))
  (dec-check "cvtps ovf V=1" (logand (vax-psl cpu) #xF) #x2))

;; 2. CVTSP: leading separate "-0456" -> packed 4 digits (#x00 #x45 #x6D), and space-sign " 789"
(put-bytes #x2000 '(#x2D #x30 #x34 #x35 #x36))
(let ((cpu (run-vax '((cvtsp 4 (abs #x2000) 4 (abs #x2100)) (halt)))))
  (dec-check "cvtsp -0456" (mem-bytes #x2100 3) '(#x00 #x45 #x6D))
  (dec-check "cvtsp N=1" (logand (vax-psl cpu) #xF) #x8))

(put-bytes #x2000 '(#x20 #x37 #x38 #x39))
(let ((cpu (run-vax '((cvtsp 3 (abs #x2000) 3 (abs #x2100)) (halt)))))
  (dec-check "cvtsp ' 789'" (mem-bytes #x2100 2) '(#x78 #x9C))
  (dec-check "cvtsp + N=0" (logand (vax-psl cpu) #xF) #x0))

;; 3. CVTPT / CVTTP: overpunch table where (d<<4)|C -> 'A'+d-1 (1..9), (d<<4)|D -> 'J'+d-1 (1..9)
(dotimes (i 256) (mem-write 8 (+ #x3000 i) 0) (mem-write 8 (+ #x3100 i) 0))
(loop for d from 1 to 9 do
  (mem-write 8 (+ #x3000 (logior (ash d 4) #xC)) (+ #x40 d))  ; 'A'..'I'
  (mem-write 8 (+ #x3000 (logior (ash d 4) #xD)) (+ #x49 d))  ; 'J'..'R'
  (mem-write 8 (+ #x3100 (+ #x40 d)) (logior (ash d 4) #xC))
  (mem-write 8 (+ #x3100 (+ #x49 d)) (logior (ash d 4) #xD)))

(put-bytes #x2000 '(#x12 #x3D)) ; -123
(let ((cpu (run-vax '((cvtpt 3 (abs #x2000) (abs #x3000) 3 (abs #x2100)) (halt)))))
  (dec-check "cvtpt -123 -> 12L" (mem-bytes #x2100 3) '(#x31 #x32 #x4C))
  (dec-check "cvtpt N=1" (logand (vax-psl cpu) #xF) #x8))

(let ((cpu (run-vax '((cvttp 3 (abs #x2100) (abs #x3100) 3 (abs #x2200)) (halt)))))
  (dec-check "cvttp 12L -> -123" (mem-bytes #x2200 2) '(#x12 #x3D))
  (dec-check "cvttp N=1" (logand (vax-psl cpu) #xF) #x8))

;; 4. EDITPC: format -001234 (len 6) with floating '$', comma, decimal point -> "  $12.34-"
;; pattern: LOAD_SIGN '$', FLOAT 3, INSERT '.', SET_SIGNIF, MOVE 2, LOAD_MINUS '-', LOAD_PLUS ' ', STORE_SIGN, END
(put-bytes #x2000 '(#x00 #x01 #x23 #x4D)) ; -001234 (6 digits)
(put-bytes #x2300 '(#x41 #x24 #xA4 #x01 #x44 #x2E #x03 #x92 #x43 #x2D #x42 #x20 #x04 #x00))
(let ((cpu (run-vax '((editpc 6 (abs #x2000) (abs #x2300) (abs #x2400)) (halt)))))
  ;; 4 floated digits of "0012" -> "  $12", then '.', then "34", then '-' = "  $12.34-" (9 bytes)
  (dec-check "editpc formatted" (mem-bytes #x2400 9)
             (map 'list #'char-code "  $12.34-"))
  (dec-check "editpc R5 dst end" (aref (vax-r cpu) 5) (+ #x2400 9))
  (dec-check "editpc N=1 Z=0 V=0 C=1" (logand (vax-psl cpu) #xF) #x9))

;; EDITPC EO$BLANK_ZERO on 0000 -> 4 spaces, N=0 Z=1
(put-bytes #x2000 '(#x00 #x00 #x0D)) ; -0000 (4 digits)
(put-bytes #x2300 '(#x03 #x94 #x45 #x04 #x00))
(let ((cpu (run-vax '((editpc 4 (abs #x2000) (abs #x2300) (abs #x2400)) (halt)))))
  (dec-check "editpc blank_zero" (mem-bytes #x2400 4) '(#x20 #x20 #x20 #x20))
  (dec-check "editpc -0 clears N, sets Z" (logand (vax-psl cpu) #xE) #x4))

;; EDITPC EO$ADJUST_INPUT dropping a non-zero digit sets V=1
(put-bytes #x2000 '(#x12 #x34 #x5C)) ; 12345 (5 digits) -> adjust to 3 drops "12" -> "345", V=1
(put-bytes #x2300 '(#x47 #x03 #x93 #x00))
(let ((cpu (run-vax '((editpc 5 (abs #x2000) (abs #x2300) (abs #x2400)) (halt)))))
  (dec-check "editpc adjust drop" (mem-bytes #x2400 3) '(#x33 #x34 #x35))
  (dec-check "editpc adjust V=1 C=1" (logand (vax-psl cpu) #xF) #x3))

(format t "vax_dec: ~D checks, ~D wrong~%" *dec-checks* *dec-wrong*)
(unless (= *dec-wrong* 0) (error "vax_dec: ~D wrong" *dec-wrong*))
