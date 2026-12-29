;;;; loop.lisp - TI C64x+ loop buffer: the examples of chapter 7 of the CPU manual.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Words from GNU as 2.44 for the examples of [TIC6X-CPU] (SPRUFE8B) chapter 7, each with
;;;; an IDLE after it. Expected memory follows from the C text of each example, cycles from
;;;; tables 7-1 and 7-2 and figure 7-9.
;;;;
;;;; Some examples need a change to do what their text says: 7-7 tests [A0], not [!A0]; the
;;;; product of 7-11 goes to A3, since A2 gets a load in the same cycle; the ADD of 7-12 is on
;;;; .S1, since .L1 has the CMPLT; the B of 7-15 is on .S2. In 7-13 iterations 2 and 3 change
;;;; B0 between the MV and the STB of the first, so only the null string of figure 7-9 works.

(in-package :isa.c6x)

(defun words-at (cpu addr n) (loop for i below n collect (c6x-mem-r32 cpu (+ addr (* 4 i)))))
(defun data (n &optional (from 1)) (loop for i below n collect (* #x01010101 (+ from i))))
(defun go-idle (cpu) (funcall (c6x-sym *ex-model* 'run) cpu 2000) cpu)
(defun copy-cpu (words n &key before)
  "A copy loop from 100h (A1) to 200h (B0) with N in B1; the buffer holds an older loop."
  (used-cpu words :regs (append before `((1 #x100) (32 #x200) (33 ,(ldb (byte 32 0) n))))
                 :mem (list (cons #x100 (data 40)) (cons #x200 (make-list 40 :initial-element 0)))))
(defun copied (cpu n)
  (equal (words-at cpu #x200 40) (append (data n) (make-list (- 40 n) :initial-element 0))))

(defun used-cpu (&rest args)
  (let ((cpu (apply #'new-cpu args)))
    (fill (c6x-lp-n cpu) 1)
    (fill (c6x-lp-word cpu) #x048000a8)
    cpu))

;;; Examples 7-4 and 7-5, table 7-1: with 8 iterations the epilog ends in cycle 14.
(defvar *e74* '(#x068403a2 #x00004000 #x00038000 #x01043664 #x00006000 #x01081fda #x06034001 #x010036f6
                #x048000a8 #x0001e000))
(defvar *e75* '(#x0003a001 #x068403a2 #x01043664 #x00006000 #x01081fda #x06034001 #x010036f6 #x048000a8
                #x0001e000))
(chk "example 7-4: cycles" (packets (copy-cpu *e74* 8) 20)
     '(#x400 #x404 nil nil #x408 #x40c #x410 nil nil nil #x414 #x418 nil nil nil nil nil nil nil #x420))
(chk "example 7-5: cycles" (packets (copy-cpu *e75* 4) 16)
     '(#x400 #x408 #x40c nil nil nil #x410 #x414 nil nil nil nil nil nil nil #x41c))
(loop for n from 0 to 20 do
  (chk (list "example 7-4: words copied" n) (copied (go-idle (copy-cpu *e74* n)) n) t))
(loop for n from 4 to 20 do
  (chk (list "example 7-5: words copied" n) (copied (go-idle (copy-cpu *e75* (- n 4))) n) t))
;; Fewer iterations than stages: the body is read once, and the epilog ends early (7.8.2).
(chk "example 7-4: one iteration" (nth 11 (packets (copy-cpu *e74* 1) 13)) #x418)
(chk "example 7-4: code after one iteration" (nth 12 (packets (copy-cpu *e74* 1) 13)) #x420)
(chk "example 7-4: code after no iteration" (nth 12 (packets (copy-cpu *e74* 0) 13)) #x420)

;;; Example 7-7, table 7-2: iterations 9 to 14 begin and do not finish.
(let ((cpu (copy-cpu '(#x00000428 #xc003e000 #x01043664 #x00000000 #x0003e1a0 #x00002000 #x01081fda #x00034001
                       #x010036f6 #x048000a8 #x0001e000) 0)))
  (chk "example 7-7: cycles" (position #x424 (packets cpu 20)) 16)
  (chk "example 7-7: words copied" (copied (go-idle cpu) 8) t)
  (chk "example 7-7: loads" (reg-of cpu 1) (+ #x100 (* 4 14)))
  (chk "example 7-7: SPLX" (ldb (byte 1 14) (reg-of cpu 90)) 0))

;;; Example 7-11 with 8 for 32: y[j] = sum of x[i+j] * h[i], the inner loop reloaded.
(let* ((x (loop for i below 16 collect (- (* 7 i) 20)))
       (h (loop for i below 8 collect (- 5 (* 3 i))))
       (half (lambda (l) (loop for (a b) on l by #'cddr collect (logior (ldb (byte 16 0) a) (ash (ldb (byte 16 0) b) 16)))))
       (cpu (new-cpu '(#x0000042a #x068003a2 #x00004000 #x20838001 #x070003a3 #x000029c3 #x02800729 #x02900fdb
                       #x03800040 #x01103645 #x011036c6 #x00006000 #x01885c80 #x00000000 #x00034001 #x039c6078
                       #x0210a8c1 #x021408f2 #x00032000 #x20008121 #x2003e1a2 #x03983655 #x03800028 #x0001e000)
                     :regs '((4 #x100) (36 #x180) (6 #x200))
                     :mem (list (cons #x100 (funcall half x)) (cons #x180 (funcall half h))))))
  (go-idle cpu)
  (chk "example 7-11" (words-at cpu #x200 4)
       (funcall half (loop for j below 8 collect (loop for i below 8 sum (* (nth (+ i j) x) (nth i h)))))))

;;; Example 7-12: LDH runs eight times more than the loop.
(let ((cpu (new-cpu '(#x9003e001 #x00800028 #x01943645 #x031436c6 #x00002000 #x021c80fa #x009018d8 #x02187c80
                      #x00000000 #x031881e0 #x00034000 #x048000a8 #x0001e000)
                    :regs '((5 #x100) (37 #x140) (36 9) (39 2)))))
  (go-idle cpu)
  (chk "example 7-12: loads" (reg-of cpu 5) (+ #x100 (* 2 (+ 5 8)))))

;;; Example 7-13: strcpy; figure 7-9 is the null string.
(defvar *e713* '(#xc003e001 #x000000ab #x000000a8 #xc0103624 #x00006000 #x20001fda #x00002000 #x00034001
                 #x201036b6 #x001002b6 #x0001e000))
(flet ((cpu (&rest string) (new-cpu *e713* :regs '((4 #x100) (36 #x200))
                                           :mem (list (cons #x100 string) (list* #x200 (make-list 4 :initial-element #xffffffff))))))
  (let ((cpu (cpu 0)))
    (chk "example 7-13: null string, cycles" (packets cpu 11)
         '(#x400 #x40c #x410 nil nil nil #x414 #x418 nil #x41c #x424))
    (go-idle cpu)
    (chk "example 7-13: null string" (words-at cpu #x200 1) '(#xffffff00))
    (chk "example 7-13: null string, loads" (reg-of cpu 4) #x105)))

;;; Example 7-14: SPMASK adds the offset once; do { } while (count--) copies count + 1 words.
(loop for n from 0 to 9 do
  (let ((cpu (new-cpu '(#x8003e001 #x00982059 #x03184ca2 #x000b0001 #x0210c07b #x00103664 #x00000000 #x8087e1a0
                        #x00002000 #x00001fda #x00034001 #x001036f6 #x0001e000)
                      :regs `((4 #x100) (36 #x1c0) (6 ,n) (38 16))
                      :mem (list (cons #x100 (data 40))))))
    (go-idle cpu)
    (chk (list "example 7-14" n) (words-at cpu #x200 12) (append (data (+ n 1)) (make-list (- 11 n) :initial-element 0)))))

;;; Example 7-15, table 7-6: SPKERNELR reloads with no gap; SPMASK D1 puts in the new source.
(loop for n from 7 to 12 do
  (let ((cpu (new-cpu '(#x06a013a2 #x072013a2 #x008000a8 #x00004000 #x80038000 #x00103664 #x00006000 #x00001fda
                        #x00036001 #x001036f6 #x00430001 #x80000113 #x8087e1a1 #x80180265 #x82188058 #x00006000
                        #x021806a2 #x00000000 #x0001e000)
                      :regs `((4 #x100) (36 #x200) (6 #x180) (38 #x280) (8 ,n))
                      :mem (list (cons #x100 (data 20)) (cons #x180 (data 20 40))))))
    (go-idle cpu)
    (chk (list "example 7-15, first" n) (words-at cpu #x200 13) (append (data n) (make-list (- 13 n) :initial-element 0)))
    (chk (list "example 7-15, second" n) (words-at cpu #x280 13) (append (data n 40) (make-list (- 13 n) :initial-element 0)))))

;;; Interrupts (7.13): whenever INT4 comes the loop copies the same words, and an interrupt
;;; that drained it returns to SPLOOP with SPLX in ITSR.
(dolist (prog (list (list *e74* 20 #x408) (list *e75* 16 #x400)))
  (let ((resumed 0))
    (dotimes (when 40)
      (let ((cpu (copy-cpu (first prog) (second prog) :before '((65 #x14000101) (90 1) (68 #x13)))))
        (c6x-load-program cpu #x80 '(#x001800e2 #x00008000))
        (cycles cpu when)
        (c674x-irq cpu 4)
        (go-idle cpu)
        (when (/= (logand (reg-of cpu 91) #x4000) 0)
          (incf resumed)
          (chk (list "SPLOOP interrupted: IRP" when) (reg-of cpu 70) (third prog)))
        (chk (list "SPLOOP interrupted: taken" when) (reg-of cpu 66) 0)
        (chk (list "SPLOOP interrupted: words" when) (copied cpu 20) t)))
    (chk "SPLOOP interrupted while it ran" (> resumed 5) t)))

;;; An exception ends the loop at once (7.13.3).
(let ((cpu (copy-cpu *e74* 20 :before '((90 #x0c) (68 3)))))
  (cycles cpu 15)
  (chk "SPLX in the loop" (logand (reg-of cpu 90) #x4000) #x4000)
  (c674x-excep cpu)
  (cycles cpu 1)
  (chk "exception in the loop" (list (logand (reg-of cpu 92) #x4000) (logand (reg-of cpu 90) #x4000) (c6x-lp-on cpu))
       '(#x4000 0 0)))
;; ILC written less than four cycles before SPLOOP (7.9.7): LBX.
(let ((cpu (new-cpu '(#x068403a2 #x00002000 #x00038000) :regs '((90 4)))))
  (cycles cpu 4)
  (chk "late ILC" (regs cpu 93 95) '(2 #x80)))
;; A packet and the buffer on one unit without SPMASK (7.15.1): RCX.
(let ((cpu (new-cpu '(#x068403a2 #x00004000 #x00038000 #x01043664 #x01043664 #x00034000) :regs '((90 4) (33 5) (1 #x100)))))
  (cycles cpu 7)
  (chk "unit conflict" (regs cpu 93 95) '(2 #x10)))

(summary "c6x_loop")
