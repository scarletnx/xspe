;;;; unmapped.lisp - tests of what the T210's bus says of an address with no device: each register once, by its address.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What is said stands in the golden file between the checks. The addresses lie in the gaps after XUSB's windows.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun test-once ()
  (soc-reset)
  (w32 #x7009A000 #x11)
  (w32 #x7009A004 #x22)
  (check "two registers of a page are said, each once"
         (list (r32 #x7009A000) (r32 #x7009A004) (r32 #x7009A000) *soc-unmapped* *soc-last-unmapped*)
         '(#x11 #x22 #x11 5 #x7009A000))
  ;; 1C02_6800h and 1C03_6810h, their words' numbers, fall to the same place of the table
  (check "700DA040h, at 7009A000h's place in the table, is another register" (list (r32 #x700DA040) (r32 #x700DA040)) '(0 0))
  (check "and hides none that was said" (list (r32 #x7009A000) (r32 #x7009A004)) '(#x11 #x22))
  (soc-reset)
  (check "after a reset it is said again" (r32 #x7009A004) #x22))

(defun test-quiet ()
  "nothing but the lines depends on --log"
  (soc-reset)
  (setq *fmt-verbose* 0)
  (w32 #x7009A008 #x33)
  (let ((quiet (list (r32 #x7009A008) *soc-unmapped* *soc-last-unmapped*)))
    (setq *fmt-verbose* 1)
    (check "with --log 0 it is counted and holds its value" quiet '(#x33 2 #x7009A008)))
  (check "with --log 1 after that it is said" (r32 #x7009A008) #x33))

(defun test-many ()
  "3072 registers are said, and of those after them one line; the test starts at 3071"
  (soc-reset)
  (setq *soc-said-n* 3071)
  (w32 #x7009A00C #x44)
  (check "the last one said, then that there are more" (list (r32 #x7009A00C) (r32 #x7009A010) (r32 #x7009A014)) '(#x44 0 0))
  (w32 #x7009A014 #x55)
  (check "one that is not said is counted and holds its value" (list (r32 #x7009A014) *soc-unmapped*) '(#x55 6)))

(test-once)
(test-quiet)
(test-many)
(format t "nx_unmapped: all passed~%")
