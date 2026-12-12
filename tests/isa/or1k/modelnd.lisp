;;;; modelnd.lisp - OpenRISC 1000 no-delay-slot (or32nd) checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.or1k)

(let ((cpu (make-or1k)))
  (let ((end (or1k-load-program
              '((l.jal sub)
                (l.addi 4 3 1)         ; NOT a delay slot in or32nd: runs after return!
                (l.j done)
                (l.addi 5 0 99)        ; skipped in or32nd!
                sub
                (l.addi 3 0 10)
                (l.jr 9)
                (l.addi 3 0 88)        ; skipped in or32nd!
                done
                (l.nop))
              #x1000)))
    (or1k-reset-pc cpu #x1000)
    (or1k-run cpu end 50)
    (unless (and (= (aref (or1k-r cpu) 3) 10)
                 (= (aref (or1k-r cpu) 4) 11)
                 (= (aref (or1k-r cpu) 5) 0))
      (error "or32nd no-delay-slot failed: r3=~D r4=~D r5=~D"
             (aref (or1k-r cpu) 3) (aref (or1k-r cpu) 4) (aref (or1k-r cpu) 5))))
  (format t "or32nd ~D insns OK~%" (length (isa-insn-list 'or1k))))
