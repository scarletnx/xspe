;;;; modeltiny.lisp - AVRTINY (AVRrc) reduced core checks (16-bit LDS/STS, q=0 Y/Z).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.avr)

(let ((n (length (isa-insn-list 'avr))))
  ;; Verify all 4 tiny-only instructions exist and work, while ldd/std/lds/sts/mul are absent
  (dolist (present '(lds16 sts16 ld-yz st-yz))
    (unless (find present (isa-insn-list 'avr) :key #'insn-name)
      (error "avrtiny missing ~A" present)))
  (dolist (absent '(ldd std lds sts adiw sbiw mul movw jmp call des xch))
    (when (find absent (isa-insn-list 'avr) :key #'insn-name)
      (error "avrtiny should not define ~A" absent)))
  ;; Execute LDS16/STS16 across both halves of 0x40..0xBF and LD-YZ/ST-YZ
  (let ((cpu (make-avr)))
    (setf (avr-sp cpu) #x005F)
    (avr-pair-write cpu 28 #x0050) ; Y
    (avr-pair-write cpu 30 #x0052) ; Z
    (let ((end (avr-load-program
                '((ldi 18 #xA1) (sts16 #x45 18) (lds16 19 #x45)
                  (ldi 20 #xB2) (sts16 #xA3 20) (lds16 21 #xA3)
                  (st-yz 1 19) (ld-yz 22 1)
                  (st-yz 0 21) (ld-yz 23 0))
                #x0020)))
      (setf (avr-pc cpu) #x0020 (avr-exc cpu) 0)
      (avr-run cpu end 50)
      (unless (and (= (aref (avr-r cpu) 19) #xA1)
                   (= (aref (avr-r cpu) 21) #xB2)
                   (= (aref (avr-r cpu) 22) #xA1)
                   (= (aref (avr-r cpu) 23) #xB2))
        (error "avrtiny lds16/sts16/ld-yz/st-yz failed"))
      ;; Verify binutils/DS40002198A encoding for sts16 #x45, r18 and lds16 r21, #xA3
      ;; 0x45: k6=1(bit8), k5:4=00(bits10:9), k3:0=5 -> #xA925
      ;; 0xA3: k6=0(bit8), k5:4=10(bits10:9), k3:0=3 -> #xA453
      (let ((w-sts (first (avr-assemble '((sts16 #x45 18)) 0)))
            (w-lds (first (avr-assemble '((lds16 21 #xA3)) 0))))
        (unless (and (= w-sts #xA925) (= w-lds #xA453))
          (error "avrtiny 16-bit lds/sts encoding mismatch: sts=#x~4,'0X lds=#x~4,'0X" w-sts w-lds)))))
  (format t "avrtiny ~D insns OK~%" n))
