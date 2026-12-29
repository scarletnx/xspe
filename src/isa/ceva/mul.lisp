;;;; mul.lisp - CEVA XpertTeak multiply, MAC, MSU, APP, and MMA instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defun ceva-set-px (cpu unit val33)
  (declare (type ceva cpu) (type (unsigned-byte 8) unit) (type (unsigned-byte 64) val33))
  (let ((lo (logand val33 #xFFFFFFFF))
        (pe (logand (ash val33 -32) 1)))
    (if (= unit 0)
        (setf (ceva-p0 cpu) lo (ceva-pe0 cpu) pe)
        (setf (ceva-p1 cpu) lo (ceva-pe1 cpu) pe))))

(defun ceva-set-p32 (cpu unit val)
  (declare (type ceva cpu) (type (unsigned-byte 8) unit) (type (unsigned-byte 32) val))
  (ceva-set-px cpu unit (logior val (ash (logand (ash val -31) 1) 32))))

(defun ceva-do-mul-op (cpu op ax)
  "Mul3 OP (0 mpy, 1 mpysu, 2 mac, 3 macus, 4 maa, 5 macuu, 6 macsu, 7 maasu): add the last p0 (>>16 for
maa and maasu) into a[AX] unless mpy or mpysu, then multiply x0 by y0.  su: x unsigned, y signed."
  (declare (type ceva cpu) (type (unsigned-byte 8) op ax))
  (unless (or (= op 0) (= op 1))
    (let* ((prod (ceva-product-bus40 cpu 0))
           (p (if (or (= op 4) (= op 7)) (ceva-sext24-40 (ash prod -16)) prod)))
      (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) p 0))))
  (case (logand op 7)
    ((0 2 4) (ceva-do-mul cpu 0 1 1))
    ((1 6 7) (ceva-do-mul cpu 0 0 1))
    (3       (ceva-do-mul cpu 0 1 0))
    (t       (ceva-do-mul cpu 0 0 0))))

(defun ceva-do-mul-y0 (cpu op val16 ax)
  (declare (type ceva cpu) (type (unsigned-byte 8) op ax) (type (unsigned-byte 16) val16))
  (setf (ceva-x0 cpu) val16)
  (ceva-do-mul-op cpu op ax))

(defun ceva-product-sum (cpu base ab sub0 al0 sub1 al1)
  "Sum p0 and p1 into accumulator AB with optional >>16 alignment and negation (teakra ProductSum)."
  (declare (type ceva cpu) (type (unsigned-byte 8) base ab sub0 al0 sub1 al1))
  (let* ((pa0 (ceva-product-bus40 cpu 0))
         (pa (if (/= al0 0) (ceva-sext24-40 (ash pa0 -16)) pa0))
         (pb0 (ceva-product-bus40 cpu 1))
         (pb (if (/= al1 0) (ceva-sext24-40 (ash pb0 -16)) pb0))
         (vc (case base
               (0 0)
               (1 (ceva-get-ab cpu ab))
               (2 (ceva-sext32-40 (ash (ceva-sv cpu) 16)))
               (t (logior (ceva-sext32-40 (ash (ceva-sv cpu) 16)) #x8000))))
         (r1 (ceva-addsub40 cpu vc pa sub0))
         (flags1 (logand (ceva-st0 cpu) #x0180))
         (r2 (ceva-addsub40 cpu r1 pb sub1))
         (flags2 (logand (ceva-st0 cpu) #x0180))
         ;; fc0 and fv of the two additions: either when both go the same way, else their difference
         (both (if (= sub0 sub1) (logior flags1 flags2) (logxor flags1 flags2))))
    (setf (ceva-st0 cpu) (logior (logand (ceva-st0 cpu) #xFE7F) both))
    (ceva-sat-and-set-ab cpu ab r2)))

(defun ceva-do-mma-noswap (cpu ab x0s y0s x1s y1s base sub0 al0 sub1 al1)
  (ceva-product-sum cpu base ab sub0 al0 sub1 al1)
  (rotatef (ceva-x0 cpu) (ceva-x1 cpu))
  (ceva-do-mul cpu 0 x0s y0s)
  (ceva-do-mul cpu 1 x1s y1s))

(defun ceva-do-mma-arp (cpu ap si sj ab x0s y0s x1s y1s base sub0 al0 sub1 al1 dmodi dmodj)
  "Sum, then load x0 and x1 from i and its offset, y0 and y1 from j and its offset, and multiply.  DMODI
and DMODJ leave modulo arithmetic out on that side."
  (declare (type ceva cpu) (type (unsigned-byte 8) ap si sj ab x0s y0s x1s y1s base sub0 al0 sub1 al1
                                 dmodi dmodj))
  (ceva-product-sum cpu base ab sub0 al0 sub1 al1)
  (let* ((ui (ceva-arp-rn cpu ap 0))
         (uj (ceva-arp-rn cpu ap 1))
         (i (ceva-rn-address cpu ui (ceva-rn-modify cpu ui (ceva-arp-step cpu si 0) dmodi)))
         (j (ceva-rn-address cpu uj (ceva-rn-modify cpu uj (ceva-arp-step cpu sj 1) dmodj))))
    (setf (ceva-x0 cpu) (ceva-dmem-read cpu i)
          (ceva-y0 cpu) (ceva-dmem-read cpu j)
          (ceva-x1 cpu) (ceva-dmem-read cpu (ceva-offset-address cpu ui i (ceva-arp-offset cpu si 0) dmodi))
          (ceva-y1 cpu) (ceva-dmem-read cpu (ceva-offset-address cpu uj j (ceva-arp-offset cpu sj 1) dmodj))))
  (ceva-do-mul cpu 0 x0s y0s)
  (ceva-do-mul cpu 1 x1s y1s))

(defceva app (:asm ab) 
  (ceva-product-sum cpu 0 ab 0 0 0 0))

(defceva app_1 (:asm ab) 
  (ceva-product-sum cpu 0 ab 0 0 0 1))

(defceva app_2 (:asm ab) 
  (ceva-product-sum cpu 1 ab 0 0 0 0))

(defceva app_3 (:asm ab) 
  (ceva-product-sum cpu 1 ab 0 0 0 1))

(defceva app_4 (:asm ab) 
  (ceva-product-sum cpu 1 ab 0 1 0 1))

(defceva app_5 (:asm ab) 
  (ceva-product-sum cpu 0 ab 0 0 1 0))

(defceva app_6 (:asm ab) 
  (ceva-product-sum cpu 0 ab 0 0 1 1))

(defceva app_7 (:asm ab) 
  (ceva-product-sum cpu 1 ab 1 0 1 0))

(defceva app_8 (:asm ab) 
  (ceva-product-sum cpu 1 ab 1 0 1 1))

(defceva app_9 (:asm ab) 
  (ceva-product-sum cpu 1 ab 1 1 1 1))

(defceva app_10 (:asm ab) 
  (ceva-product-sum cpu 1 ab 0 0 1 0))

(defceva app_11 (:asm ab) 
  (ceva-product-sum cpu 1 ab 1 0 0 0))

(defceva app_12 (:asm ab) 
  (ceva-product-sum cpu 1 ab 0 0 1 1))

(defceva app_13 (:asm ab) 
  (ceva-product-sum cpu 1 ab 1 0 0 1))

(defceva mul (:asm mul3 rn stepzids word2 ax) 
  (let ((vy (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)))) (setf (ceva-y0 cpu) vy (ceva-x0 cpu) word2) (ceva-do-mul-op cpu mul3 ax)))

(defceva mul_y0 (:asm mul3 rn stepzids ax) 
  (ceva-do-mul-y0 cpu mul3 (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)) ax))

(defceva mul_y0_1 (:asm mul3 register ax) 
  (ceva-do-mul-y0 cpu mul3 (ceva-read-reg5-raw cpu register) ax))

(defceva mul_1 (:asm mul3 r45 stepzids r0123 stepzids1 ax) 
  (let ((vy (ceva-dmem-read cpu (ceva-rn-step cpu (+ 4 r45) stepzids))) (vx (ceva-dmem-read cpu (ceva-rn-step cpu r0123 stepzids1)))) (setf (ceva-y0 cpu) vy (ceva-x0 cpu) vx) (ceva-do-mul-op cpu mul3 ax)))

(defceva mul_y0_r6 (:asm mul3 ax) 
  (ceva-do-mul-y0 cpu mul3 (aref (ceva-r cpu) 6) ax))

(defceva mul_y0_2 (:asm mul2 memimm8 ax) 
  (ceva-do-mul-y0 cpu (* 2 mul2) (ceva-read-memimm8 cpu memimm8) ax))

(defceva mpyi (:asm imm8s) 
  (progn (setf (ceva-x0 cpu) (ceva-sext8-16 imm8s)) (ceva-do-mul cpu 0 1 1)))

(defceva msu (:asm r45 stepzids r0123 stepzids1 ax) 
  (let ((vy (ceva-dmem-read cpu (ceva-rn-step cpu (+ 4 r45) stepzids))) (vx (ceva-dmem-read cpu (ceva-rn-step cpu r0123 stepzids1)))) (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 0) 1)) (setf (ceva-y0 cpu) vy (ceva-x0 cpu) vx) (ceva-do-mul cpu 0 1 1)))

(defceva msu_1 (:asm rn stepzids word2 ax) 
  (let ((vy (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)))) (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 0) 1)) (setf (ceva-y0 cpu) vy (ceva-x0 cpu) word2) (ceva-do-mul cpu 0 1 1)))

(defceva msusu (:asm arrn2 arstep2 ax)
  (let ((address (ceva-arrn-addr cpu arrn2 arstep2)))
    (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 0) 1))
    (setf (ceva-x0 cpu) (ceva-dmem-read cpu address))
    (ceva-do-mul cpu 0 0 1)))

(defceva mac_x1to0 (:asm ax) 
  (progn (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 0) 0)) (setf (ceva-x0 cpu) (ceva-x1 cpu)) (ceva-do-mul cpu 0 1 1)))

(defceva mac1 (:asm arprn1 arpstep11 arpstep1 ax) 
  (multiple-value-bind (ai aj) (ceva-arp-addr-pair cpu arprn1 arpstep11 arpstep1) (let ((vx (ceva-dmem-read cpu ai)) (vy (ceva-dmem-read cpu aj))) (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 1) 0)) (setf (ceva-x1 cpu) vx (ceva-y1 cpu) vy) (ceva-do-mul cpu 1 1 1))))

(defceva pacr1 (:asm ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-product-bus40 cpu 1) #x8000 0)))

(defceva clrp0 (:asm) 
  (setf (ceva-p0 cpu) 0 (ceva-pe0 cpu) 0))

(defceva clrp1 (:asm) 
  (setf (ceva-p1 cpu) 0 (ceva-pe1 cpu) 0))

(defceva clrp (:asm) 
  (setf (ceva-p0 cpu) 0 (ceva-pe0 cpu) 0 (ceva-p1 cpu) 0 (ceva-pe1 cpu) 0))

(defceva mma (:asm ax) 
  (ceva-do-mma-noswap cpu (+ 2 ax) 1 1 1 1 0 0 0 1 0))

(defceva mma_1 (:asm bx) 
  (ceva-do-mma-noswap cpu bx 1 1 1 1 0 0 0 1 0))

(defceva mma_2 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 0 0 0 0 0))

(defceva mma_3 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 0 0 0 0))

(defceva mma_4 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 0 0 0 1))

(defceva mma_5 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 1 0 1 0))

(defceva mma_6 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 1 0 1 1))

(defceva mma_7 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 0 1 0 1))

(defceva mma_8 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 0 0 1 0))

(defceva mma_9 (:asm ax) 
  (ceva-do-mma-noswap cpu (+ 2 ax) 1 1 1 0 0 0 0 1 0))

(defceva mma_10 (:asm bx) 
  (ceva-do-mma-noswap cpu bx 1 1 1 0 0 0 0 1 0))

(defceva mma_11 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 0 0 0 0 0))

(defceva mma_12 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 0 0 0 0))

(defceva mma_13 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 0 0 0 1))

(defceva mma_14 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 1 0 1 0))

(defceva mma_15 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 1 0 1 1))

(defceva mma_16 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 0 1 0 1))

(defceva mma_17 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 0 0 1 0))

(defceva mma_18 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 0 1 1 1 0 1 1 0 0))

(defceva mma_19 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 1 0 1 1 0 1 1 0 0))

(defceva mma_20 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 0 1 1 1 1 1 1 0 0))

(defceva mma_21 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 1 0 1 1 1 1 1 0 0))

(defceva mma_22 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 0 1 1 0 0 0 1 0 0))

(defceva mma_23 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 1 0 1 0 0 0 1 0 0))

(defceva mma_24 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 0 1 1 0 1 0 1 0 0))

(defceva mma_25 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 1 0 1 0 1 0 1 0 0))

(defceva mma_26 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 0 1 1 1 0 1 0 0 0))

(defceva mma_27 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 0 1 1 0 1 0 0 0))

(defceva mma_28 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 0 1 1 1 0 1 1 0 0))

(defceva mma_29 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 0 1 1 0 1 1 0 0))

(defceva mma_30 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 0 1 1 0 0 0 0 0 0))

(defceva mma_31 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 0 1 0 0 0 0 0 0))

(defceva mma_32 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 0 1 1 0 0 0 1 0 0))

(defceva mma_33 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 0 1 0 0 0 1 0 0))

(defceva mma_34 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 0 1 0 0 0 1 0 1))

(defceva mma_35 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 0 1 0 0 0 1 1 0))

(defceva mma_36 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 0 1 0 0 0 1 1 1))

(defceva mma_37 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 0 0 1))

(defceva mma_38 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 0 1 0))

(defceva mma_39 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 0 1 1))

(defceva mma_40 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 1 0 1))

(defceva mma_41 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 1 1 0))

(defceva mma_42 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 1 1 1))

(defceva mma_43 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 1 0 0 1 0 0 0))

(defceva mma_44 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 1 0 0 1 1 0 0))

(defceva mma_45 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 0 0 0 0 0 0 0))

(defceva mma_46 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 0 0 0 0 1 0 0))

(defceva mma_47 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 1 0 0 0 1 0 0))

(defceva mma_48 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 1 1 0 1 1 0 0))

(defceva mma_49 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 0 0 0 1 0 0 0))

(defceva mma_50 (:asm arprn1 arpstep11 arpstep1 ab)
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 0 0 0 1 1 0 0))

(defceva mma_51 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 2 0 0 0 0 0 0))

(defceva mma_52 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 3 0 0 0 0 0 0))

(defceva mma_53 (:asm arprn2 arpstep21 arpstep2 ab) 
  (ceva-do-mma-arp cpu arprn2 arpstep21 arpstep2 ab 1 1 1 1 1 0 0 0 0 0 0))

(defceva mma_54 (:asm arprn2 arpstep21 arpstep2 ab) 
  (ceva-do-mma-arp cpu arprn2 arpstep21 arpstep2 ab 1 1 1 1 1 1 0 1 0 0 0))

;;; ---------------------------------------------------------------------------
;;; Multiply-accumulate with memory moves, squares, codebook search
;;; ---------------------------------------------------------------------------

(defun ceva-do-muls (cpu signs)
  "Both multipliers; SIGNS has one bit each for x0, y0, x1, y1 signed, from bit 3 down."
  (declare (type ceva cpu) (type (unsigned-byte 8) signs))
  (ceva-do-mul cpu 0 (logand (ash signs -3) 1) (logand (ash signs -2) 1))
  (ceva-do-mul cpu 1 (logand (ash signs -1) 1) (logand signs 1)))

(defun ceva-swap-x (cpu)
  (declare (type ceva cpu))
  (rotatef (ceva-x0 cpu) (ceva-x1 cpu))
  0)

(defun ceva-do-mma-load-y (cpu arrn arstep ab signs side sub0 sub1)
  "Sum, swap the x pair, load y0 (SIDE 0) or y1 (SIDE 1), multiply."
  (declare (type ceva cpu) (type (unsigned-byte 8) arrn arstep ab signs side sub0 sub1))
  (ceva-product-sum cpu 1 ab sub0 0 sub1 0)
  (ceva-swap-x cpu)
  (let ((v (ceva-dmem-read cpu (ceva-arrn-addr cpu arrn arstep))))
    (if (= side 0)
        (setf (ceva-y0 cpu) v)
        (setf (ceva-y1 cpu) v)))
  (ceva-do-muls cpu signs))

(defun ceva-do-mma-load-x (cpu arrn arstep ab signs sub0 sub1 al1)
  "Sum, load x0 and x1 from an address and its offset, multiply."
  (declare (type ceva cpu) (type (unsigned-byte 8) arrn arstep ab signs sub0 sub1 al1))
  (ceva-product-sum cpu 1 ab sub0 0 sub1 al1)
  (let* ((u (ceva-arrn-unit cpu arrn))
         (address (ceva-rn-step-ex cpu u (ceva-arstep-val cpu arstep))))
    (setf (ceva-x0 cpu) (ceva-dmem-read cpu address)
          (ceva-x1 cpu) (ceva-dmem-read cpu (ceva-offset-address cpu u address (ceva-aroffset cpu arstep) 0))))
  (ceva-do-muls cpu signs))

(defun ceva-do-mma-store (cpu arrn arstep hi lo ab base sub1)
  "Store the high halves of accumulators HI (at the address) and LO (at its offset), then sum into AB,
swap the x pair and multiply signed."
  (declare (type ceva cpu) (type (unsigned-byte 8) arrn arstep hi lo ab base sub1))
  (let* ((u (ceva-arrn-unit cpu arrn))
         (address (ceva-rn-step-ex cpu u (ceva-arstep-val cpu arstep)))
         (hv (logand (ash (ceva-get-sat-ab-noflag cpu hi) -16) #xFFFF))
         (lv (logand (ash (ceva-get-sat-ab-noflag cpu lo) -16) #xFFFF)))
    (ceva-dmem-write cpu (ceva-offset-address cpu u address (ceva-aroffset cpu arstep) 0) lv)
    (ceva-dmem-write cpu address hv))
  (ceva-product-sum cpu base ab 0 0 sub1 0)
  (ceva-swap-x cpu)
  (ceva-do-muls cpu #xF))

(defceva mma_mx_xy (:asm ax arrn1 arstep1) (ceva-do-mma-load-y cpu arrn1 arstep1 (+ 2 ax) #xF 0 1 1))
(defceva mma_mx_xy_1 (:asm ax arrn1 arstep1) (ceva-do-mma-load-y cpu arrn1 arstep1 (+ 2 ax) #xF 0 0 0))
(defceva mma_xy_mx (:asm ax arrn1 arstep1) (ceva-do-mma-load-y cpu arrn1 arstep1 (+ 2 ax) #xF 1 1 1))
(defceva mma_xy_mx_1 (:asm ax arrn1 arstep1) (ceva-do-mma-load-y cpu arrn1 arstep1 (+ 2 ax) #xF 1 0 0))

(defceva mma_my_my (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xE 1 1 0))
(defceva mma_my_my_1 (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xE 1 1 1))
(defceva mma_my_my_2 (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xE 0 0 0))
(defceva mma_my_my_3 (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xE 0 0 1))
(defceva mma_my_my_4 (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xF 1 1 0))
(defceva mma_my_my_5 (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xD 1 1 0))
(defceva mma_my_my_6 (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xF 1 1 1))
(defceva mma_my_my_7 (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xD 1 1 1))
(defceva mma_my_my_8 (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xF 0 0 0))
(defceva mma_my_my_9 (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xD 0 0 0))
(defceva mma_my_my_10 (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xF 0 0 1))
(defceva mma_my_my_11 (:asm ax arrn1 arstep1) (ceva-do-mma-load-x cpu arrn1 arstep1 (+ 2 ax) #xD 0 0 1))

;; base 1 adds to the accumulator, 2 to sv<<16, 3 to sv<<16 rounded
(defceva mma_mov (:asm axh ab bxh arrn1 arstep1)
  (ceva-do-mma-store cpu arrn1 arstep1 (+ 2 axh) bxh ab 1 0))
(defceva mma_mov_1 (:asm axh ab bxh arrn1 arstep1)
  (ceva-do-mma-store cpu arrn1 arstep1 (+ 2 axh) bxh ab 1 1))
(defceva mma_mov_2 (:asm ax axh bxh arrn1 arstep1)
  (ceva-do-mma-store cpu arrn1 arstep1 (+ 2 axh) bxh (+ 2 ax) 2 1))
(defceva mma_mov_3 (:asm ax axh bxh arrn1 arstep1)
  (ceva-do-mma-store cpu arrn1 arstep1 (+ 2 axh) bxh (+ 2 ax) 3 1))
(defceva mma_mov_4 (:asm ax axh bxh arrn1 arstep1)
  (ceva-do-mma-store cpu arrn1 arstep1 (+ 2 axh) bxh (+ 2 ax) 2 0))
(defceva mma_mov_5 (:asm ax axh bxh arrn1 arstep1)
  (ceva-do-mma-store cpu arrn1 arstep1 (+ 2 axh) bxh (+ 2 ax) 3 0))
(defceva mma_mov_6 (:asm arrn2 arstep1 ax)
  (ceva-do-mma-store cpu arrn2 arstep1 (+ 2 ax) (+ 2 (logxor ax 1)) (+ 2 ax) 2 1))
(defceva mma_mov_7 (:asm arrn2 arstep1 ax)
  (ceva-do-mma-store cpu arrn2 arstep1 (+ 2 ax) (+ 2 (logxor ax 1)) (+ 2 ax) 3 1))

(defun ceva-do-mov-sv-app (cpu arrn arstep ab base sub1)
  (declare (type ceva cpu) (type (unsigned-byte 8) arrn arstep ab base sub1))
  (setf (ceva-sv cpu) (ceva-dmem-read cpu (ceva-arrn-addr cpu arrn arstep)))
  (ceva-product-sum cpu base ab 1 0 sub1 0))

;; arstep1alt names ArStep 2 and 3, those of ar1
(defceva mov_sv_app (:asm arrn1 arstep1 bx) (ceva-do-mov-sv-app cpu arrn1 arstep1 bx 2 0))
(defceva mov_sv_app_1 (:asm arrn1 arstep1alt bx) (ceva-do-mov-sv-app cpu arrn1 (+ 2 arstep1alt) bx 2 0))
(defceva mov_sv_app_2 (:asm arrn1 arstep1 bx) (ceva-do-mov-sv-app cpu arrn1 arstep1 bx 3 0))
(defceva mov_sv_app_3 (:asm arrn1 arstep1alt bx) (ceva-do-mov-sv-app cpu arrn1 (+ 2 arstep1alt) bx 3 0))
(defceva mov_sv_app_4 (:asm arrn1 arstep1) (ceva-do-mov-sv-app cpu arrn1 arstep1 0 2 1))
(defceva mov_sv_app_5 (:asm arrn1 arstep1) (ceva-do-mov-sv-app cpu arrn1 arstep1 1 2 1))
(defceva mov_sv_app_6 (:asm arrn1 arstep1alt bx) (ceva-do-mov-sv-app cpu arrn1 (+ 2 arstep1alt) bx 2 1))
(defceva mov_sv_app_7 (:asm arrn1 arstep1) (ceva-do-mov-sv-app cpu arrn1 arstep1 0 3 1))
(defceva mov_sv_app_8 (:asm arrn1 arstep1) (ceva-do-mov-sv-app cpu arrn1 arstep1 1 3 1))
(defceva mov_sv_app_9 (:asm arrn1 arstep1alt bx) (ceva-do-mov-sv-app cpu arrn1 (+ 2 arstep1alt) bx 3 1))

(defceva addhp (:asm ax px arrn2 arstep2)
  (let* ((w (ceva-dmem-read cpu (ceva-arrn-addr cpu arrn2 arstep2)))
         (v (ceva-sext32-40 (logior (ash w 16) #x8000))))
    (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu v (ceva-product-bus40 cpu px) 0))))

(defun ceva-square-load (cpu x0 x1 y1)
  (declare (type ceva cpu) (type (unsigned-byte 16) x0 x1 y1))
  (setf (ceva-x0 cpu) x0 (ceva-y0 cpu) x0 (ceva-x1 cpu) x1 (ceva-y1 cpu) y1)
  0)

(defceva sqr_sqr_add3 (:asm ab ab1)
  (let* ((v (ceva-get-ab cpu ab))
         (hi (logand (ash v -16) #xFFFF))
         (lo (logand v #xFFFF)))
    (ceva-product-sum cpu 1 ab1 0 0 0 0)
    (ceva-square-load cpu hi lo lo)
    (ceva-do-muls cpu #xF)))

(defceva sqr_sqr_add3_1 (:asm arrn2 arstep2 ab)
  (progn
    (ceva-product-sum cpu 1 ab 0 0 0 0)
    (let* ((u (ceva-arrn-unit cpu arrn2))
           (address (ceva-rn-step-ex cpu u (ceva-arstep-val cpu arstep2)))
           (x0 (ceva-dmem-read cpu address))
           (x1 (ceva-dmem-read cpu (ceva-offset-address cpu u address (ceva-aroffset cpu arstep2) 0))))
      (ceva-square-load cpu x0 x1 x1))
    (ceva-do-muls cpu #xF)))

(defceva sqr_mpysu_add3a (:asm ab ab1)
  (let* ((v (ceva-get-ab cpu ab))
         (hi (logand (ash v -16) #xFFFF))
         (lo (logand v #xFFFF)))
    (ceva-product-sum cpu 1 ab1 0 0 0 1)
    (ceva-square-load cpu hi lo hi)
    (ceva-do-muls cpu #xD)))

(defun ceva-codebook-search (cpu u v r strict)
  "One step of the codebook search: when p0 >= p1 (STRICT 1: p0 > p1) keep the candidate (x1, x0, mixp),
then form the next pair of products from U and V."
  (declare (type ceva cpu) (type (unsigned-byte 16) u v r) (type (unsigned-byte 8) strict))
  (let ((p (logxor (ceva-product-bus40 cpu 0) #x8000000000))
        (q (logxor (ceva-product-bus40 cpu 1) #x8000000000)))
    (when (if (= strict 1) (> p q) (>= p q))
      (setf (ceva-x1 cpu) (ceva-p0hcbs cpu)
            (ceva-x0 cpu) (ceva-y1 cpu)
            (ceva-mixp cpu) r))
    (let ((x0 (ceva-x0 cpu)))
      (declare (type (unsigned-byte 16) x0))
      (setf (ceva-x0 cpu) u (ceva-y0 cpu) u)
      (ceva-do-mul cpu 0 1 1)
      (let ((h (logand (ash (ceva-product-bus40 cpu 0) -16) #xFFFF)))
        (setf (ceva-p0hcbs cpu) h (ceva-y0 cpu) h))
      (setf (ceva-x0 cpu) x0 (ceva-y1 cpu) v))
    (ceva-do-muls cpu #xF)))

(defceva cbs (:asm cbscond axh)
  (ceva-codebook-search cpu
                        (logand (ash (ceva-get-ax cpu axh) -16) #xFFFF)
                        (logand (ash (ceva-get-ax cpu (logxor axh 1)) -16) #xFFFF)
                        (aref (ceva-r cpu) 0) cbscond))

(defceva cbs_1 (:asm axh bxh cbscond)
  (ceva-codebook-search cpu
                        (logand (ash (ceva-get-ax cpu axh) -16) #xFFFF)
                        (logand (ash (ceva-get-ab cpu bxh) -16) #xFFFF)
                        (aref (ceva-r cpu) 0) cbscond))

(defceva cbs_2 (:asm cbscond arprn1 arpstep1 arpstep11)
  (let* ((ui (ceva-arp-rn cpu arprn1 0))
         (uj (ceva-arp-rn cpu arprn1 1))
         (old (ceva-rn-modify cpu ui (ceva-arp-step cpu arpstep11 0) 0))
         (i (ceva-rn-address cpu ui old))
         (j (ceva-rn-step-ex cpu uj (ceva-arp-step cpu arpstep1 1))))
    (ceva-codebook-search cpu (ceva-dmem-read cpu i) (ceva-dmem-read cpu j) old cbscond)))
