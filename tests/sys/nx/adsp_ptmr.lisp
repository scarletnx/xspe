;;;; adsp_ptmr.lisp - ADSP Cortex-A9 private timer, watchdog, PL310, and MMU permission checks (lle).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-adsp-ptmr
  (:use :cl :core :lib :dev :dev.irq.gic :isa.a32 :sys.nx.soc :sys.nx.adsp))
(in-package :test-nx-adsp-ptmr)

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun ap-pair (ap2 ap10 afe write-p user-p)
  "(allowed access-flag-fault) of the descriptor bits AP2 and AP10 in the A9's table: a section held at 0"
  (let ((cp (arm-cp15 *adsp*)))
    (setf (aref cp +cp15-dacr+) 1
          (aref cp +cp15-control+) (if afe (ash 1 29) 0)
          (aref sys.nx.adsp::*adsp-tlb* 0) (logior 2 (ash ap10 10) (ash ap2 15)))
    (pt-tlb-drop sys.nx.adsp::adsp-mmu)          ; written past CP15's hook, which does it
    (let ((fs (nth-value 1 (sys.nx.adsp::adsp-mmu-translate 0 write-p user-p))))
      (setf (aref sys.nx.adsp::*adsp-tlb* 0) 0 (aref cp +cp15-control+) 0)
      (list (= fs 0) (= fs 3)))))

(soc-reset)
(adsp-power-reset)

;; 1. Private timer (0x00C0_0600..0x00C0_060C): prescaler, auto-reload, IRQ enable, W1C, PPI 29
(adsp-write-any #x00C00600 4 1)                                     ; LOAD = COUNTER = 1
(adsp-write-any #x00C00608 4 #x0107)                                ; prescaler=1, IRQ en, auto-reload, enable
(sys.nx.adsp::adsp-ptmr-tick)                                        ; div 0 -> 1 (no decrement)
(sys.nx.adsp::adsp-ptmr-tick)                                        ; div 2 > 1 -> COUNTER 1 -> 0
(check "ptmr prescaler: counts down after prescaler+1 ticks"
       (list (adsp-read-any #x00C00604 4) (adsp-read-any #x00C0060C 4))
       '(0 0))
(sys.nx.adsp::adsp-ptmr-tick)                                        ; div 0 -> 1
(sys.nx.adsp::adsp-ptmr-tick)                                        ; div 2 > 1 -> status=1, reload COUNTER=1
(sys.nx.adsp::adsp-lines)
(check "ptmr auto-reload: sets status, reloads counter, raises PPI 29"
       (list (adsp-read-any #x00C00604 4)
             (adsp-read-any #x00C0060C 4)
             (logbitp 29 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(1 1 t))
(adsp-write-any #x00C0060C 4 1)                                     ; W1C status
(sys.nx.adsp::adsp-lines)
(check "ptmr W1C: clears status; the edge of PPI 29 stays pending"
       (list (adsp-read-any #x00C0060C 4)
             (logbitp 29 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(0 t))
(adsp-write-any #x00C01280 4 #x20000000)                            ; ICPENDR0: PPI 29
(adsp-write-any #x00C00600 4 0)                                     ; LOAD = COUNTER = 0
(adsp-write-any #x00C00608 4 #x0001)                                ; one-shot, IRQ disabled, enable
(sys.nx.adsp::adsp-ptmr-tick)
(sys.nx.adsp::adsp-lines)
(check "ptmr one-shot: disables timer and masks PPI 29 when IRQ disabled"
       (list (logbitp 0 (adsp-read-any #x00C00608 4))
             (adsp-read-any #x00C0060C 4)
             (logbitp 29 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(nil 1 nil))

;; An event flag that a handler leaves set interrupts once: PPI 29 is rising-edge sensitive ([A9MPTRM] 3.3.7)
(check "ICFGR1: the timers' and the watchdog's PPIs edge-triggered, the legacy nFIQ and nIRQ not"
       (adsp-read-any #x00C01C04 4) #x28800000)
(adsp-write-any #x00C01000 4 1)                                     ; the distributor and the CPU interface on
(adsp-write-any #x00C00104 4 #xFF)
(adsp-write-any #x00C00100 4 1)
(adsp-write-any #x00C01100 4 #x20000000)                            ; ISENABLER0: PPI 29
(adsp-write-any #x00C0060C 4 1)
(sys.nx.adsp::adsp-lines)
(adsp-write-any #x00C00604 4 0)
(adsp-write-any #x00C00608 4 #x0005)                                ; one-shot, IRQ enabled, enable
(sys.nx.adsp::adsp-ptmr-tick)
(sys.nx.adsp::adsp-lines)
(let ((id (adsp-read-any #x00C0010C 4)))                            ; IAR, then EOIR, the flag not cleared
  (adsp-write-any #x00C00110 4 id)
  (sys.nx.adsp::adsp-lines)
  (check "ptmr: an event flag left set interrupts once"
         (list id (adsp-read-any #x00C0060C 4) (arm-irq-line *adsp*) (adsp-read-any #x00C0010C 4))
         '(29 1 0 1023)))
(adsp-write-any #x00C0060C 4 1)
(adsp-write-any #x00C00100 4 0)
(sys.nx.adsp::adsp-lines)

;; 2. Watchdog (0x00C0_0620..0x00C0_0634): timer mode PPI 30, W1C, watchdog mode reset status, disable sequence
(adsp-write-any #x00C00620 4 0)                                     ; LOAD = COUNTER = 0
(adsp-write-any #x00C00628 4 #x0005)                                ; timer mode, IRQ en, enable
(sys.nx.adsp::adsp-ptmr-tick)
(sys.nx.adsp::adsp-lines)
(check "wdog timer mode: sets status, raises PPI 30, leaves reset status clear"
       (list (adsp-read-any #x00C0062C 4)
             (adsp-read-any #x00C00630 4)
             (logbitp 30 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(1 0 t))
(adsp-write-any #x00C0062C 4 1)                                     ; W1C status
(sys.nx.adsp::adsp-lines)
(check "wdog W1C: clears status; the edge of PPI 30 stays pending"
       (list (adsp-read-any #x00C0062C 4)
             (logbitp 30 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(0 t))
(adsp-write-any #x00C00620 4 0)                                     ; LOAD = COUNTER = 0
(adsp-write-any #x00C00628 4 #x000B)                                ; watchdog mode, auto-reload, enable
(sys.nx.adsp::adsp-ptmr-tick)
(check "wdog mode: sets reset status and auto-reloads"
       (list (adsp-read-any #x00C00630 4) (adsp-read-any #x00C00624 4))
       '(1 0))
(adsp-write-any #x00C00634 4 #x12345678)
(adsp-write-any #x00C00634 4 #x00000000)
(adsp-write-any #x00C00634 4 #x87654321)
(check "wdog disable: broken sequence keeps watchdog mode bit 3"
       (logbitp 3 (adsp-read-any #x00C00628 4)) t)
(adsp-write-any #x00C00634 4 #x12345678)
(adsp-write-any #x00C00634 4 #x87654321)
(check "wdog disable: 0x12345678 then 0x87654321 clears mode bit 3"
       (logbitp 3 (adsp-read-any #x00C00628 4)) nil)

;; 3. PL310 (0x00C0_2000..0x00C0_2FFF): ID/type read-only, ctrl writable, maintenance/sync read 0
(check "pl310: ID and cache type reset values"
       (list (adsp-read-any #x00C02000 4) (adsp-read-any #x00C02004 4))
       '(#x410000C9 #x9E440440))
(adsp-write-any #x00C02000 4 #xDEADBEEF)
(adsp-write-any #x00C02004 4 #xCAFEBABE)
(adsp-write-any #x00C02100 4 1)
(check "pl310: ID/type read-only, ctrl writable"
       (list (adsp-read-any #x00C02000 4)
             (adsp-read-any #x00C02004 4)
             (adsp-read-any #x00C02100 4))
       '(#x410000C9 #x9E440440 1))
(check "pl310: maintenance and sync read 0"
       (list (sys.nx.adsp::pl310-read #x730)
             (sys.nx.adsp::pl310-read #x77C)
             (sys.nx.adsp::pl310-read #x7BC)
             (sys.nx.adsp::pl310-read #x7FC))
       '(0 0 0 0))

;; 4. MMU permission checks (adsp-mmu-translate)
(check "mmu ap: AFE=0 kernel and user permissions"
       (list (ap-pair 0 1 nil t nil)
             (ap-pair 0 1 nil nil t)
             (ap-pair 0 2 nil nil t)
             (ap-pair 0 2 nil t t)
             (ap-pair 1 1 nil nil nil)
             (ap-pair 1 1 nil t nil)
             (ap-pair 1 2 nil nil t)
             (ap-pair 1 2 nil t t))
       '((t nil) (nil nil) (t nil) (nil nil) (t nil) (nil nil) (t nil) (nil nil)))
(check "mmu ap: AFE=1 access flag fault when AP[0]=0"
       (list (ap-pair 0 2 t nil nil)
             (ap-pair 0 3 t t t)
             (ap-pair 1 3 t t t))
       '((nil t) (t nil) (nil nil)))
(check "mmu ap: AFE=1 a clear access flag comes before the domain, a manager's and a closed one's; a set one leaves it to the domain"
       (let ((cp (arm-cp15 *adsp*)))
         (setf (aref cp +cp15-control+) (ash 1 29))
         (prog1 (loop for (ap10 dacr) in '((2 3) (2 0) (3 3) (3 0))
                      do (setf (aref cp +cp15-dacr+) dacr
                               (aref sys.nx.adsp::*adsp-tlb* 0) (logior 2 (ash ap10 10)))
                         (pt-tlb-drop sys.nx.adsp::adsp-mmu)
                      collect (nth-value 1 (sys.nx.adsp::adsp-mmu-translate 0 t t)))
           (setf (aref sys.nx.adsp::*adsp-tlb* 0) 0 (aref cp +cp15-control+) 0)))
       '(3 3 0 9))

(let ((cp (arm-cp15 *adsp*))
      (l1 #x80100000))
  (dotimes (i 4096) (dev-dma-write32 (+ l1 (* 4 i)) 0))
  (dev-dma-write32 (+ l1 (* 4 #x100)) (logior #x80200000 (ash 2 10) 2))               ; AP=010: priv RW, user RO
  (dev-dma-write32 (+ l1 (* 4 #x101)) (logior #x80300000 (ash 1 15) (ash 1 10) 2))    ; AP=101: priv RO, user none
  (setf (aref cp +cp15-ttbr0+) l1
        (aref cp +cp15-ttbr1+) 0
        (aref cp +cp15-ttbcr+) 0
        (aref cp +cp15-dacr+) #x1
        (aref cp +cp15-control+) (logior (aref cp +cp15-control+) 1))
  (pt-tlb-drop sys.nx.adsp::adsp-mmu)
  (check "mmu translate: AP=010 allows kernel write and user read, faults user write"
         (list (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10000040 t nil))
               (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10000040 nil t))
               (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10000040 t t)))
         '((#x80200040 0) (#x80200040 0) (0 13)))
  (check "mmu translate: AP=101 allows kernel read, faults user read and kernel write"
         (list (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10100040 nil nil))
               (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10100040 nil t))
               (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10100040 t nil)))
         '((#x80300040 0) (0 13) (0 13)))
  ;; The TLB: an empty second-level table over a section in use shows after the invalidation only
  (dev-dma-write32 #x80400000 0)
  (dev-dma-write32 (+ l1 (* 4 #x100)) (logior #x80400000 1))
  (check "mmu tlb: a section stays until its invalidation by MVA, then the table is walked"
         (list (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10000040 nil nil))
               (progn (isa.a32::arm-cp15-written *adsp* #x0871 #x10100000)
                      (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10000040 nil nil)))
               (progn (isa.a32::arm-cp15-written *adsp* #x0871 #x10000000)
                      (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10000040 nil nil))))
         '((#x80200040 0) (#x80200040 0) (0 7)))
  (dev-dma-write32 (+ l1 (* 4 #x101)) 0)
  (check "mmu tlb: TLBIALL drops every section; a fault is not held"
         (list (progn (sys.nx.adsp::adsp-mmu-translate #x10100040 nil nil)
                      (isa.a32::arm-cp15-written *adsp* #x0870 0)
                      (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10100040 nil nil)))
               (progn (dev-dma-write32 (+ l1 (* 4 #x101)) (logior #x80300000 (ash 1 10) 2))
                      (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10100040 nil nil))))
         '((0 5) (#x80300040 0)))
  (dev-dma-write32 (+ l1 (* 4 #x101)) 0)
  (check "mmu tlb: a section stays over writes of TTBR0, TTBR1, TTBCR and SCTLR"
         (loop for (key . value) in (list (cons #x0200 l1) (cons #x0201 0) (cons #x0202 0)
                                          (cons #x0100 (aref cp +cp15-control+)))
               do (isa.a32::arm-cp15-write *adsp* key value)
               collect (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10100040 nil nil)))
         '((#x80300040 0) (#x80300040 0) (#x80300040 0) (#x80300040 0)))
  (check "mmu tlb: and over a load of a save state, which has it"
         (list (progn (adsp-wait-drop) (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10100040 nil nil)))
               (member 'sys.nx.adsp::*adsp-tlb* core:*ctil-state-run*))
         '((#x80300040 0) nil))
  ;; a supersection at 3000_0000h, read through its second MiB, invalidated by an address in its fifth
  (dotimes (k 16)
    (dev-dma-write32 (+ l1 (* 4 (+ #x300 k))) (logior #x81000000 (ash 1 18) (ash 1 10) 2)))
  (sys.nx.adsp::adsp-mmu-translate #x30100040 nil nil)
  (dotimes (k 16) (dev-dma-write32 (+ l1 (* 4 (+ #x300 k))) 0))
  (check "mmu tlb: a supersection goes by any address in it"
         (list (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x30100040 nil nil))
               (progn (isa.a32::arm-cp15-written *adsp* #x0871 #x30400000)
                      (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x30100040 nil nil))))
         '((#x81100040 0) (0 5)))
  ;; a small page, 4000_0000h, AP=001: the TLB has it until an invalidation, or a write of what the walk reads
  (dev-dma-write32 (+ l1 (* 4 #x400)) (logior #x80400000 1))
  (check "mmu tlb: a small page stays until TLBIALL, TLBIMVA, TLBIASID or a write of TTBR0, DACR or CONTEXTIDR"
         (loop for (key . value) in (list (cons #x0870 0) (cons #x0871 #x40000000) (cons #x0872 0) (cons #x0200 l1)
                                          (cons #x0300 1) (cons #x0D01 0))
               for k from 1
               do (dev-dma-write32 #x80400000 (logior #x80500000 (ash 1 4) 2))
                  (isa.a32::arm-cp15-written *adsp* #x0870 0)
                  (sys.nx.adsp::adsp-mmu-translate #x40000040 nil nil)
                  (dev-dma-write32 #x80400000 (logior (+ #x80500000 (* k #x1000)) (ash 1 4) 2))
               collect (list (sys.nx.adsp::adsp-mmu-translate #x40000040 nil nil)
                             (progn (isa.a32::arm-cp15-write *adsp* key value)
                                    (sys.nx.adsp::adsp-mmu-translate #x40000040 nil nil))
                             (nth-value 1 (sys.nx.adsp::adsp-mmu-translate #x40000040 nil t))))
         (loop for k from 1 to 6 collect (list #x80500040 (+ #x80500040 (* k #x1000)) 15)))
  (check "mmu tlb: a small page goes at the load of a save state, which does not have the TLB"
         (list (progn (dev-dma-write32 #x80400000 (logior #x80500000 (ash 1 4) 2))
                      (isa.a32::arm-cp15-written *adsp* #x0870 0)
                      (sys.nx.adsp::adsp-mmu-translate #x40000040 nil nil))
               (progn (dev-dma-write32 #x80400000 (logior #x80501000 (ash 1 4) 2))
                      (sys.nx.adsp::adsp-mmu-translate #x40000040 nil nil))
               (progn (adsp-wait-drop) (sys.nx.adsp::adsp-mmu-translate #x40000040 nil nil))
               (length (intersection '(sys.nx.adsp::*adsp-mmu-pt-tlb* sys.nx.adsp::*adsp-mmu-pt-tlb-gen*)
                                     core:*ctil-state-run*)))
         '(#x80500040 #x80500040 #x80501040 2)))
