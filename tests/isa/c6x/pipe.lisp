;;;; pipe.lisp - TI C6x execute packets, delay slots, interrupts and exceptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Words from GNU as 2.44; expected values from the rules and tables of [TIC6X-CPU]
;;;; (SPRUFE8B) named at each case.

(in-package :isa.c6x)

(defun new-cpu (words &key (pc #x400) regs mem (sp #x800))
  (let ((cpu (make-c6x-cpu)))
    (clear-memory cpu)
    (funcall (c6x-sym *ex-model* 'start) cpu pc sp)
    (dolist (r regs) (set-reg-of cpu (first r) (second r)))
    (dolist (m mem) (c6x-load-program cpu (first m) (rest m)))
    (c6x-load-program cpu pc words)
    cpu))
(defun cycles (cpu n) (dotimes (i n) (funcall (c6x-sym *ex-model* 'step) cpu)))
(defun packets (cpu n)
  "The address of the packet each of N cycles executes, NIL in a cycle without a new one."
  (loop repeat n
        collect (progn (setf (c6x-epc cpu) #xFFFFFFFF)
                       (cycles cpu 1)
                       (if (= (c6x-epc cpu) #xFFFFFFFF) nil (c6x-epc cpu)))))
(defun regs (cpu &rest ns) (mapcar (lambda (n) (reg-of cpu n)) ns))

;;; ---- Execute packets and delay slots ----

(ex "MV A1,A2 || MV A2,B1 || MV B1,A1: all read before any writes" (#x01040fd9 #x00881fdb #x008416a0)
    ((1 11) (2 22) (33 33)) ()
    (1 ((1 33) (2 11) (33 22)) ()))
(ex "LDW *A4,A1; MV A1,A2; NOP 2; MV A1,A3; MV A1,A5: four delay slots"
    (#x00900264 #x01040fd8 #x00002000 #x01840fd8 #x02840fd8)
    ((1 7) (4 #x100)) ((#x100 4 #x1234))
    (4 ((1 7) (2 7)) ())
    (5 ((1 #x1234) (3 7)) ())
    (6 ((5 #x1234)) ()))
(ex "MPY A1,A2,A3; MV A3,A4; MV A3,A5: one delay slot" (#x01882c80 #x020c0fd8 #x028c0fd8)
    ((1 6) (2 7) (3 1)) ()
    (3 ((3 42) (4 1) (5 42)) ()))
;; A NOP 5 lets every packet of the ring before it finish; IDLE waits for a pending load.
(let ((cpu (new-cpu '(#x00900264 #x0001e000) :regs '((4 #x100)) :mem '((#x100 #xabcd)))))
  (chk "IDLE after LDW: cycles run" (funcall (c6x-sym *ex-model* 'run) cpu 100) 5)
  (chk "IDLE after LDW: A1" (regs cpu 1) '(#xabcd)))
;; Up to eight instructions follow the p-bits; the packet may cross fetch packets from C64x on.
(let ((words '(0 0 0 0 0 0 0 #x01040fd9 #x01040fda)))
  (chk "packet across fetch packets" (regs (let ((c (new-cpu words :regs '((1 5) (33 6))))) (cycles c 8) c) 2 34) '(5 6))
  (let ((*ex-model* :c62x))
    (chk "C62x: a packet ends with its fetch packet"
         (regs (let ((c (new-cpu words :regs '((1 5) (33 6))))) (cycles c 8) c) 2 34) '(5 0))))

;; Tables 3-19 and 3-20: the program counter in each cycle of a branch.
(let ((code '(#x02986c80 #x041ccc80 #x0211eda0 #x0210c840)))
  (chk "Table 3-19"
       (packets (new-cpu (list* #x00000190 #x01882079 #x0188207a #x020c7c81 #x0314c8c0 code)) 8)
       '(#x400 #x404 #x40c #x414 #x418 #x41c #x40c #x414))
  (chk "Table 3-20"
       (packets (new-cpu (list* (c6x-encode :c674x 'b.s.2 :src2 10) #x01882079 #x0188207a #x020c7c81 #x0314c8c0 code)
                         :regs '((42 #x40c))) 8)
       '(#x400 #x404 #x40c #x414 #x418 #x41c #x40c #x414)))
;; The two examples in the text of BNOP: 7 cycles of NOP when not taken, 5 when taken.
(chk "BNOP L,7 not taken" (packets (new-cpu '(#x0000a358 #xc004e120 #x018000a8 0 #x020000a8)) 11)
     '(#x400 #x404 nil nil nil nil nil nil nil #x408 #x40c))
(chk "BNOP L,7 taken" (packets (new-cpu '(#x00002040 #xc004e120 #x018000a8 0 #x020000a8)) 9)
     '(#x400 #x404 nil nil nil nil nil #x410 #x414))
;; A branch in the delay slots of another: one packet of the first target runs.
(chk "B L4; B L5; NOP 4"
     (packets (new-cpu '(#x00000290 #x00000390 #x00006000 #x00842058 0 #x01082058 #x018c2058 #x02102058 0)) 9)
     '(#x400 #x404 #x408 nil nil nil #x414 #x41c #x420))

;;; ---- Control registers ----

;; MVC B4,ISR; MVC IFR,B5; MVC IFR,B6: the flag has one delay slot (5.2.3).
(let ((cpu (new-cpu '(#x011003a2 #x028803e2 #x030803e2) :regs '((36 #xffffffff)))))
  (cycles cpu 3)
  (chk "ISR sets IFR" (regs cpu 37 38) '(0 #xfff0)))
;; IER: the reset bit always reads 1, NMIE cannot be cleared.
(let ((cpu (new-cpu '(#x021003a2 #x029003e2) :regs '((36 #x10) (68 #x3)))))
  (cycles cpu 2)
  (chk "IER keeps NMIE and bit 0" (regs cpu 37) '(#x13)))
;; TSCL: a write starts the counter at 0, a read of TSCL holds TSCH.
(let ((cpu (new-cpu '(#x051003a2 0 0 #x02a803e2 #x032c03e2))))
  (cycles cpu 3)
  (setf (c6x-tsc cpu) (+ (ash 3 32) #xffffffff))
  (cycles cpu 2)
  (chk "TSCL, TSCH" (regs cpu 37 38) '(#xffffffff 3)))
;; DINT and RINT (chapter 3): SGIE <- GIE <- 0, and back; CSR.GIE is the same bit.
(let ((cpu (new-cpu '(#x10004000 #x10006000) :regs '((65 #x14000101) (90 #x1)))))
  (cycles cpu 1)
  (chk "DINT" (regs cpu 65 90) '(#x14000100 2))
  (cycles cpu 1)
  (chk "RINT" (regs cpu 65 90) '(#x14000101 1)))

;;; ---- Interrupts (chapter 5) ----

;; Table 5-3; the vector of INT4 is at 80h, its first packet nine cycles after the last one.
(let ((cpu (new-cpu '(0 0 0 0 0 0 0 0) :regs '((65 #x14000101) (90 #x0d) (68 #x13))
                                       :mem '((#x80 #x001800e2 #x00008000)))))
  (cycles cpu 2)
  (c674x-irq cpu 4)
  (chk "INT4: packets" (packets cpu 11) '(nil nil nil nil nil nil nil nil nil #x80 #x84))
  (chk "INT4: IRP, ITSR, TSR, IFR" (regs cpu 70 91 90 66) '(#x408 #x0d #x204 0))
  (chk "INT4: PGIE <- GIE <- 0" (ldb (byte 2 0) (reg-of cpu 65)) 2)
  (cycles cpu 5)
  (chk "B IRP: packet" (c6x-epc cpu) #x408)
  (chk "B IRP: TSR <- ITSR" (regs cpu 90) '(#x0d))
  (chk "B IRP: GIE" (ldb (byte 1 0) (reg-of cpu 65)) 1))
;; Not in the delay slots of a branch (5.4.2), taken or not.
(let ((cpu (new-cpu '(#x00000410 0 0 0 0 0 0 0 0 0) :regs '((65 #x14000101) (90 1) (68 #x13)))))
  (cycles cpu 1)
  (c674x-irq cpu 4)
  (chk "INT4 waits for the branch" (packets cpu 7) '(#x404 #x408 #x40c #x410 #x414 nil nil))
  (chk "INT4 after a branch: IRP" (regs cpu 70) '(#x420)))
;; An older CPU has PGIE instead of ITSR.
(let* ((*ex-model* :c62x) (cpu (new-cpu '(0 0 0) :regs '((65 #x101) (68 #x13)) :mem '((#x80 #x001800e2 #x00008000)))))
  (c62x-irq cpu 4)
  (cycles cpu 11)
  (chk "C62x INT4" (regs cpu 65 70) '(#x102 #x400))
  (cycles cpu 5)
  (chk "C62x B IRP" (list (reg-of cpu 65) (c6x-epc cpu)) '(#x103 #x400)))
;; NMI without exceptions: table 5-4, GIE unchanged, NMIE cleared; B NRP sets it.
(let ((cpu (new-cpu '(0 0 0) :regs '((65 #x14000101) (90 #x3) (68 #x3)) :mem '((#x20 #x001c00e2 #x00008000)))))
  (c674x-nmi cpu)
  (cycles cpu 11)
  (chk "NMI: NRP, TSR, IER" (regs cpu 71 90 68) '(#x400 #x201 1))
  (cycles cpu 5)
  (chk "B NRP" (list (c6x-epc cpu) (reg-of cpu 90) (reg-of cpu 68)) '(#x400 3 3)))
;; IDLE ends with an interrupt, and the return address is behind it (5.6.2).
(let ((cpu (new-cpu '(#x0001e000 0) :regs '((65 #x14000101) (90 1) (68 #x13)))))
  (cycles cpu 20)
  (chk "IDLE stops" (c6x-stop cpu) 1)
  (c674x-irq cpu 4)
  (cycles cpu 1)
  (chk "IDLE: interrupt" (list (c6x-stop cpu) (reg-of cpu 70)) '(0 #x404)))

;;; ---- Exceptions (chapter 6) ----

;; SWE: EFR.SXF, HWE 0, NRP the next packet, vector 20h.
(let ((cpu (new-cpu '(#x10000000 0) :regs '((90 #x44)) :mem '((#x20 #x001c00e2 #x00008000)))))
  (cycles cpu 11)
  (chk "SWE: EFR, NRP, NTSR, TSR" (regs cpu 93 71 92 90) '(1 #x404 #x44 #x404))
  (chk "SWE: vector" (c6x-epc cpu) #x20)
  (cycles cpu 6)
  (chk "SWE: B NRP" (list (c6x-epc cpu) (reg-of cpu 90)) '(#x404 #x44)))
;; SWENR goes to REP and leaves NTSR and NRP alone.
(let ((cpu (new-cpu '(#x10002000 0) :regs '((90 #x44) (79 #x600) (71 #x55)))))
  (cycles cpu 11)
  (chk "SWENR" (list (c6x-epc cpu) (reg-of cpu 71) (reg-of cpu 92)) '(#x600 #x55 0)))
;; User mode: a restricted register gives RAX and PRX, a restricted instruction OPX and PRX.
(let ((cpu (new-cpu '(#x021003a2) :regs '((90 #x44)))))
  (cycles cpu 1)
  (chk "User: MVC B4,IER" (regs cpu 93 95 71 92) '(2 #x60 #x404 #x10044)))
(let ((cpu (new-cpu '(#x0001e000) :regs '((90 #x44)))))
  (cycles cpu 1)
  (chk "User: IDLE" (regs cpu 93 95) '(2 #x48)))
;; In User mode only GIE and SGIE of TSR change.
(let ((cpu (new-cpu '(#x0d1003a2) :regs '((90 #x44) (36 #xffffffff)))))
  (cycles cpu 1)
  (chk "User: MVC B4,TSR" (regs cpu 90) '(#x47)))
;; An exception inside an exception (6.3.4): the reset vector, IRP and ITSR, NMIE cleared.
(let ((cpu (new-cpu '(#x10000000) :regs '((90 #x404) (68 3) (71 #x55) (92 #x66)))))
  (cycles cpu 1)
  (chk "nested" (regs cpu 71 92 70 91 68) '(#x55 #x66 #x404 #x404 1))
  (cycles cpu 10)
  (chk "nested: vector" (c6x-epc cpu) 0))
;; EXCEP needs GEE, NMIE and XEN.
(let ((cpu (new-cpu '(0 0) :regs '((90 #x0c) (68 3)))))
  (c674x-excep cpu)
  (cycles cpu 1)
  (chk "EXCEP" (regs cpu 71 92 93) '(#x404 #x1000c #x40000000)))
;; Without GEE an undefined opcode has no defined effect: the CPU stops and says so.
(let ((cpu (new-cpu '(#xe0000000))))
  (cycles cpu 3)
  (chk "illegal without GEE" (list (c6x-stop cpu) (c6x-exc cpu)) (list 2 +exc-illegal+)))

(summary "c6x_pipe")
