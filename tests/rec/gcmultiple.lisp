;;;; gcmultiple.lisp - lmw and stmw on the GameCube, the recompiler against the interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every first register 0..31, with addresses aligned and not, across a 32-byte GX block, a 256-byte code line and a
;;;; 4 KiB page, at and across the end of MEM1, with RA among the registers loaded and RA = 0. All registers, the pc and
;;;; the memory around the address are compared.

(in-package :rec)

(defconstant +mult-code+ #x10000)
(defconstant +mult-data+ #x20000)
;; MEM1 around an access that is compared: 8 words below the address, the 32 it may reach and 8 above
(defconstant +mult-words+ 48)

(defun mult-d (op r a d)
  "a D-form word (the words here have their registers at run time)"
  (declare (type u32 op r a d))
  (logior (ash op 26) (ash r 21) (ash a 16) (logand d #xFFFF)))

(declaim (type u32 *mult-fails* *mult-cases*))
(defparameter *mult-fails* 0)
(defparameter *mult-cases* 0)
(defparameter *mult-regs* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mult-mem* (make-array 48 :element-type '(unsigned-byte 32) :initial-element 0))

(defun mult-setup (op rt ra disp ea)
  "the machine with one lmw (OP 0) or stmw at +MULT-CODE+, RA holding EA - DISP, memory around EA filled"
  (declare (type u8 op rt ra) (type u32 disp ea))
  (sys.gc::gc-reset)
  (rec-reset)
  (rec-link-forget)
  (let ((cpu sys.gc::*cpu*) (pc (+ #x80000000 +mult-code+)))
    (setf (aref (isa.ppc::ppu-spr cpu) 528) #x800003FF
          (aref (isa.ppc::ppu-spr cpu) 529) 2
          (aref (isa.ppc::ppu-spr cpu) 536) #x800003FF
          (aref (isa.ppc::ppu-spr cpu) 537) 2
          ;; with no RA the address is the displacement, and data translation is off so that it is memory's
          (ppu-msr cpu) (if (= ra 0) #xB022 #xB032)
          (ppu-pc cpu) pc
          (ppu-npc cpu) pc)
    ;; a data storage interrupt: r6 += 7, then spin
    (sys.gc::gc-write32 #x300 (mult-d 14 6 6 7))
    (sys.gc::gc-write32 #x304 (mult-d 18 0 0 0))
    (dotimes (g 32)
      (setf (aref (isa.ppc::ppu-gpr cpu) g) (wrap 32 (+ #x01010101 (* g #x02030407)))))
    (unless (= ra 0)
      (setf (aref (isa.ppc::ppu-gpr cpu) ra) (wrap 32 (- ea disp))))
    (dotimes (k +mult-words+)
      (let ((pa (wrap 32 (+ (- (logand ea #x0FFFFFFF) 32) (* 4 k)))))
        (when (<= pa (- sys.gc::+mem1-size+ 4))
          (sys.gc::gc-write32 pa (wrap 32 (+ #xA5000000 (* k #x10101)))))))
    (sys.gc::gc-write32 +mult-code+ (mult-d (if (= op 0) 46 47) rt ra disp))    ; lmw, stmw
    (sys.gc::gc-write32 (+ +mult-code+ 4) (mult-d 18 0 0 0))
    (setq sys.gc::*next-event* #x100000000
          sys.gc::*cpi* 1
          sys.gc::*frame-limit* 0
          sys.gc::*insn-limit* 6))
  nil)

(defun mult-fail (what op rt ra ea got want)
  (declare (type string what) (type u8 op rt ra) (type u32 ea) (type u64 got want))
  (when (< *mult-fails* 20)
    (host-write-string "FAIL ") (host-write-string (if (= op 0) "lmw r" "stmw r")) (host-write-udec rt)
    (host-write-string " ra=") (host-write-udec ra) (host-write-string " ea=") (host-write-hex ea 8)
    (host-write-string " ") (host-write-string what) (host-write-string ": got ") (host-write-hex got 8)
    (host-write-string " want ") (host-write-hex want 8) (host-newline))
  (setq *mult-fails* (+ *mult-fails* 1))
  nil)

(defun mult-case (op rt ra disp ea)
  (declare (type u8 op rt ra) (type u32 disp ea))
  (let ((cpu sys.gc::*cpu*) (pc-ref 0))
    (declare (type u32 pc-ref))
    (mult-setup op rt ra disp ea)
    (setq *rec-enabled* 0)
    (sys.gc::gc-run)
    (dotimes (g 32) (setf (aref *mult-regs* g) (wrap 32 (aref (isa.ppc::ppu-gpr cpu) g))))
    (dotimes (k +mult-words+)
      (let ((pa (wrap 32 (+ (- (logand ea #x0FFFFFFF) 32) (* 4 k)))))
        (setf (aref *mult-mem* k) (if (<= pa (- sys.gc::+mem1-size+ 4)) (sys.gc::gc-read32 pa) 0))))
    (setq pc-ref (wrap 32 (ppu-pc cpu)))
    (mult-setup op rt ra disp ea)
    (setq *rec-enabled* 1)
    (sys.gc::gc-run)
    (dotimes (g 32)
      (let ((got (wrap 32 (aref (isa.ppc::ppu-gpr cpu) g))))
        (unless (= got (aref *mult-regs* g)) (mult-fail "gpr" op rt ra ea got (aref *mult-regs* g)))))
    (dotimes (k +mult-words+)
      (let ((pa (wrap 32 (+ (- (logand ea #x0FFFFFFF) 32) (* 4 k)))))
        (when (<= pa (- sys.gc::+mem1-size+ 4))
          (let ((got (sys.gc::gc-read32 pa)))
            (unless (= got (aref *mult-mem* k)) (mult-fail "memory" op rt ra ea got (aref *mult-mem* k)))))))
    (unless (= (wrap 32 (ppu-pc cpu)) pc-ref) (mult-fail "pc" op rt ra ea (wrap 32 (ppu-pc cpu)) pc-ref))
    (setq *mult-cases* (+ *mult-cases* 1)))
  nil)

(defun mult-address (k)
  "the K-th address: aligned, the three ways not to be, across a GX block, a code line and a page, and around MEM1's end"
  (declare (type u32 k))
  (let ((data (+ #x80000000 +mult-data+))
        (end (+ #x80000000 sys.gc::+mem1-size+)))
    (case k
      (0 data)
      (1 (+ data 1))
      (2 (+ data 2))
      (3 (+ data 3))
      (4 (+ data #x1C))
      (5 (+ data #xF0))
      (6 (+ data #xFF0))
      (7 (- end 128))
      (8 (- end 64))
      (9 (- end 4))
      (t end))))

(define-entry main "main" ()
  (dotimes (op 2)
    (dotimes (rt 32)
      (dotimes (k 11)
        ;; around MEM1's end, where the bus says each word that there is none of: four first registers are enough
        (when (or (< k 7) (= rt 0) (= rt 16) (= rt 24) (= rt 31))
        ;; RA below the range where one is (r3), at a displacement below 0
          (mult-case op rt (if (> rt 3) 3 2) #xFFFFFFF8 (mult-address k))))
      ;; RA the first and the last of the range, and no RA at all
      (mult-case op rt (if (= rt 0) 1 rt) 16 (mult-address 0))
      (mult-case op rt 31 16 (mult-address 4))
      (mult-case op rt 0 #x100 #x100)))
  (host-write-udec *mult-cases*) (host-write-string " cases, ")
  (host-write-udec *mult-fails*) (host-write-string " failures") (host-newline)
  (if (= *mult-fails* 0) 0 1))
