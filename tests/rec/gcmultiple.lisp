;;;; gcmultiple.lisp - lmw and stmw on the GameCube, the recompiler against the interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every first register 0..31, with addresses aligned and not, across a 32-byte GX block, a 256-byte code line and a
;;;; 4 KiB page, at and across the end of MEM1, with RA among the registers loaded and RA = 0; and stores that end on the
;;;; first byte of the block's own code line, short of it, and over the block itself. All registers, the pc and the memory
;;;; around the address are compared. For each kind of address, the cases that a block did not run natively, whole, are
;;;; counted, so the golden says which the recompiler takes and which it leaves to the interpreter.

(in-package :rec)

(defconstant +mult-code+ #x10000)
(defconstant +mult-data+ #x20000)
;; MEM1 around an access that is compared: 8 words below the address, the 32 it may reach and 8 above
(defconstant +mult-words+ 48)

(defmacro mult-index (name)
  "NAME's place in the counts of the instructions that blocks hand to the interpreter"
  (insn-index (find-insn 'isa.ppc::ppu (intern (symbol-name name) :isa.ppc))))

(defun mult-calls ()
  "how many lmw and stmw blocks have handed to the interpreter"
  (+ (aref *rec-interp-counts* (mult-index lmw)) (aref *rec-interp-counts* (mult-index stmw))))

(defun mult-d (op r a d)
  "a D-form word (the words here have their registers at run time)"
  (declare (type u32 op r a d))
  (logior (ash op 26) (ash r 21) (ash a 16) (logand d #xFFFF)))

(declaim (type u32 *mult-fails* *mult-cases* *mult-fill*) (type u8 *mult-filled*))
(defparameter *mult-fails* 0)
(defparameter *mult-cases* 0)
;; the word every register holds but RA, where *MULT-FILLED* is 1
(defparameter *mult-fill* 0)
(defparameter *mult-filled* 0)
(defparameter *mult-interpreted* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mult-kind-cases* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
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
          ;; a block runs only where every view of MEM1 reaches it: the uncached one at #xC0000000 too
          (aref (isa.ppc::ppu-spr cpu) 530) #xC0001FFF
          (aref (isa.ppc::ppu-spr cpu) 531) #x2A
          (aref (isa.ppc::ppu-spr cpu) 536) #x800003FF
          (aref (isa.ppc::ppu-spr cpu) 537) 2
          (aref (isa.ppc::ppu-spr cpu) 538) #xC0001FFF
          (aref (isa.ppc::ppu-spr cpu) 539) #x2A
          ;; with no RA the address is the displacement, which this maps to MEM1's first bytes
          (aref (isa.ppc::ppu-spr cpu) 540) #x000003FF
          (aref (isa.ppc::ppu-spr cpu) 541) 2
          (ppu-msr cpu) #xB032
          (ppu-pc cpu) pc
          (ppu-npc cpu) pc)
    ;; a data storage interrupt: r6 += 7, then spin
    (sys.gc::gc-write32 #x300 (mult-d 14 6 6 7))
    (sys.gc::gc-write32 #x304 (mult-d 18 0 0 0))
    (dotimes (g 32)
      (setf (aref (isa.ppc::ppu-gpr cpu) g)
            (if (= *mult-filled* 1) *mult-fill* (wrap 32 (+ #x01010101 (* g #x02030407))))))
    (unless (= ra 0)
      (setf (aref (isa.ppc::ppu-gpr cpu) ra) (wrap 32 (- ea disp))))
    (dotimes (k +mult-words+)
      (let ((pa (wrap 32 (+ (- (logand ea #x0FFFFFFF) 32) (* 4 k)))))
        (when (<= pa (- sys.gc::+mem1-size+ 4))
          (sys.gc::gc-write32 pa (wrap 32 (+ #xA5000000 (* k #x10101)))))))
    ;; words behind MEM1's end, in the flat memory, that no access may reach: the interpreter reads 0 there, so a
    ;; guard that lets a load through brings these into the registers
    (dotimes (k 32)
      (mem-write 32 (+ sys.gc::+mem1-size+ (* 4 k)) (logior #xBEEF0000 k)))
    (sys.gc::gc-write32 +mult-code+ (mult-d (if (= op 0) 46 47) rt ra disp))    ; lmw, stmw
    (sys.gc::gc-write32 (+ +mult-code+ 4) (mult-d 18 0 0 0))
    (setq sys.gc::*next-event* #x100000000
          sys.gc::*cpi* 1
          sys.gc::*frame-limit* 0
          sys.gc::*insn-limit* 100))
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

(defun mult-case (op rt ra disp ea kind)
  (declare (type u8 op rt ra) (type u32 disp ea kind))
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
    (let ((calls (mult-calls)) (ran (rec-ran)) (native (rec-ran-native)))
      (declare (type u64 calls ran native))
      (sys.gc::gc-run)
      ;; native: a block ran, and every instruction of it natively
      (let ((dran (- (rec-ran) ran)) (dnat (- (rec-ran-native) native)))
        (declare (type u64 dran dnat))
        (when (or (= dran 0) (/= dran dnat) (/= (mult-calls) calls))
          (when (< (aref *mult-interpreted* kind) 1)
            (host-write-string "NOT NATIVE ") (host-write-string (if (= op 0) "lmw r" "stmw r")) (host-write-udec rt)
            (host-write-string " address ") (host-write-udec kind)
            (host-write-string " ran ") (host-write-udec dran) (host-write-string " native ") (host-write-udec dnat)
            (host-newline))
          (setf (aref *mult-interpreted* kind) (+ (aref *mult-interpreted* kind) 1))))
      (setf (aref *mult-kind-cases* kind) (+ (aref *mult-kind-cases* kind) 1)))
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
          (mult-case op rt (if (> rt 3) 3 2) #xFFFFFFF8 (mult-address k) k)))
      ;; RA the first and the last of the range, and no RA at all
      (mult-case op rt (if (= rt 0) 1 rt) 16 (mult-address 0) 11)
      (mult-case op rt 31 16 (mult-address 4) 11)
      (mult-case op rt 0 #x100 #x100 12)))
  ;; a store that ends just short of the block's code line, one whose last byte is in it, and one over the block itself,
  ;; with a branch-to-itself in every register so that whatever it writes there stops
  (dotimes (rt 32)
    (let ((code (+ #x80000000 +mult-code+))
          (bytes (* 4 (- 32 rt)))
          (ra (if (> rt 3) 3 2)))
      (declare (type u32 code bytes))
      (mult-case 1 rt ra #xFFFFFFF8 (wrap 32 (- code bytes)) 13)
      (mult-case 1 rt ra #xFFFFFFF8 (wrap 32 (+ (- code bytes) 1)) 14)
      (setq *mult-filled* 1 *mult-fill* (mult-d 18 0 0 0))
      (mult-case 1 rt ra #xFFFFFFF8 (+ code 4) 15)
      (setq *mult-filled* 0)))
  (dotimes (kind 16)
    (host-write-string "address ") (host-write-udec kind) (host-write-string ": ")
    (host-write-udec (aref *mult-kind-cases* kind)) (host-write-string " cases, ")
    (host-write-udec (aref *mult-interpreted* kind)) (host-write-string " not native") (host-newline))
  (host-write-udec *mult-cases*) (host-write-string " cases, ")
  (host-write-udec *mult-fails*) (host-write-string " failures") (host-newline)
  (if (= *mult-fails* 0) 0 1))
