;;;; mmu.lisp - Infineon TriCore data and code access checks: alignment, segments, and the protection ranges.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TC162ARCH] Vol. 1, 6.3 (the traps, and their order for one access), 2.2
;;;; (alignment), 8 (physical memory attributes), 10 (memory protection):
;;;;   MEM  the access leaves the segment of its base address or crosses a segment's end
;;;;   ALN  the address is not a multiple of what the access needs
;;;;   MPN  the address is 0
;;;;   MPP  User-0 mode accesses a peripheral segment (PMA2's reset value: segments E and F)
;;;;   MPR, MPW, MPX  SYSCON.PROTEN is 1 and no enabled range of the set PSW.PRS holds the access:
;;;;        DPR with DPRE (read) or DPWE (write), CPR with CPXE (code); L <= address < U
;;;; TC1.3 to TC1.6 have four fixed sets of ranges with mode registers (DPRs_n, DPMs) that no public
;;;; Infineon manual at hand describes; enabling protection there is refused by name.

(in-package :isa.tricore)

(defconstant +refused-old-mpu+ 2)        ; SYSCON.PROTEN on TC1.3 .. TC1.6
(defconstant +refused-break-interrupt+ 3) ; a debug event whose action is a breakpoint interrupt
(defconstant +refused-trigger+ 4)        ; EXEVT, CREVT or TRnEVT with an action while the debugger is on
(defconstant +refused-tps+ 5)            ; the temporal protection timers
(defconstant +refused-fpu-trap+ 6)       ; an enabled asynchronous FPU trap

(defmacro tc-check-range-table (regs count mask ea end)
  (let ((i (gensym "I")) (lo (gensym "LO")) (hi (gensym "HI")) (hit (gensym "HIT")))
    `(let ((,hit 0))
       (declare (type (unsigned-byte 8) ,hit))
       (dotimes (,i ,count)
         (when (/= (logand ,mask (ash 1 ,i)) 0)
           (let ((,lo (aref ,regs (ash ,i 1)))
                 (,hi (aref ,regs (logior (ash ,i 1) 1))))
             (declare (type (unsigned-byte 32) ,lo ,hi))
             (when (and (< ,lo ,hi) (>= ,ea ,lo) (<= ,end ,hi))
               (setq ,hit 1)))))
       ,hit)))

(defun tc-prs (cpu)
  "The protection register set number: PSW.PRS[1:0], and on TC1.6.2 PRS[2]."
  (declare (type tricore cpu))
  (let ((psw (tricore-psw cpu)))
    (if (>= (tricore-rev cpu) +rev-162+)
        (logior (bit-field psw 12 2) (ash (bit-at psw 15) 2))
        (bit-field psw 12 2))))

(defun tc-mpu-check (cpu ea nbytes access)
  "Check the protection ranges for [EA, EA+NBYTES) under ACCESS (0=read, 1=write, 2=exec).
   Returns 1 if permitted (or SYSCON.PROTEN=0); on fault sets exc=+exc-prot+, tin=MPR/MPW/MPX and returns 0."
  (declare (type tricore cpu)
           (type (unsigned-byte 32) ea)
           (type (unsigned-byte 8) nbytes access))
  (if (= (logand (tricore-syscon cpu) +syscon-proten+) 0)
      1
      (let* ((prs (tc-prs cpu))
             (end (+ ea nbytes))
             (ok (cond
                   ((= access 2)
                    (let ((mask (aref (tricore-cpxe cpu) prs)))
                      (declare (type (unsigned-byte 32) mask))
                      (tc-check-range-table (tricore-cprs cpu) 10 mask ea end)))
                   ((= access 1)
                    (let ((mask (aref (tricore-dpwe cpu) prs)))
                      (declare (type (unsigned-byte 32) mask))
                      (tc-check-range-table (tricore-dprs cpu) 18 mask ea end)))
                   (t
                    (let ((mask (aref (tricore-dpre cpu) prs)))
                      (declare (type (unsigned-byte 32) mask))
                      (tc-check-range-table (tricore-dprs cpu) 18 mask ea end))))))
        (declare (type (unsigned-byte 8) prs ok)
                 (type (unsigned-byte 64) end))
        (if (/= ok 0)
            1
            (progn
              (setf (tricore-exc cpu) +exc-prot+
                    (tricore-tin cpu) (cond ((= access 2) +tin-mpx+)
                                            ((= access 1) +tin-mpw+)
                                            (t +tin-mpr+)))
              0)))))

(defun tc-fault (cpu code tin)
  "Post trap CODE with TIN -> 0, the checks' answer for a refused access."
  (declare (type tricore cpu) (type (unsigned-byte 8) code tin))
  (setf (tricore-exc cpu) code (tricore-tin cpu) tin)
  0)

(defun tc-data-check (cpu ea nbytes align access)
  "Whether the data access of NBYTES at EA may be made (ACCESS 0 read, 1 write) -> 1, or 0 with the trap
   posted. ALIGN is what EA must be a multiple of; a peripheral segment wants natural alignment."
  (declare (type tricore cpu) (type (unsigned-byte 32) ea) (type (unsigned-byte 8) nbytes align access))
  (let* ((seg (ash ea -28))
         (need (if (and (>= seg 14) (> nbytes align)) nbytes align)))
    (declare (type (unsigned-byte 8) seg need))
    (cond ((/= (ash (wrap 32 (+ ea (- nbytes 1))) -28) seg) (tc-fault cpu +exc-inst+ +tin-mem+))
          ((/= (logand ea (- need 1)) 0) (tc-fault cpu +exc-inst+ +tin-aln+))
          ((= ea 0) (tc-fault cpu +exc-prot+ +tin-mpn+))
          ((and (>= seg 14) (= (bit-field (tricore-psw cpu) 10 2) 0)) (tc-fault cpu +exc-prot+ +tin-mpp+))
          (t (tc-mpu-check cpu ea nbytes access)))))

(defun tc-fetch-check (cpu pc)
  "Whether the halfword at PC may be fetched -> 1, or 0 with the trap posted (PSE for a peripheral segment)."
  (declare (type tricore cpu) (type (unsigned-byte 32) pc))
  (if (>= (ash pc -28) 14)
      (tc-fault cpu +exc-bus+ +tin-pse+)
      (tc-mpu-check cpu pc 2 2)))

;;; Checked memory access macros used inside deftricore bodies (with block tc-sem in scope)
(defmacro tc-check (ea bits align access)
  `(when (= (tc-data-check cpu ,ea ,(ash bits -3) ,(or align (min 2 (ash bits -3))) ,access) 0)
     (return-from tc-sem 0)))

(defmacro tc-r (bits ea &optional align)
  "The BITS at EA after its checks. ALIGN is the alignment in bytes: 1 for a byte and 2 for more by
   default, 4 for addresses and the read-modify-write instructions."
  (let ((a (gensym "EA")))
    `(let ((,a ,ea))
       (declare (type (unsigned-byte 32) ,a))
       (tc-check ,a ,bits ,align 0)
       (mem ,bits ,a))))

(defmacro tc-w (bits ea val &optional align)
  "Store the BITS VAL at EA after its checks (TC-R)."
  (let ((a (gensym "EA")) (v (gensym "VAL")))
    `(let ((,a ,ea) (,v ,val))
       (declare (type (unsigned-byte 32) ,a) (type (unsigned-byte ,bits) ,v))
       (tc-check ,a ,bits ,align 1)
       (set-mem ,bits ,a ,v))))

(defmacro tc-ea (base offset)
  "BASE + OFFSET as an address; the MEM trap when that is in another segment than BASE."
  (let ((b (gensym "BASE")) (e (gensym "EA")))
    `(let* ((,b ,base) (,e (wrap 32 (+ ,b ,offset))))
       (declare (type (unsigned-byte 32) ,b ,e))
       (when (/= (ash ,b -28) (ash ,e -28)) (tc-trap :illegal +tin-mem+))
       ,e)))
