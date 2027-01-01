;;;; cfi.lisp - DWARF call frame information: .eh_frame_hdr, .eh_frame's CIEs and FDEs, their CFA rules, LSDAs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A module's unwind tables in guest memory (little-endian: the x86-64 and AArch64 guests), as a loaded
;;;; image has them: the PT_GNU_EH_FRAME segment's .eh_frame_hdr, the .eh_frame it points to, and the
;;;; language-specific data areas (.gcc_except_table) the FDEs name. What each gives is a fact about the
;;;; module's functions that the compiler wrote: where a function starts and ends, its canonical frame
;;;; address (CFA) at each instruction (a register plus an offset), where it saves the registers it must
;;;; keep, and the landing pads of its call sites. Nothing here knows an ISA: registers are DWARF numbers,
;;;; which the reader of an ISA maps ([X86PSABI-DW] for x86-64).
;;;;
;;;;   (cfi-hdr-open hdr)       the .eh_frame_hdr at HDR -> FMT-OK; *CFI-FDE-COUNT* functions, sorted
;;;;   (cfi-hdr-fde i)          entry I of its table -> its FDE's address (*CFI-FN* the function's start)
;;;;   (cfi-fde fde)            the FDE at FDE and its CIE -> FMT-OK; *CFI-LO*, *CFI-HI* the function's
;;;;                            range, *CFI-LSDA* its LSDA (0: none), *CFI-PERS* the personality's pointer
;;;;   (cfi-rows)               run the CIE's and the FDE's instructions -> FMT-OK; the rows (below)
;;;;   (cfi-row-at pc)          the row in effect at PC -> its index
;;;;   (cfi-lsda-open lsda)     the LSDA at LSDA of the function at *CFI-LO* -> FMT-OK; its call-site table
;;;;   (cfi-call-site ea)       the call-site record at EA -> the next one's address; *LSDA-START*,
;;;;                            *LSDA-END*, *LSDA-PAD* (0: no landing pad), *LSDA-ACTION*
;;;;
;;;; The formats: .eh_frame_hdr, .eh_frame's CIE and FDE with their augmentations ("zR", "zPLR", "zLR",
;;;; "S") and the pointer encodings DW_EH_PE_* from [LSB-EH] (10.5, 10.6); the call frame instructions
;;;; (DW_CFA_*) and the rule table they describe from [DWARF5] 6.4.1 and 6.4.2, their numbers as
;;;; [LIBUNWIND]'s dwarf2.h has them (with the GNU extensions args_size and negative_offset_extended); the
;;;; LSDA's header and call-site records as [LIBCXXRT]'s parse_lsda and dwarf_eh_find_callsite read them
;;;; (the Itanium C++ ABI defines the personality routine and the landing pads, not this layout, which is the
;;;; compilers' own).
;;;;
;;;; The rows. A row is the CFA rule from its address to the next row's: *CFI-ROW-PC*, *CFI-ROW-REG* (the
;;;; CFA's register), *CFI-ROW-OFF* (CFA = that register + this), *CFI-ROW-EXPR* (1: the CFA is a DWARF
;;;; expression this reader does not evaluate). Of the registers (DWARF numbers below 32): *CFI-SAVED*, a
;;;; bit per register that some row saves at CFA + N (DW_CFA_offset and its forms), N in *CFI-SAVE-OFF*
;;;; (the first rule of each); *CFI-MAX-OFF*, the largest CFA offset of a row whose CFA is register
;;;; *CFI-SP* (the frame's size, with the return address); *CFI-ODD*, 1 when a rule is one this summary
;;;; cannot hold (an expression, a register kept in another register, a value rule), said by its caller.
;;;; A function with more rows than +CFI-ROWS+ is refused (FMT-E-SPACE).

(in-package :lib)

(defconstant +cfi-rows+ 512 "the rows a function may have")
(defconstant +cfi-regs+ 32 "the DWARF registers whose save rules are kept")
(defconstant +cfi-stack+ 8 "DW_CFA_remember_state's depth")
(defconstant +dw-eh-pe-omit+ #xFF)

(declaim (type u32 *cfi-next* *cfi-hdr* *cfi-eh-frame* *cfi-fde-count* *cfi-tab* *cfi-fn*
               *cfi-lo* *cfi-hi* *cfi-lsda* *cfi-pers* *cfi-cie* *cfi-cie-insn* *cfi-cie-end*
               *cfi-insn* *cfi-end* *cfi-caf* *cfi-ra* *cfi-nrows* *cfi-saved*)
         (type u8 *cfi-tab-enc* *cfi-fde-enc* *cfi-lsda-enc* *cfi-pers-enc* *cfi-signal* *cfi-odd* *cfi-sp* *cfi-zaug*)
         (type (signed-byte 32) *cfi-daf* *cfi-max-off*)
         (type (simple-array u32 (#.+cfi-rows+)) *cfi-row-pc*)
         (type (simple-array u8 (#.+cfi-rows+)) *cfi-row-reg* *cfi-row-expr*)
         (type (simple-array (signed-byte 32) (#.+cfi-rows+)) *cfi-row-off*)
         (type (simple-array (signed-byte 32) (#.+cfi-regs+)) *cfi-save-off* *cfi-rule-off*)
         (type (simple-array u8 (#.+cfi-regs+)) *cfi-rule*))
(defparameter *cfi-next* 0 "the address after the last value read")
(defparameter *cfi-hdr* 0)
(defparameter *cfi-eh-frame* 0 "the .eh_frame the header points to")
(defparameter *cfi-fde-count* 0)
(defparameter *cfi-tab* 0 "the header's table of (start, FDE) pairs")
(defparameter *cfi-tab-enc* 0)
(defparameter *cfi-fn* 0 "the start of the function of the last table entry read")
(defparameter *cfi-lo* 0)
(defparameter *cfi-hi* 0)
(defparameter *cfi-lsda* 0)
(defparameter *cfi-pers* 0 "the personality routine's pointer as encoded: under DW_EH_PE_indirect the place
  that holds it, not read")
(defparameter *cfi-cie* 0)
(defparameter *cfi-cie-insn* 0)
(defparameter *cfi-cie-end* 0)
(defparameter *cfi-insn* 0)
(defparameter *cfi-end* 0)
(defparameter *cfi-caf* 1 "the code alignment factor")
(defparameter *cfi-daf* -8 "the data alignment factor")
(defparameter *cfi-ra* 16 "the return address's column")
(defparameter *cfi-fde-enc* 0)
(defparameter *cfi-lsda-enc* #xFF)
(defparameter *cfi-pers-enc* #xFF)
(defparameter *cfi-signal* 0 "1: a signal frame (augmentation S)")
(defparameter *cfi-zaug* 0 "1: the CIE's augmentation starts with z (its FDEs have augmentation data)")
(defparameter *cfi-sp* (abi-dwarf sysv-x86-64 :sp)
  "the stack pointer's DWARF number, its ABI's (src/core/abi.lisp): the ISA's reader sets it (x86-64's by default)")
(defparameter *cfi-nrows* 0)
(defparameter *cfi-row-pc* (make-array +cfi-rows+ :element-type 'u32 :initial-element 0))
(defparameter *cfi-row-reg* (make-array +cfi-rows+ :element-type 'u8 :initial-element 0))
(defparameter *cfi-row-expr* (make-array +cfi-rows+ :element-type 'u8 :initial-element 0))
(defparameter *cfi-row-off* (make-array +cfi-rows+ :element-type '(signed-byte 32) :initial-element 0))
(defparameter *cfi-saved* 0)
(defparameter *cfi-save-off* (make-array +cfi-regs+ :element-type '(signed-byte 32) :initial-element 0))
(defparameter *cfi-max-off* 0)
(defparameter *cfi-odd* 0)
;; the rules in effect while the instructions run: 0 none (undefined or the same value), 1 saved at CFA + N
(defparameter *cfi-rule* (make-array +cfi-regs+ :element-type 'u8 :initial-element 0))
(defparameter *cfi-rule-off* (make-array +cfi-regs+ :element-type '(signed-byte 32) :initial-element 0))

;;; ---- values -------------------------------------------------------------------------------

(defun cfi-le64 (ea)
  (declare (type u32 ea))
  (logior (le32 ea) (ash (le32 (wrap 32 (+ ea 4))) 32)))

(defun cfi-uleb (ea)
  "the ULEB128 at EA -> its value (its bits past 64 dropped); *CFI-NEXT* after it"
  (declare (type u32 ea))
  (let ((v 0) (shift 0) (a ea) (go t))
    (declare (type u64 v) (type u32 shift a))
    (loop while go do
      (let ((b (mem-read 8 a)))
        (declare (type u8 b))
        (when (< shift 64) (setq v (logior v (wrap 64 (ash (logand b #x7F) shift)))))
        (setq a (wrap 32 (1+ a)) shift (+ shift 7) go (logbitp 7 b))))
    (setq *cfi-next* a)
    v))

(defun cfi-sleb (ea)
  "the SLEB128 at EA -> its value; *CFI-NEXT* after it"
  (declare (type u32 ea))
  (let ((v 0) (shift 0) (a ea) (b 0) (go t))
    (declare (type u64 v) (type u32 shift a) (type u8 b))
    (loop while go do
      (setq b (mem-read 8 a))
      (when (< shift 64) (setq v (logior v (wrap 64 (ash (logand b #x7F) shift)))))
      (setq a (wrap 32 (1+ a)) shift (+ shift 7) go (logbitp 7 b)))
    (when (and (< shift 64) (logbitp 6 b))
      (setq v (logior v (wrap 64 (ash #xFFFFFFFFFFFFFFFF shift)))))
    (setq *cfi-next* a)
    (sext 64 v)))

(defun cfi-uoff (ea)
  "the ULEB128 at EA as a signed offset (a frame's offsets are far below 2^31)"
  (declare (type u32 ea))
  (sext 32 (wrap 31 (cfi-uleb ea))))

(defun cfi-enc-size (enc)
  "the bytes of a value of pointer encoding ENC's format, 0 for a LEB128"
  (declare (type u8 enc))
  (case (logand enc #x0F)
    (0 8) (2 2) (3 4) (4 8) (#xA 2) (#xB 4) (#xC 8)
    (otherwise 0)))

(defun cfi-ptr (ea enc data)
  "the value of pointer encoding ENC at EA ([LSB-EH] 10.5.1): its format, then relative to EA (pcrel), DATA
   (datarel) or absolute; the result a guest address (32 bits) -> it, *CFI-NEXT* after it. Indirect is not
   followed. An encoding this reader does not know gives 0 and *CFI-ODD* 1"
  (declare (type u32 ea data) (type u8 enc))
  (let ((v 0))
    (declare (type u64 v))
    (case (logand enc #x0F)
      (0 (setq v (cfi-le64 ea) *cfi-next* (wrap 32 (+ ea 8))))
      (1 (setq v (cfi-uleb ea)))
      (2 (setq v (le16 ea) *cfi-next* (wrap 32 (+ ea 2))))
      (3 (setq v (le32 ea) *cfi-next* (wrap 32 (+ ea 4))))
      (4 (setq v (cfi-le64 ea) *cfi-next* (wrap 32 (+ ea 8))))
      (9 (setq v (wrap 64 (cfi-sleb ea))))
      (#xA (setq v (wrap 64 (sext 16 (le16 ea))) *cfi-next* (wrap 32 (+ ea 2))))
      (#xB (setq v (wrap 64 (sext 32 (le32 ea))) *cfi-next* (wrap 32 (+ ea 4))))
      (#xC (setq v (cfi-le64 ea) *cfi-next* (wrap 32 (+ ea 8))))
      (otherwise (setq *cfi-odd* 1 *cfi-next* ea)))
    (case (logand enc #x70)
      (0 nil)
      (#x10 (setq v (wrap 64 (+ v ea))))
      (#x30 (setq v (wrap 64 (+ v data))))
      (otherwise (setq *cfi-odd* 1)))
    (wrap 32 v)))

;;; ---- .eh_frame_hdr ------------------------------------------------------------------------

(defun cfi-hdr-open (hdr)
  "the .eh_frame_hdr at HDR ([LSB-EH] 10.6.2): version 1, eh_frame_ptr, fde_count and its sorted table of
   fixed-size entries -> FMT-OK, or FMT-E-UNSUPPORTED (no table, or one of LEB128 entries)"
  (declare (type u32 hdr))
  (setq *cfi-hdr* hdr *cfi-fde-count* 0 *cfi-odd* 0)
  (let ((ver (mem-read 8 hdr)) (fenc (mem-read 8 (1+ hdr))) (cenc (mem-read 8 (+ hdr 2)))
        (tenc (mem-read 8 (+ hdr 3))))
    (declare (type u8 ver fenc cenc tenc))
    (cond ((/= ver 1) fmt-e-format)
          ((or (= cenc +dw-eh-pe-omit+) (= tenc +dw-eh-pe-omit+) (= (cfi-enc-size tenc) 0)) fmt-e-unsupported)
          (t (setq *cfi-eh-frame* (cfi-ptr (+ hdr 4) fenc hdr))
             (setq *cfi-fde-count* (cfi-ptr *cfi-next* cenc hdr))
             (setq *cfi-tab* *cfi-next* *cfi-tab-enc* tenc)
             (if (= *cfi-odd* 0) fmt-ok fmt-e-unsupported)))))

(defun cfi-hdr-fde (i)
  "entry I of the header's table -> its FDE's address; *CFI-FN* its function's start"
  (declare (type u32 i))
  (let ((ea (wrap 32 (+ *cfi-tab* (* i 2 (cfi-enc-size *cfi-tab-enc*))))))
    (declare (type u32 ea))
    (setq *cfi-fn* (cfi-ptr ea *cfi-tab-enc* *cfi-hdr*))
    (cfi-ptr *cfi-next* *cfi-tab-enc* *cfi-hdr*)))

;;; ---- CIE and FDE --------------------------------------------------------------------------

(defun cfi-cie-read (cie)
  "the CIE at CIE ([LSB-EH] 10.6.1.1) -> FMT-OK; its factors, return column, encodings and instructions"
  (declare (type u32 cie))
  (let* ((len (le32 cie)) (body (wrap 32 (+ cie 4))) (zaug 0) (a 0) (ver 0) (aug 0))
    (declare (type u32 len body a aug) (type u8 zaug ver))
    (when (= len #xFFFFFFFF) (setq len (le32 (+ cie 4)) body (wrap 32 (+ cie 12))))
    (setq *cfi-cie* cie *cfi-cie-end* (wrap 32 (+ body len)) *cfi-fde-enc* 0 *cfi-lsda-enc* +dw-eh-pe-omit+
          *cfi-pers-enc* +dw-eh-pe-omit+ *cfi-pers* 0 *cfi-signal* 0)
    (cond
      ((/= (le32 body) 0) fmt-e-format)
      (t
       (setq ver (mem-read 8 (+ body 4)) aug (wrap 32 (+ body 5)) a aug)
       (loop while (/= (mem-read 8 a) 0) do (setq a (wrap 32 (1+ a))))
       (setq a (wrap 32 (1+ a)))
       ;; "eh": a pointer of the old GCC's ([LSB-EH] 10.6.1.1, EH Data)
       (when (and (= (mem-read 8 aug) 101) (= (mem-read 8 (1+ aug)) 104)) (setq a (wrap 32 (+ a 8))))
       (setq *cfi-caf* (wrap 32 (cfi-uleb a)))
       (setq *cfi-daf* (sext 32 (cfi-sleb *cfi-next*)))
       (if (= ver 1)
           (setq *cfi-ra* (mem-read 8 *cfi-next*) a (wrap 32 (+ *cfi-next* 1)))
           (setq *cfi-ra* (wrap 32 (cfi-uleb *cfi-next*)) a *cfi-next*))
       (cond
         ((= (mem-read 8 aug) 122)        ; 'z': the augmentation data's length, then a field per letter
          (let* ((dlen (wrap 32 (cfi-uleb a))) (d *cfi-next*) (dend (wrap 32 (+ d dlen))) (p (wrap 32 (1+ aug))))
            (declare (type u32 dlen d dend p))
            (setq zaug 1)
            (loop while (/= (mem-read 8 p) 0) do
              (case (mem-read 8 p)
                (76 (setq *cfi-lsda-enc* (mem-read 8 d) d (wrap 32 (1+ d))))                      ; L
                (80 (setq *cfi-pers-enc* (mem-read 8 d))                                           ; P
                 (setq *cfi-pers* (cfi-ptr (wrap 32 (1+ d)) *cfi-pers-enc* 0) d *cfi-next*))
                (82 (setq *cfi-fde-enc* (mem-read 8 d) d (wrap 32 (1+ d))))                       ; R
                (83 (setq *cfi-signal* 1))                                                         ; S
                (otherwise nil))                                                                   ; B, G: no data
              (setq p (wrap 32 (1+ p))))
            (setq *cfi-cie-insn* dend)))
         ((= (mem-read 8 aug) 0) (setq *cfi-cie-insn* a))
         (t (setq zaug 2)))
       (setq *cfi-zaug* (if (= zaug 1) 1 0))
       (if (= zaug 2) fmt-e-unsupported fmt-ok)))))

(defun cfi-fde (fde)
  "the FDE at FDE and its CIE ([LSB-EH] 10.6.1.2) -> FMT-OK; *CFI-LO* *CFI-HI* *CFI-LSDA* and the
   instructions *CFI-INSN* to *CFI-END*. FMT-E-FORMAT for a CIE where an FDE was expected"
  (declare (type u32 fde))
  (let* ((len (le32 fde)) (body (wrap 32 (+ fde 4))))
    (declare (type u32 len body))
    (when (= len #xFFFFFFFF) (setq len (le32 (+ fde 4)) body (wrap 32 (+ fde 12))))
    (setq *cfi-odd* 0 *cfi-lsda* 0)
    (if (or (= len 0) (= (le32 body) 0))
        fmt-e-format
        (let ((r (cfi-cie-read (wrap 32 (- body (le32 body))))))
          (declare (type s32 r))
          (if (/= r fmt-ok)
              r
              (progn
                (setq *cfi-end* (wrap 32 (+ body len)))
                (setq *cfi-lo* (cfi-ptr (wrap 32 (+ body 4)) *cfi-fde-enc* 0))
                (setq *cfi-hi* (wrap 32 (+ *cfi-lo* (cfi-ptr *cfi-next* (logand *cfi-fde-enc* #x0F) 0))))
                (setq *cfi-insn* *cfi-next*)
                (when (= *cfi-zaug* 1)
                  (let* ((dlen (wrap 32 (cfi-uleb *cfi-insn*))) (d *cfi-next*))
                    (declare (type u32 dlen d))
                    (when (and (/= *cfi-lsda-enc* +dw-eh-pe-omit+) (> dlen 0))
                      (setq *cfi-lsda* (cfi-ptr d *cfi-lsda-enc* 0)))
                    (setq *cfi-insn* (wrap 32 (+ d dlen)))))
                (if (= *cfi-odd* 0) fmt-ok fmt-e-unsupported)))))))

;;; ---- the rows -------------------------------------------------------------------------

(declaim (type u32 *cfi-loc* *cfi-cfa-reg* *cfi-depth*) (type (signed-byte 32) *cfi-cfa-off*) (type u8 *cfi-cfa-expr*)
         (type (simple-array u32 (#.+cfi-stack+)) *cfi-st-reg*)
         (type (simple-array (signed-byte 32) (#.+cfi-stack+)) *cfi-st-off*)
         (type (simple-array u8 (#.+cfi-stack+)) *cfi-st-expr*)
         (type (simple-array u8 (#.(* +cfi-stack+ +cfi-regs+))) *cfi-st-rule*)
         (type (simple-array (signed-byte 32) (#.(* +cfi-stack+ +cfi-regs+))) *cfi-st-rule-off*)
         (type (simple-array u8 (#.+cfi-regs+)) *cfi-init-rule*)
         (type (simple-array (signed-byte 32) (#.+cfi-regs+)) *cfi-init-off*))
(defparameter *cfi-loc* 0)
(defparameter *cfi-cfa-reg* 0)
(defparameter *cfi-cfa-off* 0)
(defparameter *cfi-cfa-expr* 0)
(defparameter *cfi-depth* 0)
(defparameter *cfi-st-reg* (make-array +cfi-stack+ :element-type 'u32 :initial-element 0))
(defparameter *cfi-st-off* (make-array +cfi-stack+ :element-type '(signed-byte 32) :initial-element 0))
(defparameter *cfi-st-expr* (make-array +cfi-stack+ :element-type 'u8 :initial-element 0))
(defparameter *cfi-st-rule* (make-array (* +cfi-stack+ +cfi-regs+) :element-type 'u8 :initial-element 0))
(defparameter *cfi-st-rule-off* (make-array (* +cfi-stack+ +cfi-regs+) :element-type '(signed-byte 32) :initial-element 0))
;; the rules after the CIE's instructions: DW_CFA_restore's
(defparameter *cfi-init-rule* (make-array +cfi-regs+ :element-type 'u8 :initial-element 0))
(defparameter *cfi-init-off* (make-array +cfi-regs+ :element-type '(signed-byte 32) :initial-element 0))

(defun cfi-row-put ()
  "the row from *CFI-LOC*: the CFA rule now (a row at the same address replaced) -> NIL, or T when full"
  (let ((n *cfi-nrows*))
    (declare (type u32 n))
    (when (and (> n 0) (= (aref *cfi-row-pc* (1- n)) *cfi-loc*)) (setq n (1- n)))
    (if (>= n +cfi-rows+)
        t
        (progn
          (setf (aref *cfi-row-pc* n) *cfi-loc* (aref *cfi-row-reg* n) (wrap 8 *cfi-cfa-reg*)
                (aref *cfi-row-off* n) *cfi-cfa-off* (aref *cfi-row-expr* n) *cfi-cfa-expr*)
          (when (and (= *cfi-cfa-expr* 0) (= *cfi-cfa-reg* *cfi-sp*) (> *cfi-cfa-off* *cfi-max-off*))
            (setq *cfi-max-off* *cfi-cfa-off*))
          (setq *cfi-nrows* (1+ n))
          nil))))

(defun cfi-save (reg off)
  "register REG saved at CFA + OFF"
  (declare (type u64 reg) (type (signed-byte 64) off))
  (if (< reg +cfi-regs+)
      (progn
        (setf (aref *cfi-rule* reg) 1 (aref *cfi-rule-off* reg) (sext 32 off))
        (unless (logbitp reg *cfi-saved*)
          (setq *cfi-saved* (logior *cfi-saved* (ash 1 reg)))
          (setf (aref *cfi-save-off* reg) (sext 32 off))))
      (setq *cfi-odd* 1))
  nil)

(defun cfi-forget (reg)
  "register REG's rule: none (undefined, the same value)"
  (declare (type u64 reg))
  (when (< reg +cfi-regs+) (setf (aref *cfi-rule* reg) 0))
  nil)

(defun cfi-insns (start end)
  "run the call frame instructions from START to END ([DWARF5] 6.4.2) -> NIL, or T when the rows are full"
  (declare (type u32 start end))
  (let ((a start) (full nil))
    (declare (type u32 a))
    (loop while (and (< a end) (not full)) do
      (let* ((op (mem-read 8 a)) (hi (ash op -6)) (lo (logand op #x3F)))
        (declare (type u8 op hi lo))
        (setq a (wrap 32 (1+ a)))
        (cond
          ((= hi 1) (setq full (cfi-row-put)) (setq *cfi-loc* (wrap 32 (+ *cfi-loc* (* lo *cfi-caf*)))))
          ((= hi 2) (cfi-save lo (* (cfi-uoff a) *cfi-daf*)) (setq a *cfi-next*))
          ((= hi 3) (when (< lo +cfi-regs+)
                      (setf (aref *cfi-rule* lo) (aref *cfi-init-rule* lo) (aref *cfi-rule-off* lo) (aref *cfi-init-off* lo))))
          (t
           (case lo
             (0 nil)                                                       ; nop
             (1 (setq full (cfi-row-put)) (setq *cfi-loc* (cfi-ptr a *cfi-fde-enc* 0) a *cfi-next*))  ; set_loc
             (2 (setq full (cfi-row-put))
              (setq *cfi-loc* (wrap 32 (+ *cfi-loc* (* (mem-read 8 a) *cfi-caf*))) a (wrap 32 (1+ a))))
             (3 (setq full (cfi-row-put))
              (setq *cfi-loc* (wrap 32 (+ *cfi-loc* (* (le16 a) *cfi-caf*))) a (wrap 32 (+ a 2))))
             (4 (setq full (cfi-row-put))
              (setq *cfi-loc* (wrap 32 (+ *cfi-loc* (* (le32 a) *cfi-caf*))) a (wrap 32 (+ a 4))))
             (5 (let ((r (cfi-uleb a))) (cfi-save r (* (cfi-uoff *cfi-next*) *cfi-daf*)) (setq a *cfi-next*)))
             ((6 7 8) (let ((r (cfi-uleb a)))                              ; restore_extended, undefined, same_value
                        (setq a *cfi-next*)
                        (if (and (= lo 6) (< r +cfi-regs+))
                            (setf (aref *cfi-rule* r) (aref *cfi-init-rule* r) (aref *cfi-rule-off* r) (aref *cfi-init-off* r))
                            (cfi-forget r))))
             (9 (let ((r (cfi-uleb a))) (cfi-uleb *cfi-next*) (setq a *cfi-next*) (cfi-forget r) (setq *cfi-odd* 1)))
             (#xA (if (>= *cfi-depth* +cfi-stack+)                         ; remember_state
                      (setq *cfi-odd* 1)
                      (let ((d *cfi-depth*))
                        (setf (aref *cfi-st-reg* d) *cfi-cfa-reg* (aref *cfi-st-off* d) *cfi-cfa-off*
                              (aref *cfi-st-expr* d) *cfi-cfa-expr*)
                        (dotimes (i +cfi-regs+)
                          (setf (aref *cfi-st-rule* (+ (* d +cfi-regs+) i)) (aref *cfi-rule* i)
                                (aref *cfi-st-rule-off* (+ (* d +cfi-regs+) i)) (aref *cfi-rule-off* i)))
                        (setq *cfi-depth* (1+ d)))))
             (#xB (if (= *cfi-depth* 0)                                    ; restore_state
                      (setq *cfi-odd* 1)
                      (let ((d (- *cfi-depth* 1)))
                        (setq *cfi-cfa-reg* (aref *cfi-st-reg* d) *cfi-cfa-off* (aref *cfi-st-off* d)
                              *cfi-cfa-expr* (aref *cfi-st-expr* d) *cfi-depth* d)
                        (dotimes (i +cfi-regs+)
                          (setf (aref *cfi-rule* i) (aref *cfi-st-rule* (+ (* d +cfi-regs+) i))
                                (aref *cfi-rule-off* i) (aref *cfi-st-rule-off* (+ (* d +cfi-regs+) i)))))))
             (#xC (setq *cfi-cfa-reg* (wrap 32 (cfi-uleb a)))               ; def_cfa
              (setq *cfi-cfa-off* (cfi-uoff *cfi-next*) a *cfi-next* *cfi-cfa-expr* 0))
             (#xD (setq *cfi-cfa-reg* (wrap 32 (cfi-uleb a)) a *cfi-next* *cfi-cfa-expr* 0))
             (#xE (setq *cfi-cfa-off* (cfi-uoff a) a *cfi-next*))
             (#xF (setq a (wrap 32 (+ (wrap 32 (cfi-uleb a)) *cfi-next*)) *cfi-cfa-expr* 1))  ; def_cfa_expression
             ((#x10 #x16) (let ((r (cfi-uleb a)))                           ; expression, val_expression
                            (setq a (wrap 32 (+ (wrap 32 (cfi-uleb *cfi-next*)) *cfi-next*)))
                            (cfi-forget r) (setq *cfi-odd* 1)))
             (#x11 (let ((r (cfi-uleb a))) (cfi-save r (* (cfi-sleb *cfi-next*) *cfi-daf*)) (setq a *cfi-next*)))
             (#x12 (setq *cfi-cfa-reg* (wrap 32 (cfi-uleb a)))
              (setq *cfi-cfa-off* (sext 32 (* (cfi-sleb *cfi-next*) *cfi-daf*)) a *cfi-next* *cfi-cfa-expr* 0))
             (#x13 (setq *cfi-cfa-off* (sext 32 (* (cfi-sleb a) *cfi-daf*)) a *cfi-next*))
             ((#x14 #x15) (let ((r (cfi-uleb a)))                           ; val_offset(_sf)
                            (if (= lo #x14) (cfi-uleb *cfi-next*) (cfi-sleb *cfi-next*))
                            (setq a *cfi-next*) (cfi-forget r) (setq *cfi-odd* 1)))
             (#x2E (cfi-uleb a) (setq a *cfi-next*))                       ; GNU_args_size
             (#x2F (let ((r (cfi-uleb a))) (cfi-save r (- 0 (* (cfi-uoff *cfi-next*) *cfi-daf*))) (setq a *cfi-next*)))
             (otherwise (setq *cfi-odd* 1 a end)))))))
    full))

(defun cfi-rows ()
  "the rows of the FDE CFI-FDE read: the CIE's initial instructions, then the FDE's -> FMT-OK, or
   FMT-E-SPACE when they are more than +CFI-ROWS+"
  (setq *cfi-loc* *cfi-lo* *cfi-cfa-reg* *cfi-sp* *cfi-cfa-off* 0 *cfi-cfa-expr* 0 *cfi-depth* 0
        *cfi-nrows* 0 *cfi-saved* 0 *cfi-max-off* 0)
  (dotimes (i +cfi-regs+) (setf (aref *cfi-rule* i) 0 (aref *cfi-rule-off* i) 0))
  (cfi-insns *cfi-cie-insn* *cfi-cie-end*)
  ;; the CIE's own saves (the return address) are the initial rules, not the function's
  (dotimes (i +cfi-regs+) (setf (aref *cfi-init-rule* i) (aref *cfi-rule* i) (aref *cfi-init-off* i) (aref *cfi-rule-off* i)))
  (setq *cfi-saved* 0)
  (let ((full (cfi-insns *cfi-insn* *cfi-end*)))
    (when (not full) (setq full (cfi-row-put)))
    (if full fmt-e-space fmt-ok)))

(defun cfi-row-at (pc)
  "the index of the row in effect at PC (the last whose address is at most PC; 0 before the first)"
  (declare (type u32 pc))
  (let ((lo 0) (hi *cfi-nrows*))
    (declare (type u32 lo hi))
    (loop while (> (- hi lo) 1) do
      (let ((mid (ash (+ lo hi) -1)))
        (declare (type u32 mid))
        (if (<= (aref *cfi-row-pc* mid) pc) (setq lo mid) (setq hi mid))))
    lo))

;;; ---- LSDA -------------------------------------------------------------------------------

(declaim (type u32 *lsda-lp* *lsda-cs* *lsda-cs-end* *lsda-start* *lsda-end* *lsda-pad* *lsda-action*)
         (type u8 *lsda-cs-enc*))
(defparameter *lsda-lp* 0 "the base of the landing pads (@LPStart): the function's start unless given")
(defparameter *lsda-cs* 0 "the call-site table")
(defparameter *lsda-cs-end* 0)
(defparameter *lsda-cs-enc* 0)
(defparameter *lsda-start* 0)
(defparameter *lsda-end* 0)
(defparameter *lsda-pad* 0)
(defparameter *lsda-action* 0)

(defun cfi-lsda-open (lsda)
  "the LSDA at LSDA of the function at *CFI-LO* ([LIBCXXRT] parse_lsda): @LPStart's encoding and value,
   the type table's encoding and offset, the call-site encoding and the table's length -> FMT-OK"
  (declare (type u32 lsda))
  (setq *cfi-odd* 0)
  (let ((lpenc (mem-read 8 lsda)) (a (wrap 32 (1+ lsda))))
    (declare (type u8 lpenc) (type u32 a))
    (setq *lsda-lp* *cfi-lo*)
    (when (/= lpenc +dw-eh-pe-omit+) (setq *lsda-lp* (cfi-ptr a lpenc 0) a *cfi-next*))
    (let ((tenc (mem-read 8 a)))
      (declare (type u8 tenc))
      (setq a (wrap 32 (1+ a)))
      (when (/= tenc +dw-eh-pe-omit+) (cfi-uleb a) (setq a *cfi-next*)))
    (setq *lsda-cs-enc* (mem-read 8 a))
    (let ((len (wrap 32 (cfi-uleb (wrap 32 (1+ a))))))
      (declare (type u32 len))
      (setq *lsda-cs* *cfi-next* *lsda-cs-end* (wrap 32 (+ *cfi-next* len))))
    (if (= *cfi-odd* 0) fmt-ok fmt-e-unsupported)))

(defun cfi-call-site (ea)
  "the call-site record at EA ([LIBCXXRT] dwarf_eh_find_callsite: start, length and landing pad in the
   call-site encoding, relative to the function and to @LPStart, then the action's ULEB128) -> the next
   record's address; *LSDA-START* *LSDA-END* the range, *LSDA-PAD* the landing pad (0: none)"
  (declare (type u32 ea))
  (let* ((s (cfi-ptr ea *lsda-cs-enc* 0)) (n (cfi-ptr *cfi-next* *lsda-cs-enc* 0))
         (p (cfi-ptr *cfi-next* *lsda-cs-enc* 0)))
    (declare (type u32 s n p))
    (setq *lsda-start* (wrap 32 (+ *cfi-lo* s)) *lsda-end* (wrap 32 (+ *cfi-lo* s n))
          *lsda-pad* (if (= p 0) 0 (wrap 32 (+ *lsda-lp* p))))
    (setq *lsda-action* (wrap 32 (cfi-uleb *cfi-next*)))
    *cfi-next*))
