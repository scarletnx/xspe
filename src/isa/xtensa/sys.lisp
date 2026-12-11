;;;; sys.lisp - Xtensa system instructions: the special registers (RSR, WSR, XSR), synchronization, the exception and interrupt returns, and the refusals of the options not described.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [XTISA] 5.3 (the special registers, their numbers and options), 4.4
;;;; (the Exception, Interrupt and High-Priority Interrupt Options), 6 (the
;;;; instruction pages). The numbers agree with [QEMUXT] cpu.h.
;;;;
;;;; A special register is three instructions, RSR.x, WSR.x and XSR.x at
;;;; their 8-bit number sr (RSR format: op2 0, 1, 6 and op1 3, 3, 1). A
;;;; register of an option the configuration does not have is no
;;;; instruction (an illegal instruction exception, exec.lisp); one of an
;;;; option that is configured but not described yet (the model's
;;;; :undescribed) is refused, so a program that needs it stops with its
;;;; name and never gets a wrong value. The registers 64 and above are
;;;; privileged [XTISA] 5.3.
;;;;
;;;; What a write keeps [XTISA] 5.3 and [QEMUXT] translate.c: SAR 6 bits,
;;;; BR 16, ACCHI 8 (read back sign-extended), WINDOWBASE moves the window,
;;;; WINDOWSTART NAREG/4 bits, PS the fields INTLEVEL EXCM UM OWB CALLINC
;;;; WOE and, with the rings, RING (translate_wsr_ps). INTSET sets only the
;;;; software interrupts' bits; INTCLEAR clears the software and the edge-
;;;; triggered interrupts' bits [XTISA] 4.4.4.2. RSR.INTERRUPT reads the
;;;; pending bits; it has no XSR.

(in-package :isa.xtensa)

;;; ---- special registers -----------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun xt-level-p (l)
    "does the configuration have the interrupt level L (2 to 7) and its EPC, EPS and EXCSAVE?"
    (and (xt-model-has :high-priority-interrupt)
         (or (<= l (xt-prop :nlevels)) (= l (xt-prop :nmi-level)))))

  (defun xt-sr-name (prefix name)
    (intern (format nil "~A.~A" prefix (string-upcase name)) :isa.xtensa))

  (defun xt-indexed (prefix i)
    "the symbol PREFIX followed by I: EPC2"
    (intern (format nil "~A~D" prefix i) :isa.xtensa)))

;; the bits of the levels 2 to 7 the configuration has
(defmacro levels-mask () (loop for l from 2 to 7 when (xt-level-p l) sum (ash 1 l)))
;; the INTERRUPT bits WSR.INTSET writes, and those WSR.INTCLEAR clears
(defmacro software-mask () (xt-type-mask :software))
(defmacro clearable-mask () (xt-type-mask :software :edge))

;; RSR.NAME, WSR.NAME and XSR.NAME of special register NUM. READ is its
;; value, WRITE a form of v that writes it. FEATURE: the option it needs;
;; UNDESCRIBED: the option whose being configured but not described makes
;; it a refusal; RSR WSR XSR nil: no such instruction
(defmacro defsr (name num &key feature undescribed (read `(reg ,name)) (write `(set-reg ,name v))
                              (rsr t) (wsr t) (xsr t))
  (let* ((there (cond ((and undescribed (xt-undescribed-p undescribed)) :refused)
                      ((and undescribed (null feature)) nil)
                      ((or (null feature) (xt-model-has feature)) t)))
         (priv (if (>= num 64) '((:privileged)) nil))
         (lname (string-downcase (symbol-name name))))
    (flet ((insn (prefix op2 op1 body)
             (let ((n (xt-sr-name prefix name)))
               `(defxt ,n (:rsr ,op2 ,op1 ,num tt 0) (:asm ,(format nil "~(~A~).~A" prefix lname) tt)
                  (:doc ,(format nil "~A.~:@(~A~) at (special register ~D)" prefix name num)) ,@priv (:ar tt)
                  ,(if (eq there :refused) `(refuse +refused-sr+) body)))))
      (when there
        `(progn
           ,@(when rsr (list (insn "RSR" 0 3 `(set-reg ar tt ,read))))
           ,@(when wsr (list (insn "WSR" 1 3 `(let ((v (reg ar tt))) ,write))))
           ,@(when xsr (list (insn "XSR" 6 1 `(let ((v (reg ar tt))) (set-reg ar tt ,read) ,write)))))))))

(defsr lbeg 0 :feature :loop)
(defsr lend 1 :feature :loop)
(defsr lcount 2 :feature :loop)
(defsr sar 3 :write (set-reg sar (wrap 6 v)))
(defsr br 4 :feature :boolean :write (set-reg br (wrap 16 v)))
(defsr litbase 5 :feature :extended-l32r :write (set-reg litbase (logand v #xFFFFF001)))
(defsr scompare1 12 :feature :s32c1i)
(defsr acclo 16 :feature :mac16)
(defsr acchi 17 :feature :mac16 :write (set-reg acchi (wrap 32 (sext 8 v))))
(defsr m0 32 :feature :mac16 :read (reg m 0) :write (set-reg m 0 v))
(defsr m1 33 :feature :mac16 :read (reg m 1) :write (set-reg m 1 v))
(defsr m2 34 :feature :mac16 :read (reg m 2) :write (set-reg m 2 v))
(defsr m3 35 :feature :mac16 :read (reg m 3) :write (set-reg m 3 v))
;; XSR.WINDOWBASE: at gets the old WindowBase in the old window, then the
;; window moves (the view's write-back keeps at's new value)
(defsr windowbase 72 :feature :windowed :write (xtensa-rotate cpu (wb-wrap v)))
(defsr windowstart 73 :feature :windowed :write (set-reg windowstart (wrap (nquad) v)))
(defsr ptevaddr 83 :feature :mmu :write (set-reg ptevaddr (logand v #xFFC00000)))
(defsr rasid 90 :feature :mmu :write (set-reg rasid (logior (logand v #xFFFFFF00) 1)))
(defsr itlbcfg 91 :feature :mmu)
(defsr dtlbcfg 92 :feature :mmu)
(defsr ibreakenable 96 :feature :debug :write (set-reg ibreakenable (wrap 2 v)))
(defsr memctl 97 :feature :dcache)
(defsr ddr 104 :feature :debug)
(defsr ibreaka0 128 :feature :debug :read (reg ibreaka 0) :write (set-reg ibreaka 0 v))
(defsr ibreaka1 129 :feature :debug :read (reg ibreaka 1) :write (set-reg ibreaka 1 v))
(defsr dbreaka0 144 :feature :debug :read (reg dbreaka 0) :write (set-reg dbreaka 0 v))
(defsr dbreaka1 145 :feature :debug :read (reg dbreaka 1) :write (set-reg dbreaka 1 v))
(defsr dbreakc0 160 :feature :debug :read (reg dbreakc 0) :write (set-reg dbreakc 0 v))
(defsr dbreakc1 161 :feature :debug :read (reg dbreakc 1) :write (set-reg dbreakc 1 v))
(defsr configid0 176 :feature :prid)
(defsr epc1 177 :feature :exception :read (reg epc 1) :write (set-reg epc 1 v))
(defsr depc 192 :feature :depc)
(defsr configid1 208 :feature :prid)
(defsr excsave1 209 :feature :exception :read (reg excsave 1) :write (set-reg excsave 1 v))
(defsr cpenable 224 :feature :coprocessor :write (set-reg cpenable (wrap 8 v)))
(defsr interrupt 226 :feature :interrupt :xsr nil :wsr nil)
(defsr intset 226 :feature :interrupt :rsr nil :xsr nil
  :write (set-reg interrupt (logior (reg interrupt) (logand v (software-mask)))))
(defsr intclear 227 :feature :interrupt :rsr nil :xsr nil
  :write (set-reg interrupt (logandc2 (reg interrupt) (logand v (clearable-mask)))))
(defsr intenable 228 :feature :interrupt)
(defsr ps 230 :feature :exception :write (set-reg ps (logand v (ps-mask))))
(defsr vecbase 231 :feature :relocatable-vector)
(defsr exccause 232 :feature :exception)
(defsr debugcause 233 :feature :debug :wsr nil :xsr nil)
(defsr ccount 234 :feature :timer)
(defsr prid 235 :feature :prid :wsr nil :xsr nil)
(defsr icount 236 :feature :debug)
(defsr icountlevel 237 :feature :debug)
(defsr excvaddr 238 :feature :exception)

;; the levels' EPC, EPS and EXCSAVE, the timers' CCOMPARE, MISC0-MISC3
(defmacro defsr-levels ()
  `(progn
     ,@(loop for l from 2 to 7 when (xt-level-p l)
             append `((defsr ,(xt-indexed "EPC" l) ,(+ 176 l) :read (reg epc ,l) :write (set-reg epc ,l v))
                      (defsr ,(xt-indexed "EPS" l) ,(+ 192 l) :read (reg eps ,l) :write (set-reg eps ,l v))
                      (defsr ,(xt-indexed "EXCSAVE" l) ,(+ 208 l) :read (reg excsave ,l)
                        :write (set-reg excsave ,l v))))
     ,@(when (xt-model-has :timer)
         (loop for i below (xt-prop :ntimers)
               collect `(defsr ,(xt-indexed "CCOMPARE" i) ,(+ 240 i) :feature :timer
                          :read (reg ccompare ,i) :write (set-reg ccompare ,i v))))
     ,@(when (xt-model-has :misc-sr)
         (loop for i below (xt-prop :nmisc)
               collect `(defsr ,(xt-indexed "MISC" i) ,(+ 244 i) :read (reg misc ,i) :write (set-reg misc ,i v))))))
(defsr-levels)

;;; ---- synchronization and no-operations [XTISA] 6 ----------------------------------
;;;
;;; One processor and no cache are described: each barrier waits for
;;; nothing (exec.lisp completes an instruction before the next).

(defmacro defnop (name t-field doc &rest opts)
  `(defxt ,name (:rrr 0 0 2 0 ,t-field 0) (:asm ,(string-downcase (symbol-name name))) (:doc ,doc) ,@opts nil))
(defnop isync 0 "ISYNC: instruction fetch synchronize")
(defnop rsync 1 "RSYNC: register read synchronize")
(defnop esync 2 "ESYNC: execute synchronize")
(defnop dsync 3 "DSYNC: load and store synchronize")
(defnop excw 8 "EXCW: exception wait" (:feature :exception))
(defnop memw 12 "MEMW: memory wait")
(defnop extw 13 "EXTW: external wait")
(defnop nop 15 "NOP")
(defxt nop.n (:rrrn 15 0 3 13) (:asm "nop.n") (:doc "NOP.N") (:feature :density) nil)

;;; ---- exceptions and their returns [XTISA] 4.4.1, 6 --------------------------------

(defxt ill (:callx 0 0 0 0 0 0 0) (:asm "ill") (:doc "ILL: an illegal instruction exception")
  (raise :illegal))
(defxt ill.n (:rrrn 15 0 6 13) (:asm "ill.n") (:doc "ILL.N") (:feature :density)
  (raise :illegal))
(defxt syscall (:rrr 0 0 5 0 0 0) (:asm "syscall") (:doc "SYSCALL: a system call exception")
  (:feature :exception)
  (raise :syscall))

;; RFE: PS.EXCM <- 0, to EPC1 [XTISA] 6, RFE
(defxt rfe (:rrr 0 0 3 0 0 0) (:asm "rfe") (:doc "RFE: return from exception") (:feature :exception) (:privileged)
  (set-reg-field ps excm 0)
  (jump (reg epc 1)))
;; RFDE: to DEPC [XTISA] 6, RFDE
(defxt rfde (:rrr 0 0 3 2 0 0) (:asm "rfde") (:doc "RFDE: return from a double exception") (:feature :depc)
  (:privileged)
  (jump (reg depc)))
;; RFWO, RFWU: the window handlers' returns [XTISA] 6, RFWO: PS.EXCM <- 0,
;; WindowStart[WindowBase] <- 0 (RFWO) or 1 (RFWU), WindowBase <- PS.OWB,
;; to EPC1
(defmacro defrfw (name s bit)
  `(defxt ,name (:rrr 0 0 3 ,s 0 0) (:asm ,(string-downcase (symbol-name name)))
     (:doc ,(format nil "~:@(~A~): return from a window ~:[overflow~;underflow~]" name (= bit 1)))
     (:feature :windowed) (:privileged)
     (let ((to (reg epc 1)))
       (set-reg windowstart (dpb ,bit (byte 1 (reg windowbase)) (reg windowstart)))
       (set-reg-field ps excm 0)
       (xtensa-rotate cpu (ps-field owb))
       (jump to))))
(defrfw rfwo 4 0)
(defrfw rfwu 5 1)

;; RFI level: PS <- EPS[level], to EPC[level], for a level 2 to 7 that the
;; configuration has [XTISA] 6, RFI; another level is an illegal instruction
(defxt rfi (:rrr 0 0 3 level 1 0) (:asm "rfi" level) (:doc "RFI level: return from a high-priority interrupt")
  (:feature :high-priority-interrupt) (:privileged)
  (if (= 0 (logand (ash 1 level) (levels-mask)))
      (raise :illegal)
      (let ((to (reg epc level)))
        (set-reg ps (logand (reg eps level) (ps-mask)))
        (jump to))))

;; RSIL at, level: at <- PS, PS.INTLEVEL <- level [XTISA] 6, RSIL
(defxt rsil (:rrr 0 0 6 level tt 0) (:asm "rsil" tt level) (:doc "RSIL at, level") (:feature :interrupt)
  (:privileged) (:ar tt)
  (let ((old (reg ps)))
    (set-reg-field ps intlevel level)
    (set-reg ar tt old)))
;; WAITI level: PS.INTLEVEL <- level, then the processor waits for an
;; interrupt (exec.lisp: stop 1)
(defxt waiti (:rrr 0 0 7 level 0 0) (:asm "waiti" level) (:doc "WAITI level") (:feature :interrupt) (:privileged)
  (set-reg-field ps intlevel level)
  (setf (xtensa-stop cpu) 1)
  nil)

;;; ---- debug, external registers, thread pointer, MMU/TLB, cache, and FPU [XTISA] ------

;; Debug Option: BREAK s, t and BREAK.N s [XTISA] 4.7.6
(defxt break (:rrr 0 0 4 ss tt 0) (:asm "break" ss tt) (:doc "BREAK s, t: debug breakpoint")
  (:feature :debug)
  (set-reg debugcause #x04)
  (raise :debug))
(defxt break.n (:rrrn 15 ss 2 13) (:asm "break.n" ss) (:doc "BREAK.N s: narrow debug breakpoint")
  (:feature :debug) (:feature :density)
  (set-reg debugcause #x08)
  (raise :debug))

;; External Registers: RER at, as and WER at, as [XTISA] 6
(defxt rer (:rrr 4 0 6 ss tt 0) (:asm "rer" tt ss) (:doc "RER at, as: read external register")
  (:feature :extern-regs) (:privileged) (:ar ss tt)
  (set-reg ar tt (reg er (wrap 8 (ash (reg ar ss) -2)))))
(defxt wer (:rrr 4 0 7 ss tt 0) (:asm "wer" tt ss) (:doc "WER at, as: write external register")
  (:feature :extern-regs) (:privileged) (:ar ss tt)
  (set-reg er (wrap 8 (ash (reg ar ss) -2)) (reg ar tt)))

;; Thread Pointer Option: user register 231 [XTISA] 4.7.7
(defxt rur.threadptr (:rrr 14 3 rr 14 7 0) (:asm "rur.threadptr" rr) (:doc "RUR.THREADPTR ar")
  (:feature :threadptr) (:ar rr)
  (set-reg ar rr (reg threadptr)))
(defxt wur.threadptr (:rrr 15 3 14 7 tt 0) (:asm "wur.threadptr" tt) (:doc "WUR.THREADPTR at")
  (:feature :threadptr) (:ar tt)
  (set-reg threadptr (reg ar tt)))

;; FPU user registers: FCR (UR 232 = 0xE8) and FSR (UR 233 = 0xE9) [XTISA] 4.3.11
(defmacro fp-enable-check ()
  (when (xt-model-has :coprocessor)
    `(when (= (logand (reg cpenable) 1) 0) (raise :cp0-disabled))))

(defxt rur.fcr (:rrr 14 3 rr 14 8 0) (:asm "rur.fcr" rr) (:doc "RUR.FCR ar")
  (:feature :fp) (:ar rr)
  (fp-enable-check)
  (set-reg ar rr (reg fcr)))
(defxt wur.fcr (:rrr 15 3 14 8 tt 0) (:asm "wur.fcr" tt) (:doc "WUR.FCR at")
  (:feature :fp) (:ar tt)
  (fp-enable-check)
  (set-reg fcr (logand (reg ar tt) #x7F)))
(defxt rur.fsr (:rrr 14 3 rr 14 9 0) (:asm "rur.fsr" rr) (:doc "RUR.FSR ar")
  (:feature :fp) (:ar rr)
  (fp-enable-check)
  (set-reg ar rr (reg fsr)))
(defxt wur.fsr (:rrr 15 3 14 9 tt 0) (:asm "wur.fsr" tt) (:doc "WUR.FSR at")
  (:feature :fp) (:ar tt)
  (fp-enable-check)
  (set-reg fsr (logand (reg ar tt) #xF80)))

;; MMU Option: TLB instructions (op2=5, op1=0, op0=0) [XTISA] 4.6.5, [QEMUXT] core-de233_fpu
;; r: 3 RITLB0, 4 IITLB, 5 PITLB, 6 WITLB, 7 RITLB1, 11 RDTLB0, 12 IDTLB, 13 PDTLB, 14 WDTLB, 15 RDTLB1
(defxt tlb (:rrr 5 0 rr ss tt 0) (:doc "TLB instructions: R/W/P/I ITLB and DTLB")
  (:feature :mmu) (:privileged) (:ar ss tt)
  (let* ((as (reg ar ss))
         (idx (logior (ash (bit-field as 12 2) 4) (bit-field as 0 4))))
    (case rr
      (3 (set-reg ar tt (reg itlb-v idx)))
      (4 (if (/= tt 0) (raise :illegal) (set-reg itlb-v idx 0)))
      (5 (let ((vpn (logand as #xFFFFF000)) (hit 0))
           (dotimes (k 64)
             (let ((e (reg itlb-v k)))
               (when (and (/= (logand e #xFF) 0) (= (logand e #xFFFFF000) vpn))
                 (setq hit (logior #x10 (bit-field k 0 4))))))
           (set-reg ar tt hit)))
      (6 (set-reg itlb-v idx (logior (logand as #xFFFFF000) (logand (reg rasid) #xFF)))
         (set-reg itlb-p idx (reg ar tt)))
      (7 (set-reg ar tt (reg itlb-p idx)))
      (11 (set-reg ar tt (reg dtlb-v idx)))
      (12 (if (/= tt 0) (raise :illegal) (set-reg dtlb-v idx 0)))
      (13 (let ((vpn (logand as #xFFFFF000)) (hit 0))
            (dotimes (k 64)
              (let ((e (reg dtlb-v k)))
                (when (and (/= (logand e #xFF) 0) (= (logand e #xFFFFF000) vpn))
                  (setq hit (logior #x10 (bit-field k 0 4))))))
            (set-reg ar tt hit)))
      (14 (set-reg dtlb-v idx (logior (logand as #xFFFFF000) (logand (reg rasid) #xFF)))
          (set-reg dtlb-p idx (reg ar tt)))
      (15 (set-reg ar tt (reg dtlb-p idx)))
      (t (raise :illegal)))))

;; Cache options: CACHE (op0=2, r=7) and IMP (op1=1, op2=15) [XTISA] 4.6.4
(defxt cache (:rri8 imm8 7 ss tt 2) (:doc "CACHE: data/instruction cache prefetch, writeback, invalidate")
  (:feature :dcache) (:ar ss)
  (when (or (= tt 7) (= tt 10) (= tt 11) (= tt 12) (= tt 15))
    (privileged nil))
  nil)

(defxt imp (:rrr 15 1 rr ss tt 0) (:doc "IMP: cache tag/way read and write")
  (:feature :dcache) (:privileged) (:ar ss tt)
  (when (or (= rr 0) (= rr 2) (= rr 8))
    (set-reg ar tt 0))
  nil)

;; Single-Precision Floating-Point Coprocessor [XTISA] 4.3.11, [QEMUXT] core-de233_fpu
(defmacro xt-fbin (op a b)
  `(case (wrap 2 (reg fcr))
     (0 (,op :f32 :rne ,a ,b))
     (1 (,op :f32 :rtz ,a ,b))
     (2 (,op :f32 :rup ,a ,b))
     (t (,op :f32 :rdn ,a ,b))))

(defmacro xt-ffma (a b c)
  `(case (wrap 2 (reg fcr))
     (0 (ffma :f32 :rne ,a ,b ,c))
     (1 (ffma :f32 :rtz ,a ,b ,c))
     (2 (ffma :f32 :rup ,a ,b ,c))
     (t (ffma :f32 :rdn ,a ,b ,c))))

(defmacro xt-fcvt-from (x)
  `(case (wrap 2 (reg fcr))
     (0 (int-to-f :f32 :rne ,x))
     (1 (int-to-f :f32 :rtz ,x))
     (2 (int-to-f :f32 :rup ,x))
     (t (int-to-f :f32 :rdn ,x))))

(defxt lsci (:rri8 imm8 rr ss tt 3) (:doc "LSCI: LSI, SSI, LSIP, SSIP floating-point loads and stores")
  (:feature :fp) (:ar ss)
  (fp-enable-check)
  (let ((off (ash imm8 2)))
    (case rr
      (0 (with-ea (a 32 (+ (reg ar ss) off)) (set-reg fr tt (mem 32 a))))
      (4 (with-ea (a 32 (+ (reg ar ss) off)) (set-mem 32 a (reg fr tt))))
      (8 (with-ea (a 32 (reg ar ss))
           (set-reg fr tt (mem 32 a))
           (set-reg ar ss (wrap 32 (+ (reg ar ss) off)))))
      (12 (with-ea (a 32 (reg ar ss))
            (set-mem 32 a (reg fr tt))
            (set-reg ar ss (wrap 32 (+ (reg ar ss) off)))))
      (t (raise :illegal)))))

(defxt lscx (:rrr op2 8 rr ss tt 0) (:doc "LSCX: LSX, LSXP, SSX, SSXP indexed floating-point loads and stores")
  (:feature :fp) (:ar ss tt)
  (fp-enable-check)
  (case op2
    (0 (with-ea (a 32 (+ (reg ar ss) (reg ar tt))) (set-reg fr rr (mem 32 a))))
    (1 (with-ea (a 32 (reg ar ss))
         (set-reg fr rr (mem 32 a))
         (set-reg ar ss (wrap 32 (+ (reg ar ss) (reg ar tt))))))
    (4 (with-ea (a 32 (+ (reg ar ss) (reg ar tt))) (set-mem 32 a (reg fr rr))))
    (5 (with-ea (a 32 (reg ar ss))
         (set-mem 32 a (reg fr rr))
         (set-reg ar ss (wrap 32 (+ (reg ar ss) (reg ar tt))))))
    (t (raise :illegal))))

(defxt fp0 (:rrr op2 10 rr ss tt 0) (:doc "FP0: single-precision arithmetic, FMA, conversions, moves")
  (:feature :fp)
  (fp-enable-check)
  (case op2
    (0 (set-reg fr rr (xt-fbin fadd (reg fr ss) (reg fr tt))))
    (1 (set-reg fr rr (xt-fbin fsub (reg fr ss) (reg fr tt))))
    (2 (set-reg fr rr (xt-fbin fmul (reg fr ss) (reg fr tt))))
    (4 (set-reg fr rr (xt-ffma (reg fr ss) (reg fr tt) (reg fr rr))))
    (5 (set-reg fr rr (xt-ffma (fneg :f32 (reg fr ss)) (reg fr tt) (reg fr rr))))
    (6 (set-reg fr rr (ffma :f32 :rne (reg fr ss) (reg fr tt) (reg fr rr))))
    (8 (window-check (ash rr -2)
         (let ((x (fmul :f32 :rne (reg fr ss) (ash (+ 127 tt) 23))))
           (set-reg ar rr (wrap 32 (fcvt-to-int :f32 :rne x -2147483648 2147483647))))))
    (9 (window-check (ash rr -2)
         (let ((x (fmul :f32 :rne (reg fr ss) (ash (+ 127 tt) 23))))
           (set-reg ar rr (wrap 32 (fcvt-to-int :f32 :rtz x -2147483648 2147483647))))))
    (10 (window-check (ash rr -2)
          (let ((x (fmul :f32 :rne (reg fr ss) (ash (+ 127 tt) 23))))
            (set-reg ar rr (wrap 32 (fcvt-to-int :f32 :rdn x -2147483648 2147483647))))))
    (11 (window-check (ash rr -2)
          (let ((x (fmul :f32 :rne (reg fr ss) (ash (+ 127 tt) 23))))
            (set-reg ar rr (wrap 32 (fcvt-to-int :f32 :rup x -2147483648 2147483647))))))
    (12 (window-check (ash ss -2)
          (set-reg fr rr (fmul :f32 :rne (xt-fcvt-from (sext 32 (reg ar ss))) (ash (- 127 tt) 23)))))
    (13 (window-check (ash ss -2)
          (set-reg fr rr (fmul :f32 :rne (xt-fcvt-from (reg ar ss)) (ash (- 127 tt) 23)))))
    (14 (window-check (ash rr -2)
          (let ((x (fmul :f32 :rne (reg fr ss) (ash (+ 127 tt) 23))))
            (set-reg ar rr (wrap 32 (fcvt-to-int :f32 :rtz x 0 #xFFFFFFFF))))))
    (15 (case tt
          (0 (set-reg fr rr (reg fr ss)))
          (1 (set-reg fr rr (fabs :f32 (reg fr ss))))
          (4 (window-check (ash rr -2) (set-reg ar rr (reg fr ss))))
          (5 (window-check (ash ss -2) (set-reg fr rr (reg ar ss))))
          (6 (set-reg fr rr (fneg :f32 (reg fr ss))))
          (8 (set-reg fr rr (fdiv :f32 :rne (fconst :f32 1.0) (reg fr ss))))
          (9 (set-reg fr rr (fsqrt :f32 :rne (reg fr ss))))
          (10 (set-reg fr rr (fdiv :f32 :rne (fconst :f32 1.0) (fsqrt :f32 :rne (reg fr ss)))))
          (t (raise :illegal))))
    (t (raise :illegal))))

(defxt fp1 (:rrr op2 11 rr ss tt 0) (:doc "FP1: single-precision comparisons and conditional moves")
  (:feature :fp)
  (fp-enable-check)
  (case op2
    (1 (set-reg br (dpb (funord :f32 (reg fr ss) (reg fr tt)) (byte 1 rr) (reg br))))
    (2 (set-reg br (dpb (feq :f32 (reg fr ss) (reg fr tt)) (byte 1 rr) (reg br))))
    (3 (set-reg br (dpb (logior (feq :f32 (reg fr ss) (reg fr tt)) (funord :f32 (reg fr ss) (reg fr tt)))
                        (byte 1 rr) (reg br))))
    (4 (set-reg br (dpb (flt :f32 (reg fr ss) (reg fr tt)) (byte 1 rr) (reg br))))
    (5 (set-reg br (dpb (logior (flt :f32 (reg fr ss) (reg fr tt)) (funord :f32 (reg fr ss) (reg fr tt)))
                        (byte 1 rr) (reg br))))
    (6 (set-reg br (dpb (fle :f32 (reg fr ss) (reg fr tt)) (byte 1 rr) (reg br))))
    (7 (set-reg br (dpb (logior (fle :f32 (reg fr ss) (reg fr tt)) (funord :f32 (reg fr ss) (reg fr tt)))
                        (byte 1 rr) (reg br))))
    (8 (window-check (ash tt -2) (when (= (reg ar tt) 0) (set-reg fr rr (reg fr ss)))))
    (9 (window-check (ash tt -2) (when (/= (reg ar tt) 0) (set-reg fr rr (reg fr ss)))))
    (10 (window-check (ash tt -2) (when (< (sext 32 (reg ar tt)) 0) (set-reg fr rr (reg fr ss)))))
    (11 (window-check (ash tt -2) (when (>= (sext 32 (reg ar tt)) 0) (set-reg fr rr (reg fr ss)))))
    (12 (when (= (bit-at (reg br) tt) 0) (set-reg fr rr (reg fr ss))))
    (13 (when (= (bit-at (reg br) tt) 1) (set-reg fr rr (reg fr ss))))
    (t (raise :illegal))))
