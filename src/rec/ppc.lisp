;;;; ppc.lisp - the PowerPC's blocks on every host: the PPU as a guest, its steps, and what runs the PS3's blocks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#4379): a processor's glue to its recompiler. Wanted: one form, as DEFINE-REC-M68K-MACHINE is.
;;;;
;;;; The PS3's HLE and MLE run their blocks from the scheduler's step (DEFINE-PPC-SCHED-STEP), its LLE through
;;;; HW-CPU-BLOCK (DEFINE-HW-BLOCK). The GameCube's and the Wii's half of it is a declaration (gc.lisp), and the
;;;; guest is made there, after it.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :isa.ppc :rec))

;; (rec-gc name): the symbol NAME of the GameCube's machine (src/sys/gc) in a build of it, else nil;
;; (rec-hw name): the symbol NAME of the PS3 LLE hardware (src/sys/ps3/hw) in a build of it, else nil
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-gc (name) (and (find-package :sys.gc) (find-symbol name :sys.gc)))
  (defun rec-wiiu (name) (and (find-package :sys.wiiu) (find-symbol name :sys.wiiu)))
  (defun rec-x360 (name) (and (find-package :sys.x360) (find-symbol name :sys.x360)))
  (defun rec-ppc-declared-p () (or (rec-gc "GC-STEPS") (rec-wiiu "WIIU-STEPS")))
  (defun rec-hw (name) (and (find-package :sys.ps3.hw) (find-symbol name :sys.ps3.hw))))

;; the PS3 LLE's hooks in an interpreted instruction of a block: its block's instructions before it passed, and after
;; it whether the block must be left; elsewhere nothing
(defmacro ppu-step-before (cpu)
  (when (rec-hw "HW-CPU-BLOCK") `(rec-hw-before ,cpu pos)))
(defmacro ppu-step-leave-p (cpu fn)
  (cond ((rec-hw "HW-CPU-BLOCK")
         (if (let ((insn (find fn (isa-insn-list 'ppu) :key #'insn-fn)))
               ;; sync only orders memory accesses (no guest register, MSR, MMU, or MMIO change); icbi only fences
               ;; and marks a written code line via hw-code-stored (saving/restoring fault slots), so if it hits
               ;; translated code *hw-code-dirty* leaves the block below and otherwise nothing changed
               (or (rec-only-memory-p insn 'ppu '(fpr vr) :stores t)
                   (member (symbol-name (insn-name insn)) '("SYNC" "ICBI") :test #'string=)))
             `(or (/= ,(rec-hw "*HW-MMIO-WRITTEN*") 0)
                  (/= ,(rec-hw "*HW-CODE-DIRTY*") 0))
             t))
        ;; Xbox 360 HLE: hletrap/sc may set *x360-stop* or *frame-done* (VdSwap/exit), so leave the block
        ((and (rec-x360 "X360-STEPS")
              (let ((insn (find fn (isa-insn-list 'ppu) :key #'insn-fn)))
                (and insn (ppu-hook-p insn))))
         t)
        ;; the PS3's HLE and MLE: icbi on a line that blocks hold leaves its block, and they are dropped before
        ;; the next run
        ((eq fn (insn-fn (find-insn 'ppu 'isa.ppc::icbi))) '(/= (isa.ppc::ppu-code-gone cpu) 0))
        (t nil)))

(defmacro rec-code-read (addr)
  "the instruction word at guest address ADDR: guest memory's, or the bus-based machine's code reader"
  (cond ((rec-hw "HW-CODE-READ") `(,(rec-hw "HW-CODE-READ") ,addr))
        (t `(mem-read 32 ,addr))))

;; on PS3 LLE a block ends at a 4 KiB page boundary so every instruction in a block shares one physical page
(defmacro define-hw-stop ()
  (when (rec-hw "HW-CPU-BLOCK")
    '(defun rec-stop-p (a) (declare (type u64 a)) (= (logand a #xFFF) 0))))
(define-hw-stop)

;;; ---- the PPU as a guest, on every host ------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ppu-calls-p (insn fns)
    "does INSN's canonical body contain a call to one of FNS?"
    (labels ((walk (x)
               (cond ((or (atom x) (eq (car x) 'quote)) nil)
                     ((member (car x) '(let let*))
                      (or (some (lambda (b) (and (consp b) (walk (second b)))) (second x))
                          (some #'walk (cddr x))))
                     ((and (symbolp (car x)) (member (car x) fns :test #'eq)) t)
                     (t (or (walk (car x)) (walk (cdr x)))))))
      (walk (isel::insn-canon insn))))

  (defun ppu-writes-place-p (insn accessor)
    "does INSN's canonical body contain a SETF to a place headed by ACCESSOR?"
    (labels ((walk (x)
               (cond ((or (atom x) (eq (car x) 'quote)) nil)
                     ((eq (car x) 'setf)
                      (loop for (p v) on (cdr x) by #'cddr
                            thereis (or (and (consp p) (eq (car p) accessor))
                                        (walk p)
                                        (walk v))))
                     (t (or (walk (car x)) (walk (cdr x)))))))
      (walk (isel::insn-canon insn))))

  (defun ppu-hook-p (insn)
    "does INSN call the HLE's hooks (sc, an HLE thunk)? Those come only first
     in a block: a run loop that dispatches them itself (the loader's) then
     sees each one before it runs a block"
    (let ((hooks (remove nil (list (find-symbol "LV2-SYSCALL" :isa.ppc)
                                   (find-symbol "HLE-TRAP" :isa.ppc)))))
      (and hooks (ppu-calls-p insn hooks))))

  (defun rec-gc-msr-native-p ()
    "true when GameCube/Wii native mfmsr/mtmsr emission is active"
    (and (rec-gc "GC-STEPS") (fboundp 'rec-emit-window-access) (not (rec-i386-p))
         (find 'isa.ppc::mfmsr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name)
         (find 'isa.ppc::mtmsr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name)
         t))

  (defun ppu-writes-msr-p (insn)
    "does INSN write the MSR (mtmsr, mtmsrd, the returns from an interrupt)?"
    (ppu-writes-place-p insn 'ppu-msr))

  (defun ppu-ends-block-p (insn)
    "does INSN (may) change the flow of control: write npc, or call the HLE?
     Ending blocks there only avoids translating dead code: any instruction
     that branches leaves the block at run time. On GameCube and PS3 LLE one
     that writes the MSR (mtmsr, mtmsrd) ends it for a reason of its own: the
     run loop has to see the interrupt it enabled and the fetch translation it
     turned on or off before the next instruction, and MSR is a declared
     register, so a plan may come to run it as native code, which leaves no
     block; its exit has no link either (REC-PPU-GUEST's :no-chain-p).
     On GameCube/Wii with native MSR emission, mtmsr stays inside the block on
     its fast path (PR=0, only EE/RI changed, no IRQ pending when EE=1) and
     exits via its fallback entry on any mode/translation change or pending IRQ."
    (and (or (ppu-hook-p insn)
             (and (or (rec-ppc-declared-p) (rec-hw "HW-CPU-BLOCK"))
                  (ppu-writes-msr-p insn)
                  (not (and (rec-gc-msr-native-p) (eq (insn-name insn) 'isa.ppc::mtmsr))))
             (ppu-writes-place-p insn 'ppu-npc))
         t)))

(defmacro ppu-step-body (fn)
  "one PPU instruction (its function FN) as ppu-step runs it, the decoding done: true when the block must be left. On
   machines using DEFINE-REC-MACHINE (gc.lisp, wiiu.lisp) as the machine declares (REC-STEP-BODY)"
  (if (rec-ppc-declared-p)
      `(rec-step-body (rec-insn-step ppu ,fn) ,fn)
      `(rec-step-body-of ppu ,fn :before (ppu-step-before cpu) :leave (ppu-step-leave-p cpu ,fn))))

;; the word at a pc, and the interpreter for one instruction, called from recompiled code: one step at (ppu-pc cpu); true
;; when the block must be left (an exception, or the instruction went elsewhere than the next one). INSN is the word at
;; pc, decoded already.
(defmacro define-ppu-step ()
  (unless (rec-ppc-declared-p)
    `(progn
       (defun rec-fetch (addr)
         "the instruction word at ADDR"
         (declare (type u64 addr))
         (rec-code-read addr))
       (define-rec-step-entry ppu ppu-step :step-pos ,(and (rec-hw "HW-CPU-BLOCK") t)))))

(define-ppu-step)

(defmacro define-hw-mem-emitter ()
  "the PS3 LLE's accesses of XDR RAM, native behind a look into the state's TLB"
  (when (rec-hw "HW-CPU-BLOCK")
    `(progn
       (defhost host-rec-lines-at ((lines (simple-array u8 (#x100000)))) u64
         (declare (ignore lines))
         0)
       (define-rec-access-emitter (rec-hw-mem at i insn step-addr) ppu (:decode ppu-decode :when (rec-emit-tlb-mem-p) :temps 5)
         ;; the host's own order is little-endian: it swaps what the access does not
         (rec-emit-tlb-mem at i insn step-addr store width signed (if (or (= swap 1) (= width 8)) 0 1) update base-zero
                           base index indexed disp value
                           (slot-offset isa.ppc::ppu isa.ppc::msr)
                           (slot-offset isa.ppc::ppu isa.ppc::tlb-ea)
                           (slot-offset isa.ppc::ppu isa.ppc::tlb-pa)
                           #x10000000
                           (host-rec-lines-at ,(rec-hw "*HW-CODE-LINES*")))))))

(define-hw-mem-emitter)

(defmacro define-gc-mem-emitter ()
  "Integer accesses through the cached and uncached views of RAM. Misses use the machine bus."
  (when (and (rec-gc "GC-STEPS") (fboundp 'rec-emit-window-access) (not (rec-i386-p)))
    (let* ((lines (rec-gc "*CODE-LINES*")) (gx (rec-gc "*GX*")) (mem1 (rec-gc "+MEM1-SIZE+"))
          (wii (= (symbol-value (rec-gc "+GC-WII+")) 1))
          (mem2 (rec-gc "+MEM2-BASE+")) (size2 (rec-gc "+MEM2-SIZE+"))
          (npages (symbol-value (find-symbol "+HOST-PAGES+" :isa.gx)))
          (gx-pages (find-symbol "FL-HOST-PAGES" :isa.gx))
          (irq-pending (rec-gc "*IRQ-PENDING*"))
          (mfmsr-i (find 'isa.ppc::mfmsr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name))
          (mtmsr-i (find 'isa.ppc::mtmsr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name))
          (mtspr-i (find 'isa.ppc::mtspr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name))
          (mfspr-i (find 'isa.ppc::mfspr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name))
          (oea-p (isa.ppc::ppu-model-has :oea))
          (ps1-p (isa.ppc::ppu-model-has :paired-singles))
          (fpr-cases
            (loop for spec in '((isa.ppc::lfs    0 32 1 0 0 1)
                                (isa.ppc::lfsu   0 32 1 0 1 0)
                                (isa.ppc::lfsx   0 32 1 1 0 1)
                                (isa.ppc::lfsux  0 32 1 1 1 0)
                                (isa.ppc::lfd    0 64 0 0 0 1)
                                (isa.ppc::lfdu   0 64 0 0 1 0)
                                (isa.ppc::lfdx   0 64 0 1 0 1)
                                (isa.ppc::lfdux  0 64 0 1 1 0)
                                (isa.ppc::stfs   1 32 1 0 0 1)
                                (isa.ppc::stfsu  1 32 1 0 1 0)
                                (isa.ppc::stfsx  1 32 1 1 0 1)
                                (isa.ppc::stfsux 1 32 1 1 1 0)
                                (isa.ppc::stfd   1 64 0 0 0 1)
                                (isa.ppc::stfdu  1 64 0 0 1 0)
                                (isa.ppc::stfdx  1 64 0 1 0 1)
                                (isa.ppc::stfdux 1 64 0 1 1 0)
                                (isa.ppc::stfiwx 1 32 2 1 0 1))
                  for insn = (find (first spec) (isa-insn-list 'isa.ppc::ppu) :key #'insn-name)
                  when insn
                    collect (let* ((fs (insn-fields insn))
                                   (vf (or (assoc 'isa.ppc::frt fs) (assoc 'isa.ppc::frs fs)))
                                   (bf (assoc 'isa.ppc::ra fs))
                                   (ifld (assoc 'isa.ppc::rb fs))
                                   (dfld (assoc 'isa.ppc::d fs)))
                              `((,(insn-index insn))
                                (setq store ,(second spec) width ,(third spec) kind ,(fourth spec)
                                      indexed ,(fifth spec) update ,(sixth spec) base-zero ,(seventh spec)
                                      value (ldb (byte ,(third vf) ,(second vf)) insn)
                                      base (ldb (byte ,(third bf) ,(second bf)) insn)
                                      index ,(if ifld `(ldb (byte ,(third ifld) ,(second ifld)) insn) 0)
                                      disp ,(if dfld
                                                `(wrap 32 (sext 16 (ldb (byte ,(third dfld) ,(second dfld)) insn)))
                                                0))))))
          (psq-cases
            (when (and oea-p ps1-p)
              (loop for spec in '((isa.ppc::psq_l    0 0 0 1)
                                  (isa.ppc::psq_lu   0 0 1 0)
                                  (isa.ppc::psq_lx   0 1 0 1)
                                  (isa.ppc::psq_lux  0 1 1 0)
                                  (isa.ppc::psq_st   1 0 0 1)
                                  (isa.ppc::psq_stu  1 0 1 0)
                                  (isa.ppc::psq_stx  1 1 0 1)
                                  (isa.ppc::psq_stux 1 1 1 0))
                    for insn = (find (first spec) (isa-insn-list 'isa.ppc::ppu) :key #'insn-name)
                    when insn
                      collect (let* ((fs (insn-fields insn))
                                     (vf (assoc 'isa.ppc::frt fs))
                                     (bf (assoc 'isa.ppc::ra fs))
                                     (ifld (assoc 'isa.ppc::rb fs))
                                     (dfld (assoc 'isa.ppc::d fs))
                                     (wfld (assoc 'isa.ppc::w fs))
                                     (gfld (assoc 'isa.ppc::i fs)))
                                `((,(insn-index insn))
                                  (setq valid 1 store ,(second spec) indexed ,(third spec)
                                        update ,(fourth spec) base-zero ,(fifth spec)
                                        value (ldb (byte ,(third vf) ,(second vf)) insn)
                                        base (ldb (byte ,(third bf) ,(second bf)) insn)
                                        index ,(if ifld `(ldb (byte ,(third ifld) ,(second ifld)) insn) 0)
                                        disp ,(if dfld
                                                  `(wrap 32 (sext 12 (ldb (byte ,(third dfld) ,(second dfld)) insn)))
                                                  0)
                                        w (ldb (byte ,(third wfld) ,(second wfld)) insn)
                                        gqr-idx (ldb (byte ,(third gfld) ,(second gfld)) insn))))))))
      `(progn
         (define-rec-lines-at :sys.gc)
         (defhost host-lcode-bytes-at ((b (simple-array u8 (,npages)))) u64
           (declare (ignore b))
           0)
         ,@(when (and mfmsr-i mtmsr-i irq-pending)
             '((defhost host-rec-also-lines-at ((lines (simple-array u8 (1)))) u64
                 (declare (ignore lines))
                 0)))
         ,@(when wii '((declaim (type u8 *rec-gc-mem2*)) (defparameter *rec-gc-mem2* 0)))
         (defun rec-gc-input (dst g)
           "Copy a guest register without allocating another temporary or clobbering its alias."
           (declare (type u8 dst g))
           (let ((r (aref *rec-alias* g)))
             (declare (type u8 r))
             (if (= r +no-reg+) (rec-load-gpr dst g) (rec-mov-u32 dst r))))
         (define-rec-access-emitter (rec-gc-mem-access at i insn step-addr) ppu (:decode ppu-decode :temps 4)
           (setq *rec-blk-inline-flush* 1)
           (let* ((dirty0 *rec-dirty*) (vdirty0 *rec-vdirty*)
                  (ea (rec-temp)) (pa (rec-temp)) (t1 (rec-temp)) (t2 (rec-temp))
                  (bytes (ash width -3)) (big (- 1 swap))
                  (pages (host-lcode-bytes-at (,gx-pages ,gx)))
                  (o-range 0) (o-cross 0) (o-gx 0) (o-code 0) (o-gx2 0))
             (declare (type u64 dirty0 pages) (type u32 vdirty0) (type u8 ea pa t1 t2 big)
                      (type u32 bytes o-range o-cross o-gx o-code o-gx2))
             (cond ((and (= base-zero 1) (= base 0))
                    (if (= indexed 1) (rec-gc-input ea index) (rec-mov-imm ea disp)))
                   (t
                    (rec-gc-input ea base)
                    (cond ((= indexed 1)
                           (rec-gc-input t1 index)
                           (rec-emit-add-reg3 ea ea t1 32))
                          ((/= disp 0) (rec-emit-stack-add ea disp)))))
             (when (= update 1) (rec-mov-u32 ea ea))
             ;; Both banks are page aligned. A store must also stay in one watched line.
             (when (> width 8)
               (let ((span (if (= store 1) #x100 #x1000)))
                 (declare (type u32 span))
                 (rec-emit-mask-u32 t1 ea (- span 1))
                 (setq o-cross (rec-emit-cmp-u32-branch t1 (- span bytes) 2))))
             (setq o-range (rec-emit-range-guard pa ea #xBFFFFFFF #x80000000 (- ,mem1 bytes) 1))
             (setq o-gx (rec-emit-code-line-check pa 0 12 pages t1 t2))
             (when (= store 1)
               (setq o-code (rec-emit-code-line-check pa 0 8 (host-rec-lines-at ,lines) t1 t2)))
             ,@(when wii
                 `((when (= *rec-gc-mem2* 1)
                     (let ((access (rec-emit-skip)))
                       (declare (type u32 access))
                       (rec-patch-rel32 o-range)
                       ;; PA is already physical. GX packs MEM2 pages immediately after MEM1.
                       (setq o-range (rec-emit-range-guard t1 ea #xBFFFFFFF (+ #x80000000 ,mem2) (- ,size2 bytes) 1)
                             o-gx2 (rec-emit-code-line-check pa (- ,mem2 ,mem1) 12 pages t1 t2))
                       (rec-patch-rel32 access)))))
             (if (= store 0)
                 (progn
                   (rec-emit-window-access 0 width t1 pa 0 big)
                   (when (= signed 1)
                     ;; The guest has 32-bit GPRs. Subtract 2^width only for negative loads.
                     (let ((positive (rec-emit-cmp-u32-branch t1 (ash 1 (- width 1)) 0)))
                       (declare (type u32 positive))
                       (rec-emit-sub-u32-imm t1 (ash 1 width))
                       (rec-patch-rel32 positive)))
                   (rec-gpr-out value t1))
                 (progn
                   (rec-gc-input t1 value)
                   (rec-emit-window-access 1 width t1 pa 0 big)))
             (when (= update 1) (rec-gpr-out base ea))
             ;; Skip slow path, then emit interpreter fallback for any guard miss
             (let ((dirty-fast *rec-dirty*)
                   (done (rec-emit-skip)))
               (declare (type u64 dirty-fast) (type u32 done))
               (rec-patch-rel32 o-range)
               (unless (= o-cross 0) (rec-patch-rel32 o-cross))
               (rec-patch-rel32 o-gx)
               (unless (= o-gx2 0) (rec-patch-rel32 o-gx2))
               (unless (= o-code 0) (rec-patch-rel32 o-code))
               (rec-begin-insn)
               (setq *rec-dirty* dirty0 *rec-vdirty* vdirty0)
               (rec-emit-fallback at i insn step-addr)
               (setq *rec-dirty* dirty-fast *rec-vdirty* vdirty0)
               (rec-patch-rel32 done))))
         ,@(when fpr-cases
             (let ((fp-mask (ash 1 isa.ppc::+msr-fp+)))
               `((defun rec-gc-emit-s2d (val tmp aux)
                   "Convert zero-extended 32-bit IEEE single in VAL to exact 64-bit double in VAL
                    for normals and +-0.0; return fallback patch pos for subnormal/Inf/NaN."
                   (declare (type u8 val tmp aux))
                   (let ((o-zero 0) (o-spec 0) (o-conv 0))
                     (declare (type u32 o-zero o-spec o-conv))
                     (rec-emit-mask-u32 tmp val #x7FFFFFFF)
                     (setq o-zero (rec-emit-test-u32-z tmp #xFFFFFFFF))
                     (setq o-spec (rec-emit-range-guard aux tmp #xFFFFFFFF #x00800000 #x7F000000 0))
                     (rec-emit-mask-u32 val val #x80000000)
                     (rec-emit-shl64-imm val val 32)
                     (rec-emit-shl64-imm tmp tmp 29)
                     (rec-mov-imm aux #x3800000000000000)
                     (rec-emit-add64 tmp tmp aux)
                     (rec-emit-or64 val val tmp)
                     (setq o-conv (rec-emit-skip))
                     (rec-patch-rel32 o-zero)
                     (rec-emit-shl64-imm val val 32)
                     (rec-patch-rel32 o-conv)
                     o-spec))
                 (defun rec-gc-emit-d2s-ftz (val tmp)
                   "Convert 64-bit double in VAL to exact 32-bit single-ftz in VAL (denormals flushed
                    to signed zero; handles all 2^64 inputs inline with no fallback)."
                   (declare (type u8 val tmp))
                   (let ((o-norm 0) (o-done 0))
                     (declare (type u32 o-norm o-done))
                     (rec-emit-shr64-imm tmp val 52)
                     (rec-emit-mask-u32 tmp tmp #x7FF)
                     (setq o-norm (rec-emit-cmp-u32-branch tmp 896 2))
                     (rec-emit-shr64-imm val val 32)
                     (rec-emit-mask-u32 val val #x80000000)
                     (setq o-done (rec-emit-skip))
                     (rec-patch-rel32 o-norm)
                     (rec-emit-shr64-imm tmp val 32)
                     (rec-emit-mask-u32 tmp tmp #xC0000000)
                     (rec-emit-shr64-imm val val 29)
                     (rec-emit-mask-u32 val val #x3FFFFFFF)
                     (rec-emit-or64 val val tmp)
                     (rec-patch-rel32 o-done))
                   nil)
                 (defun rec-gc-fpr (at i insn step-addr emit)
                   "Native OEA-32 FPR loads and stores (lfs*, lfd*, stfs*, stfd*, stfiwx) through RAM views;
                    falls back on MSR[FP]=0, non-RAM/cross/GX/code misses, and subnormal/Inf/NaN singles."
                   (declare (type u64 at step-addr) (type u32 i insn))
                   (let ((width 0) (store 0) (kind 0) (indexed 0) (update 0) (base-zero 0)
                         (value 0) (base 0) (index 0) (disp 0))
                     (declare (type u8 store kind indexed update base-zero value base index)
                              (type u32 width disp))
                     (case (ppu-decode insn) ,@fpr-cases (t nil))
                     (cond
                       ((= width 0) nil)
                       ((not emit)
                        (unless (and (= base-zero 1) (= base 0)) (rec-count base))
                        (when (= indexed 1) (rec-count index))
                        (rec-vslot-ban (+ (slot-offset isa.ppc::ppu isa.ppc::fpr) (* 8 value)))
                        ,@(when ps1-p
                            '((when (and (= kind 1) (= store 0))
                                (rec-vslot-ban (+ (slot-offset isa.ppc::ppu isa.ppc::ps1) (* 8 value))))))
                        (rec-note-feat (if (= store 1) +rec-feat-store+ +rec-feat-load+))
                        (rec-need-temps 4)
                        t)
                       (t
                        (setq *rec-blk-inline-flush* 1)
                        (let* ((dirty0 *rec-dirty*) (vdirty0 *rec-vdirty*)
                               (ea (rec-temp)) (pa (rec-temp)) (t1 (rec-temp)) (t2 (rec-temp))
                               (bytes (ash width -3))
                               (pages (host-lcode-bytes-at (,gx-pages ,gx)))
                               (fpr-off (+ (slot-offset isa.ppc::ppu isa.ppc::fpr) (* 8 value)))
                               ,@(when ps1-p
                                   '((ps1-off (+ (slot-offset isa.ppc::ppu isa.ppc::ps1) (* 8 value)))))
                               (o-fp 0) (o-range 0) (o-cross 0) (o-gx 0) (o-gx2 0) (o-code 0) (o-spec 0))
                          (declare (type u64 dirty0 pages) (type u8 ea pa t1 t2)
                                   (type u32 vdirty0 bytes fpr-off ,@(when ps1-p '(ps1-off))
                                         o-fp o-range o-cross o-gx o-gx2 o-code o-spec))
                          ,@(when oea-p
                              `((rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                                (setq o-fp (rec-emit-test-u32-z t1 ,fp-mask))))
                          (cond ((and (= base-zero 1) (= base 0))
                                 (if (= indexed 1) (rec-gc-input ea index) (rec-mov-imm ea disp)))
                                (t
                                 (rec-gc-input ea base)
                                 (cond ((= indexed 1)
                                        (rec-gc-input t1 index)
                                        (rec-emit-add-reg3 ea ea t1 32))
                                       ((/= disp 0) (rec-emit-stack-add ea disp)))))
                          (when (= update 1) (rec-mov-u32 ea ea))
                          (let ((span (if (= store 1) #x100 #x1000)))
                            (declare (type u32 span))
                            (rec-emit-mask-u32 t1 ea (- span 1))
                            (setq o-cross (rec-emit-cmp-u32-branch t1 (- span bytes) 2)))
                          (setq o-range (rec-emit-range-guard pa ea #xBFFFFFFF #x80000000 (- ,mem1 bytes) 1))
                          (setq o-gx (rec-emit-code-line-check pa 0 12 pages t1 t2))
                          (when (= store 1)
                            (setq o-code (rec-emit-code-line-check pa 0 8 (host-rec-lines-at ,lines) t1 t2)))
                          ,@(when wii
                              `((when (= *rec-gc-mem2* 1)
                                  (let ((access (rec-emit-skip)))
                                    (declare (type u32 access))
                                    (rec-patch-rel32 o-range)
                                    (setq o-range (rec-emit-range-guard t1 ea #xBFFFFFFF (+ #x80000000 ,mem2) (- ,size2 bytes) 1)
                                          o-gx2 (rec-emit-code-line-check pa (- ,mem2 ,mem1) 12 pages t1 t2))
                                    (rec-patch-rel32 access)))))
                          (cond
                            ((= kind 0)
                             (if (= store 0)
                                 (progn
                                   (rec-emit-window-access 0 64 t1 pa 0 1)
                                   (rec-ctx-access 8 0 t1 fpr-off))
                                 (progn
                                   (rec-ctx-access 8 1 t1 fpr-off)
                                   (rec-emit-window-access 1 64 t1 pa 0 1))))
                            ((= kind 1)
                             (if (= store 0)
                                 ;; lfs*: big-endian u32 -> exact single->double for normals and +-0.0;
                                 ;; subnormals, Inf, and NaN fall back to the interpreter (no state written yet).
                                 (progn
                                   (rec-emit-window-access 0 32 t1 pa 0 1)
                                   (setq o-spec (rec-gc-emit-s2d t1 t2 pa))
                                   (rec-ctx-access 8 0 t1 fpr-off)
                                   ,@(when ps1-p '((rec-ctx-access 8 0 t1 ps1-off))))
                                 ;; stfs*: exact double->single-store for e > 896 or +-0.0;
                                 ;; denormalizing exponents (e <= 896, nonzero) fall back before storing.
                                 (let ((o-norm 0))
                                   (declare (type u32 o-norm))
                                   (rec-ctx-access 8 1 t1 fpr-off)
                                   (rec-emit-shr64-imm t2 t1 52)
                                   (rec-emit-mask-u32 t2 t2 #x7FF)
                                   (setq o-norm (rec-emit-cmp-u32-branch t2 896 2))
                                   (rec-emit-shl64-imm t2 t1 1)
                                   (setq o-spec (rec-emit-u64-nz t2))
                                   (rec-patch-rel32 o-norm)
                                   (rec-emit-shr64-imm t2 t1 32)
                                   (rec-emit-mask-u32 t2 t2 #xC0000000)
                                   (rec-emit-shr64-imm t1 t1 29)
                                   (rec-emit-mask-u32 t1 t1 #x3FFFFFFF)
                                   (rec-emit-or64 t1 t1 t2)
                                   (rec-emit-window-access 1 32 t1 pa 0 1))))
                            (t
                             ;; stfiwx: store low 32 bits of FPR big-endian
                             (rec-ctx-access 8 1 t1 fpr-off)
                             (rec-emit-window-access 1 32 t1 pa 0 1)))
                          (when (= update 1) (rec-gpr-out base ea))
                          (let ((dirty-fast *rec-dirty*)
                                (done (rec-emit-skip)))
                            (declare (type u64 dirty-fast) (type u32 done))
                            (unless (= o-fp 0) (rec-patch-rel32 o-fp))
                            (rec-patch-rel32 o-range)
                            (unless (= o-cross 0) (rec-patch-rel32 o-cross))
                            (rec-patch-rel32 o-gx)
                            (unless (= o-gx2 0) (rec-patch-rel32 o-gx2))
                            (unless (= o-code 0) (rec-patch-rel32 o-code))
                            (unless (= o-spec 0) (rec-patch-rel32 o-spec))
                            (rec-begin-insn)
                            (setq *rec-dirty* dirty0 *rec-vdirty* vdirty0)
                            (rec-emit-fallback at i insn step-addr)
                            (setq *rec-dirty* dirty-fast *rec-vdirty* vdirty0)
                            (rec-patch-rel32 done)))
                        t)))))))
         ,@(when psq-cases
             (let ((fp-mask (ash 1 isa.ppc::+msr-fp+)))
               `((defun rec-gc-psq (at i insn step-addr emit)
                   "Native OEA-32 paired-single float loads/stores (psq_l*, psq_st* when GQR[i] type == 0);
                    falls back on HID2[PSE/LSQE]=0, MSR[FP]=0, quantized/reserved GQR types, non-RAM/cross/GX/code
                    misses, and subnormal/Inf/NaN psq_l singles."
                   (declare (type u64 at step-addr) (type u32 i insn))
                   (let ((valid 0) (store 0) (indexed 0) (update 0) (base-zero 0)
                         (value 0) (base 0) (index 0) (w 0) (gqr-idx 0) (disp 0))
                     (declare (type u8 valid store indexed update base-zero value base index w gqr-idx)
                              (type u32 disp))
                     (case (ppu-decode insn) ,@psq-cases (t nil))
                     (cond
                       ((= valid 0) nil)
                       ((not emit)
                        (unless (and (= base-zero 1) (= base 0)) (rec-count base))
                        (when (= indexed 1) (rec-count index))
                        (rec-vslot-ban (+ (slot-offset isa.ppc::ppu isa.ppc::fpr) (* 8 value)))
                        (rec-vslot-ban (+ (slot-offset isa.ppc::ppu isa.ppc::ps1) (* 8 value)))
                        (rec-note-feat (if (= store 1) +rec-feat-store+ +rec-feat-load+))
                        (rec-need-temps (if (= w 1) 4 5))
                        t)
                       (t
                        (setq *rec-blk-inline-flush* 1)
                        (let* ((dirty0 *rec-dirty*) (vdirty0 *rec-vdirty*)
                               (ea (rec-temp)) (pa (rec-temp)) (t1 (rec-temp)) (t2 (rec-temp))
                               (t3 (if (= w 0) (rec-temp) 0))
                               (bytes (if (= w 1) 4 8))
                               (pages (host-lcode-bytes-at (,gx-pages ,gx)))
                               (fpr-off (+ (slot-offset isa.ppc::ppu isa.ppc::fpr) (* 8 value)))
                               (ps1-off (+ (slot-offset isa.ppc::ppu isa.ppc::ps1) (* 8 value)))
                               (gqr-off (+ (slot-offset isa.ppc::ppu isa.ppc::spr) (* 4 (+ 912 gqr-idx))))
                               (o-pse 0) (o-lsqe 0) (o-fp 0) (o-type 0)
                               (o-range 0) (o-cross 0) (o-gx 0) (o-gx2 0) (o-code 0)
                               (o-spec0 0) (o-spec1 0))
                          (declare (type u64 dirty0 pages) (type u8 ea pa t1 t2 t3)
                                   (type u32 vdirty0 bytes fpr-off ps1-off gqr-off
                                         o-pse o-lsqe o-fp o-type o-range o-cross o-gx o-gx2 o-code
                                         o-spec0 o-spec1))
                          (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::hid2))
                          (setq o-pse (rec-emit-test-u32-z t1 #x20000000))
                          (when (= indexed 0)
                            (setq o-lsqe (rec-emit-test-u32-z t1 #x80000000)))
                          (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                          (setq o-fp (rec-emit-test-u32-z t1 ,fp-mask))
                          (rec-ctx-access 4 1 t1 gqr-off)
                          (setq o-type (rec-emit-test-u32-nz t1 (if (= store 1) #x7 #x70000)))
                          (cond ((and (= base-zero 1) (= base 0))
                                 (if (= indexed 1) (rec-gc-input ea index) (rec-mov-imm ea disp)))
                                (t
                                 (rec-gc-input ea base)
                                 (cond ((= indexed 1)
                                        (rec-gc-input t1 index)
                                        (rec-emit-add-reg3 ea ea t1 32))
                                       ((/= disp 0) (rec-emit-stack-add ea disp)))))
                          (when (= update 1) (rec-mov-u32 ea ea))
                          (let ((span (if (= store 1) #x100 #x1000)))
                            (declare (type u32 span))
                            (rec-emit-mask-u32 t1 ea (- span 1))
                            (setq o-cross (rec-emit-cmp-u32-branch t1 (- span bytes) 2)))
                          (setq o-range (rec-emit-range-guard pa ea #xBFFFFFFF #x80000000 (- ,mem1 bytes) 1))
                          (setq o-gx (rec-emit-code-line-check pa 0 12 pages t1 t2))
                          (when (= store 1)
                            (setq o-code (rec-emit-code-line-check pa 0 8 (host-rec-lines-at ,lines) t1 t2)))
                          ,@(when wii
                              `((when (= *rec-gc-mem2* 1)
                                  (let ((access (rec-emit-skip)))
                                    (declare (type u32 access))
                                    (rec-patch-rel32 o-range)
                                    (setq o-range (rec-emit-range-guard t1 ea #xBFFFFFFF (+ #x80000000 ,mem2) (- ,size2 bytes) 1)
                                          o-gx2 (rec-emit-code-line-check pa (- ,mem2 ,mem1) 12 pages t1 t2))
                                    (rec-patch-rel32 access)))))
                          (if (= store 0)
                              (if (= w 1)
                                  (progn
                                    (rec-emit-window-access 0 32 t1 pa 0 1)
                                    (setq o-spec0 (rec-gc-emit-s2d t1 t2 pa))
                                    (rec-ctx-access 8 0 t1 fpr-off)
                                    (rec-mov-imm t2 #x3FF0000000000000)
                                    (rec-ctx-access 8 0 t2 ps1-off))
                                  (progn
                                    (rec-emit-window-access 0 64 t3 pa 0 1)
                                    (rec-emit-shr64-imm t1 t3 32)
                                    (setq o-spec0 (rec-gc-emit-s2d t1 t2 pa))
                                    (rec-mov-u32 pa t3)
                                    (setq o-spec1 (rec-gc-emit-s2d pa t2 t3))
                                    (rec-ctx-access 8 0 t1 fpr-off)
                                    (rec-ctx-access 8 0 pa ps1-off)))
                              (if (= w 1)
                                  (progn
                                    (rec-ctx-access 8 1 t1 fpr-off)
                                    (rec-gc-emit-d2s-ftz t1 t2)
                                    (rec-emit-window-access 1 32 t1 pa 0 1))
                                  (progn
                                    (rec-ctx-access 8 1 t3 fpr-off)
                                    (rec-gc-emit-d2s-ftz t3 t2)
                                    (rec-emit-shl64-imm t3 t3 32)
                                    (rec-ctx-access 8 1 t1 ps1-off)
                                    (rec-gc-emit-d2s-ftz t1 t2)
                                    (rec-emit-or64 t1 t1 t3)
                                    (rec-emit-window-access 1 64 t1 pa 0 1))))
                          (when (= update 1) (rec-gpr-out base ea))
                          (let ((dirty-fast *rec-dirty*)
                                (done (rec-emit-skip)))
                            (declare (type u64 dirty-fast) (type u32 done))
                            (rec-patch-rel32 o-pse)
                            (unless (= o-lsqe 0) (rec-patch-rel32 o-lsqe))
                            (rec-patch-rel32 o-fp)
                            (rec-patch-rel32 o-type)
                            (rec-patch-rel32 o-range)
                            (unless (= o-cross 0) (rec-patch-rel32 o-cross))
                            (rec-patch-rel32 o-gx)
                            (unless (= o-gx2 0) (rec-patch-rel32 o-gx2))
                            (unless (= o-code 0) (rec-patch-rel32 o-code))
                            (unless (= o-spec0 0) (rec-patch-rel32 o-spec0))
                            (unless (= o-spec1 0) (rec-patch-rel32 o-spec1))
                            (rec-begin-insn)
                            (setq *rec-dirty* dirty0 *rec-vdirty* vdirty0)
                            (rec-emit-fallback at i insn step-addr)
                            (setq *rec-dirty* dirty-fast *rec-vdirty* vdirty0)
                            (rec-patch-rel32 done)))
                        t)))))))
         ,@(when (and oea-p mtspr-i mfspr-i)
             (let* ((mt-rs (assoc 'isa.ppc::rs (insn-fields mtspr-i)))
                    (mt-spr (assoc 'isa.ppc::spr (insn-fields mtspr-i)))
                    (mf-rt (assoc 'isa.ppc::rt (insn-fields mfspr-i)))
                    (mf-spr (assoc 'isa.ppc::spr (insn-fields mfspr-i)))
                    (pr-mask (ash 1 isa.ppc::+msr-pr+)))
               `((defun rec-gc-pure-mtspr-p (n)
                   "True when supervisor SPR N is pure 32-bit storage in oea-mtspr (e.g. GQR0-7, SPRG0-3, SRR0-1, WPAR, DMAU)."
                   (declare (type u16 n))
                   (and (isa.ppc::oea-spr-p n)
                        (/= (logand n #x10) 0)
                        (/= n 22) (/= n 284) (/= n 285) (/= n 287) (/= n 1023)
                        (/= n 920) (/= n 923) (/= n 1009) (/= n 1011)
                        (not (and (>= n 528) (<= n 543)))
                        (not (and (>= n 560) (<= n 575)))))
                 (defun rec-gc-pure-mfspr-p (n)
                   "True when supervisor SPR N is a pure 32-bit read of (ppu-spr cpu)[N] in oea-mfspr."
                   (declare (type u16 n))
                   (and (isa.ppc::oea-spr-p n)
                        (/= (logand n #x10) 0)
                        (/= n 22) (/= n 287) (/= n 920)))
                 (defun rec-gc-spr (at i insn step-addr emit)
                   "Native OEA-32 mtspr/mfspr for user XER/LR/CTR and pure-storage supervisor SPRs (GQR0-7, SPRG0-3, SRR0-1, etc.)."
                   (declare (type u64 at step-addr) (type u32 i insn))
                   (let ((idx (ppu-decode insn)))
                     (declare (type (signed-byte 32) idx))
                     (cond
                       ((= idx ,(insn-index mtspr-i))
                        (let* ((f (ldb (byte ,(third mt-spr) ,(second mt-spr)) insn))
                               (n (logior (ash (ldb (byte 5 0) f) 5) (ldb (byte 5 5) f))))
                          (declare (type u16 f n))
                          (cond
                            ((or (= n 1) (= n 8) (= n 9))
                             (let ((rs (ldb (byte ,(third mt-rs) ,(second mt-rs)) insn)))
                               (declare (type u8 rs))
                               (if (not emit)
                                   (progn (rec-count rs) (rec-need-temps 1) t)
                                   (let ((t1 (rec-temp)))
                                     (declare (type u8 t1))
                                     (rec-gc-input t1 rs)
                                     (when (= n 1) (rec-emit-mask-u32 t1 t1 #xE000007F))
                                     (rec-state-out (cond ((= n 8) (slot-offset isa.ppc::ppu isa.ppc::lr))
                                                          ((= n 9) (slot-offset isa.ppc::ppu isa.ppc::ctr))
                                                          (t (slot-offset isa.ppc::ppu isa.ppc::xer)))
                                                    64 t1)
                                     t))))
                            ((rec-gc-pure-mtspr-p n)
                             (let ((rs (ldb (byte ,(third mt-rs) ,(second mt-rs)) insn)))
                               (declare (type u8 rs))
                               (if (not emit)
                                   (progn (rec-count rs) (rec-need-temps 1) t)
                                   (progn
                                     (setq *rec-blk-inline-flush* 1)
                                     (let* ((dirty0 *rec-dirty*) (vdirty0 *rec-vdirty*)
                                            (t1 (rec-temp))
                                            (o-priv 0))
                                       (declare (type u64 dirty0) (type u32 vdirty0 o-priv) (type u8 t1))
                                       (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                                       (setq o-priv (rec-emit-test-u32-nz t1 ,pr-mask))
                                       (rec-gc-input t1 rs)
                                       (rec-ctx-access 4 0 t1 (+ (slot-offset isa.ppc::ppu isa.ppc::spr) (* 4 n)))
                                       (let ((dirty-fast *rec-dirty*)
                                             (done (rec-emit-skip)))
                                         (declare (type u64 dirty-fast) (type u32 done))
                                         (rec-patch-rel32 o-priv)
                                         (rec-begin-insn)
                                         (setq *rec-dirty* dirty0 *rec-vdirty* vdirty0)
                                         (rec-emit-fallback at i insn step-addr)
                                         (setq *rec-dirty* dirty-fast *rec-vdirty* vdirty0)
                                         (rec-patch-rel32 done)))
                                     t))))
                            (t nil))))
                       ((= idx ,(insn-index mfspr-i))
                        (let* ((f (ldb (byte ,(third mf-spr) ,(second mf-spr)) insn))
                               (n (logior (ash (ldb (byte 5 0) f) 5) (ldb (byte 5 5) f))))
                          (declare (type u16 f n))
                          (cond
                            ((or (= n 1) (= n 8) (= n 9))
                             (let ((rt (ldb (byte ,(third mf-rt) ,(second mf-rt)) insn)))
                               (declare (type u8 rt))
                               (if (not emit)
                                   (progn (rec-count rt) (rec-need-temps 1) t)
                                   (let ((t1 (rec-temp)))
                                     (declare (type u8 t1))
                                     (rec-ctx-access 8 1 t1
                                                     (cond ((= n 8) (slot-offset isa.ppc::ppu isa.ppc::lr))
                                                           ((= n 9) (slot-offset isa.ppc::ppu isa.ppc::ctr))
                                                           (t (slot-offset isa.ppc::ppu isa.ppc::xer))))
                                     (rec-gpr-out rt t1)
                                     t))))
                            ((rec-gc-pure-mfspr-p n)
                             (let ((rt (ldb (byte ,(third mf-rt) ,(second mf-rt)) insn)))
                               (declare (type u8 rt))
                               (if (not emit)
                                   (progn (rec-count rt) (rec-need-temps 1) t)
                                   (progn
                                     (setq *rec-blk-inline-flush* 1)
                                     (let* ((dirty0 *rec-dirty*) (vdirty0 *rec-vdirty*)
                                            (t1 (rec-temp))
                                            (o-priv 0))
                                       (declare (type u64 dirty0) (type u32 vdirty0 o-priv) (type u8 t1))
                                       (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                                       (setq o-priv (rec-emit-test-u32-nz t1 ,pr-mask))
                                       (rec-ctx-access 4 1 t1 (+ (slot-offset isa.ppc::ppu isa.ppc::spr) (* 4 n)))
                                       (rec-gpr-out rt t1)
                                       (let ((dirty-fast *rec-dirty*)
                                             (done (rec-emit-skip)))
                                         (declare (type u64 dirty-fast) (type u32 done))
                                         (rec-patch-rel32 o-priv)
                                         (rec-begin-insn)
                                         (setq *rec-dirty* dirty0 *rec-vdirty* vdirty0)
                                         (rec-emit-fallback at i insn step-addr)
                                         (setq *rec-dirty* dirty-fast *rec-vdirty* vdirty0)
                                         (rec-patch-rel32 done)))
                                     t))))
                            (t nil))))
                       (t nil)))))))
         ,@(if (and mfmsr-i mtmsr-i irq-pending)
               (let ((rt-f (first (insn-fields mfmsr-i)))
                     (rs-f (first (insn-fields mtmsr-i)))
                     (pr-mask (ash 1 isa.ppc::+msr-pr+))
                     (ee-mask (ash 1 isa.ppc::+msr-ee+))
                     (unsafe-mask (logandc2 #xFFFFFFFF (logior (ash 1 isa.ppc::+msr-ee+) 2))))
                 `((defun rec-gc-msr (at i insn step-addr emit)
                     "Native OEA-32 mfmsr/mtmsr inside blocks when PR=0, only EE/RI change, and no IRQ is pending."
                     (declare (type u64 at step-addr) (type u32 i insn))
                     (let ((idx (ppu-decode insn)))
                       (declare (type (signed-byte 32) idx))
                       (cond
                         ((= idx ,(insn-index mfmsr-i))
                          (let ((rt (ldb (byte ,(third rt-f) ,(second rt-f)) insn)))
                            (declare (type u8 rt))
                            (if (not emit)
                                (progn (rec-count rt) (rec-need-temps 1) t)
                                (progn
                                  (setq *rec-blk-inline-flush* 1)
                                  (let* ((dirty0 *rec-dirty*) (vdirty0 *rec-vdirty*)
                                         (t1 (rec-temp))
                                         (o-priv 0))
                                    (declare (type u64 dirty0) (type u32 vdirty0 o-priv) (type u8 t1))
                                    (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                                    (setq o-priv (rec-emit-test-u32-nz t1 ,pr-mask))
                                    (rec-gpr-out rt t1)
                                    (let ((dirty-fast *rec-dirty*)
                                          (done (rec-emit-skip)))
                                      (declare (type u64 dirty-fast) (type u32 done))
                                      (rec-patch-rel32 o-priv)
                                      (rec-begin-insn)
                                      (setq *rec-dirty* dirty0 *rec-vdirty* vdirty0)
                                      (rec-emit-fallback at i insn step-addr)
                                      (setq *rec-dirty* dirty-fast *rec-vdirty* vdirty0)
                                      (rec-patch-rel32 done)))
                                  t))))
                         ((= idx ,(insn-index mtmsr-i))
                          (let ((rs (ldb (byte ,(third rs-f) ,(second rs-f)) insn)))
                            (declare (type u8 rs))
                            (if (not emit)
                                (progn (rec-count rs) (rec-need-temps 4) t)
                                (progn
                                  (setq *rec-blk-inline-flush* 1)
                                  (let* ((dirty0 *rec-dirty*) (vdirty0 *rec-vdirty*)
                                         (old (rec-temp)) (new (rec-temp)) (t1 (rec-temp)) (t2 (rec-temp))
                                         (msr-off (slot-offset isa.ppc::ppu isa.ppc::msr))
                                         (irq-addr (host-rec-also-lines-at ,irq-pending))
                                         (o-priv 0) (o-bits 0) (o-ee 0) (o-irq 0) (o-done0 0) (o-done1 0))
                                    (declare (type u64 dirty0 irq-addr) (type u8 old new t1 t2)
                                             (type u32 vdirty0 msr-off o-priv o-bits o-ee o-irq o-done0 o-done1))
                                    (rec-ctx-access 4 1 old msr-off)
                                    (rec-gc-input new rs)
                                    (setq o-priv (rec-emit-test-u32-nz old ,pr-mask))
                                    (setq o-bits (rec-emit-reg-diff-mask-nz t1 old new ,unsafe-mask))
                                    (setq o-ee (rec-emit-test-u32-nz new ,ee-mask))
                                    ;; EE = 0: no external/decrementer interrupt can become due
                                    (rec-ctx-access 4 0 new msr-off)
                                    (setq o-done0 (rec-emit-skip))
                                    ;; EE = 1: check *irq-pending*[0] before staying native
                                    (rec-patch-rel32 o-ee)
                                    (rec-mov-imm t1 0)
                                    (setq o-irq (rec-emit-code-line-check t1 0 0 irq-addr t1 t2))
                                    (rec-ctx-access 4 0 new msr-off)
                                    (setq o-done1 (rec-emit-skip))
                                    ;; Slow path: PR=1 trap, non-EE/RI bit change, or IRQ pending -> fallback exits block
                                    (rec-patch-rel32 o-priv)
                                    (rec-patch-rel32 o-bits)
                                    (rec-patch-rel32 o-irq)
                                    (rec-begin-insn)
                                    (setq *rec-dirty* dirty0 *rec-vdirty* vdirty0)
                                    (rec-emit-fallback at i insn step-addr)
                                    (setq *rec-dirty* dirty0 *rec-vdirty* vdirty0)
                                    (rec-patch-rel32 o-done0)
                                    (rec-patch-rel32 o-done1))
                                  t))))
                         (t nil))))
                   (defun rec-gc-mem (at i insn step-addr emit)
                     (declare (type u64 at step-addr) (type u32 i insn))
                     (or (rec-gc-mem-access at i insn step-addr emit)
                         ,@(when fpr-cases '((rec-gc-fpr at i insn step-addr emit)))
                         ,@(when psq-cases '((rec-gc-psq at i insn step-addr emit)))
                         ,@(when (and oea-p mtspr-i mfspr-i) '((rec-gc-spr at i insn step-addr emit)))
                         (rec-gc-msr at i insn step-addr emit)))))
               `((defun rec-gc-mem (at i insn step-addr emit)
                   (declare (type u64 at step-addr) (type u32 i insn))
                   (or (rec-gc-mem-access at i insn step-addr emit)
                       ,@(when fpr-cases '((rec-gc-fpr at i insn step-addr emit)))
                       ,@(when psq-cases '((rec-gc-psq at i insn step-addr emit)))
                       ,@(when (and oea-p mtspr-i mfspr-i) '((rec-gc-spr at i insn step-addr emit)))))))))))

(define-gc-mem-emitter)

(defmacro rec-ppu-guest (plans &key (chain t))
  "the PPU as a guest of the recompiler (guest.lisp), its plans PLANS: the PS3 HLE/MLE blocks linked (CHAIN nil:
   a host whose links are not written yet, A64's), the GameCube's linked within its event budget with inline RAM
   accesses, and PS3 LLE keyed on (pc, pa) with a per-address-space context tag and exact step position (:step-pos t)"
  (let ((decl (rec-ppc-declared-p))
        (hw (rec-hw "HW-CPU-BLOCK"))
        (gc-mem (and (rec-gc "GC-STEPS") (fboundp 'rec-emit-window-access) (not (rec-i386-p)))))
    `(progn
       ,@(when hw '((defun rec-link-pc-only-p () nil) (defun rec-link-ctx-p () t)))
       (define-rec-guest :ppu :isa ppu :prefix rec :decode ppu-decode :fetch rec-fetch
         :plans ,plans :ends-block-p ppu-ends-block-p :hook-p ppu-hook-p
         :step ppu-step-body :step-default rec-step
         :chain ,(cond (decl (and chain (not (rec-i386-p))))
                       (hw (and chain (not (rec-i386-p))))
                       (t chain))
         :no-chain-p ,(and (or decl hw) 'ppu-writes-msr-p)
         :probe ,(and chain (not hw) (not (rec-i386-p)))
         :stop-p ,(and (or decl hw) 'rec-stop-p)
         :keyed ,(and hw t)
         :step-pos ,(and (or decl hw) t)
         :link-ctx ,(and hw 'isa.ppc::link-ctx)
         :emit-mem ,(cond (hw 'rec-hw-mem) (gc-mem 'rec-gc-mem) (t nil))
         :prelink-attach ,(and decl t)
         ;; --explore's assembler (src/rec/explore.lisp): the PPU's own (src/isa/ppc/asm.lisp)
         :asm (isa.ppc::ppu-explore-asm-entries)))))

;; when the HLE is part of the build, its scheduler's step (sched-step, in
;; src/sys/ps3/lv2/sched.lisp: the ordinary instructions at pc) runs a block,
;; dropping stale blocks first when guest code went (os-code-gone: a PRX
;; unloaded or dynamic relocations patched live code)
(defmacro define-ppc-sched-step ()
  (let ((name (and (find-package :sys.ps3.lv2) (find-symbol "SCHED-STEP" :sys.ps3.lv2)))
        (insn (and (find-package :sys.ps3.lv2) (find-symbol "*SCHED-INSN*" :sys.ps3.lv2)))
        (hostp (and (find-package :sched) (find-symbol "SCHED-HOST-MODE-P" :sched)))
        (gone (and (find-package :sys.ps3.lv2) (find-symbol "OS-CODE-GONE" :sys.ps3.lv2))))
    (when name
      `(progn
         ;; a thread's slice first drops the blocks of code that went: it holds no machine
         ;; lock here, as a lookup that calls rec-room holds none
         (defun ,name (cpu max)
           (declare (type ppu cpu) (type u64 max))
           (when (/= *rec-stale* 0) (rec-drop-stale))
           (if (= *rec-enabled* 0)
               (progn (ppu-step cpu) 1)
               (let ((n (if ,(if hostp `(,hostp) nil)
                            (rec-run-until-hook cpu #xFFFFFFFFFFFFFFFF (min max #xFFFFFFFF))
                            (rec-run-one cpu #xFFFFFFFFFFFFFFFF (min max #xFFFFFFFF)))))
                 ;; a fault's report names the instruction that faulted (pc stays on it), not the
                 ;; first of the block or chain the slice took the word of
                 ,@(when insn `((unless (= (ppu-exc cpu) 0) (setq ,insn (rec-fetch (ppu-pc cpu))))))
                 n)))
         ;; LV2's OS-CODE-GONE (called from syscalls under the machine lock): the drop waits
         ;; for the next slice
         ,@(when gone
             `((defun ,gone (a size)
                 (declare (type (unsigned-byte 64) a size) (ignorable a size))
                 (rec-code-gone)
                 nil)))))))

;; PS3 PPU runtime devirtualisation (devirt.lisp, guest.lisp): declared when the PS3 loader's
;; RTTI reader (src/sys/ps3/loader/rtti.lisp) is in the build and the host emitter prices a
;; guarded exit below a plain indirect one (x86-64; not GameCube, not IA-32/A64, not standalone
;; PPU tests without the loader, and never overriding a test fold declared before ppc.lisp).
(defmacro define-ppc-devirt ()
  (let* ((pkg (find-package :sys.ps3.loader))
         (rtti (and pkg (find-symbol "PS3-RTTI" pkg)))
         (nvt (and pkg (find-symbol "PS3-RTTI-NVT" pkg)))
         (pc-bytes (getf (guest-context :ppu) :pc-bytes)))
    (when (and rtti nvt
               (not (rec-gc "GC-STEPS"))
               (not (assoc :ppu *rec-guest-devirt*))
               (macro-function 'define-rec-devirt)
               (rec-devirt-plan (list 'ps3-dv rtti pc-bytes) nil nil))
      `(progn
         (define-rec-devirt ps3-dv :isa isa.ppc::ppu :decode isa.ppc:ppu-decode :rtti ,rtti :abi ppc64-elf)
         (define-rec-guest-devirt :ppu ps3-dv ,rtti)))))

(define-ppc-devirt)

(defmacro define-ppu-blocks ()
  "the PPU's guest and its run loops, but for a machine that has its own and makes the guest after its declaration"
  (unless (rec-ppc-declared-p)
    `(progn
       (rec-ppu-guest (rec-host-tilings 'isa.ppc::ppu))
       (defhost host-code-run ((entry u32) (cpu ppu)) u32
         (rec-reference-run entry cpu))
       (defhost host-code-run-chain ((entry u32) (cpu ppu) (left u32)) u32
         (rec-reference-chain entry cpu left))
       (define-rec-run-loops :ppu :step ppu-step :step-pos ,(and (rec-hw "HW-CPU-BLOCK") t)))))

(define-ppu-blocks)

(define-ppc-sched-step)

(defmacro define-ppc-page-fault-capture ()
  "enable block.lisp's fault-map side-table and wire LV2's PAGE-FAULT-CAPTURE-REC to resolve the
   exact faulting instruction PC and live host-register-aliased GPRs on mid-block host page faults"
  (let* ((ok (and (find-package :sys.ps3.lv2) (not (build-has :rec-small))
                  (member (rec-host-key) '(:x86-64 :a64))))
         (fn (and ok (find-symbol "PAGE-FAULT-CAPTURE-REC" :sys.ps3.lv2)))
         (pc-arr (and ok (find-symbol "*PF-CTX-PC*" :sys.ps3.lv2)))
         (gpr-arr (and ok (find-symbol "*PF-CTX-GPR*" :sys.ps3.lv2))))
    (when (and fn pc-arr gpr-arr)
      `(progn
         (define-rec-fault-map)
         (defun ,fn (slot)
           (declare (type u32 slot))
           (let ((off (host-code-fault-off)))
             (declare (type u32 off))
             (unless (= off +code-full+)
               (rec-lock)
               (let ((b (rec-fm-find off)))
                 (declare (type u32 b))
                 (when (< b +rec-fm-blocks+)
                   (setf (aref ,pc-arr slot) (rec-fm-block-pc b off))
                   (let ((aat (aref *rec-fm-aat* b))
                         (an (aref *rec-fm-an* b))
                         (valid (rec-fm-block-valid b off))
                         (base (* slot 32)))
                     (declare (type u32 aat valid base) (type u8 an))
                     (dotimes (k an)
                       (let* ((pair (aref *rec-fm-alias* (+ aat k)))
                              (g (ash pair -8))
                              (r (logand pair #xFF)))
                         (declare (type u16 pair) (type u32 g r))
                         (when (and (< g 32) (logbitp g valid))
                           (setf (aref ,gpr-arr (+ base g)) (host-code-fault-reg r))))))))
               (host-rec-unlock)))
           nil)))))

(define-ppc-page-fault-capture)

;; PS3 LLE's block runner (sys.ps3.hw): blocks end at 4 KiB page boundaries and are keyed in block.lisp's
;; table on (pc, pa) so multiple user processes sharing virtual addresses stay cached simultaneously.
;; Any phys-write to a marked 256-byte XDR line bumps that page's generation, clears its line marks, and
;; queues the page for O(blocks-on-page) drop + O(in-degree) link unlinking via rec-unlink-dropped.
;; Chained exits compare (pc ^ cpu->link-ctx) against 2-way link cells within the exact DEC/HDEC budget,
;; while :step-pos passes chain->total + i to interpreted steps so mftb remains cycle-exact.
(defmacro define-hw-block ()
  (when (rec-hw "HW-CPU-BLOCK")
    (flet ((h (n) (rec-hw n)))
      (let ((n (ash 1 (rec-slot-bits)))
            (chain-ok (not (rec-i386-p))))
        `(progn
           (defhost host-code-run-wide ((entry u32) (cpu ppu)) u32
             (rec-reference-run entry cpu))
           (defhost host-code-run-chain-wide ((entry u32) (cpu ppu) (left u32)) u32
             (rec-reference-chain entry cpu left))

           (declaim (type (simple-array u64 (,n)) *rec-hw-pc* *rec-hw-pa* *rec-hw-key*)
                    (type (simple-array u32 (,n)) *rec-hw-pg-next*)
                    (type (simple-array u32 (65536)) *rec-hw-pg-head*)
                    (type (simple-array u32 (512)) *rec-hw-stale-cells*)
                    (type (simple-array u32 (2)) *rec-hw-pend-cell* *rec-hw-pend-gen*)
                    (type (simple-array u64 (4)) *rec-hw-u-gen* *rec-hw-u-ctx*)
                    (type (simple-array u64 (2)) *rec-hw-pend-key* *rec-hw-k-gen* *rec-hw-k-ctx* *rec-hw-r-gen* *rec-hw-r-ctx*)
                    (type u32 *rec-hw-ctx-next* *rec-hw-stale-n*)
                    (type u64 *rec-hw-kern-gen* *rec-hw-kern-e* *rec-hw-kern-v* *rec-hw-kern-ctx* *rec-hw-base-i*
                          *rec-hw-pa-miss*))
           (define-tls *rec-hw-base-i*)
           (defparameter *rec-hw-pc* (make-array ,n :element-type 'u64 :initial-element 0))
           (defparameter *rec-hw-pa* (make-array ,n :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
           (defparameter *rec-hw-key* (make-array ,n :element-type 'u64 :initial-element 0))
           (defparameter *rec-hw-pg-next* (make-array ,n :element-type 'u32 :initial-element 0))
           (defparameter *rec-hw-pg-head* (make-array 65536 :element-type 'u32 :initial-element 0))
           (defparameter *rec-hw-stale-cells* (make-array 512 :element-type 'u32 :initial-element 0))
           (defparameter *rec-hw-stale-n* 0)
           (defparameter *rec-hw-pend-cell* (make-array 2 :element-type 'u32 :initial-element +code-full+))
           (defparameter *rec-hw-pend-gen* (make-array 2 :element-type 'u32 :initial-element 0))
           (defparameter *rec-hw-pend-key* (make-array 2 :element-type 'u64 :initial-element 0))
           ;; by thread, and 2 on for supervisor state
           (defparameter *rec-hw-u-gen* (make-array 4 :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
           (defparameter *rec-hw-u-ctx* (make-array 4 :element-type 'u64 :initial-element 0))
           (defparameter *rec-hw-k-gen* (make-array 2 :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
           (defparameter *rec-hw-k-ctx* (make-array 2 :element-type 'u64 :initial-element 0))
           (defparameter *rec-hw-r-gen* (make-array 2 :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
           (defparameter *rec-hw-r-ctx* (make-array 2 :element-type 'u64 :initial-element 0))
           (defparameter *rec-hw-ctx-next* 2)
           (defparameter *rec-hw-kern-gen* #xFFFFFFFFFFFFFFFF)
           (defparameter *rec-hw-kern-e* 0)
           (defparameter *rec-hw-kern-v* 0)
           (defparameter *rec-hw-kern-ctx* (ash 1 40))
           (defparameter *rec-hw-base-i* 0)
           (defparameter *rec-hw-pa-miss* 0)

           (defun rec-stop-world () (,(h "HW-SMP-STOP-WORLD")) nil)
           (defun rec-resume-world () (,(h "HW-SMP-RESUME-WORLD")) nil)

           (defun rec-reset-others ()
             "clear per-page block lists and pending link cells whenever rec-reset runs (under stop-world + rec-lock)"
             (dotimes (i 65536) (setf (aref *rec-hw-pg-head* i) 0))
             (setf (aref *rec-hw-pend-cell* 0) +code-full+
                   (aref *rec-hw-pend-cell* 1) +code-full+)
             (setq *rec-hw-stale-n* 0)
             nil)

           (defun rec-hw-key (pc pa)
             "combined 64-bit block table key from virtual PC and 4 KiB physical page of PA"
             (declare (type u64 pc pa))
             (let ((h (logxor pc (wrap 64 (ash (* (ash pa -12) #xBF58476D1CE4E5B9) 2)))))
               (declare (type u64 h))
               (if (or (= h 0) (= h #xFFFFFFFFFFFFFFFF)) 4 h)))

           (defun rec-hw-alloc-ctx ()
             "allocate a fresh 20-bit link-context epoch in bits 59..40; resets code cache on wrap"
             (loop
               (rec-lock)
               (if (>= *rec-hw-ctx-next* #xFFFFE)
                   (let ((gen *rec-gen*))
                     (declare (type u32 gen))
                     (host-rec-unlock)
                     (rec-stop-world)
                     (rec-lock)
                     (when (= *rec-gen* gen)
                       (rec-reset)
                       (setq *rec-hw-ctx-next* 1
                             *rec-hw-kern-gen* #xFFFFFFFFFFFFFFFF)
                       (dotimes (j 4) (setf (aref *rec-hw-u-gen* j) #xFFFFFFFFFFFFFFFF))
                       (setf (aref *rec-hw-k-gen* 0) #xFFFFFFFFFFFFFFFF
                             (aref *rec-hw-k-gen* 1) #xFFFFFFFFFFFFFFFF
                             (aref *rec-hw-r-gen* 0) #xFFFFFFFFFFFFFFFF
                             (aref *rec-hw-r-gen* 1) #xFFFFFFFFFFFFFFFF))
                     (host-rec-unlock)
                     (rec-resume-world))
                   (let ((e *rec-hw-ctx-next*))
                     (declare (type u32 e))
                     (setq *rec-hw-ctx-next* (+ e 1))
                     (host-rec-unlock)
                     (return (ash (wrap 64 e) 40))))))

           (defun rec-hw-link-ctx (k cpu pc)
             "link-context tag (bits 59..40) for thread K's current address space and mode at PC. What a link takes for
              granted is where the address it goes on at is translated to, so a tag must die with any change of that"
             (declare (type u32 k) (type ppu cpu) (type u64 pc))
             (let* ((msr (ppu-msr cpu))
                    (ir (ldb (byte 1 5) msr))
                    (pr (ldb (byte 1 14) msr))
                    (hv (ldb (byte 1 60) msr))
                    (sf (ldb (byte 1 63) msr))
                    (e0 (aref (ppu-slb-e cpu) 0)))
               (declare (type u64 msr e0) (type u32 ir pr hv sf))
               (cond
                 ((and (= ir 1) (= pr 0) (= sf 1) (logbitp 27 e0) (= (logand (logxor pc e0) #xFFFFFFFFF0000000) 0))
                  ;; Kernel virtual mode in SLB entry 0's segment, the one slbia keeps: shared by both threads while
                  ;; they have the same entry and nothing the segment's pages hang on changed for either (kern-gen, of
                  ;; which each event moves its own thread's count, so the sum never comes back)
                  (let ((kg (ppu-kern-gen cpu)) (v0 (aref (ppu-slb-v cpu) 0)))
                    (declare (type u64 kg v0))
                    (unless (= (aref *rec-hw-k-gen* k) kg)
                      (let ((sum (wrap 64 (+ (ppu-kern-gen (aref ,(h "*THREADS*") 0))
                                             (ppu-kern-gen (aref ,(h "*THREADS*") 1)))))
                            (ctx 0))
                        (declare (type u64 sum ctx))
                        (rec-lock)
                        (when (and (= sum *rec-hw-kern-gen*) (= e0 *rec-hw-kern-e*) (= v0 *rec-hw-kern-v*))
                          (setq ctx *rec-hw-kern-ctx*))
                        (host-rec-unlock)
                        (when (= ctx 0)
                          (setq ctx (rec-hw-alloc-ctx))
                          (rec-lock)
                          (setq *rec-hw-kern-gen* sum *rec-hw-kern-e* e0 *rec-hw-kern-v* v0 *rec-hw-kern-ctx* ctx)
                          (host-rec-unlock))
                        (setf (aref *rec-hw-k-gen* k) kg
                              (aref *rec-hw-k-ctx* k) ctx)))
                    (aref *rec-hw-k-ctx* k)))
                 ((= ir 1)
                  ;; User virtual mode, 32-bit supervisor state and the kernel's other segments: unique per thread &
                  ;; SLB/HTAB generation
                  (let ((ug (logior (logand (ppu-mmu-gen cpu) #x3FFFFFFFFFFFFFFF) (ash sf 63) (ash pr 62)))
                        (j (if (= pr 1) k (+ k 2))))
                    (declare (type u64 ug) (type u32 j))
                    (unless (= (aref *rec-hw-u-gen* j) ug)
                      (setf (aref *rec-hw-u-gen* j) ug
                            (aref *rec-hw-u-ctx* j) (rec-hw-alloc-ctx)))
                    (aref *rec-hw-u-ctx* j)))
                 (t
                  ;; Real addressing mode
                  (let ((rg (logior (logand (ppu-kern-gen cpu) #x0FFFFFFFFFFFFFFF)
                                    (ash hv 60) (ash sf 61) (ash pr 62))))
                    (declare (type u64 rg))
                    (unless (= (aref *rec-hw-r-gen* k) rg)
                      (setf (aref *rec-hw-r-gen* k) rg
                            (aref *rec-hw-r-ctx* k) (rec-hw-alloc-ctx)))
                    (aref *rec-hw-r-ctx* k))))))

           (defun rec-hw-page-forget (s)
             "take slot S out of the list of its block's page, before that block is dropped alone: another page's block
              may take the slot (rec-slot), and one word chains it"
             (declare (type u32 s))
             (let* ((pg (wrap 32 (ash (logand (aref *rec-hw-pa* s) #xFFFFFFFF) -12)))
                    (at (aref *rec-hw-pg-head* pg)) (next (aref *rec-hw-pg-next* s)))
               (declare (type u32 pg at next))
               (if (= at (+ s 1))
                   (setf (aref *rec-hw-pg-head* pg) next)
                   (loop
                     (when (= at 0) (return))
                     (let ((after (aref *rec-hw-pg-next* (- at 1))))
                       (declare (type u32 after))
                       (when (= after (+ s 1))
                         (setf (aref *rec-hw-pg-next* (- at 1)) next)
                         (return))
                       (setq at after)))))
             (setf (aref *rec-hw-pg-next* s) 0)
             nil)

           (defun rec-hw-drain-dirty ()
             "drop and unlink all queued dirty 4 KiB code pages (caller holds world stopped + rec-lock)"
             (unless (= ,(h "*HW-CODE-DIRTY*") 0)
               (if (/= ,(h "*HW-DIRTY-PG-OVF*") 0)
                   (rec-reset)
                   (progn
                     (dotimes (i ,(h "*HW-DIRTY-PGN*"))
                       (let* ((pg (aref ,(h "*HW-DIRTY-PGS*") i))
                              (head (aref *rec-hw-pg-head* pg)))
                         (declare (type u32 pg head))
                         (setf (aref *rec-hw-pg-head* pg) 0)
                         (loop
                           (when (= head 0) (return))
                           (let* ((s (- head 1))
                                  (next (aref *rec-hw-pg-next* s)))
                             (declare (type u32 s next))
                             (setf (aref *rec-hw-pg-next* s) 0)
                             (rec-drop (aref *rec-hw-key* s))
                             (setq head next)))))
                     (rec-unlink-dropped)))
               (setq ,(h "*HW-CODE-DIRTY*") 0
                     ,(h "*HW-DIRTY-PGN*") 0
                     ,(h "*HW-DIRTY-PG-OVF*") 0))
             nil)

           (defun ,(h "HW-REC-SYNC-DIRTY") ()
             "called at SMP slice barrier when worker 1 is already parked: drop/unlink dirty code pages
              and recycle any SMP link cells that missed with a stale context/target"
             (when (or (/= ,(h "*HW-CODE-DIRTY*") 0) (> *rec-hw-stale-n* 0))
               (rec-lock)
               (rec-hw-drain-dirty)
               (dotimes (i *rec-hw-stale-n*)
                 (let ((c (aref *rec-hw-stale-cells* i)))
                   (declare (type u32 c))
                   (host-code-link c +code-full+ 0 0)
                   (rec-cell-detach c)))
               (setq *rec-hw-stale-n* 0)
               (host-rec-unlock))
             nil)

           (defun rec-hw-check-dirty ()
             "drop and unlink any 4 KiB pages written as code (stop-world when SMP is active)"
             (unless (= ,(h "*HW-CODE-DIRTY*") 0)
               (rec-stop-world)
               (rec-lock)
               (rec-hw-drain-dirty)
               (host-rec-unlock)
               (rec-resume-world))
             nil)

           (defun rec-hw-lookup (pc key pg tag-pa)
             "lock-free lookup of (PC, PA) block under KEY; compiles lock-free outside rec-lock and publishes
              metadata before host-rec-tag-set release under rec-lock so concurrent SMP readers never see stale data"
             (declare (type u64 pc key tag-pa) (type u32 pg))
             (let ((slot (rec-slot key)) (tag (wrap 64 (+ key 1))))
               (declare (type u32 slot) (type u64 tag))
               (when (and (= (host-rec-tag *rec-tag* slot) tag)
                          (= (aref *rec-hw-pc* slot) pc)
                          (= (aref *rec-hw-pa* slot) tag-pa))
                 (return-from rec-hw-lookup slot)))
             (loop
               (let ((gen0 (host-code-resets)) (tag (wrap 64 (+ key 1))))
                 (declare (type u32 gen0) (type u64 tag))
                 (rec-translate-compile pc)
                 (rec-lock)
                 (let* ((stale (/= (host-code-resets) gen0))
                        (s (if stale 0 (rec-slot key)))
                        (hit (and (not stale) (= (host-rec-tag *rec-tag* s) tag))))
                   (declare (type u32 s))
                   (cond
                     (stale
                      (host-rec-unlock))
                     ((and hit (= (aref *rec-hw-pc* s) pc) (= (aref *rec-hw-pa* s) tag-pa))
                      (host-rec-unlock)
                      (return s))
                     (hit
                      ;; hash collision or page-gen mismatch: drop + unlink under stop-world
                      (setq *rec-hw-pa-miss* (+ *rec-hw-pa-miss* 1))
                      (host-rec-unlock)
                      (rec-stop-world)
                      (rec-lock)
                      ;; the lock was let go: the slot is asked again
                      (let ((old (rec-slot key)))
                        (declare (type u32 old))
                        (when (= (host-rec-tag *rec-tag* old) tag) (rec-hw-page-forget old)))
                      (rec-drop key)
                      (rec-unlink-dropped)
                      (host-rec-unlock)
                      (rec-resume-world))
                     (t
                      ;; pre-write metadata into slot S before rec-commit publishes *rec-tag*[S] with release
                      (unless (rec-no-room-p *rec-pos* 0)
                        (setf (aref *rec-hw-pc* s) pc
                              (aref *rec-hw-pa* s) tag-pa
                              (aref *rec-hw-key* s) key
                              (aref *rec-hw-pg-next* s) (aref *rec-hw-pg-head* pg)
                              (aref *rec-hw-pg-head* pg) (+ s 1)))
                      (let ((r (rec-translate-commit key))
                            (gen *rec-gen*) (cause *rec-room-cause*))
                        (declare (type u32 r gen) (type u8 cause))
                        (host-rec-unlock)
                        (if (= r +rec-no-room+)
                            (rec-room gen cause)
                            (return r)))))))))

           (defun rec-hw-before (cpu pos)
             "update sys.ps3.hw:*slice-i* before an interpreted instruction inside a chained run so mftb is exact, and
              *pc-now*, the pc a device's messages name"
             (declare (type ppu cpu) (type u32 pos))
             (setq ,(h "*SLICE-I*") (+ *rec-hw-base-i* pos) ,(h "*PC-NOW*") (ppu-pc cpu))
             nil)

           (defun ,(h "HW-CPU-BLOCK") (k cpu left)
             (declare (type u32 k) (type ppu cpu) (type u64 left))
             (,(h "HW-SMP-CHECK-STOP") k)
             (rec-hw-check-dirty)
             (let* ((sf (ldb (byte 1 63) (ppu-msr cpu)))
                    (mg (ppu-mmu-gen cpu))
                    (pc (if (= sf 0) (wrap 32 (ppu-pc cpu)) (ppu-pc cpu))))
               (declare (type u32 sf) (type u64 mg pc) (ignorable mg))
               (if (or (= *rec-enabled* 0) (= pc 0) (/= (logand pc 3) 0)
                       (and (= sf 0) (>= pc #xFFFFF000)))
                   (progn (setf (aref *rec-hw-pend-cell* k) +code-full+) 0)
                   (let ((pa (,(h "HW-CODE-BLOCK-P") cpu pc)))
                     (declare (type u64 pa))
                     (if (= pa isa.ppc::+ppc64-fault+)
                         (progn (setf (aref *rec-hw-pend-cell* k) +code-full+) 0)
                         (let* ((pg (wrap 32 (ash pa -12)))
                                (gen (aref ,(h "*HW-PAGE-GEN*") pg))
                                (tag-pa (logior pa (ash (wrap 64 gen) 32)))
                                (key (rec-hw-key pc pa))
                                (hi20 (ldb (byte 20 40) pc))
                                ;; compute link-ctx BEFORE rec-hw-lookup so any ctx-wrap rec-reset happens first
                                (ctx ,(if chain-ok '(if (= hi20 0) (rec-hw-link-ctx k cpu pc) 0) 0)))
                           (declare (type u32 pg gen hi20) (type u64 tag-pa key ctx) (ignorable hi20 ctx))
                           (setq ,(h "*HW-REC-PAGE-PA*") (logand pa #xFFFFFFFFFFFFF000))
                           (let* ((slot (rec-hw-lookup pc key pg tag-pa))
                                  (n (aref *rec-len* slot)))
                             (declare (type u32 slot n))
                             (if (and (> n 0) (<= n left))
                                 ,(if chain-ok
                                      `(let* ((lkey (logxor pc ctx))
                                              (budget (if (= hi20 0) (if (> left #xFFFFFFFF) #xFFFFFFFF (wrap 32 left)) n)))
                                         (declare (type u32 budget) (type u64 lkey))
                                         (when (= hi20 0)
                                           (let ((pcell (aref *rec-hw-pend-cell* k)))
                                             (declare (type u32 pcell))
                                             (when (and (/= pcell +code-full+)
                                                        (= lkey (aref *rec-hw-pend-key* k))
                                                        (= (aref *rec-hw-pend-gen* k) *rec-gen*))
                                               (if (= ,(h "*SMP-ON*") 0)
                                                   (rec-link-fill pcell slot lkey n)
                                                   (progn
                                                     (rec-lock)
                                                     (when (= (aref *rec-hw-pend-gen* k) *rec-gen*)
                                                       (if (= (aref *rec-cell-to* pcell) 0)
                                                           (rec-link-fill pcell slot lkey n)
                                                           (when (< *rec-hw-stale-n* 512)
                                                             (setf (aref *rec-hw-stale-cells* *rec-hw-stale-n*) pcell)
                                                             (setq *rec-hw-stale-n* (+ *rec-hw-stale-n* 1)))))
                                                     (host-rec-unlock))))))
                                         (setf (aref *rec-hw-pend-cell* k) +code-full+
                                               (ppu-link-ctx cpu) ctx)
                                         (setq ,(h "*HW-MMIO-WRITTEN*") 0
                                               *rec-hw-base-i* ,(h "*SLICE-I*"))
                                         (,(h "HW-RUN-MOVE") k)
                                         (if (and (/= ,(h "*SMP-ON*") 0)
                                                  (or (/= (ppu-mmu-gen cpu) mg) (/= ,(h "*SMP-STOP-REQ*") 0)))
                                             ;; the other thread flushed this one's translations since the block was
                                             ;; looked up, or wants it to stop: what was found is not entered
                                             (progn (,(h "HW-RUN-MOVE") k) 0)
                                             (let* ((msr0 (ppu-msr cpu))
                                                    (ran (host-code-run-chain-wide (aref *rec-entry* slot) cpu budget)))
                                               (declare (type u64 msr0) (type u32 ran))
                                               (,(h "HW-RUN-MOVE") k)
                                               (when (= (ldb (byte 1 63) (ppu-msr cpu)) 0)
                                                 (setf (ppu-pc cpu) (wrap 32 (ppu-pc cpu))))
                                               (host-rec-count-add +rec-count-entered+ 1)
                                               (when (> ran n) (host-rec-count-add +rec-count-linked+ 1))
                                               (host-rec-count-add +rec-count-ran+ ran)
                                               (host-rec-count-add +rec-count-ran-native+ (host-code-chain-native))
                                               (let ((lcell (host-code-last-cell))
                                                     (npc (ppu-pc cpu)))
                                                 (declare (type u32 lcell) (type u64 npc))
                                                 (when (and (/= lcell +code-full+)
                                                            (= hi20 0)
                                                            (= (ldb (byte 20 40) npc) 0)
                                                            (= (ppu-exc cpu) 0)
                                                            ;; else HW-KICK ended the run: its last cell is right
                                                            (= (ppu-link-ctx cpu) ctx)
                                                            (= ,(h "*HW-MMIO-WRITTEN*") 0)
                                                            (= ,(h "*HW-CODE-DIRTY*") 0)
                                                            (= (logand (logxor msr0 (ppu-msr cpu)) #x9000000000004020)
                                                               0))
                                                   (setf (aref *rec-hw-pend-cell* k) lcell
                                                         (aref *rec-hw-pend-key* k) (logxor npc ctx)
                                                         (aref *rec-hw-pend-gen* k) *rec-gen*)))
                                               ran)))
                                      `(progn
                                         (setq ,(h "*HW-MMIO-WRITTEN*") 0
                                               *rec-hw-base-i* ,(h "*SLICE-I*")
                                               *rec-entered* (+ *rec-entered* 1))
                                         (,(h "HW-RUN-MOVE") k)
                                         (if (and (/= ,(h "*SMP-ON*") 0) (/= (ppu-mmu-gen cpu) mg))
                                             (progn (,(h "HW-RUN-MOVE") k) 0)
                                             (let ((ran (host-code-run-wide (aref *rec-entry* slot) cpu)))
                                               (declare (type u32 ran))
                                               (,(h "HW-RUN-MOVE") k)
                                               (when (= (ldb (byte 1 63) (ppu-msr cpu)) 0)
                                                 (setf (ppu-pc cpu) (wrap 32 (ppu-pc cpu))))
                                               (rec-count-run slot ran)
                                               ran))))
                                 (progn (setf (aref *rec-hw-pend-cell* k) +code-full+) 0)))))))))

           (defun ,(h "HW-CPU-BLOCK-SAY") ()
             (when (>= ,(find-symbol "*FMT-VERBOSE*" :lib) 1)
               (host-write-string "run: code lines written ") (host-write-udec ,(h "*HW-CODE-WRITES*"))
               (host-write-string ", page/gen remaps ") (host-write-udec *rec-hw-pa-miss*)
               (host-write-string ", chained runs ") (host-write-udec (rec-linked))
               (host-write-string ", cells unlinked ") (host-write-udec *rec-unlinked*)
               (host-newline)
               (host-write-string "run: flushes of both threads' TLBs ")
               (host-write-udec (+ (aref ,(h "*HW-FLUSHES*") 0) (aref ,(h "*HW-FLUSHES*") 1)))
               (host-write-string ", those that waited for the other thread's run ")
               (host-write-udec (+ (aref ,(h "*HW-FLUSH-WAITS*") 0) (aref ,(h "*HW-FLUSH-WAITS*") 1)))
               (host-newline))
             nil))))))

;; a program that writes its own code says so by icbi, a line at a time (branch.lisp, CODE-LINE-GONE)
(defmacro define-ppc-icache ()
  ;; a machine with its bus under the fetches watches the stores to its code itself: its icbi calls nothing
  (unless (or (rec-ppc-declared-p) (rec-hw "HW-CPU-BLOCK"))
    `(progn
       (define-rec-lines-gone ,(model-prop (isa-model 'ppu) :cache-line) 4)
       (defun isa.ppc::code-line-gone (ea)
         (declare (type (unsigned-byte 64) ea))
         (unless (= *rec-enabled* 0) (rec-code-line-gone ea))
         (if (= *rec-stale* 0) 0 1)))))
(define-ppc-icache)

(define-hw-block)
