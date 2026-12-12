;;;; mem.lisp - Fujitsu FR-V integer, FP, coprocessor load/store, atomic SWAP, cache, TLB and barrier semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

;;; ---- helper macros for integer / FP / coprocessor loads and stores --------

(defmacro def-frv-ld-g (name size signed-p mode)
  `(deffrv ,name (:doc "Integer load")
     (declare (ignore p))
     (let ((do-it ,(if (member mode '(:cond :cond-u)) '(frv-cond-ok-p cpu cci cnd) t)))
       (when do-it
         (let ((ea (wrap 32 (+ (frv-gr-read cpu gri)
                               ,(if (eq mode :imm) '(wrap 32 (frv-sext32 d12 12)) '(frv-gr-read cpu grj))))))
           ,(case size
              (1 `(frv-gr-write cpu grk ,(if signed-p '(wrap 32 (frv-sext32 (mem 8 ea) 8)) '(mem 8 ea))))
              (2 `(frv-gr-write cpu grk ,(if signed-p '(wrap 32 (frv-sext32 (mem 16 ea) 16)) '(mem 16 ea))))
              (4 `(frv-gr-write cpu grk (mem 32 ea)))
              (8 `(let ((k (logand grk 62)))
                    (frv-gr-write cpu k (mem 32 ea))
                    (frv-gr-write cpu (+ k 1) (mem 32 (wrap 32 (+ ea 4))))))
              (16 `(let ((k (logand grk 60)))
                     (dotimes (j 4) (frv-gr-write cpu (+ k j) (mem 32 (wrap 32 (+ ea (ash j 2)))))))))
           ,(when (member mode '(:upd :cond-u))
              '(frv-gr-write cpu gri ea)))))))

(defmacro def-frv-st-g (name size mode)
  `(deffrv ,name (:doc "Integer store")
     (declare (ignore p))
     (let ((do-it ,(if (member mode '(:cond :cond-u)) '(frv-cond-ok-p cpu cci cnd) t)))
       (when do-it
         (let ((ea (wrap 32 (+ (frv-gr-read cpu gri)
                               ,(if (eq mode :imm) '(wrap 32 (frv-sext32 d12 12)) '(frv-gr-read cpu grj))))))
           ,(case size
              (1 '(set-mem 8 ea (logand (frv-gr-read cpu grk) #xFF)))
              (2 '(set-mem 16 ea (logand (frv-gr-read cpu grk) #xFFFF)))
              (4 '(set-mem 32 ea (frv-gr-read cpu grk)))
              (8 '(let ((k (logand grk 62)))
                    (set-mem 32 ea (frv-gr-read cpu k))
                    (set-mem 32 (wrap 32 (+ ea 4)) (frv-gr-read cpu (+ k 1)))))
              (16 '(let ((k (logand grk 60)))
                     (dotimes (j 4) (set-mem 32 (wrap 32 (+ ea (ash j 2))) (frv-gr-read cpu (+ k j)))))))
           ,(when (member mode '(:upd :cond-u))
              '(frv-gr-write cpu gri ea)))))))

(defmacro def-frv-ld-f (name size mode)
  `(deffrv ,name (:doc "FP/Media load")
     (declare (ignore p))
     (let ((do-it ,(if (member mode '(:cond :cond-u)) '(frv-cond-ok-p cpu cci cnd) t)))
       (when do-it
         (let ((ea (wrap 32 (+ (frv-gr-read cpu gri)
                               ,(if (eq mode :imm) '(wrap 32 (frv-sext32 d12 12)) '(frv-gr-read cpu grj))))))
           ,(case size
              (1 '(frv-fr-write cpu frk (mem 8 ea)))
              (2 '(frv-fr-write cpu frk (mem 16 ea)))
              (4 '(frv-fr-write cpu frk (mem 32 ea)))
              (8 '(let ((k (logand frk 62)))
                    (frv-fr-write cpu k (mem 32 ea))
                    (frv-fr-write cpu (+ k 1) (mem 32 (wrap 32 (+ ea 4))))))
              (16 '(let ((k (logand frk 60)))
                     (dotimes (j 4) (frv-fr-write cpu (+ k j) (mem 32 (wrap 32 (+ ea (ash j 2)))))))))
           ,(when (member mode '(:upd :cond-u))
              '(frv-gr-write cpu gri ea)))))))

(defmacro def-frv-st-f (name size mode)
  `(deffrv ,name (:doc "FP/Media store")
     (declare (ignore p))
     (let ((do-it ,(if (member mode '(:cond :cond-u)) '(frv-cond-ok-p cpu cci cnd) t)))
       (when do-it
         (let ((ea (wrap 32 (+ (frv-gr-read cpu gri)
                               ,(if (eq mode :imm) '(wrap 32 (frv-sext32 d12 12)) '(frv-gr-read cpu grj))))))
           ,(case size
              (1 '(set-mem 8 ea (logand (frv-fr-read cpu frk) #xFF)))
              (2 '(set-mem 16 ea (logand (frv-fr-read cpu frk) #xFFFF)))
              (4 '(set-mem 32 ea (frv-fr-read cpu frk)))
              (8 '(let ((k (logand frk 62)))
                    (set-mem 32 ea (frv-fr-read cpu k))
                    (set-mem 32 (wrap 32 (+ ea 4)) (frv-fr-read cpu (+ k 1)))))
              (16 '(let ((k (logand frk 60)))
                     (dotimes (j 4) (set-mem 32 (wrap 32 (+ ea (ash j 2))) (frv-fr-read cpu (+ k j)))))))
           ,(when (member mode '(:upd :cond-u))
              '(frv-gr-write cpu gri ea)))))))

(defmacro def-frv-ld-c (name size upd-p)
  `(deffrv ,name (:doc "Coprocessor load")
     (declare (ignore p))
     (let ((ea (wrap 32 (+ (frv-gr-read cpu gri) (frv-gr-read cpu grj)))))
       ,(case size
          (4 '(setf (aref (frv-cpr cpu) (logand cprk 63)) (mem 32 ea)))
          (8 '(let ((k (logand cprk 62)))
                (setf (aref (frv-cpr cpu) k) (mem 32 ea)
                      (aref (frv-cpr cpu) (+ k 1)) (mem 32 (wrap 32 (+ ea 4))))))
          (16 '(let ((k (logand cprk 60)))
                 (dotimes (j 4) (setf (aref (frv-cpr cpu) (+ k j)) (mem 32 (wrap 32 (+ ea (ash j 2)))))))))
       ,(when upd-p '(frv-gr-write cpu gri ea)))))

(defmacro def-frv-st-c (name size upd-p)
  `(deffrv ,name (:doc "Coprocessor store")
     (declare (ignore p))
     (let ((ea (wrap 32 (+ (frv-gr-read cpu gri) (frv-gr-read cpu grj)))))
       ,(case size
          (4 '(set-mem 32 ea (aref (frv-cpr cpu) (logand cprk 63))))
          (8 '(let ((k (logand cprk 62)))
                (set-mem 32 ea (aref (frv-cpr cpu) k))
                (set-mem 32 (wrap 32 (+ ea 4)) (aref (frv-cpr cpu) (+ k 1)))))
          (16 '(let ((k (logand cprk 60)))
                 (dotimes (j 4) (set-mem 32 (wrap 32 (+ ea (ash j 2))) (aref (frv-cpr cpu) (+ k j)))))))
       ,(when upd-p '(frv-gr-write cpu gri ea)))))

;;; ---- Integer loads (base, non-faulting, update, immediate, conditional) ---

(def-frv-ld-g ldsb 1 t :reg)    (def-frv-ld-g ldub 1 nil :reg)
(def-frv-ld-g ldsh 2 t :reg)    (def-frv-ld-g lduh 2 nil :reg)
(def-frv-ld-g ld   4 nil :reg)  (def-frv-ld-g ldd  8 nil :reg)  (def-frv-ld-g ldq  16 nil :reg)
(def-frv-ld-g nldsb 1 t :reg)   (def-frv-ld-g nldub 1 nil :reg)
(def-frv-ld-g nldsh 2 t :reg)   (def-frv-ld-g nlduh 2 nil :reg)
(def-frv-ld-g nld   4 nil :reg) (def-frv-ld-g nldd  8 nil :reg) (def-frv-ld-g nldq  16 nil :reg)

(def-frv-ld-g ldsbu 1 t :upd)   (def-frv-ld-g ldubu 1 nil :upd)
(def-frv-ld-g ldshu 2 t :upd)   (def-frv-ld-g lduhu 2 nil :upd)
(def-frv-ld-g ldu   4 nil :upd) (def-frv-ld-g lddu  8 nil :upd) (def-frv-ld-g ldqu  16 nil :upd)
(def-frv-ld-g nldsbu 1 t :upd)  (def-frv-ld-g nldubu 1 nil :upd)
(def-frv-ld-g nldshu 2 t :upd)  (def-frv-ld-g nlduhu 2 nil :upd)
(def-frv-ld-g nldu   4 nil :upd)(def-frv-ld-g nlddu  8 nil :upd)(def-frv-ld-g nldqu  16 nil :upd)

(def-frv-ld-g ldsbi 1 t :imm)   (def-frv-ld-g ldubi 1 nil :imm)
(def-frv-ld-g ldshi 2 t :imm)   (def-frv-ld-g lduhi 2 nil :imm)
(def-frv-ld-g ldi   4 nil :imm) (def-frv-ld-g lddi  8 nil :imm) (def-frv-ld-g ldqi  16 nil :imm)
(def-frv-ld-g nldsbi 1 t :imm)  (def-frv-ld-g nldubi 1 nil :imm)
(def-frv-ld-g nldshi 2 t :imm)  (def-frv-ld-g nlduhi 2 nil :imm)
(def-frv-ld-g nldi   4 nil :imm)(def-frv-ld-g nlddi  8 nil :imm)

(def-frv-ld-g cldsb 1 t :cond)  (def-frv-ld-g cldub 1 nil :cond)
(def-frv-ld-g cldsh 2 t :cond)  (def-frv-ld-g clduh 2 nil :cond)
(def-frv-ld-g cld   4 nil :cond)(def-frv-ld-g cldd  8 nil :cond)(def-frv-ld-g cldq  16 nil :cond)
(def-frv-ld-g cldsbu 1 t :cond-u)  (def-frv-ld-g cldubu 1 nil :cond-u)
(def-frv-ld-g cldshu 2 t :cond-u)  (def-frv-ld-g clduhu 2 nil :cond-u)
(def-frv-ld-g cldu   4 nil :cond-u)(def-frv-ld-g clddu  8 nil :cond-u)(def-frv-ld-g cldqu 16 nil :cond-u)

;;; ---- Integer stores -------------------------------------------------------

(def-frv-st-g stb 1 :reg)  (def-frv-st-g sth 2 :reg)  (def-frv-st-g st  4 :reg)  (def-frv-st-g std  8 :reg)  (def-frv-st-g stq  16 :reg)
(def-frv-st-g stbu 1 :upd) (def-frv-st-g sthu 2 :upd) (def-frv-st-g stu 4 :upd)  (def-frv-st-g stdu 8 :upd)  (def-frv-st-g stqu 16 :upd)
(def-frv-st-g stbi 1 :imm) (def-frv-st-g sthi 2 :imm) (def-frv-st-g sti 4 :imm)  (def-frv-st-g stdi 8 :imm)  (def-frv-st-g stqi 16 :imm)
(def-frv-st-g cstb 1 :cond)(def-frv-st-g csth 2 :cond)(def-frv-st-g cst 4 :cond) (def-frv-st-g cstd 8 :cond) (def-frv-st-g cstq 16 :cond)
(def-frv-st-g cstbu 1 :cond-u)(def-frv-st-g csthu 2 :cond-u)(def-frv-st-g cstu 4 :cond-u)(def-frv-st-g cstdu 8 :cond-u)

;;; ---- FP/Media loads & stores ----------------------------------------------

(def-frv-ld-f ldbf 1 :reg)   (def-frv-ld-f ldhf 2 :reg)   (def-frv-ld-f ldf 4 :reg)   (def-frv-ld-f lddf 8 :reg)   (def-frv-ld-f ldqf 16 :reg)
(def-frv-ld-f nldbf 1 :reg)  (def-frv-ld-f nldhf 2 :reg)  (def-frv-ld-f nldf 4 :reg)  (def-frv-ld-f nlddf 8 :reg)  (def-frv-ld-f nldqf 16 :reg)
(def-frv-ld-f ldbfu 1 :upd)  (def-frv-ld-f ldhfu 2 :upd)  (def-frv-ld-f ldfu 4 :upd)  (def-frv-ld-f lddfu 8 :upd)  (def-frv-ld-f ldqfu 16 :upd)
(def-frv-ld-f nldbfu 1 :upd) (def-frv-ld-f nldhfu 2 :upd) (def-frv-ld-f nldfu 4 :upd) (def-frv-ld-f nlddfu 8 :upd) (def-frv-ld-f nldqfu 16 :upd)
(def-frv-ld-f ldbfi 1 :imm)  (def-frv-ld-f ldhfi 2 :imm)  (def-frv-ld-f ldfi 4 :imm)  (def-frv-ld-f lddfi 8 :imm)  (def-frv-ld-f ldqfi 16 :imm)
(def-frv-ld-f nldbfi 1 :imm) (def-frv-ld-f nldhfi 2 :imm) (def-frv-ld-f nldfi 4 :imm) (def-frv-ld-f nlddfi 8 :imm) (def-frv-ld-f nldqfi 16 :imm)
(def-frv-ld-f cldbf 1 :cond) (def-frv-ld-f cldhf 2 :cond) (def-frv-ld-f cldf 4 :cond) (def-frv-ld-f clddf 8 :cond)
(def-frv-ld-f cldbfu 1 :cond-u)(def-frv-ld-f cldhfu 2 :cond-u)(def-frv-ld-f cldfu 4 :cond-u)(def-frv-ld-f clddfu 8 :cond-u)

(def-frv-st-f stbf 1 :reg)   (def-frv-st-f sthf 2 :reg)   (def-frv-st-f stf 4 :reg)   (def-frv-st-f stdf 8 :reg)   (def-frv-st-f stqf 16 :reg)
(def-frv-st-f stbfu 1 :upd)  (def-frv-st-f sthfu 2 :upd)  (def-frv-st-f stfu 4 :upd)  (def-frv-st-f stdfu 8 :upd)  (def-frv-st-f stqfu 16 :upd)
(def-frv-st-f stbfi 1 :imm)  (def-frv-st-f sthfi 2 :imm)  (def-frv-st-f stfi 4 :imm)  (def-frv-st-f stdfi 8 :imm)  (def-frv-st-f stqfi 16 :imm)
(def-frv-st-f cstbf 1 :cond) (def-frv-st-f csthf 2 :cond) (def-frv-st-f cstf 4 :cond) (def-frv-st-f cstdf 8 :cond)
(def-frv-st-f cstbfu 1 :cond-u)(def-frv-st-f csthfu 2 :cond-u)(def-frv-st-f cstfu 4 :cond-u)(def-frv-st-f cstdfu 8 :cond-u)

;;; ---- Coprocessor loads & stores -------------------------------------------

(def-frv-ld-c ldc 4 nil)  (def-frv-ld-c lddc 8 nil)  (def-frv-ld-c ldqc 16 nil)
(def-frv-ld-c ldcu 4 t)   (def-frv-ld-c lddcu 8 t)   (def-frv-ld-c ldqcu 16 t)
(def-frv-st-c stc 4 nil)  (def-frv-st-c stdc 8 nil)  (def-frv-st-c stqc 16 nil)
(def-frv-st-c stcu 4 t)   (def-frv-st-c stdcu 8 t)   (def-frv-st-c stqcu 16 t)

;;; ---- Atomic SWAP / SWAPI / CSWAP ------------------------------------------

(deffrv swap (:doc "Atomic memory-register word swap")
  (declare (ignore p))
  (let* ((ea (wrap 32 (+ (frv-gr-read cpu gri) (frv-gr-read cpu grj))))
         (old (mem 32 ea)))
    (set-mem 32 ea (frv-gr-read cpu grk))
    (frv-gr-write cpu grk old)))

(deffrv swapi (:doc "Atomic memory-register word swap with 12-bit offset")
  (declare (ignore p))
  (let* ((ea (wrap 32 (+ (frv-gr-read cpu gri) (wrap 32 (frv-sext32 d12 12)))))
         (old (mem 32 ea)))
    (set-mem 32 ea (frv-gr-read cpu grk))
    (frv-gr-write cpu grk old)))

(deffrv cswap (:doc "Conditional atomic word swap")
  (declare (ignore p))
  (when (frv-cond-ok-p cpu cci cnd)
    (let* ((ea (wrap 32 (+ (frv-gr-read cpu gri) (frv-gr-read cpu grj))))
           (old (mem 32 ea)))
      (set-mem 32 ea (frv-gr-read cpu grk))
      (frv-gr-write cpu grk old))))

;;; ---- Cache, TLB, barrier, non-excepting commit/clear, coprocessor ---------

(defmacro def-frv-noop-mem (name &rest ignores)
  `(deffrv ,name (:doc "Cache/TLB/barrier/coprocessor maintenance")
     (declare (ignore p ,@ignores))
     nil))

(def-frv-noop-mem bar)    (def-frv-noop-mem membar)
(def-frv-noop-mem ici gri grj)   (def-frv-noop-mem dci gri grj)   (def-frv-noop-mem dcf gri grj)
(def-frv-noop-mem icei ae gri grj)(def-frv-noop-mem dcei ae gri grj)(def-frv-noop-mem dcef ae gri grj)
(def-frv-noop-mem icpl lock gri grj)(def-frv-noop-mem dcpl lock gri grj)
(def-frv-noop-mem icul gri)      (def-frv-noop-mem dcul gri)
(def-frv-noop-mem itlbi gri grj) (def-frv-noop-mem dtlbi gri grj)
(def-frv-noop-mem witlb grk gri grj)(def-frv-noop-mem wdtlb grk gri grj)
(def-frv-noop-mem tlbpr tlbpropx tlbprl gri grj)
(def-frv-noop-mem cop1 cprk cpri s6 cprj) (def-frv-noop-mem cop2 cprk cpri s6 cprj)

(deffrv lrai (:doc "Load real address (instruction): identity map in flat memory")
  (declare (ignore p lrae lrad lras))
  (frv-gr-write cpu grk (frv-gr-read cpu gri)))

(deffrv lrad (:doc "Load real address (data): identity map in flat memory")
  (declare (ignore p lrae lrad lras))
  (frv-gr-write cpu grk (frv-gr-read cpu gri)))

(deffrv clrgr (:doc "Clear non-excepting deferred error for GRk")
  (declare (ignore p))
  (if (< grk 32)
      (setf (frv-gner0 cpu) (logand (frv-gner0 cpu) (logxor #xFFFFFFFF (ash 1 grk))))
      (setf (frv-gner1 cpu) (logand (frv-gner1 cpu) (logxor #xFFFFFFFF (ash 1 (- grk 32)))))))

(deffrv clrfr (:doc "Clear non-excepting deferred error for FRk")
  (declare (ignore p))
  (if (< frk 32)
      (setf (frv-fner0 cpu) (logand (frv-fner0 cpu) (logxor #xFFFFFFFF (ash 1 frk))))
      (setf (frv-fner1 cpu) (logand (frv-fner1 cpu) (logxor #xFFFFFFFF (ash 1 (- frk 32)))))))

(deffrv clrga (:doc "Clear all GR non-excepting error flags")
  (declare (ignore p))
  (setf (frv-gner0 cpu) 0 (frv-gner1 cpu) 0))

(deffrv clrfa (:doc "Clear all FR non-excepting error flags")
  (declare (ignore p))
  (setf (frv-fner0 cpu) 0 (frv-fner1 cpu) 0))

(deffrv commitgr (:doc "Commit GRk non-excepting deferred error")
  (declare (ignore p))
  (let ((bit (if (< grk 32)
                 (logand (ash (frv-gner0 cpu) (- grk)) 1)
                 (logand (ash (frv-gner1 cpu) (- (- grk 32))) 1))))
    (when (/= bit 0) (raise :trap))))

(deffrv commitfr (:doc "Commit FRk non-excepting deferred error")
  (declare (ignore p))
  (let ((bit (if (< frk 32)
                 (logand (ash (frv-fner0 cpu) (- frk)) 1)
                 (logand (ash (frv-fner1 cpu) (- (- frk 32))) 1))))
    (when (/= bit 0) (raise :trap))))

(deffrv commitga (:doc "Commit all GR non-excepting deferred errors")
  (declare (ignore p))
  (when (or (/= (frv-gner0 cpu) 0) (/= (frv-gner1 cpu) 0)) (raise :trap)))

(deffrv commitfa (:doc "Commit all FR non-excepting deferred errors")
  (declare (ignore p))
  (when (or (/= (frv-fner0 cpu) 0) (/= (frv-fner1 cpu) 0)) (raise :trap)))
