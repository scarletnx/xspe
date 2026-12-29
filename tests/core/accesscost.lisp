;;;; accesscost.lisp - DEFINE-ACCESS-COSTS (:regions, :fixed, :pipeline), evaluated and lowered.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;;; ---- 1. :regions mode (waitstate-table access costs) -----------------------------------------------

(declaim (type u32 *ac-changed*))
(defparameter *ac-changed* 0)

(define-access-costs :regions :key :ac-regions
  :set (ac-wait-set v)
  :on-change (setq *ac-changed* (wrap 32 (+ *ac-changed* 1)))
  :entries
  (((0) :bus 32 :first 0               :next 0)
   ((1) :bus 16 :first 2               :next 2)
   ((2) :bus 16 :first (0 2 (4 3 2 8)) :next (2 1 (2 1)) :window #x1000)
   ((3) :bus 32 :first (0 2 (4 3 2 8)) :next (0 2 (4 3 2 8)))))

;;; ---- 2. :fixed mode with :charge-fn ----------------------------------------------------------------

(defconstant +ac-bus-clocks+ 12)
(declaim (type u64 *ac-bus-now*))
(defparameter *ac-bus-now* 0)

(defun ac-bus-charge (clocks)
  (declare (type u64 clocks))
  (setq *ac-bus-now* (wrap 64 (+ *ac-bus-now* clocks)))
  nil)

(define-access-costs :fixed :key :ac-bus
  :cycles +ac-bus-clocks+
  :charge-fn ac-bus-charge)

;;; ---- 3. :fixed mode with :clock and :after ---------------------------------------------------------

(defstruct (ac-cpu (:conc-name ac-cpu-))
  (cycles 0 :type u64)
  (r 0 :type u8))

(declaim (type ac-cpu *ac-cpu*))
(defparameter *ac-cpu* (make-ac-cpu))

(define-access-costs :fixed :key :ac-reg
  :cycles 4
  :clock (ac-cpu-cycles cpu)
  :after (let ((r (ac-cpu-r cpu)))
           (declare (type u8 r))
           (setf (ac-cpu-r cpu) (logior (logand r #x80) (logand (+ r n) #x7F)))))

;;; ---- 4. :pipeline mode (fetch / load / busy units + generated charge fn + derived :waits) ---------

(declaim (type u64 *ac-pipe-now* *ac-mul-free* *ac-cop-free*)
         (type u32 *ac-pipe-cpi* *ac-fetch* *ac-data* *ac-word*))
(defparameter *ac-pipe-now* 0)
(defparameter *ac-pipe-cpi* 0)
(defparameter *ac-fetch* 1)
(defparameter *ac-data* 0)
(defparameter *ac-word* 0)
(defparameter *ac-mul-free* 0)
(defparameter *ac-cop-free* 0)

(defun ac-fetch (a p) (declare (type u32 a p) (ignore a p)) 1)
(defun ac-fetch-run (a p n) (declare (type u32 a p n) (ignore a p n)) 1)
(defun ac-fetch-line (a p n) (declare (type u32 a p n) (ignore a p)) (logior (ash n 9) 256 1))
(defun ac-reads-mul (w) (declare (type u32 w)) (if (= w 2) 1 0))
(defun ac-reads-cop (w) (declare (type u32 w)) (if (= w 4) 1 0))
(defun ac-mul-busy (w) (declare (type u32 w)) (if (= w 1) 10 0))
(defun ac-cop-busy (w) (declare (type u32 w)) (if (= w 3) 18 0))

(define-access-costs :pipeline :key :ac-pipe
  :clock *ac-pipe-now*
  :each *ac-pipe-cpi*
  :record (*ac-fetch* *ac-data* *ac-word*)
  :fetch (:one ac-fetch :run ac-fetch-run :most 7 :line ac-fetch-line)
  :load 6
  :units ((mul :free *ac-mul-free* :max 10 :wait ac-reads-mul :busy (ac-mul-busy w))
          (cop :free *ac-cop-free* :max 18 :wait ac-reads-cop :busy (ac-cop-busy w)))
  :charge (ac-pipe-charge (cpu ac-cpu)))

(defmacro capture-costs-ok (&key costs)
  (let ((load (getf costs :load))
        (waits (getf costs :waits))
        (fetch (getf costs :fetch)))
    (if (and (eql load 6)
             (eql (car waits) 19)
             (= (length (cdr waits)) 2)
             (eql (third fetch) 7))
        1
        0)))

(defun ac-check-spec ()
  "compile-time WITH-ACCESS-COSTS derivation: load=6, derived waits max = 1+max(10,18)=19, 2 preds, fetch most=7"
  (with-access-costs (:ac-pipe :one ac-fetch :next-event *ac-pipe-now*)
    (capture-costs-ok :costs :access-costs)))

(defun ac-say (tag v)
  (declare (type u32 tag) (type u64 v))
  (host-write-udec tag)
  (host-write-string " ")
  (host-write-udec v)
  (host-newline)
  nil)

(define-entry main "main" ()
  ;; 1. Regions: default v=0 (first=4, next=2) then v=5 (first=3, next=1)
  (ac-wait-set 0)
  (ac-say 1 *ac-changed*)
  (ac-say 2 (access-cycles 0 32 #x0000 0))           ; 32-bit 0/0 -> 1
  (ac-say 3 (access-cycles 1 16 #x0000 0))           ; 16-bit 2/2 -> 3
  (ac-say 4 (access-cycles 1 32 #x0000 0))           ; 16-bit 2/2 word -> 6
  (ac-say 5 (access-cycles 2 16 #x2000 1))           ; window boundary -> non-seq = 5
  (ac-say 6 (access-cycles 2 16 #x2002 1))           ; in-window seq -> 3
  (ac-say 7 (access-cycles 2 32 #x2000 0))           ; word non-seq: 1+4 + 1+2 = 8
  (ac-say 8 (access-cycles-in-window 2 32))          ; word in-window seq: 2*(2+1) = 6
  (ac-wait-set 5)
  (ac-say 9 *ac-changed*)
  (ac-say 10 (access-cycles 2 16 #x2000 1))          ; boundary non-seq: 1+3 = 4
  (ac-say 11 (access-cycles 2 16 #x2002 1))          ; in-window seq: 1+1 = 2
  (ac-say 12 (access-cycles 2 32 #x2002 1))          ; word seq: 2*(1+1) = 4
  (ac-say 13 (access-cycles 3 32 #x0000 0))          ; 32-bit first=3 -> 4

  ;; 2. Fixed with :charge-fn
  (ac-say 20 (access-cost-step :ac-bus))
  (let ((dummy *ac-cpu*)
        (n 5))
    (declare (type ac-cpu dummy) (type u32 n))
    (access-cost-charge :ac-bus n dummy)             ; 5 * 12 = 60
    (ac-say 21 *ac-bus-now*)
    (access-cost-idle :ac-bus *ac-bus-now* 100)      ; +40 -> 100
    (ac-say 22 *ac-bus-now*)
    (access-cost-idle :ac-bus *ac-bus-now* 105)      ; max(12, 5) = +12 -> 112
    (ac-say 23 *ac-bus-now*)

    ;; 3. Fixed with :clock + :after
    (setf (ac-cpu-cycles dummy) 1000 (ac-cpu-r dummy) #xFD)
    (let ((k 7))
      (declare (type u32 k))
      (access-cost-charge :ac-reg k dummy)           ; cycles += 28 -> 1028; r = 0x80 | ((0x7D+7)&0x7F) = 0x84
      (ac-say 30 (access-cost-step :ac-reg))
      (ac-say 31 (ac-cpu-cycles dummy))
      (ac-say 32 (ac-cpu-r dummy)))

    ;; 4. Pipeline with busy units + CPI override + derived :waits bound
    (ac-say 40 (ac-check-spec))
    (setq *ac-pipe-now* 100 *ac-pipe-cpi* 0 *ac-mul-free* 0 *ac-cop-free* 0)
    (setq *ac-fetch* 1 *ac-data* 6 *ac-word* 0)
    (ac-pipe-charge dummy)                           ; +1+6 = 107
    (ac-say 41 *ac-pipe-now*)
    (setq *ac-fetch* 1 *ac-data* 0 *ac-word* 1)      ; start mul (busy 10): at=107, free=107+1+10=118, now=108
    (ac-pipe-charge dummy)
    (ac-say 42 *ac-pipe-now*)
    (ac-say 43 *ac-mul-free*)
    (setq *ac-fetch* 1 *ac-data* 0 *ac-word* 0)      ; 1 plain insn: now=109
    (ac-pipe-charge dummy)
    (setq *ac-fetch* 1 *ac-data* 0 *ac-word* 2)      ; read mul: at=109, wait=118-109=9, now=109+1+9=119
    (ac-pipe-charge dummy)
    (ac-say 44 *ac-pipe-now*)
    (setq *ac-fetch* 2 *ac-data* 0 *ac-word* 3)      ; start cop (busy 18): at=120, free=120+1+18=139, now=121
    (ac-pipe-charge dummy)
    (ac-say 45 *ac-cop-free*)
    (setq *ac-pipe-cpi* 3 *ac-fetch* 7 *ac-data* 6 *ac-word* 4)
    (ac-pipe-charge dummy)                           ; CPI override: now=121+3=124
    (ac-say 46 *ac-pipe-now*))
  0)
