;;;; packet.lisp - the Hexagon packet: fetch and decode, slots, .new producers, the execution order, the commit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A step runs one packet. The rules are QEMU's decode.c and translate.c
;;;; [QEMUHEX] (decode_packet and the functions it calls), which follow
;;;; the Hexagon V73 PRM [HEXV73PRM] 3.3, 10.3-10.10:
;;;;
;;;; 1 Fetch. Words at pc, at most four. A word's parse bits (15-14) say
;;;;   the end: 11 the last word, 00 a duplex (the last word too), 10 or 01
;;;;   not the last. A packet without an end in four words is invalid.
;;;; 2 Decode. A word is a 32-bit instruction (vNN-decode), an extender
;;;;   (A4_ext: its 26 bits above 6 zero bits are the next instruction's
;;;;   constant, ext with extv 1), or a duplex: the duplex class (bits
;;;;   31-29 and 13) names the groups of its two sub-instructions, bits
;;;;   28-16 the slot 1 one and 12-0 the slot 0 one, the slot 1 one first
;;;;   (vNN-sub-decode, a 16-bit word: the group in bits 15-13).
;;;; 3 Endloop. Parse bits 10 in word 0 end loop 0, in word 1 loop 1; with
;;;;   two words only word 0's count. The endloop is an entry after the
;;;;   others.
;;;; 4 Slots. Counted down from 3, each instruction to the highest slot
;;;;   left that its class allows; then, from the last instruction back,
;;;;   the first memory instruction to slot 0 and the others to slot 1, the
;;;;   last sub-instruction to slot 0 and the other to slot 1; slot 1 used
;;;;   without slot 0 becomes slot 0. A packet whose instructions do not
;;;;   fit the slots is invalid.
;;;; 5 .new producers. An N field's bits 2-1 are the distance back to the
;;;;   producing instruction, extenders not counted; its register is the
;;;;   producer's first destination by the letters of the ids (QEMU's
;;;;   dest_idx; the N field's bit 0, the odd register of a pair, is not
;;;;   read, as in QEMU).
;;;; 6 Execution order. Stores move after the other instructions but not
;;;;   past a load or one another; predicate writers (not stores), P3's
;;;;   loop setup and P0's implicit writers (not compare-and-jumps) move
;;;;   first; the first .new consumer goes last. Each compare-and-jump is
;;;;   split: a copy with part1 1 (the compare alone, writing P0 or P1)
;;;;   goes first, the original (the jump) stays.
;;;; 7 Run. In that order, each instruction with its slot, extender, nreg
;;;;   and part1. Reads see the registers of before the packet, writes go
;;;;   to the logs (state.lisp, macros.lisp). An exception or a refusal
;;;;   stops the packet: nothing is committed, pc stays.
;;;; 8 Commit. The GPRs, predicates, control registers and USR from the
;;;;   logs; the stores, slot 1's then slot 0's; pc <- the branch taken,
;;;;   else the next packet.
;;;;
;;;; stop: 0 running; 1 idle (a one-instruction packet that branched to
;;;; itself, "jump ."); 2 an exception for the machine (exc, trapno;
;;;; system mode is described later); 3 refused (hex-refused,
;;;; hex-refused-insn: its index in hex-insns).

(in-package :isa.hexagon)

;;; ---- per model: the instructions, the decoders, the tables ---------------------------------------

(defmacro define-hex-cpu (m)
  (let ((isa (hexagon-model-isa m)) (sub (hexagon-model-sub-isa m)))
    `(progn
       (define-hex-insns ,m)
       (define-hex-endloops ,m)
       (define-executor ,(hex-sym m 'execute) ,isa)
       (define-decoder ,(hex-sym m 'decode) ,isa)
       (define-executor ,(hex-sym m 'sub-execute) ,sub)
       (define-decoder ,(hex-sym m 'sub-decode) ,sub)
       (define-hex-tables ,isa)
       (define-hex-tables ,sub))))

(defmacro define-hex-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-hex-cpu ,m)) (hexagon-models))))
(define-hex-cpus)

;; the model's own function NAME, called without the state (the decoders)
(defmacro mfun (name &rest args &environment env)
  `(,(hex-sym (isa-model (isa-in-scope env `(mfun ,name))) name) ,@args))

;; entry IDX of the table SUFFIX (attr slots dest nfield) of the model's 32-bit ISA, or SUB's when SUB is true
(defmacro mtab (suffix sub idx &environment env)
  (let* ((m (isa-model (isa-in-scope env `(mtab ,suffix))))
         (isa (if sub (hexagon-model-sub-isa m) (hexagon-model-isa m))))
    `(aref ,(intern (format nil "*~A-~A*" (symbol-name isa) (symbol-name suffix)) :isa.hexagon) ,idx)))

;;; ---- the entries -------------------------------------------------------------------------------------

;; an invalid packet: the machine's illegal-instruction exception
(defmacro invalid-packet ()
  `(progn (setf (hex-exc cpu) +exc-illegal+ (hex-stop cpu) 2) (return-from hex-sem 0)))

(defhexfn (pk-attr (unsigned-byte 16)) ((k (unsigned-byte 8)))
  (let ((kind (aref (hex-pk-kind cpu) k)) (idx (aref (hex-pk-idx cpu) k)))
    (cond ((= kind 0) (mtab attr nil idx))
          ((= kind 1) (mtab attr t idx))
          (t +a-endloop+))))

(defhexfn (pk-slots (unsigned-byte 8)) ((k (unsigned-byte 8)))
  (let ((kind (aref (hex-pk-kind cpu) k)) (idx (aref (hex-pk-idx cpu) k)))
    (cond ((= kind 0) (mtab slots nil idx))
          ((= kind 1) (mtab slots t idx))
          (t #xF))))

;; the register a field code (define-hex-tables' dest and nfield) selects in entry K's word
(defhexfn (pk-field (unsigned-byte 8)) ((k (unsigned-byte 8)) (code (unsigned-byte 16)))
  (let* ((v (ldb (byte (ldb (byte 3 5) code) (ldb (byte 5 0) code)) (aref (hex-pk-word cpu) k)))
         (map (ldb (byte 2 8) code)))
    (cond ((= map 1) (if (< v 8) v (+ v 8)))
          ((= map 2) (if (< v 4) (* 2 v) (+ (* 2 v) 8)))
          (t v))))

;; append an entry
(defhexfn add-entry ((kind (unsigned-byte 8)) word (idx (signed-byte 32)) (extv (unsigned-byte 8)) ext)
  (let ((n (hex-pk-n cpu)))
    (when (>= n 12) (invalid-packet))
    (setf (aref (hex-pk-kind cpu) n) kind (aref (hex-pk-word cpu) n) word (aref (hex-pk-idx cpu) n) idx
          (aref (hex-pk-slot cpu) n) 0 (aref (hex-pk-extv cpu) n) extv (aref (hex-pk-ext cpu) n) ext
          (aref (hex-pk-nreg cpu) n) 0 (aref (hex-pk-part1 cpu) n) 0)
    (setf (hex-pk-n cpu) (1+ n))
    0))

(defmacro swap-arefs (acc a b)
  (let ((x (gensym "X")))
    `(let ((,x (aref (,acc cpu) ,a)))
       (setf (aref (,acc cpu) ,a) (aref (,acc cpu) ,b))
       (setf (aref (,acc cpu) ,b) ,x))))

(defhexfn swap-entries ((a (unsigned-byte 8)) (b (unsigned-byte 8)))
  (swap-arefs hex-pk-kind a b) (swap-arefs hex-pk-word a b) (swap-arefs hex-pk-idx a b)
  (swap-arefs hex-pk-slot a b) (swap-arefs hex-pk-extv a b) (swap-arefs hex-pk-ext a b)
  (swap-arefs hex-pk-nreg a b) (swap-arefs hex-pk-part1 a b)
  0)

;; move entry FROM to TO, the entries between moving one place (decode.c's decode_send_insn_to)
(defhexfn send-to ((from (unsigned-byte 8)) (to (unsigned-byte 8)))
  (let ((i from))
    (declare (type (unsigned-byte 8) i))
    (loop (when (= i to) (return))
          (if (< i to)
              (progn (mcall swap-entries i (1+ i)) (setq i (1+ i)))
              (progn (mcall swap-entries i (1- i)) (setq i (1- i))))))
  0)

;;; ---- steps 1-3: fetch, decode, endloop ------------------------------------------------------------

;; the groups of a duplex's sub-instructions by its class (A 0, L1 1, L2 2, S1 3, S2 4), a nibble each
(defconstant +duplex-slot0+ #x444433343210221)
(defconstant +duplex-slot1+ #x421332100000211)

;; -> the packet's bytes
(defhexfn decode-packet ()
  (let ((pc (hex-pc cpu)) (words 0) (done 0) (p0 0) (p1 0) (extp 0) (extval 0))
    (declare (type (unsigned-byte 32) pc extval) (type (unsigned-byte 8) words done p0 p1 extp))
    (setf (hex-pk-n cpu) 0)
    ;; a packet must be word-aligned: exception 0x1E [HEXV73PRM] 3.3.7
    (unless (= (logand pc 3) 0)
      (setf (hex-exc cpu) +exc-pc-misaligned+ (hex-faddr cpu) pc (hex-stop cpu) 2)
      (return-from hex-sem 0))
    (loop
      (when (or (= done 1) (>= words 4)) (return))
      (let* ((pa (mcall xlate (wrap 32 (+ pc (* 4 words))) 2))
             (w (if (= (hex-exc cpu) 0) (hex-fetch32 pa) (return-from hex-sem 0)))
             (parse (ldb (byte 2 14) w)))
        (when (= words 0) (setq p0 parse))
        (when (= words 1) (setq p1 parse))
        (if (= parse 0)
            (let ((iclass (logior (ash (ldb (byte 3 29) w) 1) (ldb (byte 1 13) w))))
              (when (= iclass 15) (invalid-packet))
              (let* ((s1 (logior (ash (ldb (byte 4 (* 4 iclass)) +duplex-slot1+) 13) (ldb (byte 13 16) w)))
                     (s0 (logior (ash (ldb (byte 4 (* 4 iclass)) +duplex-slot0+) 13) (ldb (byte 13 0) w)))
                     (i1 (mfun sub-decode s1))
                     (i0 (mfun sub-decode s0)))
                (when (or (< i1 0) (< i0 0)) (invalid-packet))
                (mcall add-entry 1 s1 i1 extp extval)
                (mcall add-entry 1 s0 i0 0 0)
                (setq extp 0 done 1)))
            (let ((idx (mfun decode w)))
              (when (< idx 0) (invalid-packet))
              (if (/= (logand (mtab attr nil idx) +a-extender+) 0)
                  (progn
                    (when (= extp 1) (invalid-packet))
                    (setq extp 1 extval (wrap 32 (ash (logior (ash (ldb (byte 12 16) w) 14) (ldb (byte 14 0) w)) 6))))
                  (progn
                    (mcall add-entry 0 w idx extp extval)
                    (setq extp 0)))
              (when (= parse 3) (setq done 1))))
        (setq words (1+ words))))
    (when (or (= done 0) (= extp 1) (= (hex-pk-n cpu) 0)) (invalid-packet))
    ;; step 3
    (cond ((and (= words 2) (= p0 2)) (mcall add-entry 2 0 0 0 0))
          ((>= words 3)
           (cond ((and (= p0 2) (= p1 2)) (mcall add-entry 2 2 0 0 0))
                 ((= p1 2) (mcall add-entry 2 1 0 0 0))
                 ((= p0 2) (mcall add-entry 2 0 0 0 0)))))
    (* 4 words)))

;;; ---- step 4: slots ------------------------------------------------------------------------------------

(defhexfn assign-slots ()
  (let ((n (hex-pk-n cpu)) (slot 3) (hit 0) (s0 0) (s1 0) (s1i 0))
    (declare (type (unsigned-byte 8) n hit s0 s1 s1i) (type (signed-byte 8) slot))
    (dotimes (i n)
      (let ((valid (mcall pk-slots i)))
        (loop (when (or (< slot 0) (/= (logand valid (ash 1 (max slot 0))) 0)) (return))
              (setq slot (1- slot)))
        (when (< slot 0) (invalid-packet))
        (setf (aref (hex-pk-slot cpu) i) slot)
        (when (> slot 0) (setq slot (1- slot)))))
    ;; memory instructions: the last to slot 0, the others to slot 1
    (let ((i n))
      (declare (type (unsigned-byte 8) i))
      (loop (when (= i 0) (return))
            (setq i (1- i))
            (when (/= (logand (mcall pk-attr i) +a-memlike+) 0)
              (setf (aref (hex-pk-slot cpu) i) (if (= hit 0) 0 1))
              (setq hit 1))))
    ;; sub-instructions: the last to slot 0, the other to slot 1
    (setq hit 0)
    (let ((i n))
      (declare (type (unsigned-byte 8) i))
      (loop (when (= i 0) (return))
            (setq i (1- i))
            (when (/= (logand (mcall pk-attr i) +a-subinsn+) 0)
              (setf (aref (hex-pk-slot cpu) i) (if (= hit 0) 0 1))
              (setq hit 1))))
    ;; slot 1 without slot 0: to slot 0
    (let ((i n))
      (declare (type (unsigned-byte 8) i))
      (loop (when (= i 0) (return))
            (setq i (1- i))
            (when (and (= (aref (hex-pk-slot cpu) i) 0) (/= (aref (hex-pk-kind cpu) i) 2)) (setq s0 1))
            (when (= (aref (hex-pk-slot cpu) i) 1) (setq s1 1 s1i i))))
    (when (and (= s0 0) (= s1 1)) (setf (aref (hex-pk-slot cpu) s1i) 0))
    ;; do the instructions fit the slots? (decode.c's has_valid_slot_assignment)
    (setq slot 3)
    (dotimes (i n)
      (unless (= (aref (hex-pk-kind cpu) i) 2)
        (when (< slot 0) (invalid-packet))
        (let ((valid (mcall pk-slots i)))
          (loop (when (/= (logand valid (ash 1 slot)) 0) (return))
                (when (<= slot 0) (invalid-packet))
                (setq slot (1- slot)))
          (setq slot (1- slot)))))
    0))

;;; ---- step 5: .new producers ---------------------------------------------------------------------------

(defhexfn fill-newvalue ()
  (dotimes (i (hex-pk-n cpu))
    (when (= (logand (mcall pk-attr i) (logior +a-dotnew+ +a-hvx+)) (logior +a-dotnew+ +a-hvx+))
      ;; an HVX .new store ([QEMUHEX] decode_ext_mmvec.c check_new_value): its field counts back HVX
      ;; instructions, its low bit the odd register of the producer's pair
      (let* ((idx (aref (hex-pk-idx cpu) i)) (nf (mtab nfield nil idx)) (f (mcall pk-field i nf))
             (off (ash f -1)) (d -1) (j (1- i)))
        (declare (type (signed-byte 8) d j))
        (when (or (= nf 0) (= off 0)) (invalid-packet))
        (loop (when (or (< j 0) (>= d 0)) (return))
              (when (/= (logand (mcall pk-attr j) +a-hvx+) 0)
                (setq off (1- off))
                (when (= off 0) (setq d j)))
              (setq j (1- j)))
        (when (< d 0) (invalid-packet))
        (let* ((dkind (aref (hex-pk-kind cpu) d)) (didx (aref (hex-pk-idx cpu) d))
               (dc (if (= dkind 0) (mtab dest nil didx) 0)))
          (cond
            ;; a gather's vtmp (no register): the store writes what it gathered (vtcm.lisp)
            ((and (= dc 0) (/= (logand (mcall pk-attr d) +a-cvi-gather+) 0))
             (setf (aref (hex-pk-nreg cpu) i) 32))
            ((= dc 0) (invalid-packet))
            (t (setf (aref (hex-pk-nreg cpu) i) (logxor (mcall pk-field d dc) (logand f 1))))))))
    (when (= (logand (mcall pk-attr i) (logior +a-dotnew+ +a-hvx+)) +a-dotnew+)
      (when (= i 0) (invalid-packet))
      (let* ((kind (aref (hex-pk-kind cpu) i)) (idx (aref (hex-pk-idx cpu) i))
             (nf (if (= kind 0) (mtab nfield nil idx) (mtab nfield t idx)))
             (offset (ash (mcall pk-field i nf) -1)))
        (when (or (= nf 0) (= offset 0) (> offset i)) (invalid-packet))
        (let* ((d (- i offset)) (dkind (aref (hex-pk-kind cpu) d)) (didx (aref (hex-pk-idx cpu) d))
               (dc (cond ((= dkind 0) (mtab dest nil didx)) ((= dkind 1) (mtab dest t didx)) (t 0))))
          (when (= dc 0) (invalid-packet))
          (setf (aref (hex-pk-nreg cpu) i) (mcall pk-field d dc))))))
  0)

;;; ---- step 6: the execution order ------------------------------------------------------------------------

;; the HVX order ([QEMUHEX] decode_ext_mmvec.c decode_shuffle_for_execution_vops): the HVX
;; instructions before the first .cur or .tmp load go to the end (they may read what it loads), then
;; the first HVX .new store goes to the end; an endloop stays last
(defhexfn shuffle-hvx ()
  (let ((n (hex-pk-n cpu)))
    (let ((first -1))
      (declare (type (signed-byte 8) first))
      (dotimes (i n)
        (when (and (< first 0) (/= (logand (mcall pk-attr i) +a-cvi-early+) 0)) (setq first i)))
      (when (> first 0)
        (let ((i 0) (max first))
          (declare (type (signed-byte 8) i max))
          (loop
            (when (>= i max) (return))
            (if (/= (logand (mcall pk-attr i) +a-hvx+) 0)
                (let ((last (if (/= (logand (mcall pk-attr (1- n)) +a-endloop+) 0) (- n 2) (1- n))))
                  (mcall send-to i last)
                  (setq max (1- max)))
                (setq i (1+ i)))))))
    (let ((i 0))
      (declare (type (signed-byte 8) i))
      (loop
        (when (>= i (1- n)) (return))
        (when (/= (logand (mcall pk-attr i) +a-cvi-newst+) 0)
          (let ((last (if (/= (logand (mcall pk-attr (1- n)) +a-endloop+) 0) (- n 2) (1- n))))
            (mcall send-to i last))
          (return))
        (setq i (1+ i)))))
  0)

(defhexfn shuffle ()
  (mcall shuffle-hvx)
  (let* ((n (hex-pk-n cpu))
         (last (if (/= (logand (mcall pk-attr (1- n)) +a-endloop+) 0) (- n 2) (1- n)))
         (changed 1) (rounds 0))
    (declare (type (signed-byte 8) last) (type (unsigned-byte 8) changed rounds))
    (loop
      (when (= changed 0) (return))
      (setq changed 0 rounds (1+ rounds))
      (when (> rounds 64) (invalid-packet))
      ;; stores last, in their order, not past a load
      (let ((flag 0) (nm 0) (i last))
        (declare (type (signed-byte 8) i nm) (type (unsigned-byte 8) flag))
        (loop
          (when (< i 0) (return))
          (let ((a (mcall pk-attr i)))
            (cond ((and (= flag 1) (/= (logand a +a-store+) 0))
                   (mcall send-to i (- last nm)) (setq nm (1+ nm) changed 1))
                  ((/= (logand a (logior +a-store+ +a-load+)) 0) (setq nm (1+ nm)))
                  ((/= (logand a +a-dotnew+) 0) nil)
                  (t (setq flag 1))))
          (setq i (1- i))))
      ;; predicate writers first
      (when (= changed 0)
        (let ((flag 0) (i 0))
          (declare (type (signed-byte 8) i) (type (unsigned-byte 8) flag))
          (loop
            (when (> i last) (return))
            (let ((a (mcall pk-attr i)))
              (if (or (and (/= (logand a +a-pred-dest+) 0) (= (logand a +a-store+) 0))
                      (and (/= (logand a +a-writes-p3+) 0) (= (logand a +a-endloop+) 0))
                      (and (/= (logand a +a-writes-p0+) 0) (= (logand a +a-newcmpjump+) 0)))
                  (when (= flag 1) (mcall send-to i 0) (setq changed 1))
                  (setq flag 1)))
            (setq i (1+ i))))))
    ;; the first .new consumer last
    (let ((i 0))
      (declare (type (signed-byte 8) i))
      (loop
        (when (>= i last) (return))
        (when (/= (logand (mcall pk-attr i) +a-dotnew+) 0)
          (mcall send-to i last)
          (return))
        (setq i (1+ i))))
    ;; split the compare-and-jumps: a copy with part1 1 at the front
    (dotimes (i n)
      (when (/= (logand (mcall pk-attr i) +a-newcmpjump+) 0)
        (let ((k (hex-pk-n cpu)))
          (mcall add-entry (aref (hex-pk-kind cpu) i) (aref (hex-pk-word cpu) i) (aref (hex-pk-idx cpu) i)
                 (aref (hex-pk-extv cpu) i) (aref (hex-pk-ext cpu) i))
          (setf (aref (hex-pk-slot cpu) k) (aref (hex-pk-slot cpu) i)
                (aref (hex-pk-nreg cpu) k) (aref (hex-pk-nreg cpu) i)
                (aref (hex-pk-part1 cpu) k) 1))))
    (dotimes (i (hex-pk-n cpu))
      (when (= (aref (hex-pk-part1 cpu) i) 1) (mcall send-to i 0)))
    0))

;;; ---- steps 7 and 8: run, commit ----------------------------------------------------------------------------

(defhexfn begin-packet ((bytes (unsigned-byte 8)))
  (setf (hex-rmask cpu) 0 (hex-pmask cpu) 0 (hex-cmask cpu) 0 (hex-usrw cpu) 0
        (hex-usrnew cpu) (reg c +c-usr+) (hex-taken cpu) 0 (hex-target cpu) 0
        (aref (hex-ston cpu) 0) 0 (aref (hex-ston cpu) 1) 0
        (aref (hex-smask cpu) 0) 0 (aref (hex-smask cpu) 1) 0 (hex-gmask cpu) 0 (hex-fpop cpu) 0
        (hex-vmask cpu) 0 (hex-vsel cpu) 0 (hex-vtmp cpu) 0 (hex-qmask cpu) 0
        (aref (hex-vst-on cpu) 0) 0 (aref (hex-vst-on cpu) 1) 0 (hex-vtcm-on cpu) 0
        (hex-pkt-pc cpu) (hex-pc cpu) (hex-pkt-bytes cpu) bytes)
  (dotimes (i 4) (setf (aref (hex-pnew cpu) i) (reg p i)))
  0)

(defhexfn run-entries ()
  (dotimes (i (hex-pk-n cpu))
    (when (/= (hex-exc cpu) 0) (return))
    (setf (hex-rprev cpu) (hex-rmask cpu)
          (hex-slot cpu) (aref (hex-pk-slot cpu) i) (hex-extv cpu) (aref (hex-pk-extv cpu) i)
          (hex-ext cpu) (aref (hex-pk-ext cpu) i) (hex-nreg cpu) (aref (hex-pk-nreg cpu) i)
          (hex-part1 cpu) (aref (hex-pk-part1 cpu) i))
    (let ((kind (aref (hex-pk-kind cpu) i)) (w (aref (hex-pk-word cpu) i)))
      (cond ((= kind 0) (mfun execute cpu w))
            ((= kind 1) (mfun sub-execute cpu (ldb (byte 16 0) w)))
            ((= w 0) (mfun endloop0 cpu))
            ((= w 1) (mfun endloop1 cpu))
            (t (mfun endloop01 cpu)))))
  0)

(defhexfn commit ()
  (dotimes (i 32)
    (when (logbitp i (hex-rmask cpu)) (set-reg r i (aref (hex-rnew cpu) i))))
  (dotimes (i 4)
    (when (logbitp i (hex-pmask cpu)) (set-reg p i (aref (hex-pnew cpu) i))))
  (dotimes (i 32)
    (when (logbitp i (hex-cmask cpu)) (set-reg c i (aref (hex-cnew cpu) i))))
  (when (= (hex-usrw cpu) 1) (set-reg c +c-usr+ (hex-usrnew cpu)))
  (mcall commit-sys)
  ;; the stores: slot 1, then slot 0
  (let ((s 1))
    (loop
      (when (= (aref (hex-ston cpu) s) 1) (hex-store-now s))
      (when (= s 0) (return))
      (setq s 0)))
  ;; HVX: the vectors, the predicates, the vector stores (hvx.lisp)
  (mcall commit-hvx)
  (setf (hex-pc cpu) (if (= (hex-taken cpu) 1) (hex-target cpu) (wrap 32 (+ (hex-pkt-pc cpu) (hex-pkt-bytes cpu)))))
  (setf (hex-packets cpu) (wrap 64 (+ (hex-packets cpu) 1)))
  0)

;; the packet's exception: a refusal stops (3); in system mode the event
;; is delivered (sys.lisp), else the run stops (2)
(defhexfn end-exc ()
  (cond ((= (hex-exc cpu) +exc-refused+) (setf (hex-stop cpu) 3))
        ;; trap0(#0), a semihosting call ([QEMUHEX] hexswi.c): the machine answers it, then delivers (stop 6)
        ((and (= (hex-sysmode cpu) 1) (= (hex-semi cpu) 1) (= (hex-exc cpu) +exc-trap0+) (= (hex-trapno cpu) 0))
         (setf (hex-stop cpu) 6))
        ((= (hex-sysmode cpu) 1) (mcall deliver))
        (t (setf (hex-stop cpu) 2)))
  0)

;; one packet (the header). In system mode a waiting (stop 4) or idle (1)
;; thread and every packet first take a pending interrupt (sys.lisp check-int)
(defhexfn step ()
  (when (and (= (hex-sysmode cpu) 1) (or (= (hex-stop cpu) 0) (= (hex-stop cpu) 1) (= (hex-stop cpu) 4)))
    (when (= (mcall check-int) 1)
      (setf (hex-stop cpu) 0)
      (return-from hex-sem 0)))
  (when (/= (hex-stop cpu) 0) (return-from hex-sem 0))
  (setf (hex-exc cpu) 0)
  (let ((bytes (mcall decode-packet)))
    (when (/= (hex-exc cpu) 0) (mcall end-exc) (return-from hex-sem 0))
    (mcall assign-slots)
    (when (/= (hex-exc cpu) 0) (mcall end-exc) (return-from hex-sem 0))
    (mcall fill-newvalue)
    (when (/= (hex-exc cpu) 0) (mcall end-exc) (return-from hex-sem 0))
    (mcall shuffle)
    (when (/= (hex-exc cpu) 0) (mcall end-exc) (return-from hex-sem 0))
    (mcall begin-packet bytes)
    ;; HVX in system mode needs SSR.XE (bit 31), else 0x16 ([QEMUHEX] translate.c, cpu.c)
    (when (= (hex-sysmode cpu) 1)
      (unless (logbitp 31 (reg s +s-ssr+))
        (dotimes (i (hex-pk-n cpu))
          (when (/= (logand (mcall pk-attr i) +a-hvx+) 0)
            (setf (hex-exc cpu) +exc-no-coproc+))))
      (when (/= (hex-exc cpu) 0) (mcall end-exc) (return-from hex-sem 0)))
    (mcall run-entries)
    (if (= (hex-exc cpu) 0)
        (progn
          (mcall commit)
          ;; a floating-point trap after the commit (fp.lisp)
          (mcall fp-trap)
          (when (/= (hex-exc cpu) 0) (mcall end-exc) (return-from hex-sem 0))
          (when (and (= (hex-taken cpu) 1) (= (hex-target cpu) (hex-pkt-pc cpu)) (= (hex-pk-n cpu) 1))
            (setf (hex-stop cpu) 1)))
        (mcall end-exc)))
  0)

;; up to N packets, until the CPU stops; -> the packets run
(defhexfn run (n)
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop (when (>= k n) (return))
          (let ((st (hex-stop cpu)))
            ;; idle (1) or waiting (4) in system mode: only an interrupt goes on
            (when (and (/= st 0) (not (and (= (hex-sysmode cpu) 1) (or (= st 1) (= st 4))))) (return))
            (mcall step)
            (when (and (/= st 0) (= (hex-stop cpu) st)) (return))
            (when (= (hex-stop cpu) 0) (setq k (1+ k)))))
    k))

;; a test's start: everything 0, pc PC, SP (R29) SP
(defhexfn start (pc sp)
  (dotimes (i 32) (set-reg r i 0) (set-reg c i 0))
  (dotimes (i 4) (set-reg p i 0))
  (setf (hex-exc cpu) 0 (hex-stop cpu) 0 (hex-refused cpu) 0 (hex-refused-insn cpu) -1 (hex-trapno cpu) 0
        (hex-resv-on cpu) 0 (hex-packets cpu) 0 (hex-pc cpu) pc)
  (set-reg r 29 sp)
  0)
