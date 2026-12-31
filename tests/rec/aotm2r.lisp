;;;; aotm2r.lisp - regression tests for AOT mem2reg, SP-addr folding, hook inlining, and CBCVOL01/CBCREL01 guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun aotm2r-put-u32 (ea v)
  (dotimes (b 4)
    (mem-write 8 (+ ea b) (logand (ash v (* -8 b)) 255))))

(defun aotm2r-setup (program &key rels vols host-name)
  (let ((words (isa.cbc::cbc-assemble program #x10000)))
    (setq *aot-base* #x10000 *aot-ncode* (length words) *aot-words* (length words)
          *aot-entry* #x10000 *aot-nsyms* 0 *aot-nhosts* 0 *aot-hosts* 0
          *aot-vol-ea* 0 *aot-vol-n* 0 *aot-rel-ea* 0 *aot-rel-n* 0 *aot-tu-obj* 0)
    (loop for w in words for i from 0 do
      (aot-put-word (+ +aot-load+ (* 8 i)) w)
      (mem-write 8 (+ +aot-mark+ i) 0))
    (when rels
      (let ((ea (+ +aot-load+ #x2000)))
        (loop for idx in rels for k from 0 do (aotm2r-put-u32 (+ ea (* 4 k)) idx))
        (setq *aot-rel-ea* ea *aot-rel-n* (length rels) *aot-tu-obj* 1)))
    (when vols
      (let ((ea (+ +aot-load+ #x2400)))
        (loop for idx in vols for k from 0 do (aotm2r-put-u32 (+ ea (* 4 k)) idx))
        (setq *aot-vol-ea* ea *aot-vol-n* (length vols))))
    (when host-name
      (let ((tbl-addr #x11000) (str-addr #x11100))
        (aot-put-word (aot-image-at tbl-addr) str-addr)
        (loop for c across host-name for k from 0 do
          (mem-write 8 (+ (aot-image-at str-addr) k) (char-code c)))
        (mem-write 8 (+ (aot-image-at str-addr) (length host-name)) 0)
        (setq *aot-hosts* tbl-addr *aot-nhosts* 1)))
    (aot-mark-all)
    (mem-write 8 +aot-mark+ (logior (mem-read 8 +aot-mark+) 4))
    (length words)))

(defun aotm2r-emptied-p (i)
  (/= (logand (mem-read 8 (+ +aot-mark+ i)) 8) 0))

(defun aotm2r-check (label ok)
  (format t "~A: ~:[FAIL~;ok~]~%" label ok))

;; 1. aot-cbc-reads-reg-p & aot-mem2reg-fn: addi r5, r255, 16 consumed by bnz/bz/cas/lih must NOT be dropped
(let ((n (aotm2r-setup '((addi 255 255 -32) (st64 1 16 255) (addi 5 255 16)
                         (bnz 5 done) (li 0 1) done (addi 255 255 32) (jr 254)))))
  (aot-mem2reg-fn 0 n)
  (aotm2r-check "m2r addi->bnz kept" (and (not (aotm2r-emptied-p 1)) (not (aotm2r-emptied-p 2)))))

(let ((n (aotm2r-setup '((addi 255 255 -32) (st64 1 16 255) (addi 5 255 16)
                         (bz 5 done) (li 0 1) done (addi 255 255 32) (jr 254)))))
  (aot-mem2reg-fn 0 n)
  (aotm2r-check "m2r addi->bz kept" (and (not (aotm2r-emptied-p 1)) (not (aotm2r-emptied-p 2)))))

(let ((n (aotm2r-setup '((addi 255 255 -32) (st64 1 16 255) (addi 5 255 16)
                         (cas64 5 2 3) (zext64 0 5) (addi 255 255 32) (jr 254)))))
  (aot-mem2reg-fn 0 n)
  (aotm2r-check "m2r addi->cas(rd) kept" (and (not (aotm2r-emptied-p 1)) (not (aotm2r-emptied-p 2)))))

(let ((n (aotm2r-setup '((addi 255 255 -32) (st64 1 16 255) (addi 5 255 16)
                         (lih 5 1) (zext64 0 5) (addi 255 255 32) (jr 254)))))
  (aot-mem2reg-fn 0 n)
  (aotm2r-check "m2r addi->lih(rd) kept" (and (not (aotm2r-emptied-p 1)) (not (aotm2r-emptied-p 2)))))

;; 2. aot-m2r-mark-regs: bnz/bz marks f1 (condition reg r80) so mem2reg does not allocate r80
(let ((n (aotm2r-setup '((addi 255 255 -32)
                         top (st64 1 8 255) (ld64 2 8 255) (add64 0 0 2)
                         (bnz 80 top) (addi 255 255 32) (jr 254)))))
  (aot-mem2reg-fn 0 n)
  (let* ((w-st (aot-word (+ +aot-load+ (* 8 1))))
         (op-st (ldb (byte 8 56) w-st))
         (dst-reg (ldb (byte 16 32) w-st)))
    (aotm2r-check "m2r bnz marks f1 (r80 avoided)" (and (= op-st #x18) (/= dst-reg 80) (= dst-reg 81)))))

;; 3. aot-hook-inline-all: must NOT shift words covered by CBCREL01 or CBCVOL01
(progn
  (aotm2r-setup '((li 2 8) (li 1 #x1234) (hcall 0) (jr 254))
                :rels '(1) :host-name "memcpy")
  (let ((ch (aot-hook-inline-all)))
    (aotm2r-check "hook-inline bails on CBCREL01 shift"
                  (and (= ch 0) (= (ldb (byte 8 56) (aot-word (+ +aot-load+ (* 8 2)))) #x37)))))

(progn
  (aotm2r-setup '((li 2 8) (ld64 1 0 3) (hcall 0) (jr 254))
                :vols '(1) :host-name "memcpy")
  (let ((ch (aot-hook-inline-all)))
    (aotm2r-check "hook-inline bails on CBCVOL01 shift"
                  (and (= ch 0) (= (ldb (byte 8 56) (aot-word (+ +aot-load+ (* 8 2)))) #x37)))))

;; Control: without CBCREL01/CBCVOL01, memcpy 8B still inlines
(progn
  (aotm2r-setup '((li 2 8) (li 1 #x1234) (hcall 0) (jr 254))
                :host-name "memcpy")
  (let ((ch (aot-hook-inline-all)))
    (aotm2r-check "hook-inline control inlines without rel/vol"
                  (and (= ch 1) (= (ldb (byte 8 56) (aot-word (+ +aot-load+ (* 8 2)))) #x21)))))

;; 4. CBCVOL01 respected by aot-fold-sp-addr, aot-mem2reg-fn (Pass A & B), and aot-opt-all
(let ((n (aotm2r-setup '((addi 255 255 -32) (addi 3 255 16) (st64 3 8 255) (ld64 4 8 255)
                         (ld64 0 0 4) (addi 255 255 32) (jr 254))
                       :vols '(2 3))))
  (aot-fold-sp-addr)
  (aot-mem2reg-fn 0 n)
  (aot-opt-all)
  (let ((op-st (ldb (byte 8 56) (aot-word (+ +aot-load+ (* 8 2)))))
        (op-ld (ldb (byte 8 56) (aot-word (+ +aot-load+ (* 8 3))))))
    (aotm2r-check "volatile SP ptr not folded or promoted"
                  (and (not (aotm2r-emptied-p 2)) (not (aotm2r-emptied-p 3))
                       (= op-st #x21) (= op-ld #x20)))))

(let ((n (aotm2r-setup '((addi 255 255 -32) (st32 1 8 255) (addi 255 255 32) (jr 254))
                       :vols '(1))))
  (aot-mem2reg-fn 0 n)
  (aotm2r-check "volatile dead local store kept"
                (and (not (aotm2r-emptied-p 1))
                     (= (ldb (byte 8 56) (aot-word (+ +aot-load+ (* 8 1)))) #x21))))

;; 5. hcall r10/r11 liveness in aot-m2r-addr-escapes-p
(let ((n (aotm2r-setup '((addi 255 255 -48) (st64 1 16 255) (st64 2 24 255)
                         (addi 10 255 16) (addi 11 255 24) (hcall 0)
                         (addi 255 255 48) (jr 254)))))
  (aot-mem2reg-fn 0 n)
  (aotm2r-check "m2r hcall r10/r11 live"
                (and (not (aotm2r-emptied-p 1)) (not (aotm2r-emptied-p 2))
                     (not (aotm2r-emptied-p 3)) (not (aotm2r-emptied-p 4)))))

;; 6. an atomic is an access to memory: a slot's pointer is not what it was, a store before one is read
(defun aotm2r-op (i) (ldb (byte 8 56) (aot-word (+ +aot-load+ (* 8 i)))))

(dolist (atomic '((stl64 1 4) (cas64 7 4 1) (amoxchg64 7 4 1)))
  (aotm2r-setup (append '((addi 255 255 -48) (addi 3 255 24) (st64 3 8 255) (addi 4 255 8)) (list atomic)
                        '((ld64 6 8 255) (ld64 0 0 6) (addi 255 255 48) (jr 254))))
  (aot-fold-sp-addr)
  (aotm2r-check (format nil "fold a slot's pointer loaded again after ~(~A~)" (first atomic)) (= (aotm2r-op 5) #x20)))
(progn
  (aotm2r-setup '((addi 255 255 -48) (addi 4 255 8) (st64 1 8 255) (lda64 0 4) (st64 2 8 255) (st64 3 8 255)
                  (addi 255 255 48) (jr 254)))
  (aot-kill-dead-frame-stores)
  (aotm2r-check "kill a store that an acquiring load reads kept, one overwritten gone"
                (and (not (aotm2r-emptied-p 2)) (aotm2r-emptied-p 4) (not (aotm2r-emptied-p 5)))))

;; 7. One address of the frame out, and every slot is memory: the words do not say where its object begins. The frame
;; below is 48 bytes, the link at 0; each program's words of interest are given by their index.
(defun aotm2r-frame-check (label program stay gone &key entered)
  "The pass over PROGRAM: the words STAY are as they were, the words GONE emptied or in a register. ENTERED: a word that
   is entered from outside, as a landing pad is."
  (let* ((n (aotm2r-setup program)) (was (loop for i in stay collect (aot-word (+ +aot-load+ (* 8 i))))))
    (when entered
      (mem-write 8 (+ +aot-mark+ entered) (logior (mem-read 8 (+ +aot-mark+ entered)) 17)))
    (aot-mem2reg-fn 0 n)
    (aotm2r-check label
                  (and (loop for i in stay for w in was
                             always (and (not (aotm2r-emptied-p i)) (= w (aot-word (+ +aot-load+ (* 8 i))))))
                       (loop for i in gone always (or (aotm2r-emptied-p i) (= (aotm2r-op i) #x18)))))))

(aotm2r-frame-check "m2r a store below an address given to a call kept"
  '((addi 255 255 -48) (st64 254 0 255) (st64 1 16 255) (st64 2 24 255) (addi 0 255 24) (call f) f
    (ld64 254 0 255) (addi 255 255 48) (jr 254))
  '(2 3 4) '())
(aotm2r-frame-check "m2r a store kept, the address past every slot that is named"
  '((addi 255 255 -48) (st64 254 0 255) (st64 1 16 255) (addi 0 255 24) (call f) f
    (ld64 254 0 255) (addi 255 255 48) (jr 254))
  '(2 3) '())
(aotm2r-frame-check "m2r a slot below an address that a store goes through not promoted"
  '((addi 255 255 -48) (st64 1 16 255) (addi 9 255 24) (st64 2 -8 9) (ld64 0 16 255) (addi 255 255 48) (jr 254))
  '(1 2 3 4) '())
(aotm2r-frame-check "m2r an address in a slot that is read again: all kept"
  '((addi 255 255 -48) (st64 1 16 255) (addi 9 255 24) (st64 9 32 255) (ld64 8 32 255) (ld64 0 -8 8)
    (addi 255 255 48) (jr 254))
  '(1 2 3 4 5) '())
;; what does not go out does not stay: no address, or one that ends in a slot nobody reads
(aotm2r-frame-check "m2r no address: a dead store gone, a slot in a register"
  '((addi 255 255 -48) (st64 1 16 255) (st64 2 24 255) (ld64 0 24 255) (addi 255 255 48) (jr 254))
  '() '(1 2 3))
(aotm2r-frame-check "m2r an address only stored where nobody reads: gone"
  '((addi 255 255 -48) (addi 9 255 24) (st64 9 32 255) (st64 1 16 255) (st64 2 24 255) (ld64 0 24 255)
    (addi 255 255 48) (jr 254))
  '() '(1 2 3 4 5))
;; r255 as a value (setjmp's store, longjmp's load, folded to an offset of the frame)
(aotm2r-frame-check "m2r r255 stored in the frame: all kept"
  '((addi 255 255 -48) (st64 1 16 255) (st64 255 24 255) (ld64 9 24 255) (ld64 0 16 9) (addi 255 255 48) (jr 254))
  '(1 2 3 4) '())
(aotm2r-frame-check "m2r r255 loaded from the frame: all kept"
  '((addi 255 255 -48) (st64 1 16 255) (ld64 255 24 255) (addi 255 255 48) (jr 254))
  '(1 2) '())
;; above the frame that the function made is its caller's
(aotm2r-frame-check "m2r a store to the caller's frame kept"
  '((addi 255 255 -48) (st64 1 64 255) (st64 2 24 255) (addi 255 255 48) (jr 254))
  '(1) '(2))
(aotm2r-frame-check "m2r a store by r255 without a frame kept"
  '((st64 1 16 255) (li 0 1) (jr 254))
  '(0) '())
;; a landing pad reads what was stored before the call that it belongs to: no register is the frame's there
(aotm2r-frame-check "m2r a slot read where the code is entered from outside not promoted"
  '((addi 255 255 -48) (st64 254 0 255) (st64 1 16 255) (call f) f (ld64 254 0 255) (addi 255 255 48) (jr 254)
    (ld64 0 16 255) (ld64 254 0 255) (addi 255 255 48) (jr 254))
  '(2 7) '() :entered 7)
