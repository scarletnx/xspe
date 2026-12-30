;;;; recmem.lisp - Broadway native integer accesses and the bus paths they must preserve.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(declaim (type u32 *writebacks*))
(defparameter *writebacks* 0)

;; A kept copy in the second page of a split read, and another at a store.
(defun isa.gx:gx-host-write-back (g pa bytes)
  (declare (type isa.gx:flipper g) (type u32 pa bytes) (ignore g))
  (when (= bytes 4)
    (case pa
      (#x10041FFE (setq *writebacks* (logior *writebacks* 1)))
      (#x10043000 (setq *writebacks* (logior *writebacks* 2)))
      ;; MEM1: a kept copy of 1020h bytes from 60000h ends inside its second page
      (#x61000 (setq *writebacks* (logior *writebacks* 4)))
      (#x61040 (setq *writebacks* (logior *writebacks* 8)))))
  ;; no mark is near MEM1's last bytes
  (when (= pa #x017FFFF0)
    (setq *writebacks* (logior *writebacks* 16)))
  nil)

(defmacro ram-program ()
  (let ((words (isa.ppc:ppu-assemble
                '((stwx 6 3 5) (lbzx 7 4 5) (lwzx 8 4 5)
                  (lha 9 4 3) (lhax 10 4 5) (lwbrx 11 4 5)
                  (stwbrx 6 3 12) (lwzu 13 4 3) (stwu 6 8 4)
                  (lwzx 14 0 3) (lwz 15 0 21) (stw 6 0 22)
                  (stw 6 0 23) (stw 6 0 24) (stw 6 0 25) (b 0))
                #x80010000)))
    `(progn
       ,@(loop for w in words for a from #x10000 by 4 collect `(mem-write 32 ,a ,w))
       (setq sys.gc::*insn-limit* ,(length words)))))

(defmacro stw-index ()
  (core::insn-index (find 'isa.ppc::stw (core::isa-insn-list 'isa.ppc::ppu) :key #'core::insn-name)))

(define-entry main "main" ()
  (sys.gc::gc-reset)
  (sys.gc::dol-boot)
  (rec-reset)
  (let* ((cpu sys.gc::*cpu*) (r (ppu-gpr cpu))
         (pages (isa.gx::fl-host-pages sys.gc::*gx*)))
    (setf (ppu-pc cpu) #x80010000 (ppu-npc cpu) #x80010000
          (aref r 3) #x90040000 (aref r 4) #xD0040000
          (aref r 5) 4 (aref r 6) #x89ABCDEF (aref r 12) 12
          (aref r 21) #x90041FFE (aref r 22) #xD0043000 (aref r 23) #x80050000
          (aref r 24) #x80061040 (aref r 25) #x80061000)
    (isa.gx:gx-host-pages-mark sys.gc::*gx* #x60000 #x1020 1)
    (setf (aref pages (isa.gx::gx-page-idx #x10042000)) 1
          (aref pages (isa.gx::gx-page-idx #x10043000)) 1)
    (mem-write 32 #x10041FFE #x12345678)
    (sys.gc::code-mark #x50000)
    (sys.gc::gc-gx-touch-range #x017FFFF0 #x100)
    (sys.gc::gc-gx-touch-range #x20000000 #x100)
    (ram-program)
    (setq *rec-enabled* 1 sys.gc::*cpi* 1)
    (unless (and (rec-translated-p cpu) (= *rec-gc-mem2* 1)
                 (= (logand (aref *rec-mask* (rec-lookup #x80010000)) #x1FFF) #x1FFF))
      (host-write-string "missing native access") (host-newline) (return-from main 1))
    (sys.gc::gc-run)
    (unless (and (= (aref r 7) #x89) (= (aref r 8) #x89ABCDEF)
                 (= (aref r 9) #xFFFF89AB) (= (aref r 10) #xFFFF89AB)
                 (= (aref r 11) #xEFCDAB89) (= (mem-read 32 #x1004000C) #xEFCDAB89)
                 (= (aref r 3) #x90040004) (= (aref r 4) #xD0040008)
                 (= (aref r 13) #x89ABCDEF) (= (aref r 14) #x89ABCDEF)
                 (= (mem-read 32 #x10040008) #x89ABCDEF))
      (host-write-string "integer access mismatch") (host-newline) (return-from main 1))
    ;; a store behind the copy's end, in its last page, stays native; one inside goes to the write-back. Three of
    ;; the four STW take the interpreter: the kept copy's two and the code line's
    (unless (and (= (aref *rec-interp-counts* (stw-index)) 3)
                 (= (mem-read 32 #x61040) #x89ABCDEF) (= (mem-read 32 #x61000) #x89ABCDEF))
      (host-write-string "kept copy's page: a store outside it left the block") (host-newline) (return-from main 1))
    (unless (and (= *writebacks* 7) (= (aref r 15) #x12345678)
                 (= (mem-read 32 #x10043000) #x89ABCDEF)
                 (= (mem-read 32 #x50000) #x89ABCDEF) (= (aref sys.gc::*code-lines* #x500) 0)
                 (= (rec-phys #x90040000) #xFFFFFFFF))
      (host-write-string "guard mismatch") (host-newline) (return-from main 1))
    ;; Remap DBAT4. MEM1 stays native, but the old MEM2 block must go.
    (setf (aref (ppu-spr cpu) 569) 2 (ppu-pc cpu) #x80010000)
    (unless (and (rec-translated-p cpu) (= *rec-gc-mem2* 0) (= *rec-held* 0))
      (host-write-string "stale DBAT") (host-newline) (return-from main 1)))
  (host-write-string "Broadway RAM guards and integer accesses passed") (host-newline)
  0)
