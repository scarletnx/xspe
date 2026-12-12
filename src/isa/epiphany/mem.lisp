;;;; mem.lisp - Adapteva Epiphany load/store (byte/half/word/doubleword), testset and movts/movfs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.epiphany)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ep-ld-form (rd-sym addr-sym width)
    (ecase width
      (8 `(set-gpr ,rd-sym (mem-read 8 ,addr-sym :le)))
      (16 `(set-gpr ,rd-sym (mem-read 16 ,addr-sym :le)))
      (32 `(set-gpr ,rd-sym (mem-read 32 ,addr-sym :le)))
      (64 `(let ((k (logand ,rd-sym 62)))
             (declare (type u8 k))
             (set-gpr k (mem-read 32 ,addr-sym :le))
             (set-gpr (+ k 1) (mem-read 32 (wrap 32 (+ ,addr-sym 4)) :le))))))

  (defun ep-st-form (rd-sym addr-sym width)
    (ecase width
      (8 `(mem-write 8 ,addr-sym (wrap 8 (gpr ,rd-sym)) :le))
      (16 `(mem-write 16 ,addr-sym (wrap 16 (gpr ,rd-sym)) :le))
      (32 `(mem-write 32 ,addr-sym (gpr ,rd-sym) :le))
      (64 `(let ((k (logand ,rd-sym 62)))
             (declare (type u8 k))
             (mem-write 32 ,addr-sym (gpr k) :le)
             (mem-write 32 (wrap 32 (+ ,addr-sym 4)) (gpr (+ k 1)) :le)))))

  (defun ep-b-ls-idx (e store-p post-p width)
    (let ((has-sub (member :f-addsubx (epe-fields e))))
      `((let* ((rd-i ,(ep-rd-expr e))
               (rn-i ,(ep-rn-expr e))
               (rm-i ,(ep-rm-expr e))
               (base (gpr rn-i))
               (off (gpr rm-i))
               (sub-p ,(if has-sub '(ldb (byte 1 20) insn) 0))
               (mod-addr (if (/= sub-p 0)
                             (wrap 32 (- base off))
                             (wrap 32 (+ base off))))
               (ea ,(if post-p 'base 'mod-addr)))
          (declare (type u8 rd-i rn-i rm-i sub-p) (type u32 base off mod-addr ea))
          ,(if store-p
               (ep-st-form 'rd-i 'ea width)
               (ep-ld-form 'rd-i 'ea width))
          ,@(when post-p
              `((set-gpr rn-i mod-addr)))))))

  (defun ep-b-ls-disp (e store-p post-p width)
    (let ((has-sub (member :f-subd (epe-fields e)))
          (shift (ecase width (8 0) (16 1) (32 2) (64 3))))
      `((let* ((rd-i ,(ep-rd-expr e))
               (rn-i ,(ep-rn-expr e))
               (base (gpr rn-i))
               (off (wrap 32 (ash ,(ep-disp-expr e) ,shift)))
               (sub-p ,(if has-sub '(ldb (byte 1 24) insn) 0))
               (mod-addr (if (/= sub-p 0)
                             (wrap 32 (- base off))
                             (wrap 32 (+ base off))))
               (ea ,(if post-p 'base 'mod-addr)))
          (declare (type u8 rd-i rn-i sub-p) (type u32 base off mod-addr ea))
          ,(if store-p
               (ep-st-form 'rd-i 'ea width)
               (ep-ld-form 'rd-i 'ea width))
          ,@(when post-p
              `((set-gpr rn-i mod-addr)))))))

  (defun ep-b-testset (e width)
    `((let* ((rd-i ,(ep-rd-expr e))
             (rn-i ,(ep-rn-expr e))
             (rm-i ,(ep-rm-expr e))
             (newv (gpr rd-i))
             (sub-p (ldb (byte 1 20) insn))
             (ea (if (/= sub-p 0)
                     (wrap 32 (- (gpr rn-i) (gpr rm-i)))
                     (wrap 32 (+ (gpr rn-i) (gpr rm-i)))))
             (oldv (mem-read ,width ea :le)))
        (declare (type u8 rd-i rn-i rm-i sub-p) (type u32 newv ea oldv))
        (set-gpr rd-i oldv)
        (when (= oldv 0)
          (mem-write ,width ea (wrap ,width newv) :le)))))

  (defun ep-b-ldrb-x (e) (ep-b-ls-idx e nil nil 8))
  (defun ep-b-ldrb-p (e) (ep-b-ls-idx e nil t 8))
  (defun ep-b-ldrb-d (e) (ep-b-ls-disp e nil nil 8))
  (defun ep-b-ldrb-dpm (e) (ep-b-ls-disp e nil t 8))

  (defun ep-b-ldrh-x (e) (ep-b-ls-idx e nil nil 16))
  (defun ep-b-ldrh-p (e) (ep-b-ls-idx e nil t 16))
  (defun ep-b-ldrh-d (e) (ep-b-ls-disp e nil nil 16))
  (defun ep-b-ldrh-dpm (e) (ep-b-ls-disp e nil t 16))

  (defun ep-b-ldr-x (e) (ep-b-ls-idx e nil nil 32))
  (defun ep-b-ldr-p (e) (ep-b-ls-idx e nil t 32))
  (defun ep-b-ldr-d (e) (ep-b-ls-disp e nil nil 32))
  (defun ep-b-ldr-dpm (e) (ep-b-ls-disp e nil t 32))

  (defun ep-b-ldrd-x (e) (ep-b-ls-idx e nil nil 64))
  (defun ep-b-ldrd-p (e) (ep-b-ls-idx e nil t 64))
  (defun ep-b-ldrd-d (e) (ep-b-ls-disp e nil nil 64))
  (defun ep-b-ldrd-dpm (e) (ep-b-ls-disp e nil t 64))

  (defun ep-b-strb-x (e) (ep-b-ls-idx e t nil 8))
  (defun ep-b-strb-p (e) (ep-b-ls-idx e t t 8))
  (defun ep-b-strb-d (e) (ep-b-ls-disp e t nil 8))
  (defun ep-b-strb-dpm (e) (ep-b-ls-disp e t t 8))

  (defun ep-b-strh-x (e) (ep-b-ls-idx e t nil 16))
  (defun ep-b-strh-p (e) (ep-b-ls-idx e t t 16))
  (defun ep-b-strh-d (e) (ep-b-ls-disp e t nil 16))
  (defun ep-b-strh-dpm (e) (ep-b-ls-disp e t t 16))

  (defun ep-b-str-x (e) (ep-b-ls-idx e t nil 32))
  (defun ep-b-str-p (e) (ep-b-ls-idx e t t 32))
  (defun ep-b-str-d (e) (ep-b-ls-disp e t nil 32))
  (defun ep-b-str-dpm (e) (ep-b-ls-disp e t t 32))

  (defun ep-b-strd-x (e) (ep-b-ls-idx e t nil 64))
  (defun ep-b-strd-p (e) (ep-b-ls-idx e t t 64))
  (defun ep-b-strd-d (e) (ep-b-ls-disp e t nil 64))
  (defun ep-b-strd-dpm (e) (ep-b-ls-disp e t t 64))

  (defun ep-b-testsetb (e) (ep-b-testset e 8))
  (defun ep-b-testseth (e) (ep-b-testset e 16))
  (defun ep-b-testset32 (e) (ep-b-testset e 32))

  (defun ep-b-movts (e bank)
    `((ep-write-cr cpu ,bank ,(ep-sn-expr e) (gpr ,(ep-rd-expr e)))))

  (defun ep-b-movfs (e bank)
    `((set-gpr ,(ep-rd-expr e) (ep-read-cr cpu ,bank ,(ep-sn-expr e)))))

  (defun ep-b-movts0 (e) (ep-b-movts e 0))
  (defun ep-b-movts1 (e) (ep-b-movts e 1))
  (defun ep-b-movts2 (e) (ep-b-movts e 2))
  (defun ep-b-movts3 (e) (ep-b-movts e 3))

  (defun ep-b-movfs0 (e) (ep-b-movfs e 0))
  (defun ep-b-movfs1 (e) (ep-b-movfs e 1))
  (defun ep-b-movfs2 (e) (ep-b-movfs e 2))
  (defun ep-b-movfs3 (e) (ep-b-movfs e 3)))

(defep (ldrbx16.s ldrbx.l) ep-b-ldrb-x)
(defep (ldrbp16.s ldrbp.l) ep-b-ldrb-p)
(defep (ldrbd16.s ldrbd.l) ep-b-ldrb-d)
(defep (ldrbdpm.l) ep-b-ldrb-dpm)

(defep (ldrhx16.s ldrhx.l) ep-b-ldrh-x)
(defep (ldrhp16.s ldrhp.l) ep-b-ldrh-p)
(defep (ldrhd16.s ldrhd.l) ep-b-ldrh-d)
(defep (ldrhdpm.l) ep-b-ldrh-dpm)

(defep (ldrx16.s ldrx.l) ep-b-ldr-x)
(defep (ldrp16.s ldrp.l) ep-b-ldr-p)
(defep (ldrd16.s ldrd.l) ep-b-ldr-d)
(defep (ldrdpm.l) ep-b-ldr-dpm)

(defep (ldrdx16.s ldrdx.l) ep-b-ldrd-x)
(defep (ldrdp16.s ldrdp.l) ep-b-ldrd-p)
(defep (ldrdd16.s ldrdd.l) ep-b-ldrd-d)
(defep (ldrddpm.l) ep-b-ldrd-dpm)

(defep (strbx16 strbx) ep-b-strb-x)
(defep (strbp16 strbp) ep-b-strb-p)
(defep (strbd16 strbd) ep-b-strb-d)
(defep (strbdpm) ep-b-strb-dpm)

(defep (strhx16 strhx) ep-b-strh-x)
(defep (strhp16 strhp) ep-b-strh-p)
(defep (strhd16 strhd) ep-b-strh-d)
(defep (strhdpm) ep-b-strh-dpm)

(defep (strx16 strx) ep-b-str-x)
(defep (strp16 strp) ep-b-str-p)
(defep (strd16 strd) ep-b-str-d)
(defep (strdpm) ep-b-str-dpm)

(defep (strdx16 strdx) ep-b-strd-x)
(defep (strdp16 strdp) ep-b-strd-p)
(defep (strdd16 strdd) ep-b-strd-d)
(defep (strddpm) ep-b-strd-dpm)

(defep (testsetbt) ep-b-testsetb)
(defep (testsetht) ep-b-testseth)
(defep (testsett) ep-b-testset32)

(defep (movts16 movts6) ep-b-movts0)
(defep (movtsdma) ep-b-movts1)
(defep (movtsmem) ep-b-movts2)
(defep (movtsmesh) ep-b-movts3)

(defep (movfs16 movfs6) ep-b-movfs0)
(defep (movfsdma) ep-b-movfs1)
(defep (movfsmem) ep-b-movfs2)
(defep (movfsmesh) ep-b-movfs3)
