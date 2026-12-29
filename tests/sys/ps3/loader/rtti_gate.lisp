;;;; rtti_gate.lisp - cold-start RTTI gating when *LDR-RTTI-ENABLED* is 0 (--interp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps3.loader)

(defconstant +rg-elf+ #x52000000)

(defun make-gate-elf (ea &key (symtab t))
  "minimal PPU ELF64 with one Itanium class vtable (and optional .symtab) -> size"
  (loop for i below #xEC0 do (w8 (+ ea i) 0))
  (w32 ea #x7F454C46) (w8 (+ ea 4) 2) (w8 (+ ea 5) 2) (w8 (+ ea 6) 1) (w8 (+ ea 7) #x66)
  (w16 (+ ea 16) 2) (w16 (+ ea 18) 21) (w32 (+ ea 20) 1) (w64 (+ ea 24) #x20000)
  (w64 (+ ea 32) #x40) (w64 (+ ea 40) (if symtab #xE00 0)) (w16 (+ ea 52) #x40) (w16 (+ ea 54) #x38)
  (w16 (+ ea 56) 2) (w16 (+ ea 58) #x40) (w16 (+ ea 60) (if symtab 3 0)) (w16 (+ ea 62) 0)
  (put-phdr (+ ea #x40) 1 5 #x100 #x10000 #x100 #x100)
  (put-phdr (+ ea #x78) 1 6 #x200 #x20000 #x300 #x1000)
  (dotimes (k 64) (w32 (+ ea #x100 (* 4 k)) #x4E800020))
  (flet ((d (va) (+ ea #x200 (- va #x20000))))
    ;; OPDs at 0x20000..0x20020
    (dotimes (k 4) (w32 (d (+ #x20000 (* 8 k))) (+ #x10000 (* 16 k))) (w32 (+ (d (+ #x20000 (* 8 k))) 4) #x28000))
    ;; Class name "4Base" at 0x20100
    (poke-string (d #x20100) "4Base")
    ;; __class_type_info vtable at 0x20180 (address point 0x20188, 2 slots)
    (w32 (d #x20180) 0) (w32 (d #x20184) 0) (w32 (d #x20188) #x20010) (w32 (d #x2018C) #x20018)
    ;; type_info for 4Base at 0x20080
    (w32 (d #x20080) #x20188) (w32 (d #x20084) #x20100)
    ;; vtable for 4Base at 0x20200 (address point 0x20208, 2 slots)
    (w32 (d #x20200) 0) (w32 (d #x20204) #x20080) (w32 (d #x20208) #x20000) (w32 (d #x2020C) #x20008))
  (let ((str (+ ea #xC00))
        (syms '(("_ZTVN10__cxxabiv117__class_type_infoE" #x20180 16)
                ("_ZTV4Base" #x20200 16)))
        (at 1))
    (loop for s in syms for i from 1
          for e = (+ ea #x800 (* 24 i))
          do (poke-string (+ str at) (first s))
             (w32 e at) (w8 (+ e 4) #x11) (w16 (+ e 6) 2) (w64 (+ e 8) (second s)) (w64 (+ e 16) (third s))
             (setq at (+ at (length (first s)) 1)))
    (let ((sh (+ ea #xE00)))
      (w32 (+ sh #x40 4) 2) (w64 (+ sh #x40 24) #x800) (w64 (+ sh #x40 32) (* 24 (1+ (length syms))))
      (w32 (+ sh #x40 40) 2) (w32 (+ sh #x40 44) 1) (w64 (+ sh #x40 56) 24)
      (w32 (+ sh #x80 4) 3) (w64 (+ sh #x80 24) #xC00) (w64 (+ sh #x80 32) at)))
  #xEC0)

;; 1. Gated off (--interp) with symtab: RTTI skipped and tables reset
(setq *ldr-rtti-enabled* 0)
(let ((n (make-gate-elf +rg-elf+ :symtab t)))
  (check "load symtab ELF with RTTI gated off" (ldr-load-elf +rg-elf+ n) ldr-ok))
(check "symtab RTTI skipped" (list ps3-vtsym-nsym ps3-rtti-nvt ps3-rtti-ncls) '(0 0 0))

;; 2. Gated off (--interp) without symtab (shape scan): RTTI skipped
(let ((n (make-gate-elf +rg-elf+ :symtab nil)))
  (check "load stripped ELF with RTTI gated off" (ldr-load-elf +rg-elf+ n) ldr-ok))
(check "shape-scan RTTI skipped" (list ps3-vtsym-nsym ps3-rtti-nvt ps3-rtti-ncls) '(0 0 0))

;; 3. Re-enabled (default): both symtab and shape-scan paths work normally
(setq *ldr-rtti-enabled* 1)
(let ((n (make-gate-elf +rg-elf+ :symtab t)))
  (check "reload symtab ELF with RTTI enabled" (ldr-load-elf +rg-elf+ n) ldr-ok))
(check "symtab RTTI restored" (list ps3-vtsym-nsym ps3-rtti-nvt ps3-rtti-ncls) '(2 2 1))

(let ((n (make-gate-elf +rg-elf+ :symtab nil)))
  (check "reload stripped ELF with RTTI enabled" (ldr-load-elf +rg-elf+ n) ldr-ok))
(check "shape-scan RTTI restored" (list ps3-vtsym-nsym ps3-rtti-nvt ps3-rtti-ncls) '(0 2 1))
