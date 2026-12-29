;; Horizon's loader on programs made from tests/os/horizon's assembly
;; (mkfix.cmake): hello.nro, one module that relocates itself (its RELR
;; table, as libnx's crt0 does); and an ExeFS of main.npdm and three NSOs
;; (LZ4): a test rtld (rtld.s), then main, which imports a function (a
;; JUMP_SLOT through the PLT) and a variable (GLOB_DAT, ABS64) from
;; subsdk0. Each is loaded, its module table printed, and run by the A64
;; interpreter to its svc #0x7; the registers are what the assembly says it
;; leaves. The loader relocates nothing, as the console's: each word gets
;; the base one time, from the program's own code ([SWITCHBREW] "Rtld",
;; [SCARLETNX] linker.c). relocate.lisp, which the loader does not call,
;; must write the same words as the test rtld. The same ExeFS with a
;; Switch 2 NPDM (exefs2/) is refused. Only computed values are printed,
;; no path.
(in-package :os.horizon)

(defvar *fails* 0)

(defun want (what got expected)
  (format t "~40A ~16,'0X~:[  WRONG, want ~16,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun show (what v) (format t "~40A ~16,'0X~%" what v))

;; register the host file DIR/NAME and stage the path STRING -> (values ea len)
(defun stage-string (s)
  (let ((p (stage-alloc (length s))))
    (dotimes (i (length s)) (mem-write 8 (+ p i) (char-code (char s i))))
    (values p (length s))))

(defun fix (name)
  (let ((path (concatenate 'string *fix-dir* "/" name)))
    (ref-host-file-slurp path)
    path))

(defun show-modules ()
  (dotimes (m *mod-count*)
    (format t "module ~D~%" m)
    (show "  base" (aref *mod-base* m))
    (show "  size" (aref *mod-size* m))
    (show "  text off, size" (logior (ash (aref *mod-text* m) 32) (aref *mod-text-size* m)))
    (show "  ro off, size" (logior (ash (aref *mod-ro* m) 32) (aref *mod-ro-size* m)))
    (show "  data off, size" (logior (ash (aref *mod-data* m) 32) (aref *mod-data-size* m)))
    (show "  bss" (aref *mod-bss* m))
    (show "  MOD0" (aref *mod-mod0* m))
    (show "  dynamic" (aref *mod-dynamic* m))
    (show "  MOD0 bss start, end" (logior (ash (aref *mod-bss-start* m) 32) (aref *mod-bss-end* m)))
    (show "  symbols" (aref *mod-nsyms* m))))

(defun show-relocations ()
  (show "relocations: RELATIVE" *rel-relative*)
  (show "  RELR" *rel-relr*)
  (show "  ABS64" *rel-abs*)
  (show "  GLOB_DAT" *rel-glob*)
  (show "  JUMP_SLOT" *rel-jump*)
  (show "  unresolved" *rel-unresolved*)
  (show "  unknown" *rel-unknown*))

(defvar *cpu* (make-a64))

;; run from the program's entry, the stack at the top of the space's half
(defun run-program ()
  (setf *cpu* (make-a64))
  (setf (a64-pc *cpu*) *program-entry* (aref (a64-x *cpu*) 31) #x4000000000)
  (let ((n (a64-run *cpu* 0 100000)))
    (show "ran" n)
    (want "  stopped at svc" (a64-exc *cpu*) +exc-syscall+)
    (want "  svc #0x7" (ldb (byte 16 5) (wr32 (a64-pc *cpu*))) 7)))

(defun x (n) (aref (a64-x *cpu*) n))

;;; ---- hello.nro ----
(stage-reset)
(multiple-value-bind (p n) (stage-string (fix "hello.nro"))
  (want "load hello.nro" (program-load-nro p n) fmt-ok))
(show-modules)
(want "entry" *program-entry* +code-base+)
(want "the NRO header kept: NRO0 at 0x10" (wr32 (+ +code-base+ #x10)) #x304F524E)
;; table: &local_a, &local_b, &counter, each a RELR word: as the file has
;; them before the program runs
(want "table[0] before the run: the offset" (wr64 (+ +code-base+ #x2018)) #x2008)
(want "table[2] before the run: the offset" (wr64 (+ +code-base+ #x2028)) #x2000)
(run-program)
;; the base one time: the loader applied none of them, the program each
(want "table[0], RELR, the base one time" (wr64 (+ +code-base+ #x2018)) (+ +code-base+ #x2008))
(want "table[1], RELR, the base one time" (wr64 (+ +code-base+ #x2020)) (+ +code-base+ #x2010))
(want "table[2], RELR, the base one time" (wr64 (+ +code-base+ #x2028)) (+ +code-base+ #x2000))
(want "x0: &counter, from the GOT" (x 0) (+ +code-base+ #x2000))
(want "x1: counter" (x 1) #x0123456789ABCDEF)
(want "x3: local_a" (x 3) #x1111111111111111)
(want "x4: local_b" (x 4) #x2222222222222222)
(want "x5: the table - the GOT" (x 5) 0)
(want "x6: BSS" (x 6) 0)

;;; ---- the ExeFS: main.npdm, rtld, main, subsdk0 ----
(defun load-exefs ()
  (stage-reset)
  (fix "exefs/main.npdm") (fix "exefs/rtld") (fix "exefs/main") (fix "exefs/subsdk0")
  (multiple-value-bind (p n) (stage-string (concatenate 'string *fix-dir* "/exefs"))
    (program-load-exefs p n)))

(want "load the ExeFS" (load-exefs) fmt-ok)
(want "npdm: 64-bit" *npdm-is64* 1)
(want "npdm: 39-bit space" *npdm-aspace* 3)
(want "npdm: priority" *npdm-prio* 44)
(want "npdm: stack" *npdm-stack* #x40000)
(want "npdm: program id" *npdm-title* #x0100000000001234)
(want "modules" *mod-count* 3)
(show-modules)
(want "entry: rtld" *program-entry* +code-base+)
(want "main after rtld" (aref *mod-base* 1) (+ (aref *mod-base* 0) (aref *mod-size* 0)))
(want "subsdk0 after main" (aref *mod-base* 2) (+ (aref *mod-base* 1) (aref *mod-size* 1)))
(let ((name "helper_fn") (at #x5000000000))
  (dotimes (i (length name)) (ww8 (+ at i) (char-code (char name i))))
  (ww8 (+ at (length name)) 0)
  (want "helper_fn found, in subsdk0" (symbol-find at) (+ (aref *mod-base* 2) #x8)))
;; main's &own (RELA RELATIVE, at data + 8): the file holds 0 there, and the
;; loader writes nothing
(want "main's &own before the run: 0" (wr64 (+ (aref *mod-base* 1) #x2008)) 0)
(run-program)
(want "x0: helper_fn(5) = 5 * 3 + 0x40" (x 0) #x4F)
(want "x1: helper_value through main's GOT" (x 1) #x40)
(want "x2: main's own data, RELATIVE" (x 2) #x3333333333333333)
(want "x3: helper_value through main's table, ABS64" (x 3) #x40)
(want "main's &own, from rtld: the base one time" (wr64 (+ (aref *mod-base* 1) #x2008))
      (+ (aref *mod-base* 1) #x2000))

;; relocate.lisp against the test rtld: the words of main's and subsdk0's
;; data after the run, then after a new load and relocate-all
(defun data-words (m)
  (let ((a (+ (aref *mod-base* m) (aref *mod-data* m))))
    (loop for i below (floor (aref *mod-data-size* m) 8) collect (wr64 (+ a (* 8 i))))))
(let ((by-rtld (append (data-words 1) (data-words 2))))
  (want "load the ExeFS again" (load-exefs) fmt-ok)
  (relocate-all)
  (show-relocations)
  (let ((by-lisp (append (data-words 1) (data-words 2))))
    (show "data words compared" (length by-rtld))
    (want "  relocate-all and rtld differ in" (count nil (mapcar #'= by-rtld by-lisp)) 0)))

;; AArch64 TLS relocations (DTPMOD64, DTPREL64, TPREL64) against loaded modules 1 (main) and 2 (subsdk0)
(let* ((base1 (aref *mod-base* 1))
       (slot (aref *mod-data* 1))
       (nsyms1 (aref *mod-nsyms* 1))
       (symtab1 (aref *mod-symtab* 1))
       (strtab1 (aref *mod-strtab* 1))
       (helper-sym (loop for i below nsyms1
                         for nidx = (wr32 (+ base1 symtab1 (* i os.horizon::+sym-size+)))
                         when (and (/= nidx 0)
                                   (= (wr8 (+ base1 strtab1 nidx)) (char-code #\h))
                                   (string= "helper_fn"
                                            (let ((p (+ base1 strtab1 nidx)))
                                              (coerce (loop for k from 0 below 9 collect (code-char (wr8 (+ p k)))) 'string))))
                         return i)))
  (relocate-reset)
  (setf (aref os.horizon::*mod-tls-off* 1) #x10
        (aref os.horizon::*mod-tls-off* 2) #x50)
  (relocate-one 1 slot os.horizon::+r-tls-dtpmod64+ 0 0)
  (want "TLS DTPMOD64 sym=0 -> module id 2 (1-based for mod 1)" (wr64 (+ base1 slot)) 2)
  (relocate-one 1 slot os.horizon::+r-tls-dtprel64+ 0 #x28)
  (want "TLS DTPREL64 sym=0 addend #x28 -> #x28" (wr64 (+ base1 slot)) #x28)
  (relocate-one 1 slot os.horizon::+r-tls-tprel64+ 0 #x28)
  (want "TLS TPREL64 sym=0 addend #x28 -> #x38" (wr64 (+ base1 slot)) #x38)
  (when helper-sym
    (relocate-one 1 slot os.horizon::+r-tls-dtpmod64+ helper-sym 0)
    (want "TLS DTPMOD64 helper_fn -> mod id 3 (subsdk0)" (wr64 (+ base1 slot)) 3)
    (relocate-one 1 slot os.horizon::+r-tls-dtprel64+ helper-sym #x10)
    (want "TLS DTPREL64 helper_fn + #x10 -> #x18" (wr64 (+ base1 slot)) #x18)
    (relocate-one 1 slot os.horizon::+r-tls-tprel64+ helper-sym #x10)
    (want "TLS TPREL64 helper_fn + #x10 -> #x68" (wr64 (+ base1 slot)) #x68))
  (want "TLS relocations counted" os.horizon::*rel-tls* (if helper-sym 6 3))
  (want "TLS unknown relocations" os.horizon::*rel-unknown* 0)
  (os.horizon::tls-offsets-reset))

;;; ---- the same ExeFS with a Switch 2 NPDM: refused by name ----
(stage-reset)
(fix "exefs2/main.npdm") (fix "exefs2/rtld") (fix "exefs2/main") (fix "exefs2/subsdk0")
(multiple-value-bind (p n) (stage-string (concatenate 'string *fix-dir* "/exefs2"))
  (want "a Switch 2 NPDM refused" (program-load-exefs p n) fmt-e-unsupported))
(want "  no module loaded" *mod-count* 0)

;; NSO segment SHA-256 verification (flags bits 3-5 vs header hashes at 0xA0)
(flet ((pw32 (a v) (dotimes (i 4) (mem-write 8 (+ a i) (ldb (byte 8 (* 8 i)) v)))))
  (stage-reset)
  (module-reset)
  (let* ((f (stage-alloc #x110))
         (text-off #x100)
         (text-len #x10))
    (dotimes (i #x110) (mem-write 8 (+ f i) 0))
    (loop for ch across "NSO0" for i from 0 do (mem-write 8 (+ f i) (char-code ch)))
    (pw32 (+ f #x0C) #x08)      ; bit 3 = text hash present
    (pw32 (+ f #x10) text-off)  ; text file offset
    (pw32 (+ f #x14) 0)         ; text mem offset
    (pw32 (+ f #x18) text-len)  ; text size
    (dotimes (i text-len) (mem-write 8 (+ f text-off i) (logand (+ #x41 i) #xFF)))
    (lib:sha256-message (+ f text-off) text-len (+ f #xA0))
    (multiple-value-bind (p n) (stage-string "sha.nso")
      (want "NSO segment SHA-256 verified -> mod >= 0" (if (>= (nso-load f #x110 p n) 0) 1 0) 1)
      (mem-write 8 (+ f #xA0) (logxor (mem-read 8 (+ f #xA0)) 1))
      (module-reset)
      (want "NSO segment SHA-256 mismatch -> fmt-e-format" (nso-load f #x110 p n) fmt-e-format))))

;; Chunked multi-block nso-sha256-match-p across padding and 64 KiB chunk boundaries
(let ((wbase #x09000000)
      (sha-ok 1)
      (hash-mis-ok 1)
      (data-mis-ok 1))
  (dolist (len '(0 55 56 64 65 65592 65601))
    (stage-reset)
    (let* ((src (stage-alloc (max 1 len)))
           (hash (stage-alloc 32)))
      (dotimes (i len)
        (mem-write 8 (+ src i) (logand (+ (* i 37) (ash i -7) 13) #xFF)))
      (when (> len 0)
        (host-wmem-copy-from-flat wbase src len))
      (lib:sha256-message src len hash)
      (unless (nso-sha256-match-p wbase len hash)
        (setq sha-ok 0))
      ;; Digest mismatch (flip last digest byte)
      (mem-write 8 (+ hash 31) (logxor (mem-read 8 (+ hash 31)) 1))
      (when (nso-sha256-match-p wbase len hash)
        (setq hash-mis-ok 0))
      (mem-write 8 (+ hash 31) (logxor (mem-read 8 (+ hash 31)) 1))
      ;; Wide payload mismatch (flip last byte, and chunk-2 byte when >64 KiB)
      (when (> len 0)
        (let ((pos (- len 1)))
          (ww8 (+ wbase pos) (logxor (wr8 (+ wbase pos)) #x80))
          (when (nso-sha256-match-p wbase len hash)
            (setq data-mis-ok 0))
          (ww8 (+ wbase pos) (logxor (wr8 (+ wbase pos)) #x80))))
      (when (> len #x10000)
        (ww8 (+ wbase #x10000) (logxor (wr8 (+ wbase #x10000)) 1))
        (when (nso-sha256-match-p wbase len hash)
          (setq data-mis-ok 0))
        (ww8 (+ wbase #x10000) (logxor (wr8 (+ wbase #x10000)) 1)))))
  (want "nso-sha256-match-p boundary lengths ok" sha-ok 1)
  (want "nso-sha256-match-p digest mismatch ok" hash-mis-ok 1)
  (want "nso-sha256-match-p payload mismatch ok" data-mis-ok 1)
  ;; Low-staging fallback to 128-byte buffer (only 192 bytes left in stage)
  (stage-reset)
  (let* ((len 300)
         (src (stage-alloc len))
         (hash (stage-alloc 32)))
    (dotimes (i len) (mem-write 8 (+ src i) (logand (+ (* i 19) 5) #xFF)))
    (host-wmem-copy-from-flat wbase src len)
    (lib:sha256-message src len hash)
    (let ((saved *stage-top*)
          (tight (- (+ stage-base stage-size) 192)))
      (setq *stage-top* tight)
      (let ((ok (if (nso-sha256-match-p wbase len hash) 1 0))
            (restored (if (= *stage-top* tight) 1 0)))
        (setq *stage-top* saved)
        (want "nso-sha256-match-p 128B fallback ok" ok 1)
        (want "nso-sha256-match-p restores *stage-top*" restored 1)))))

;; Uncompressed multi-chunk NSO load (odd >64 KiB text + empty hashed ro) via bulk flat->wide copy
(flet ((pw32 (a v) (dotimes (i 4) (mem-write 8 (+ a i) (ldb (byte 8 (* 8 i)) v)))))
  (stage-reset)
  (module-reset)
  (let* ((text-off #x100)
         (text-len 65601)
         (total (+ text-off text-len))
         (f (stage-alloc total)))
    (dotimes (i #x100) (mem-write 8 (+ f i) 0))
    (loop for ch across "NSO0" for i from 0 do (mem-write 8 (+ f i) (char-code ch)))
    (pw32 (+ f #x0C) #x18)          ; uncompressed; bits 3 and 4 = text + ro SHA-256 checked
    (pw32 (+ f #x10) text-off)      ; text file off
    (pw32 (+ f #x14) 0)             ; text mem off
    (pw32 (+ f #x18) text-len)      ; text size (65601 = 64 KiB + 65 B)
    (pw32 (+ f #x20) text-off)      ; ro file off
    (pw32 (+ f #x24) #x11000)       ; ro mem off
    (pw32 (+ f #x28) 0)             ; ro size = 0 (empty segment)
    (dotimes (i text-len)
      (mem-write 8 (+ f text-off i) (logand (+ (* i 23) (ash i -5) 7) #xFF)))
    (lib:sha256-message (+ f text-off) text-len (+ f #xA0))
    (lib:sha256-message (+ f text-off) 0 (+ f #xC0))
    (ww8 (+ +code-base+ text-len) #xCC)
    (multiple-value-bind (p n) (stage-string "raw64k.nso")
      (let* ((m (nso-load f total p n))
             (base (if (>= m 0) (aref *mod-base* m) 0))
             (match 1))
        (when (>= m 0)
          (dotimes (i text-len)
            (when (/= (wr8 (+ base i)) (mem-read 8 (+ f text-off i)))
              (setq match 0))))
        (want "uncompressed >64 KiB NSO load ok" (if (>= m 0) 1 0) 1)
        (want "uncompressed >64 KiB NSO bytes match" match 1)
        (want "uncompressed >64 KiB NSO guard intact" (wr8 (+ base text-len)) #xCC)))))

;; Synthetic uncompressed NRO load with odd multi-page image size via bulk flat->wide copy
(flet ((pw32 (a v) (dotimes (i 4) (mem-write 8 (+ a i) (ldb (byte 8 (* 8 i)) v)))))
  (stage-reset)
  (module-reset)
  (let* ((img #x2035)
         (f (stage-alloc img)))
    (dotimes (i img) (mem-write 8 (+ f i) (logand (+ (* i 31) 9) #xFF)))
    (dotimes (i #x80) (mem-write 8 (+ f i) 0))
    (loop for ch across "NRO0" for i from 0 do (mem-write 8 (+ f #x10 i) (char-code ch)))
    (pw32 (+ f #x18) img)
    (pw32 (+ f #x20) 0)        (pw32 (+ f #x24) #x1000)
    (pw32 (+ f #x28) #x1000)   (pw32 (+ f #x2C) #x1000)
    (pw32 (+ f #x30) #x2000)   (pw32 (+ f #x34) #x35)
    (ww8 (+ +code-base+ img) #xDD)
    (multiple-value-bind (p n) (stage-string "odd.nro")
      (let* ((m (nro-load f img p n))
             (base (if (>= m 0) (aref *mod-base* m) 0))
             (match 1))
        (when (>= m 0)
          (dotimes (i img)
            (when (/= (wr8 (+ base i)) (mem-read 8 (+ f i)))
              (setq match 0))))
        (want "odd multi-page NRO load ok" (if (>= m 0) 1 0) 1)
        (want "odd multi-page NRO bytes match" match 1)
        (want "odd multi-page NRO guard intact" (wr8 (+ base img)) #xDD)))))

;; zero-module-bss with unaligned multi-page and intra-page spans via host-wmem-zero
(progn
  (module-reset)
  (let ((m (module-add +mod-nso+ 0 0 #x6000 0)))
    (let ((base (aref *mod-base* m))
          (mp-ok 1)
          (ip-ok 1))
      ;; Multi-page unaligned span: [#x1005, #x400B) with guards at #x1004 and #x400B
      (dotimes (i (+ (- #x400B #x1005) 2)) (ww8 (+ base #x1004 i) #xAA))
      (setf (aref *mod-mod0* m) #x100
            (aref *mod-bss-start* m) #x1005
            (aref *mod-bss-end* m) #x400B)
      (zero-module-bss m)
      (unless (and (= (wr8 (+ base #x1004)) #xAA) (= (wr8 (+ base #x400B)) #xAA))
        (setq mp-ok 0))
      (dotimes (i (- #x400B #x1005))
        (when (/= (wr8 (+ base #x1005 i)) 0) (setq mp-ok 0)))
      ;; Intra-page unaligned span: [#x1003, #x100A) with guards at #x1002 and #x100A
      (dotimes (i (+ (- #x100A #x1003) 2)) (ww8 (+ base #x1002 i) #x55))
      (setf (aref *mod-bss-start* m) #x1003
            (aref *mod-bss-end* m) #x100A)
      (zero-module-bss m)
      (unless (and (= (wr8 (+ base #x1002)) #x55) (= (wr8 (+ base #x100A)) #x55))
        (setq ip-ok 0))
      (dotimes (i (- #x100A #x1003))
        (when (/= (wr8 (+ base #x1003 i)) 0) (setq ip-ok 0)))
      (want "zero-module-bss unaligned multi-page ok" mp-ok 1)
      (want "zero-module-bss unaligned intra-page ok" ip-ok 1))))

(format t "~:[FAIL~;PASS~]~%" (= *fails* 0))
