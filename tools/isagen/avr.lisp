;;;; avr.lisp - the AVR opcode table of GNU binutils as src/isa/avr/gen/opcodes.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: in (binutils' include/opcode/avr.h, GPL-3.0-or-later), version (the binutils version).
;;;; It reads every AVR_INSN (name, constr, opcode, nwords, isa, binopcode) entry and writes one
;;;;
;;;;   (defavrenc add "000011 r1:1 rd:5 r0:4" :nwords 1 :ext :avr1200 :constr "r,r" :also ("lsl"))
;;;;
;;;; per canonical instruction encoding, in the notation of definsn (src/core/isa.lisp) over the 16-bit
;;;; little-endian instruction word (MSB first).
;;;;
;;;; Aliases that share an encoding with a general form (clc..clz and sec..sez of bclr/bset; brcc..brvs
;;;; of brbc/brbs; clr/lsl/rol/tst of eor/add/adc/and; cbr/ser/sbr of andi/ldi/ori) are recorded in :also
;;;; on the general instruction so that one definsn covers each encoding. The pseudo-instruction __gcc_isr
;;;; (hidden behind nop in binutils) is skipped.
;;;;
;;;; Multi-form entries in avr.h that use '+' (lpm/elpm/spm with Z+) or '!' / 'ee' / '-+' (ld/st indirect,
;;;; post-increment and pre-decrement) are expanded deterministically from their bit patterns in avr.h:
;;;;   lpm/elpm "r,z"  -> lpm-z, elpm-z (inc:1 selects Z vs Z+)
;;;;   spm "z"         -> spm-z+ (bit 4 = 1; bit 4 = 0 is spm)
;;;;   lds/sts "d,j"   -> lds16, sts16 (AVRrc / AVRTINY 1-word forms; 2-word forms stay lds, sts)
;;;;   ld/st "r,e"     -> ld-x, ld-x+, ld--x, ld-y+, ld--y, ld-z+, ld--z (with !=1), plus ld-yz/st-yz
;;;;                      (q=0 on AVRTINY, where ldd/std are absent and 1010xxxx is lds16/sts16).
;;;;
;;;; The output depends only on the table, so a rerun gives identical bytes.

(in-package :isagen)

(defun avr-strip-comments (text)
  "TEXT with C comments turned into spaces (preserving string literals)"
  (with-output-to-string (o)
    (let ((i 0) (n (length text)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond ((and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\*))
                        (let ((e (search "*/" text :start2 (+ i 2))))
                          (unless e (die "an open comment"))
                          (write-char #\Space o)
                          (setq i (+ e 2))))
                       ((and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\/))
                        (setq i (or (position #\Newline text :start i) n)))
                       ((char= c #\")
                        (let ((j (1+ i)))
                          (loop while (and (< j n) (char/= (char text j) #\"))
                                do (when (char= (char text j) #\\) (incf j)) (incf j))
                          (write-string (subseq text i (min n (1+ j))) o)
                          (setq i (1+ j))))
                       (t (write-char c o) (incf i))))))))

(defun avr-ident-char-p (c) (or (alphanumericp c) (char= c #\_)))

(defun avr-read-ident (s what)
  (scan-skip-space s)
  (let* ((text (scan-text s)) (start (scan-pos s)))
    (loop while (and (scan-peek s) (avr-ident-char-p (scan-peek s))) do (incf (scan-pos s)))
    (when (= start (scan-pos s)) (die "~A: identifier expected at \"~A\"" what (scan-near s)))
    (subseq text start (scan-pos s))))

(defun avr-read-string (s what)
  (scan-skip-space s)
  (scan-expect s #\" what)
  (let* ((start (scan-pos s)) (end (or (position #\" (scan-text s) :start start) (die "~A: open string" what))))
    (setf (scan-pos s) (1+ end))
    (subseq (scan-text s) start end)))

(defun avr-parse-entries (text)
  "every AVR_INSN (name, constr, opcode, nwords, isa, binopcode) in TEXT"
  (let ((s (make-scan text)) (out nil))
    (loop
      (let ((at (search "AVR_INSN" (scan-text s) :start2 (scan-pos s))))
        (unless at (return (nreverse out)))
        (setf (scan-pos s) (+ at 8))
        (scan-skip-space s)
        (when (eql (scan-peek s) #\()
          (incf (scan-pos s))
          (let* ((name (avr-read-ident s "AVR_INSN name"))
                 (constr (progn (scan-expect s #\, name) (avr-read-string s name)))
                 (opcode (progn (scan-expect s #\, name) (avr-read-string s name)))
                 (nwords (progn (scan-expect s #\, name) (scan-c-integer s name)))
                 (isa (progn (scan-expect s #\, name) (avr-read-ident s name)))
                 (binop (progn (scan-expect s #\, name) (scan-c-integer s name))))
            (scan-expect s #\) name)
            (unless (= (length opcode) 16)
              (die "~A: opcode pattern ~S is not 16 bits" name opcode))
            (push (list name constr opcode nwords isa binop) out)))))))

(defun avr-check-binop (name pattern binop)
  "verify that every fixed 0/1 bit in PATTERN matches BINOP"
  (loop for i from 0 below 16
        for c = (char pattern i)
        for bit = (- 15 i)
        do (when (and (char= c #\0) (logbitp bit binop))
             (die "~A: bit ~D is 0 in ~S but 1 in #x~4,'0X" name bit pattern binop))
           (when (and (char= c #\1) (not (logbitp bit binop)))
             (die "~A: bit ~D is 1 in ~S but 0 in #x~4,'0X" name bit pattern binop))))

(defun avr-ext-keyword (isa constr)
  "map binutils' AVR_ISA_* macro name to our model feature keyword"
  (cond ((string= isa "AVR_ISA_1200") ":avr1200")
        ((string= isa "AVR_ISA_TINY1") ":lpm")
        ((string= isa "AVR_ISA_LPMX") ":lpmx")
        ((string= isa "AVR_ISA_2xxxa") ":sram")
        ((string= isa "AVR_ISA_2xxx") ":avr2")
        ((string= isa "AVR_ISA_TINY") ":tiny")
        ((string= isa "AVR_ISA_MEGA") ":mega")
        ((string= isa "AVR_ISA_MUL") ":mul")
        ((string= isa "AVR_ISA_ELPM") ":elpm")
        ((string= isa "AVR_ISA_ELPMX") ":elpmx")
        ((string= isa "AVR_ISA_SPM") ":spm")
        ((string= isa "AVR_ISA_BRK") ":brk")
        ((string= isa "AVR_ISA_EIND") ":eind")
        ((string= isa "AVR_ISA_MOVW") ":movw")
        ((string= isa "AVR_ISA_SPMX") ":spmx")
        ((string= isa "AVR_ISA_DES") ":des")
        ((string= isa "AVR_ISA_RMW") ":rmw")
        (t (die "unknown AVR ISA tag ~A" isa))))

(defun avr-split-runs (pattern)
  "split 16-char PATTERN into ((char . length) ...) runs, MSB first"
  (let ((out nil) (i 0) (n (length pattern)))
    (loop while (< i n)
          do (let ((c (char pattern i)) (j (1+ i)))
               (if (or (char= c #\0) (char= c #\1))
                   (progn
                     (loop while (and (< j n) (or (char= (char pattern j) #\0) (char= (char pattern j) #\1)))
                           do (incf j))
                     (push (cons :bits (subseq pattern i j)) out))
                   (progn
                     (loop while (and (< j n) (char= (char pattern j) c)) do (incf j))
                     (push (cons c (- j i)) out)))
               (setq i j)))
    (nreverse out)))

(defun avr-field-base (ch constr)
  "base field name for pattern letter CH under constraint CONSTR"
  (case ch
    (#\d (cond ((or (search "d" constr) (search "v" constr)) "rd4")
               ((search "w" constr) "rw")
               ((search "a" constr) "rd3")
               (t "rd")))
    (#\r (cond ((or (search "d,d" constr) (search "v,v" constr)) "rr4")
               ((search "a,a" constr) "rr3")
               (t "rr")))
    (#\K "k")
    (#\k "k")
    (#\P "p")
    (#\p "p")
    (#\s "s")
    (#\S "s")
    (#\l "k")
    (#\L "k")
    (#\h "h")
    (#\E "k")
    (#\o "q")
    (#\b "yz")
    (#\+ "inc")
    (t (die "unknown pattern char ~C in constr ~S" ch constr))))

(defun avr-pattern->encoding (pattern constr)
  "convert binutils' 16-char PATTERN into definsn's MSB-first encoding string"
  (let* ((runs (avr-split-runs pattern))
         ;; count occurrences of each field letter so split fields get numbered hi..lo (e.g. k1, k0)
         (counts (make-hash-table :test 'eql)))
    (dolist (r runs)
      (unless (eq (car r) :bits)
        (incf (gethash (car r) counts 0))))
    (let ((rem (make-hash-table :test 'eql)))
      (maphash (lambda (k v) (setf (gethash k rem) v)) counts)
      (with-output-to-string (o)
        (let ((first t))
          (dolist (r runs)
            (unless first (write-char #\Space o))
            (setq first nil)
            (if (eq (car r) :bits)
                (write-string (cdr r) o)
                (let* ((ch (car r))
                       (w (cdr r))
                       (total (gethash ch counts))
                       (left (decf (gethash ch rem)))
                       (base (avr-field-base ch constr)))
                  (if (= total 1)
                      (format o "~A:~D" base w)
                      (let ((stem (if (string= base "rr") "r" base)))
                        (format o "~A~D:~D" stem left w)))))))))))

(defun avr-alias-target (name constr pattern)
  "if entry is an alias of a general instruction, return its target canonical name; else NIL"
  (cond
    ;; clc..clz -> bclr, sec..sez -> bset
    ((and (string= constr "") (= (length name) 3) (prefixp "cl" name)) "bclr")
    ((and (string= constr "") (= (length name) 3) (prefixp "se" name)) "bset")
    ;; brcc..brvs -> brbc (111101...) or brbs (111100...)
    ((and (string= constr "l") (prefixp "br" name))
     (if (char= (char pattern 5) #\1) "brbc" "brbs"))
    ;; clr/lsl/rol/tst -> eor/add/adc/and
    ((string= constr "r=r")
     (cond ((string= name "clr") "eor")
           ((string= name "lsl") "add")
           ((string= name "rol") "adc")
           ((string= name "tst") "and")
           (t (die "unknown r=r alias ~A" name))))
    ((string= name "cbr") "andi")
    ((string= name "ser") "ldi")
    ((string= name "sbr") "ori")
    (t nil)))

(defun avr-expand-ldst (is-store)
  "expand binutils' ld/st '100!00[01]dddddee-+' into its exact valid encodings"
  (let* ((op (if is-store "1" "0"))
         (rf (if is-store "rr" "rd"))
         (pf (if is-store "st" "ld"))
         (c-x  (if is-store "X,r"  "r,X"))
         (c-xp (if is-store "X+,r" "r,X+"))
         (c-xm (if is-store "-X,r" "r,-X"))
         (c-yp (if is-store "Y+,r" "r,Y+"))
         (c-ym (if is-store "-Y,r" "r,-Y"))
         (c-zp (if is-store "Z+,r" "r,Z+"))
         (c-zm (if is-store "-Z,r" "r,-Z"))
         (c-yz (if is-store "yz,r" "r,yz")))
    (list
     (list (format nil "~A-x"  pf) (format nil "100100~A ~A:5 1100" op rf) 1 ":sram" c-x)
     (list (format nil "~A-x+" pf) (format nil "100100~A ~A:5 1101" op rf) 1 ":sram" c-xp)
     (list (format nil "~A--x" pf) (format nil "100100~A ~A:5 1110" op rf) 1 ":sram" c-xm)
     (list (format nil "~A-y+" pf) (format nil "100100~A ~A:5 1001" op rf) 1 ":sram" c-yp)
     (list (format nil "~A--y" pf) (format nil "100100~A ~A:5 1010" op rf) 1 ":sram" c-ym)
     (list (format nil "~A-z+" pf) (format nil "100100~A ~A:5 0001" op rf) 1 ":sram" c-zp)
     (list (format nil "~A--z" pf) (format nil "100100~A ~A:5 0010" op rf) 1 ":sram" c-zm)
     ;; q=0 indirect Y/Z for AVRTINY (non-tiny models use ldd/std with q=0..63)
     (list (format nil "~A-yz" pf) (format nil "100000~A ~A:5 yz:1 000" op rf) 1 ":tiny" c-yz))))

(defun avr ()
  (let* ((path (need-setting "in"))
         (version (need-setting "version"))
         (entries (avr-parse-entries (avr-strip-comments (file-string path))))
         (aliases (make-hash-table :test 'equal))
         (canon nil))
    (dolist (e entries)
      (destructuring-bind (name constr pattern nwords isa binop) e
        (unless (string= name "__gcc_isr")
          (avr-check-binop name pattern binop)
          (let ((target (avr-alias-target name constr pattern)))
            (if target
                (push name (gethash target aliases))
                (cond
                  ((and (string= name "lpm") (string= constr "r,z"))
                   (push (list "lpm-z" (avr-pattern->encoding pattern constr) nwords
                               (avr-ext-keyword isa constr) constr) canon))
                  ((and (string= name "elpm") (string= constr "r,z"))
                   (push (list "elpm-z" (avr-pattern->encoding pattern constr) nwords
                               (avr-ext-keyword isa constr) constr) canon))
                  ((and (string= name "spm") (string= constr "z"))
                   ;; bit 4 = 0 is already 'spm'; bit 4 = 1 is 'spm Z+'
                   (push (list "spm-z+" "1001010111111000" nwords
                               (avr-ext-keyword isa constr) "z+") canon))
                  ((and (string= name "lds") (string= constr "d,j"))
                   (push (list "lds16" (avr-pattern->encoding pattern constr) nwords
                               (avr-ext-keyword isa constr) constr) canon))
                  ((and (string= name "sts") (string= constr "j,d"))
                   (push (list "sts16" (avr-pattern->encoding pattern constr) nwords
                               (avr-ext-keyword isa constr) constr) canon))
                  ((and (string= name "ld") (string= constr "r,e"))
                   (dolist (x (avr-expand-ldst nil)) (push x canon)))
                  ((and (string= name "st") (string= constr "e,r"))
                   (dolist (x (avr-expand-ldst t)) (push x canon)))
                  (t
                   (push (list name (avr-pattern->encoding pattern constr) nwords
                               (avr-ext-keyword isa constr) constr) canon))))))))
    (setq canon (nreverse canon))
    (emit-line ";;;; opcodes.lisp - AVR instruction encodings (generated, do not edit).")
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (emit ";;;; GENERATED by tools/isagen (avr.lisp) from GNU binutils ~A, include/opcode/avr.h~%" version)
    (emit-line ";;;; (GPL-3.0-or-later) [BINUTILS].")
    (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target avr-regen")
    (emit-line ";;;; (src/isa/avr/README.md). Each line: the 16-bit instruction word MSB first")
    (emit-line ";;;; in definsn notation, its word count (1 or 2), feature tag, binutils constraint")
    (emit-line ";;;; string, and any mnemonic aliases sharing the encoding.")
    (emit-line)
    (emit-line "(in-package :isa.avr)")
    (emit-line)
    (dolist (c canon)
      (destructuring-bind (name enc nwords ext constr) c
        (let ((also (nreverse (copy-list (gethash name aliases)))))
          (emit "(defavrenc ~A ~S :nwords ~D :ext ~A :constr ~S" name enc nwords ext constr)
          (when also (emit "~%  :also (~{~S~^ ~})" also))
          (emit-line ")"))))))

(avr)
