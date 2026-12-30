;;;; zdat.lisp - S/370-XA, ESA/390 and z/Architecture storage: region, segment and page tables, access registers, keys.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What an access of those levels does ([ZPOP] chapter 3 and 5-61 to 5-65; [ESAPOP] 3-28 to 3-35 for the 31-bit
;;;; tables), for the control instructions and for a machine's storage:
;;;;
;;;;   ALET --ART--> address-space-control element --DAT--> real or absolute --prefixing--> absolute
;;;;
;;;;   * Every function takes Z: 1 for z/Architecture, 0 for the 31-bit levels ((Z-MODE) in a body gives it).
;;;;   * An address-space-control element (ASCE) designates a region-first, -second or -third table or a segment
;;;;     table, or real space (R, bit 58). In the 31-bit levels it is a segment-table designation of 32 bits.
;;;;   * Enhanced DAT 1 and 2 (1M and 2G frames) apply with CR0 bit 40. The tables are in real storage: whether
;;;;     they are in real or absolute storage is unpredictable (3-47).
;;;;   * There is no TLB or ALB: each access walks the tables, and the instructions that purge have nothing to purge.
;;;;   * Prefixing exchanges 8K-byte blocks in z/Architecture, 4K-byte blocks before (3-20).
;;;;   * The storage keys are one for each 4K-byte block of the first 4 GiB, the flat memory. They are the
;;;;     configuration's, not a CPU's. An address past the main storage (msize; 4 GiB when it is 0) is an addressing
;;;;     exception.
;;;;   * Low-address protection, key-controlled protection with its two overrides, DAT protection and
;;;;     access-list-controlled protection are checked (3-9 to 3-15). The enhanced suppression-on-protection facility 2
;;;;     gives the cause in the TEID (3-18).
;;;;   * Instruction-execution protection is not described: its facility is not installed (facil.lisp).
;;;;
;;;; The functions answer +Z-NO+ after they set the exception; (X-EXIT) then ends the instruction.

(in-package :isa.s390)

(defconstant +z-no+ #xFFFFFFFFFFFFFFFF)
(defvar *s390-keys4k* (make-array 1048576 :element-type '(unsigned-byte 8) :initial-element 0)
  "the storage keys of S/370-XA and later, one a 4K-byte block: ACC bits 7-4, F 3, R 2, C 1")

(defmacro z-mode () '(feature-case (:g64 1) (t 0)))
(defmacro x-exit () "leave the instruction when a function has set an exception"
  '(unless (= (s390-exc cpu) 0) (return-from s390-sem 0)))
(defmacro x-raise (code) "the program exception CODE"
  `(progn (setf (s390-exc cpu) ,code) (return-from s390-sem 0)))
;; bit N of control register R as z/Architecture numbers it
(defmacro cr-bit (r n) `(bit-at (aref (s390-cr cpu) ,r) ,(- 63 n)))

;; the spaces: 0-3 are the PSW's address-space control (bits 16-17), 4 is real storage
(defconstant +sp-primary+ 0)
(defconstant +sp-ar+ 1)
(defconstant +sp-secondary+ 2)
(defconstant +sp-home+ 3)
(defconstant +sp-real+ 4)

(defun z-space (cpu)
  "the space of an operand of the current program: real with DAT off (PSW bit 5)"
  (declare (type s390 cpu))
  (the (unsigned-byte 3) (if (= (psw-bit 5) 0) +sp-real+ (bit-field (s390-psw-hi cpu) 46 2))))

(defun z-absolute (cpu ra z)
  "the absolute address of real address RA"
  (declare (type s390 cpu) (type (unsigned-byte 64) ra) (type (unsigned-byte 1) z))
  (let* ((mask (if (= z 1) #x1FFF #xFFF)) (blk (logand ra (wrap 64 (lognot mask)))) (px (s390-px cpu)))
    (declare (type (unsigned-byte 64) mask blk px))
    (the (unsigned-byte 64)
         (cond ((= blk 0) (logior px ra))
               ((= blk px) (logand ra mask))
               (t ra)))))

(defun z-installed-p (cpu aa)
  "true when absolute address AA is in the main storage"
  (declare (type s390 cpu) (type (unsigned-byte 64) aa))
  (if (= (s390-msize cpu) 0) (< aa #x100000000) (< aa (s390-msize cpu))))

(defun z-key (aa)
  "the storage key of the block at absolute AA"
  (declare (type (unsigned-byte 64) aa))
  (aref *s390-keys4k* (logand (ash aa -12) #xFFFFF)))
(defun z-set-key (aa k)
  (declare (type (unsigned-byte 64) aa) (type (unsigned-byte 8) k))
  (setf (aref *s390-keys4k* (logand (ash aa -12) #xFFFFF)) (logand k #xFE))
  nil)

(defun z-abs-read (cpu aa n)
  "the N-bit value at absolute AA, no key check; an addressing exception and 0 when it is not installed"
  (declare (type s390 cpu) (type (unsigned-byte 64) aa) (type (unsigned-byte 8) n))
  (the (unsigned-byte 64)
       (if (not (z-installed-p cpu aa))
           (progn (setf (s390-exc cpu) +exc-addressing+) 0)
           (let ((a (wrap 32 aa)))
             (z-set-key aa (logior (z-key aa) +key-r+))
             (cond ((= n 8) (mem-read 8 a))
                   ((= n 16) (mem-read 16 a :be))
                   ((= n 32) (mem-read 32 a :be))
                   (t (mem-read 64 a :be)))))))

(defun z-abs-write (cpu aa n v)
  "store the N-bit V at absolute AA, no key check"
  (declare (type s390 cpu) (type (unsigned-byte 64) aa v) (type (unsigned-byte 8) n))
  (if (not (z-installed-p cpu aa))
      (setf (s390-exc cpu) +exc-addressing+)
      (let ((a (wrap 32 aa)))
        (z-set-key aa (logior (z-key aa) +key-r+ +key-c+))
        (cond ((= n 8) (mem-write 8 a (wrap 8 v)))
              ((= n 16) (mem-write 16 a (wrap 16 v) :be))
              ((= n 32) (mem-write 32 a (wrap 32 v) :be))
              (t (mem-write 64 a v :be)))))
  nil)

(defun z-real-read (cpu ra n z)
  "the N-bit value at real RA, for tables and interruptions: no key check"
  (declare (type s390 cpu) (type (unsigned-byte 64) ra) (type (unsigned-byte 8) n) (type (unsigned-byte 1) z))
  (z-abs-read cpu (z-absolute cpu ra z) n))
(defun z-real-write (cpu ra n v z)
  (declare (type s390 cpu) (type (unsigned-byte 64) ra v) (type (unsigned-byte 8) n) (type (unsigned-byte 1) z))
  (z-abs-write cpu (z-absolute cpu ra z) n v)
  nil)

;;; ---- dynamic address translation ------------------------------------------------------------

;; Z-WALK's flags
(defconstant +wk-protect+ 1)                   ; a DAT-protection bit was one
(defconstant +wk-absolute+ 2)                  ; the address is absolute, of a 1M or 2G frame
(defconstant +wk-outside+ 4)                   ; the entry is outside its table, not invalid
(defconstant +wk-level+ 4)                     ; bits 4-5: the table's level, 3 region first to 0 segment
(defconstant +wk-large+ 64)                    ; the address is of the entry of a large frame (STOP is 1)

(defun z-walk64 (cpu asce va stop)
  "translate VA with ASCE -> code, address, flags. Code 0: the address is VA's (with STOP 1, the page-table entry's);
   else the program-interruption code, and the address is the entry's that ended it ([ZPOP] 3-56 to 3-63)"
  (declare (type s390 cpu) (type (unsigned-byte 64) asce va) (type (unsigned-byte 1) stop))
  (let* ((level (bit-field asce 2 2)) (edat (= (cr-bit 0 40) 1)) (private (= (bit-at asce 8) 1))
         (origin (logand asce #xFFFFFFFFFFFFF000)) (tf 0) (tl (logand asce 3)) (flags 0) (pto 0))
    (declare (type (unsigned-byte 2) level) (type (unsigned-byte 64) origin pto) (type (unsigned-byte 8) tf tl flags))
    (when (= (bit-at asce 5) 1) (return-from z-walk64 (values 0 va 0)))
    (when (and (< level 3) (/= (ash va (- (+ 31 (* 11 level)))) 0))
      (return-from z-walk64 (values +exc-asce-type+ 0 (logior +wk-outside+ (ash level 4)))))
    (loop
      (let* ((ix (logand (ash va (- (+ 20 (* 11 level)))) 2047)) (top (ash ix -9))
             (ea (wrap 64 (+ origin (* ix 8))))
             (miss (if (= level 0) +exc-segment+ (- #x3C level))) (fl (logior flags (ash level 4))))
        (declare (type (unsigned-byte 16) ix top miss) (type (unsigned-byte 64) ea) (type (unsigned-byte 8) fl))
        (when (or (< top tf) (> top tl)) (return-from z-walk64 (values miss ea (logior fl +wk-outside+))))
        (unless (z-installed-p cpu (z-absolute cpu ea 1)) (return-from z-walk64 (values +exc-addressing+ ea fl)))
        (let ((e (z-real-read cpu ea 64 1)))
          (declare (type (unsigned-byte 64) e))
          (when (= (bit-at e 5) 1) (return-from z-walk64 (values miss ea fl)))
          ;; the table type must be the level's; a common region or segment is not a private space's
          (when (or (/= (bit-field e 2 2) level)
                    (and private (= (bit-at e 4) 1) (or (= level 0) (and edat (= level 1)))))
            (return-from z-walk64 (values +exc-xlate-spec+ ea fl)))
          (when (and (= (bit-at e 9) 1) (or edat (= level 0))) (setq flags (logior flags +wk-protect+)))
          (when (and edat (= (bit-at e 10) 1) (<= level 1))
            (let ((mask (if (= level 1) #x7FFFFFFF #xFFFFF)))
              (declare (type (unsigned-byte 64) mask))
              (return-from z-walk64
                (values 0 (if (= stop 1) ea (logior (logand e (wrap 64 (lognot mask))) (logand va mask)))
                        (logior flags +wk-absolute+ +wk-large+ (ash level 4))))))
          (when (= level 0) (setq pto (logand e #xFFFFFFFFFFFFF800)) (return))
          (setq origin (logand e #xFFFFFFFFFFFFF000) tf (bit-field e 6 2) tl (logand e 3) level (- level 1)))))
    (let ((ea (wrap 64 (+ pto (* 8 (logand (ash va -12) 255))))))
      (declare (type (unsigned-byte 64) ea))
      (when (= stop 1) (return-from z-walk64 (values 0 ea flags)))
      (unless (z-installed-p cpu (z-absolute cpu ea 1)) (return-from z-walk64 (values +exc-addressing+ ea flags)))
      (let ((e (z-real-read cpu ea 64 1)))
        (declare (type (unsigned-byte 64) e))
        (cond ((= (bit-at e 10) 1) (values +exc-page+ ea flags))
              ((= (bit-at e 11) 1) (values +exc-xlate-spec+ ea flags))
              (t (values 0 (logior (logand e #xFFFFFFFFFFFFF000) (logand va 4095))
                         (logior flags (if (= (bit-at e 9) 1) +wk-protect+ 0)))))))))

(defun z-walk31 (cpu std va)
  "Z-WALK64 with the 31-bit tables of S/370-XA and ESA/390: 1M segments and 4K pages ([ESAPOP] 3-30 to 3-35)"
  (declare (type s390 cpu) (type (unsigned-byte 64) std va))
  (let* ((sx (logand (ash va -20) 2047)) (px (logand (ash va -12) 255))
         (ea (logand (+ (logand std #x7FFFF000) (* 4 sx)) #x7FFFFFFF)))
    (declare (type (unsigned-byte 32) sx px) (type (unsigned-byte 64) ea))
    ;; the translation format, CR0 bits 8-12, has one value (3-28)
    (when (/= (bit-field (aref (s390-cr cpu) 0) 19 5) #b10110)
      (return-from z-walk31 (values +exc-xlate-spec+ 0 0)))
    ;; the segment table holds (STL + 1) x 16 entries
    (when (> (ash sx -4) (logand std 127)) (return-from z-walk31 (values +exc-segment+ ea +wk-outside+)))
    (unless (z-installed-p cpu (z-absolute cpu ea 0)) (return-from z-walk31 (values +exc-addressing+ ea 0)))
    (let* ((e (z-real-read cpu ea 32 0)) (pa (logand (+ (logand e #x7FFFFFC0) (* 4 px)) #x7FFFFFFF)))
      (declare (type (unsigned-byte 64) e pa))
      (cond ((= (bit-at e 5) 1) (values +exc-segment+ ea 0))
            ((or (= (bit-at e 31) 1) (and (= (bit-at e 4) 1) (= (bit-at std 8) 1))) (values +exc-xlate-spec+ ea 0))
            ((> (ash px -4) (logand e 15)) (values +exc-page+ pa +wk-outside+))
            ((not (z-installed-p cpu (z-absolute cpu pa 0))) (values +exc-addressing+ pa 0))
            (t (let ((pte (z-real-read cpu pa 32 0)))
                 (declare (type (unsigned-byte 64) pte))
                 (cond ((= (bit-at pte 10) 1) (values +exc-page+ pa 0))
                       ((/= (logand pte #x80000900) 0) (values +exc-xlate-spec+ pa 0))
                       (t (values 0 (logior (logand pte #x7FFFF000) (logand va 4095))
                                  (if (= (bit-at pte 9) 1) +wk-protect+ 0))))))))))

(defun z-walk (cpu asce va z)
  (declare (type s390 cpu) (type (unsigned-byte 64) asce va) (type (unsigned-byte 1) z))
  (if (= z 1) (z-walk64 cpu asce va 0) (z-walk31 cpu asce va)))

;;; ---- access-register translation ([ZPOP] 5-61 to 5-65) ---------------------------------------

(defun z-authority (cpu w0 w1 ax z)
  "the P (bit 1) and S (bit 0) bits of authority index AX in the authority table of the ASTE whose first two words are
   W0 and W1; 0 outside the table ([ZPOP] 3-36)"
  (declare (type s390 cpu) (type (unsigned-byte 32) w0 w1) (type (unsigned-byte 16) ax) (type (unsigned-byte 1) z))
  (the (unsigned-byte 2)
       (if (> (ash ax -4) (bit-field w1 4 12))
           0
           (let ((b (z-real-read cpu (logand (+ (logand w0 #x7FFFFFFC) (ash ax -2)) #x7FFFFFFF) 8 z)))
             (declare (type (unsigned-byte 64) b))
             (logand (ash b (- (* 2 (- 3 (logand ax 3))))) 3)))))

(defun z-aste-asce (cpu asteo z)
  "the ASCE, or the 31-bit levels' segment-table designation, in the ASN-second-table entry at real ASTEO"
  (declare (type s390 cpu) (type (unsigned-byte 32) asteo) (type (unsigned-byte 1) z))
  (z-real-read cpu (+ asteo 8) (if (= z 1) 64 32) z))

(defun z-art (cpu alet eax z)
  "translate ALET, not 0 or 1, with the extended authorization index EAX -> code, the ASTE's real address, and 1 when
   the entry is fetch-only. The code is 0 or the program-interruption code"
  (declare (type s390 cpu) (type (unsigned-byte 32) alet) (type (unsigned-byte 16) eax) (type (unsigned-byte 1) z))
  (when (/= (ash alet -25) 0) (return-from z-art (values +exc-alet-spec+ 0 0)))
  (let* ((source (logand (aref (s390-cr cpu) (if (= (bit-at alet 24) 1) 5 2)) #x7FFFFFC0))
         (ald (z-real-read cpu (+ source 16) 32 z))
         (alen (logand alet #xFFFF))
         (ale (logand (+ (logand ald #x7FFFFF80) (* 16 alen)) #x7FFFFFFF)))
    (declare (type (unsigned-byte 64) source ald alen ale))
    (when (/= (s390-exc cpu) 0) (return-from z-art (values +exc-addressing+ 0 0)))
    (when (> (ash alen -3) (logand ald 127)) (return-from z-art (values +exc-alen+ 0 0)))
    (let* ((e0 (z-real-read cpu ale 32 z)) (e2 (z-real-read cpu (+ ale 8) 32 z)) (e3 (z-real-read cpu (+ ale 12) 32 z))
           (asteo (logand e2 #x7FFFFFC0)))
      (declare (type (unsigned-byte 64) e0 e2 e3 asteo))
      (when (/= (s390-exc cpu) 0) (return-from z-art (values +exc-addressing+ 0 0)))
      (when (= (bit-at e0 31) 1) (return-from z-art (values +exc-alen+ 0 0)))
      (when (/= (bit-field e0 16 8) (bit-field alet 16 8)) (return-from z-art (values +exc-ale-seq+ 0 0)))
      (let ((w0 (z-real-read cpu asteo 32 z)) (w1 (z-real-read cpu (+ asteo 4) 32 z))
            (w5 (z-real-read cpu (+ asteo 20) 32 z)))
        (declare (type (unsigned-byte 64) w0 w1 w5))
        (when (/= (s390-exc cpu) 0) (return-from z-art (values +exc-addressing+ 0 0)))
        (when (= (bit-at w0 31) 1) (return-from z-art (values +exc-aste-valid+ 0 0)))
        (when (/= w5 e3) (return-from z-art (values +exc-aste-seq+ 0 0)))
        ;; a private entry: the ALEAX is the EAX, or the EAX has the secondary authority of the space
        (when (and (= (bit-at e0 24) 1) (/= (logand e0 #xFFFF) eax))
          (let ((auth (z-authority cpu (wrap 32 w0) (wrap 32 w1) eax z)))
            (declare (type (unsigned-byte 2) auth))
            (when (/= (s390-exc cpu) 0) (return-from z-art (values +exc-addressing+ 0 0)))
            (when (= (logand auth 1) 0) (return-from z-art (values +exc-ext-auth+ 0 0)))))
        (values 0 (wrap 32 asteo) (bit-at e0 25))))))

(defun z-asce (cpu space ar store va z)
  "the ASCE of SPACE, access register AR's for +SP-AR+. An exception of the translation is set, with AR in the EAID;
   STORE 1 checks the entry's fetch-only bit"
  (declare (type s390 cpu) (type (unsigned-byte 3) space) (type (unsigned-byte 4) ar) (type (unsigned-byte 1) store z)
           (type (unsigned-byte 64) va))
  (let ((alet (if (and (= space +sp-ar+) (/= ar 0)) (aref (s390-ar cpu) ar) 0)))
    (declare (type (unsigned-byte 32) alet))
    (when (= space +sp-ar+) (setf (s390-eaid cpu) ar))
    (the (unsigned-byte 64)
         (cond ((= space +sp-real+) 0)
               ((= space +sp-home+) (aref (s390-cr cpu) 13))
               ((or (= space +sp-secondary+) (= alet 1)) (aref (s390-cr cpu) 7))
               ((= alet 0) (aref (s390-cr cpu) 1))
               (t (multiple-value-bind (code asteo fo) (z-art cpu alet (bit-field (aref (s390-cr cpu) 8) 16 16) z)
                    (declare (type (unsigned-byte 32) code asteo fo))
                    (cond ((/= code 0) (setf (s390-exc cpu) (wrap 16 code)) 0)
                          ((and (= store 1) (= fo 1))
                           (setf (s390-exc cpu) +exc-protection+
                                 (s390-teid cpu) (logior (logand va #xFFFFFFFFFFFFF000) #x400 #xC +sp-ar+))
                           0)
                          (t (z-aste-asce cpu asteo z)))))))))

;;; ---- an access ------------------------------------------------------------------------------------

(defun z-access (cpu space asce a acc key z)
  "the absolute address of an access ACC (+acc-fetch+, +acc-store+) with access key KEY at effective address A of SPACE,
   whose ASCE is ASCE; its block's R and C bits set. +Z-NO+ with the exception and the TEID set. It covers one
   4K-byte block"
  (declare (type s390 cpu) (type (unsigned-byte 3) space) (type (unsigned-byte 64) asce a) (type (unsigned-byte 8) acc)
           (type (unsigned-byte 4) key) (type (unsigned-byte 1) z))
  (let* ((store (= acc +acc-store+)) (real (= space +sp-real+))
         (private (and (not real) (= (bit-at asce 8) 1)))
         (id (logior (logand a #xFFFFFFFFFFFFF000) (if store #x400 #x800) (if real 0 space))))
    (declare (type (unsigned-byte 64) id))
    (when (and store (= (cr32-bit 0 3) 1) (not private)
               (or (< a 512) (and (= z 1) (>= a 4096) (< a 4608))))
      (setf (s390-exc cpu) +exc-protection+ (s390-teid cpu) (logior id #x80))
      (return-from z-access +z-no+))
    (multiple-value-bind (code ra fl)
        (if real (values 0 a 0) (z-walk cpu asce a z))
      (declare (type (unsigned-byte 64) code ra fl))
      (when (/= code 0)
        (setf (s390-exc cpu) (wrap 16 code) (s390-teid cpu) id)
        (return-from z-access +z-no+))
      (when (and store (/= (logand fl +wk-protect+) 0))
        (setf (s390-exc cpu) +exc-protection+ (s390-teid cpu) (logior id 4))
        (return-from z-access +z-no+))
      (let ((aa (if (/= (logand fl +wk-absolute+) 0) ra (z-absolute cpu ra z))))
        (declare (type (unsigned-byte 64) aa))
        (unless (z-installed-p cpu aa)
          (setf (s390-exc cpu) +exc-addressing+)
          (return-from z-access +z-no+))
        (let ((k (z-key aa)))
          (declare (type (unsigned-byte 8) k))
          ;; the storage-protection override opens blocks of key 9, the fetch-protection override 0-2047 (3-11, 3-12)
          (when (and (/= key 0) (/= key (ash k -4))
                     (not (and (= (cr32-bit 0 7) 1) (= (ash k -4) 9)))
                     (or store (and (/= (logand k +key-f+) 0)
                                    (not (and (= (cr32-bit 0 6) 1) (< a 2048) (not private))))))
            (setf (s390-exc cpu) +exc-protection+ (s390-teid cpu) (logior id 8))
            (return-from z-access +z-no+))
          (z-set-key aa (logior k +key-r+ (if store +key-c+ 0)))
          aa)))))

(defun z-vread (cpu space asce a n key z)
  "the N-bit value at A of SPACE for the access key KEY; 0 with the exception set"
  (declare (type s390 cpu) (type (unsigned-byte 3) space) (type (unsigned-byte 64) asce a) (type (unsigned-byte 8) n)
           (type (unsigned-byte 4) key) (type (unsigned-byte 1) z))
  (let ((len (ash n -3)) (v 0))
    (declare (type (unsigned-byte 8) len) (type (unsigned-byte 64) v))
    (if (<= (+ (logand a 4095) len) 4096)
        (let ((aa (z-access cpu space asce a +acc-fetch+ key z)))
          (declare (type (unsigned-byte 64) aa))
          (unless (= aa +z-no+) (setq v (z-abs-read cpu aa n))))
        (dotimes (i len)
          (let ((aa (z-access cpu space asce (s390-mask-addr cpu (wrap 64 (+ a i))) +acc-fetch+ key z)))
            (declare (type (unsigned-byte 64) aa))
            (when (= aa +z-no+) (return-from z-vread 0))
            (setq v (logior (wrap 64 (ash v 8)) (z-abs-read cpu aa 8))))))
    v))

(defun z-vwrite (cpu space asce a n v key z)
  "store the N-bit V at A of SPACE; nothing is stored when an exception is set"
  (declare (type s390 cpu) (type (unsigned-byte 3) space) (type (unsigned-byte 64) asce a v) (type (unsigned-byte 8) n)
           (type (unsigned-byte 4) key) (type (unsigned-byte 1) z))
  (let* ((len (ash n -3)) (first (- 4096 (logand a 4095)))
         (aa (z-access cpu space asce a +acc-store+ key z)) (bb 0))
    (declare (type (unsigned-byte 16) len first) (type (unsigned-byte 64) aa bb))
    (cond ((= aa +z-no+) nil)
          ((<= len first) (z-abs-write cpu aa n v))
          (t (setq bb (z-access cpu space asce (s390-mask-addr cpu (wrap 64 (+ a first))) +acc-store+ key z))
             (unless (= bb +z-no+)
               (dotimes (i len)
                 (z-abs-write cpu (if (< i first) (+ aa i) (+ bb (- i first))) 8
                              (logand (ash v (- (* 8 (- (- len 1) i)))) 255)))))))
  nil)

(defmacro z-psw-key () '(s370-psw-key cpu))
;; the storage operand of the current program, for an instruction that itself needs the translated address
(defmacro z-current-asce (space ar store va)
  `(let ((zasce (z-asce cpu ,space ,ar ,store ,va (z-mode)))) (x-exit) zasce))

(defun z-ifetch-space (cpu)
  "the address space of an instruction fetch: primary in primary, secondary and AR mode; home in home mode; real with DAT off"
  (declare (type s390 cpu))
  (let ((sp (z-space cpu)))
    (declare (type (unsigned-byte 3) sp))
    (the (unsigned-byte 3)
         (cond ((= sp +sp-real+) +sp-real+)
               ((= sp +sp-home+) +sp-home+)
               (t +sp-primary+)))))

(defun z-ifetch (cpu a n z)
  "the N-bit value from instruction space at logical address A -> value, or 0 with the exception set"
  (declare (type s390 cpu) (type (unsigned-byte 64) a) (type (unsigned-byte 8) n) (type (unsigned-byte 1) z))
  (let* ((a (s390-mask-addr cpu a))
         (sp (z-ifetch-space cpu))
         (asce (if (= sp +sp-real+) 0 (z-asce cpu sp 0 0 a z))))
    (declare (type (unsigned-byte 64) a asce) (type (unsigned-byte 3) sp))
    (if (/= (s390-exc cpu) 0) 0 (z-vread cpu sp asce a n (z-psw-key) z))))

(defun z-read (cpu ar a n z)
  "the N-bit value at logical address A with access register AR -> value, or 0 with the exception set"
  (declare (type s390 cpu) (type (unsigned-byte 4) ar) (type (unsigned-byte 64) a) (type (unsigned-byte 8) n)
           (type (unsigned-byte 1) z))
  (let ((a (s390-mask-addr cpu a)) (sp (z-space cpu)))
    (declare (type (unsigned-byte 64) a) (type (unsigned-byte 3) sp))
    (if (= sp +sp-real+)
        (z-vread cpu +sp-real+ 0 a n (z-psw-key) z)
        (let ((asce (z-asce cpu sp ar 0 a z)))
          (declare (type (unsigned-byte 64) asce))
          (if (/= (s390-exc cpu) 0) 0 (z-vread cpu sp asce a n (z-psw-key) z))))))

(defun z-write (cpu ar a n v z)
  "store the N-bit V at logical address A with access register AR; nothing stored when an exception is set"
  (declare (type s390 cpu) (type (unsigned-byte 4) ar) (type (unsigned-byte 64) a v) (type (unsigned-byte 8) n)
           (type (unsigned-byte 1) z))
  (let ((a (s390-mask-addr cpu a)) (sp (z-space cpu)))
    (declare (type (unsigned-byte 64) a) (type (unsigned-byte 3) sp))
    (if (= sp +sp-real+)
        (z-vwrite cpu +sp-real+ 0 a n v (z-psw-key) z)
        (let ((asce (z-asce cpu sp ar 1 a z)))
          (declare (type (unsigned-byte 64) asce))
          (when (= (s390-exc cpu) 0) (z-vwrite cpu sp asce a n v (z-psw-key) z)))))
  nil)

(defun z-probe (cpu ar a len acc z)
  "check that the LEN bytes at logical address A with access register AR may be accessed (ACC),
   before an instruction changes storage: 0, or 1 with the exception set"
  (declare (type s390 cpu) (type (unsigned-byte 4) ar) (type (unsigned-byte 64) a)
           (type (unsigned-byte 32) len) (type (unsigned-byte 8) acc) (type (unsigned-byte 1) z))
  (when (= len 0) (return-from z-probe 0))
  (let* ((a (s390-mask-addr cpu a))
         (sp (z-space cpu))
         (store (if (= acc +acc-store+) 1 0))
         (asce (if (= sp +sp-real+) 0 (z-asce cpu sp ar store a z))))
    (declare (type (unsigned-byte 64) a asce) (type (unsigned-byte 3) sp) (type (unsigned-byte 1) store))
    (when (/= (s390-exc cpu) 0) (return-from z-probe 1))
    (let ((key (z-psw-key))
          (p a)
          (end (s390-mask-addr cpu (wrap 64 (+ a len -1)))))
      (declare (type (unsigned-byte 4) key) (type (unsigned-byte 64) p end))
      (loop
        (when (= (z-access cpu sp asce p acc key z) +z-no+) (return-from z-probe 1))
        (when (= (ash p -12) (ash end -12)) (return))
        (setq p (s390-mask-addr cpu (wrap 64 (logand (+ p #x1000) #xFFFFFFFFFFFFF000)))))
      0)))

(defun z-probe-byte (cpu ar a acc z)
  "check that byte A with access register AR may be accessed (ACC): 0, or 1 with the exception set"
  (declare (type s390 cpu) (type (unsigned-byte 4) ar) (type (unsigned-byte 64) a)
           (type (unsigned-byte 8) acc) (type (unsigned-byte 1) z))
  (let* ((a (s390-mask-addr cpu a))
         (sp (z-space cpu))
         (store (if (= acc +acc-store+) 1 0))
         (asce (if (= sp +sp-real+) 0 (z-asce cpu sp ar store a z))))
    (declare (type (unsigned-byte 64) a asce) (type (unsigned-byte 3) sp) (type (unsigned-byte 1) store))
    (when (/= (s390-exc cpu) 0) (return-from z-probe-byte 1))
    (if (= (z-access cpu sp asce a acc (z-psw-key) z) +z-no+) 1 0)))
