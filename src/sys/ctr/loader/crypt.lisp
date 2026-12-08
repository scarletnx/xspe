;;;; crypt.lisp - an encrypted program read where it lies: the user's 3DS keys, the key scrambler, the CIA's and the NCCH's layers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Ported from ScarletNX's src/3ds/loader/decrypt.c [SCARLETNX], which
;;;; decrypts a copy of the game: here each read is decrypted as it is made,
;;;; and nothing is written. A console's dump is encrypted in up to two
;;;; layers [3DBREW "NCCH", "CIA", "Ticket", "AES Registers"]:
;;;;
;;;;   * a CIA's content whose TMD type has bit 0: AES-128-CBC under the
;;;;     ticket's title key, its IV the content's index (big-endian, in the
;;;;     first two bytes). The title key is in the ticket's body at #x7F,
;;;;     AES-128-CBC under the common key the ticket names at #xB1 (0 to 5,
;;;;     the KeyY of slot #x3D), its IV the title ID at #x9C (big-endian, in
;;;;     the first eight bytes);
;;;;   * an NCCH without NoCrypto (#x18F bit 2): AES-128-CTR. The ExHeader, the
;;;;     ExeFS's header and its icon and banner are under the primary key
;;;;     (slot #x2C), the other ExeFS files and the RomFS under the secondary
;;;;     key the crypto method at #x18B names: 0 #x2C, 1 #x25, #xA #x18, #xB
;;;;     #x1B. Both keys' KeyY is the NCCH's first 16 bytes (its signature's).
;;;;     A section's counter: for NCCH version 1 (#x112) the partition ID
;;;;     (#x108) as it lies, then the section's byte offset in the NCCH
;;;;     (big-endian, the last four bytes); else the partition ID's 8 bytes
;;;;     reversed, then the section's type (1 ExHeader, 2 ExeFS, 3 RomFS). An
;;;;     ExeFS file is counted from the ExeFS's start.
;;;;
;;;; A normal key is the console's key scrambler of KeyX and KeyY, as 128-bit
;;;; big-endian numbers: ((KeyX <<< 2) ^ KeyY) + C <<< 87, C its generator
;;;; constant. Every key and C come from the user's aes_keys.txt, Azahar's
;;;; format: lines "name=32 hex digits" (generatorConstant, or generator as
;;;; the plain key dumps name it; slot0xNNKeyX; common0 to common5); any other
;;;; line (a comment, a section, an RSA key) is not a key read here. It is read
;;;; in place, from --keys or else ~/.3ds/aes_keys.txt (HOST-CTR-KEYS-PATH,
;;;; ScarletNX's place), and only when an image is encrypted: a decrypted image
;;;; or a 3DSX needs no keys. A name met twice keeps its first value, so that a
;;;; file with a retail block, then a dev one, keeps the retail keys. No key is
;;;; ever said; the file's text and the keys read from it are zeroed after the
;;;; load (CTR-KEYS-FORGET), and the keys the views keep are no save state's
;;;; (main.lisp).
;;;;
;;;; A view (*V-...*) is a program's NCCH in its host file: where it starts,
;;;; its CIA content's CBC layer (the title key, the IV), its NCCH's keys and
;;;; the ranges its sections take. VIEW-READ reads any bytes of the NCCH
;;;; decrypted: each CBC block that holds them, with the ciphertext block before
;;;; it as its IV, then each range's key stream from the block's counter. NCCH
;;;; seed crypto (#x18F bit 5: a title's seed from the system's seeddb) and a
;;;; system title's fixed key are refused by name.

(in-package :sys.ctr)

;; the platform's place of the 3DS keys file -> the length of the path written at EA (at most MAX bytes), or -1 when
;; there is none. unix: ~/.3ds/aes_keys.txt when it is a file. The reference: *REF-CTR-KEYS-PATH*, set by the tests
(defvar *ref-ctr-keys-path* nil "Reference only: the aes_keys.txt path the platform finds")
(defhost host-ctr-keys-path ((ea u32) (max u32)) s32
  (let ((p *ref-ctr-keys-path*))
    (if (null p)
        -1
        (let ((n (min max (length p))))
          (dotimes (i n) (mem-write 8 (+ ea i) (char-code (char p i))))
          n))))

(defconstant +keys-file-max+ #x100000)  ; an aes_keys.txt is a few KiB: past 1 MiB it is not one
(defconstant +keys-path-max+ 4096)
(defconstant +ncch-views+ 3)                 ; 0 the game's NCCH, 1 its update's, 2 a DLC content being read
(defconstant +ranges+ 16)               ; a view's encrypted sections: ExHeader, ExeFS header and files, RomFS
(defconstant +crypt-chunk+ #x10000)     ; a CBC read, a piece at a time through the staging area

;; the keys file: its path, the keys read from it (KeyX of each slot, the common keys' KeyY, the generator)
(declaim (type u32 *keys-opt* *keys-opt-len* *keys-path* *keys-path-len* *keys-given* *ck-common-have* *ck-gen-have*
               *crypt-buf*)
         (type (signed-byte 32) *keys-state*)
         (type u64 *ck-x-have*)
         (type (simple-array u8 (1024)) *ck-x*)
         (type (simple-array u8 (96)) *ck-common*)
         (type (simple-array u8 (16)) *ck-gen* *ck-t*))
(defparameter *keys-opt* 0)       ; --keys's path, staged (main.lisp), and its length (0: not given)
(defparameter *keys-opt-len* 0)
(defparameter *keys-path* 0)      ; the path read, staged
(defparameter *keys-path-len* 0)
(defparameter *keys-given* 0)     ; 1: --keys named it
;; 0 not read yet, 1 read, below 0 why it is not: -1 none found, -2 it cannot be opened, -3 its size is not a keys
;; file's, -4 it could not be read whole, -5 it has no generator
(defparameter *keys-state* 0)
(defparameter *ck-x* (make-array 1024 :element-type 'u8 :initial-element 0))     ; slot I's KeyX at 16 I
(defparameter *ck-x-have* 0)
(defparameter *ck-common* (make-array 96 :element-type 'u8 :initial-element 0))  ; common I at 16 I
(defparameter *ck-common-have* 0)
(defparameter *ck-gen* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *ck-gen-have* 0)
(defparameter *ck-t* (make-array 16 :element-type 'u8 :initial-element 0))       ; a line's key, as read
(defparameter *crypt-buf* 0)      ; +CRYPT-CHUNK+ + 16 staged bytes: a CBC piece and the block before it

;; the views: 16 bytes of a CBC title key, 32 of NCCH keys (primary, secondary) and a range's counter each
(declaim (type (simple-array u32 (3)) *v-file* *v-cbc* *v-index* *v-ranges* *v-laid*)
         (type (simple-array u64 (3)) *v-at* *v-size* *v-exefs*)
         (type (simple-array u8 (48)) *v-tkey*)
         (type (simple-array u8 (96)) *v-key* *v-exefs-ctr*)
         (type (simple-array u64 (48)) *r-off* *r-size* *r-origin*)
         (type (simple-array u8 (48)) *r-key*)
         (type (simple-array u8 (768)) *r-ctr*))
(defparameter *v-file* (make-array 3 :element-type 'u32 :initial-element #xFFFFFFFF))  ; its host file
(defparameter *v-at* (make-array 3 :element-type 'u64 :initial-element 0))     ; where the NCCH starts in it
(defparameter *v-size* (make-array 3 :element-type 'u64 :initial-element 0))   ; its CBC content's size
(defparameter *v-cbc* (make-array 3 :element-type 'u32 :initial-element 0))    ; 1: the CIA's CBC layer
(defparameter *v-index* (make-array 3 :element-type 'u32 :initial-element 0))  ; the content's index: its IV
(defparameter *v-tkey* (make-array 48 :element-type 'u8 :initial-element 0))
(defparameter *v-key* (make-array 96 :element-type 'u8 :initial-element 0))
(defparameter *v-ranges* (make-array 3 :element-type 'u32 :initial-element 0))
(defparameter *v-exefs* (make-array 3 :element-type 'u64 :initial-element 0))  ; the ExeFS's offset in the NCCH
(defparameter *v-exefs-ctr* (make-array 96 :element-type 'u8 :initial-element 0))
(defparameter *v-laid* (make-array 3 :element-type 'u32 :initial-element 0))   ; 1: its ExeFS files have ranges
(defparameter *r-off* (make-array 48 :element-type 'u64 :initial-element 0))   ; view V's range K at 16 V + K
(defparameter *r-size* (make-array 48 :element-type 'u64 :initial-element 0))
(defparameter *r-origin* (make-array 48 :element-type 'u64 :initial-element 0)) ; where its counter counts from
(defparameter *r-key* (make-array 48 :element-type 'u8 :initial-element 0))     ; 0 primary, 1 secondary
(defparameter *r-ctr* (make-array 768 :element-type 'u8 :initial-element 0))

(defun keys-options (path len)
  "the path --keys gives, LEN bytes staged at PATH (LEN 0: none): it replaces the platform's place"
  (declare (type u32 path len))
  (setq *keys-opt* path *keys-opt-len* len)
  nil)

(defun view-reset (v file at)
  "view V: the NCCH at AT of the host file FILE, plain until a layer is set"
  (declare (type u32 v file) (type u64 at))
  (setf (aref *v-file* v) file (aref *v-at* v) at (aref *v-size* v) 0 (aref *v-cbc* v) 0 (aref *v-index* v) 0
        (aref *v-ranges* v) 0 (aref *v-exefs* v) 0 (aref *v-laid* v) 1)
  (dotimes (i 16) (setf (aref *v-tkey* (+ (* 16 v) i)) 0))
  (dotimes (i 32) (setf (aref *v-key* (+ (* 32 v) i)) 0))
  nil)

(defun crypt-reset ()
  "no view, no keys read, the scratch staged again (after the staging area's reset)"
  (dotimes (v +ncch-views+) (view-reset v #xFFFFFFFF 0))
  (setq *crypt-buf* (stage-alloc (+ +crypt-chunk+ 16)) *keys-state* 0 *keys-given* 0 *keys-path-len* 0)
  nil)

;;; ---- the keys file -----------------------------------------------------------------------------

(defun say-keys-file ()
  "the keys file's path, and the option that named it, as part of a line"
  (say-on 0 (text *keys-path* *keys-path-len*))
  (when (= *keys-given* 1) (say-on 0 " (--keys)"))
  nil)

(defun hex-digit (c)
  "the value of the hex digit C, or 16 when it is not one"
  (declare (type u32 c))
  (cond ((and (>= c 48) (<= c 57)) (- c 48))
        ((and (>= c 97) (<= c 102)) (- c 87))
        ((and (>= c 65) (<= c 70)) (- c 55))
        (t 16)))

(defun key-value (text at end)
  "the 32 hex digits at AT of the staged TEXT, the line ending at END (spaces after them taken) -> 1 with the 16
   bytes in *CK-T*, else 0"
  (declare (type u32 text at end))
  (let ((d 0) (e end))
    (declare (type u32 d e))
    (loop while (and (> e at) (<= (rd8 (+ text (- e 1))) 32)) do (setq e (- e 1)))
    (loop while (and (< (+ at d) e) (< (hex-digit (rd8 (+ text at d))) 16)) do (setq d (+ d 1)))
    (if (or (/= d 32) (/= (+ at d) e))
        0
        (progn
          (dotimes (k 16)
            (setf (aref *ck-t* k) (logior (ash (hex-digit (rd8 (+ text at (* 2 k)))) 4)
                                          (hex-digit (rd8 (+ text at (* 2 k) 1))))))
          1))))

(defmacro name= (text at n literal)
  "T when the N bytes at AT of TEXT are the string LITERAL"
  (let ((len (length literal)))
    `(and (= ,n ,len)
          ,@(loop for c across literal for k from 0 collect `(= (rd8 (+ ,text ,at ,k)) ,(char-code c))))))

(defun key-line (text at end)
  "the line from AT to END of the staged TEXT: a key the 3DS needs, taken when its name has no value yet"
  (declare (type u32 text at end))
  (let ((sep at))
    (declare (type u32 sep))
    (loop while (and (< sep end) (/= (rd8 (+ text sep)) 61)) do (setq sep (+ sep 1)))
    (when (and (< sep end) (= (key-value text (+ sep 1) end) 1))
      (let ((n (- sep at)))
        (declare (type u32 n))
        (cond ((or (name= text at n "generatorConstant") (name= text at n "generator"))
               (when (= *ck-gen-have* 0)
                 (dotimes (k 16) (setf (aref *ck-gen* k) (aref *ck-t* k)))
                 (setq *ck-gen-have* 1)))
              ((and (= n 7) (name= text at 6 "common") (>= (rd8 (+ text at 6)) 48) (<= (rd8 (+ text at 6)) 53))
               (let ((i (- (rd8 (+ text at 6)) 48)))
                 (declare (type u32 i))
                 (unless (logbitp i *ck-common-have*)
                   (dotimes (k 16) (setf (aref *ck-common* (+ (* 16 i) k)) (aref *ck-t* k)))
                   (setq *ck-common-have* (logior *ck-common-have* (ash 1 i))))))
              ;; slot0xNNKeyX: NN two hex digits below #x40
              ((and (= n 12) (name= text at 6 "slot0x") (name= text (+ at 8) 4 "KeyX")
                    (< (hex-digit (rd8 (+ text at 6))) 4) (< (hex-digit (rd8 (+ text at 7))) 16))
               (let ((s (+ (* 16 (hex-digit (rd8 (+ text at 6)))) (hex-digit (rd8 (+ text at 7))))))
                 (declare (type u32 s))
                 (unless (logbitp s *ck-x-have*)
                   (dotimes (k 16) (setf (aref *ck-x* (+ (* 16 s) k)) (aref *ck-t* k)))
                   (setq *ck-x-have* (logior *ck-x-have* (ash 1 s)))))))))
    (dotimes (k 16) (setf (aref *ck-t* k) 0)))
  nil)

(defun keys-parse (text len)
  (declare (type u32 text len))
  (let ((at 0))
    (declare (type u32 at))
    (loop while (< at len) do
      (let ((e at))
        (declare (type u32 e))
        (loop while (and (< e len) (/= (rd8 (+ text e)) 10)) do (setq e (+ e 1)))
        (key-line text at e)
        (setq at (+ e 1)))))
  nil)

(defun keys-load ()
  "the keys file read into the key tables, its staged text zeroed: *KEYS-STATE* 1, or below 0 why not"
  (let ((p (stage-alloc +keys-path-max+)) (n 0))
    (declare (type u32 p) (type (signed-byte 32) n))
    (if (/= *keys-opt-len* 0)
        (progn (setq n (min *keys-opt-len* +keys-path-max+) *keys-given* 1)
               (guest-move p *keys-opt* n))
        (setq n (host-ctr-keys-path p +keys-path-max+)))
    (if (<= n 0)
        (setq *keys-state* -1)
        (let ((h (host-file-open p n)))
          (declare (type (signed-byte 32) h))
          (setq *keys-path* p *keys-path-len* n *keys-state* -2)
          (when (>= h 0)
            (let ((size (host-file-size h)))
              (declare (type (signed-byte 64) size))
              (if (or (<= size 0) (> size +keys-file-max+))
                  (setq *keys-state* -3)
                  (let ((text (stage-alloc (wrap 32 size))))
                    (if (and (/= text 0) (= (host-file-read (wrap 32 h) 0 text (wrap 32 size)) size))
                        (progn (keys-parse text (wrap 32 size))
                               (guest-zero text (wrap 32 size))
                               (setq *keys-state* (if (= *ck-gen-have* 1) 1 -5)))
                        (setq *keys-state* -4))))
              (host-file-close (wrap 32 h)))))))
  nil)

(defun keys-ready ()
  "-> 1 when the keys are read (read now, the first time an image needs them), else 0 with why said"
  (when (= *keys-state* 0) (keys-load))
  (let ((s *keys-state*))
    (declare (type (signed-byte 32) s))
    (if (= s 1)
        1
        (progn
          (if (= s -1)
              (say 0 "ctr: the image is encrypted, and there are no 3DS keys: ~/.3ds/aes_keys.txt is not there"
                   " (aes_keys.txt in Azahar's format, from your own console; --keys names another file)")
              (progn
                (say-on 0 "ctr: the 3DS keys ") (say-keys-file)
                (cond ((= s -2) (say 0 " cannot be opened"))
                      ((= s -3) (say 0 " are not a keys file: one is from 1 to " (udec +keys-file-max+) " bytes"))
                      ((= s -4) (say 0 " could not be read whole"))
                      (t (say 0 " have no generator (generatorConstant= or generator=)")))))
          0))))

(defun ctr-keys-forget ()
  "the keys read from the file zeroed: the views keep the normal keys the load made"
  (dotimes (i 1024) (setf (aref *ck-x* i) 0))
  (dotimes (i 96) (setf (aref *ck-common* i) 0))
  (dotimes (i 16) (setf (aref *ck-gen* i) 0 (aref *ck-t* i) 0))
  (setq *ck-x-have* 0 *ck-common-have* 0 *ck-gen-have* 0 *keys-state* 0)
  nil)

;;; ---- the key scrambler ------------------------------------------------------------------------

(declaim (type (simple-array u8 (16)) *sc-y* *sc-out*))
(defparameter *sc-y* (make-array 16 :element-type 'u8 :initial-element 0))      ; the KeyY SLOT-KEY takes
(defparameter *sc-out* (make-array 16 :element-type 'u8 :initial-element 0))    ; the normal key it makes

(defmacro be-half (a off)
  "the 8 bytes at OFF of the array A as a big-endian number"
  (let ((v (gensym "V")) (o (gensym "O")))
    `(let ((,v 0) (,o ,off))
       (declare (type u64 ,v) (type u32 ,o))
       (dotimes (i 8) (setq ,v (logior (ash ,v 8) (aref ,a (+ ,o i)))))
       ,v)))

(defun rol128-hi (hi lo n)
  "the high half of the 128-bit HI:LO rotated left by N (0 < N < 64)"
  (declare (type u64 hi lo) (type u32 n))
  (wrap 64 (logior (ash hi n) (ash lo (- n 64)))))

(defun slot-key (slot)
  "the normal key of SLOT's KeyX and the KeyY in *SC-Y*, to *SC-OUT* [3DBREW \"AES Registers\"] -> 1, else 0 with
   the missing KeyX said"
  (declare (type u32 slot))
  (if (logbitp slot *ck-x-have*)
      (let* ((xh (be-half *ck-x* (* 16 slot))) (xl (be-half *ck-x* (+ (* 16 slot) 8)))
             ;; X <<< 2, then XOR Y
             (h (logxor (rol128-hi xh xl 2) (be-half *sc-y* 0)))
             (l (logxor (rol128-hi xl xh 2) (be-half *sc-y* 8)))
             ;; + C, carried
             (cl (be-half *ck-gen* 8)) (sl (wrap 64 (+ l cl)))
             (sh (wrap 64 (+ h (be-half *ck-gen* 0) (if (< sl cl) 1 0))))
             ;; <<< 87: the halves swapped, then <<< 23
             (rh (rol128-hi sl sh 23)) (rl (rol128-hi sh sl 23)))
        (declare (type u64 xh xl h l cl sl sh rh rl))
        (dotimes (i 8)
          (setf (aref *sc-out* i) (ldb (byte 8 (- 56 (* 8 i))) rh)
                (aref *sc-out* (+ 8 i)) (ldb (byte 8 (- 56 (* 8 i))) rl)))
        1)
      (progn (say-on 0 "ctr: the 3DS keys ") (say-keys-file)
             (say 0 " have no slot0x" (hex slot 2) "KeyX, which the image needs")
             0)))

(defun scratch-forget ()
  (dotimes (i 16) (setf (aref *sc-y* i) 0 (aref *sc-out* i) 0))
  nil)

;;; ---- the layers' set-up ------------------------------------------------------------------------

(defun view-cbc (v index tkey-ea)
  "view V's NCCH is a CIA content (of *V-SIZE* bytes) with the CBC layer: content INDEX, its title key at TKEY-EA"
  (declare (type u32 v index tkey-ea))
  (setf (aref *v-cbc* v) 1 (aref *v-index* v) index)
  (dotimes (i 16) (setf (aref *v-tkey* (+ (* 16 v) i)) (rd8 (+ tkey-ea i))))
  nil)

(defun title-key (ticket body out)
  "the title key of the ticket staged at TICKET (its body at BODY), decrypted to the staged OUT -> 1, else 0 with
   why said"
  (declare (type u32 ticket body out))
  (let ((common (rd8 (+ ticket body #xB1))))
    (declare (type u32 common))
    (cond ((= (keys-ready) 0) 0)
          ((or (> common 5) (not (logbitp common *ck-common-have*)))
           (say-on 0 "ctr: the 3DS keys ") (say-keys-file)
           (say 0 " have no common" (udec common) ", which the CIA's ticket names")
           0)
          ((progn (dotimes (i 16) (setf (aref *sc-y* i) (aref *ck-common* (+ (* 16 common) i))))
                  (= (slot-key #x3D) 0))
           (scratch-forget) 0)
          (t (aes-set-key-table *sc-out* 0 128)
             (aes-set-iv-zero)
             (dotimes (i 8) (setf (aref *aes-iv* i) (rd8 (+ ticket body #x9C i))))
             (guest-move out (+ ticket body #x7F) 16)
             (aes-cbc-decrypt out 16)
             (scratch-forget)
             1))))

(defun ncch-counter (v h type offset)
  "the counter of the section of TYPE at OFFSET of the NCCH whose header is staged at H, to view V's scratch
   counter *V-EXEFS-CTR* (16 V)"
  (declare (type u32 v h type) (type u64 offset))
  (let ((o (* 16 v)))
    (dotimes (i 16) (setf (aref *v-exefs-ctr* (+ o i)) 0))
    (if (= (rd16 (+ h #x112)) 1)
        (progn (dotimes (i 8) (setf (aref *v-exefs-ctr* (+ o i)) (rd8 (+ h #x108 i))))
               (dotimes (i 4) (setf (aref *v-exefs-ctr* (+ o 12 i)) (ldb (byte 8 (- 24 (* 8 i))) offset))))
        (progn (dotimes (i 8) (setf (aref *v-exefs-ctr* (+ o i)) (rd8 (+ h #x108 (- 7 i)))))
               (setf (aref *v-exefs-ctr* (+ o 8)) type))))
  nil)

(defun range-add (v off size origin key)
  "a range of view V: SIZE bytes at OFF of the NCCH under KEY (0 primary, 1 secondary), counted from ORIGIN with
   the counter in view V's scratch counter"
  (declare (type u32 v key) (type u64 off size origin))
  (let ((k (aref *v-ranges* v)))
    (declare (type u32 k))
    (when (and (> size 0) (< k +ranges+))
      (let ((r (+ (* +ranges+ v) k)))
        (setf (aref *r-off* r) off (aref *r-size* r) size (aref *r-origin* r) origin (aref *r-key* r) key)
        (dotimes (i 16) (setf (aref *r-ctr* (+ (* 16 r) i)) (aref *v-exefs-ctr* (+ (* 16 v) i))))
        (setf (aref *v-ranges* v) (+ k 1)))))
  nil)

(defun view-ncch (v h)
  "view V's NCCH layer, from its header staged at H (not NoCrypto): its keys made, the ranges of its ExHeader,
   ExeFS header and RomFS laid out (the ExeFS's files once its header is read: VIEW-READ) -> FMT-OK, or an error
   with why said"
  (declare (type u32 v h))
  (let ((flags (rd8 (+ h #x18F))) (method (rd8 (+ h #x18B))))
    (declare (type u32 flags method))
    (cond ((logbitp 5 flags)
           (say 0 "ctr: the NCCH uses seed crypto (a title's seed, from the system's seeddb): not described yet")
           fmt-e-nokey)
          ((and (logbitp 0 flags) (logbitp 4 (ldb (byte 32 32) (rd64 (+ h #x118)))))
           (say 0 "ctr: the NCCH is a system title's, under its fixed key: not described yet")
           fmt-e-nokey)
          ((and (= (logand flags 1) 0) (not (or (= method 0) (= method 1) (= method #xA) (= method #xB))))
           (say 0 "ctr: the NCCH's crypto method " (hex method 2) " is not one of 00, 01, 0A, 0B") fmt-e-unsupported)
          ((and (= (logand flags 1) 0) (= (keys-ready) 0)) fmt-e-nokey)
          (t
           (let ((ok 1))
             (declare (type u32 ok))
             (if (logbitp 0 flags)
                 ;; FixedCryptoKey: an application's keys are zeros
                 (dotimes (i 32) (setf (aref *v-key* (+ (* 32 v) i)) 0))
                 (progn
                   (dotimes (i 16) (setf (aref *sc-y* i) (rd8 (+ h i))))
                   (if (= (slot-key #x2C) 0)
                       (setq ok 0)
                       (dotimes (i 16) (setf (aref *v-key* (+ (* 32 v) i)) (aref *sc-out* i))))
                   (if (or (= ok 0) (= (slot-key (case method (1 #x25) (#xA #x18) (#xB #x1B) (t #x2C))) 0))
                       (setq ok 0)
                       (dotimes (i 16) (setf (aref *v-key* (+ (* 32 v) 16 i)) (aref *sc-out* i))))
                   (scratch-forget)))
             (if (= ok 0)
                 fmt-e-nokey
                 (let ((exheader (rd32 (+ h #x180)))
                       (exefs (* #x200 (rd32 (+ h #x1A0)))) (exefs-size (* #x200 (rd32 (+ h #x1A4))))
                       (romfs (* #x200 (rd32 (+ h #x1B0)))) (romfs-size (* #x200 (rd32 (+ h #x1B4)))))
                   (declare (type u32 exheader) (type u64 exefs exefs-size romfs romfs-size))
                   (setf (aref *v-ranges* v) 0 (aref *v-laid* v) 1)
                   (when (/= exheader 0)
                     (ncch-counter v h 1 #x200)
                     (range-add v #x200 #x800 #x200 0))
                   (when (> romfs-size 0)
                     (ncch-counter v h 3 romfs)
                     (range-add v romfs romfs-size romfs 1))
                   (when (> exefs-size 0)
                     ;; the ExeFS header's counter stays in the scratch: its files take it
                     (ncch-counter v h 2 exefs)
                     (range-add v exefs #x200 exefs 0)
                     (setf (aref *v-exefs* v) exefs (aref *v-laid* v) 0))
                   fmt-ok)))))))

(defun exefs-lay (v header)
  "view V's ExeFS files, from its header decrypted at HEADER: the icon and banner under the primary key, the rest
   the secondary, each counted from the ExeFS's start"
  (declare (type u32 v header))
  (let ((exefs (aref *v-exefs* v)))
    (declare (type u64 exefs))
    (dotimes (i 10)
      (let ((f (+ header (* 16 i))))
        (declare (type u32 f))
        (when (and (/= (rd8 f) 0) (/= (rd32 (+ f 12)) 0))
          (range-add v (+ exefs #x200 (rd32 (+ f 8))) (rd32 (+ f 12)) exefs
                     (if (or (and (bytes= f "icon") (= (rd8 (+ f 4)) 0)) (and (bytes= f "banner") (= (rd8 (+ f 6)) 0)))
                         0 1)))))
    (setf (aref *v-laid* v) 1))
  nil)

;;; ---- reading -----------------------------------------------------------------------------------

(defun ranges-xor (v first off ea n)
  "view V's ranges from FIRST on over NCCH bytes [OFF, OFF + N), at EA: each one's key stream XORed in"
  (declare (type u32 v first ea n) (type u64 off))
  (loop for k from first below (aref *v-ranges* v) do
    (let* ((r (+ (* +ranges+ v) k)) (lo (max (aref *r-off* r) off))
           (hi (min (+ (aref *r-off* r) (aref *r-size* r)) (+ off n))))
      (declare (type u32 r) (type u64 lo hi))
      (when (< lo hi)
        (let* ((rel (- lo (aref *r-origin* r))) (blocks (floor rel 16)) (skip (wrap 32 (logand rel 15)))
               (at (+ ea (wrap 32 (- lo off)))) (len (wrap 32 (- hi lo))) (carry 0))
          (declare (type u64 rel blocks) (type u32 skip at len carry))
          (aes-set-key-table *v-key* (+ (* 32 v) (* 16 (aref *r-key* r))) 128)
          ;; the counter of the block that holds LO: the range's start plus its blocks
          (loop for i from 15 downto 0 do
            (let ((s (+ (aref *r-ctr* (+ (* 16 r) i)) (logand blocks #xFF) carry)))
              (declare (type u32 s))
              (setf (aref *aes-iv* i) (logand s #xFF))
              (setq carry (ash s -8) blocks (ash blocks -8))))
          (if (= skip 0)
              (aes-ctr at len)
              ;; the first block's key stream from a block of zeros, used from SKIP on
              (let ((z (+ *crypt-buf* +crypt-chunk+)) (m (min len (- 16 skip))))
                (declare (type u32 z m))
                (guest-zero z 16)
                (aes-ctr z 16)
                (dotimes (i m) (wr8 (+ at i) (logxor (rd8 (+ at i)) (rd8 (+ z skip i)))))
                (when (> len m) (aes-ctr (+ at m) (- len m)))))))))
  nil)

(defun ncch-xor (v off ea n)
  "the NCCH layer of view V over its bytes [OFF, OFF + N) at EA; its ExeFS header, once it is among them, lays
   out its files' ranges, which then apply too"
  (declare (type u32 v ea n) (type u64 off))
  (ranges-xor v 0 off ea n)
  (let ((e (aref *v-exefs* v)))
    (declare (type u64 e))
    (when (and (= (aref *v-laid* v) 0) (<= off e) (<= (+ e #x200) (+ off n)))
      (let ((first (aref *v-ranges* v)))
        (exefs-lay v (+ ea (wrap 32 (- e off))))
        (ranges-xor v first off ea n))))
  nil)

(defun cbc-read (v off ea n)
  "N bytes of view V's CIA content from OFF, its CBC layer taken off, to EA -> how many"
  (declare (type u32 v ea n) (type u64 off))
  (let ((done 0) (size (aref *v-size* v)) (buf *crypt-buf*))
    (declare (type u32 done buf) (type u64 size))
    (loop while (and (< done n) (< (+ off done) size)) do
      (let* ((at (+ off done)) (a (* 16 (floor at 16)))
             (want (min (- n done) (- size at)))
             (b (min size (* 16 (ceiling (+ at (min want (- +crypt-chunk+ 16))) 16))))
             (len (wrap 32 (- b a))) (skip (wrap 32 (- at a))) (take (min want (- len skip))))
        (declare (type u64 at a want b) (type u32 len skip take))
        ;; the IV: the content's index, or the ciphertext block before A
        (if (= a 0)
            (progn (aes-set-iv-zero)
                   (setf (aref *aes-iv* 0) (ldb (byte 8 8) (aref *v-index* v))
                         (aref *aes-iv* 1) (logand (aref *v-index* v) #xFF)))
            (if (= (src-read (aref *v-file* v) (+ (aref *v-at* v) (- a 16)) buf 16) 16)
                (aes-set-iv buf)
                (setq n done)))
        (when (< done n)
          (if (/= (src-read (aref *v-file* v) (+ (aref *v-at* v) a) buf len) len)
              (setq n done)
              (progn
                (aes-set-key-table *v-tkey* (* 16 v) 128)
                (aes-cbc-decrypt buf len)
                (guest-move (+ ea done) (+ buf skip) take)
                (setq done (+ done take)))))))
    done))

(defun view-read (v off ea n)
  "N bytes of view V's NCCH from OFF, decrypted, to EA -> how many (fewer at the end of the file or content)"
  (declare (type u32 v ea n) (type u64 off))
  (let ((got (if (= (aref *v-cbc* v) 1)
                 (cbc-read v off ea n)
                 (let ((k (src-read (aref *v-file* v) (+ (aref *v-at* v) off) ea n)))
                   (declare (type s64 k))
                   (if (< k 0) 0 (wrap 32 k))))))
    (declare (type u32 got))
    (when (and (> got 0) (> (aref *v-ranges* v) 0)) (ncch-xor v off ea got))
    got))
