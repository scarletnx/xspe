;;;; cbcimg.lisp - the image of a program in C bitcode: its words, its data and what the host gives it
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The file is xcc's --native --exe (tools/xcc/README.md, CBCEXE04), which cbcaot translates: a header of fourteen
;;;; words, the code, the data from the page after it, the symbol table. A function's words go to the host as soon as
;;;; the function is made (CB-CODE-PUT), and come back once, at the end, when every address is known. Until then a
;;;; word that needs one says which in its bits 48 to 51, which the ISA leaves at 0: a section (+sec-...+), the word's
;;;; low 32 bits the place in it.

(in-package :ctil)

(defconstant +ci-base+ 65536 "the address of the first word")
(defconstant +ci-page+ 4096)
(defconstant +ci-head+ 112 "bytes of the header")

(defconstant +ci-data+ 134217728)
(defconstant +ci-tls+ 4194304)
(defconstant +ci-rels+ 1048576)
(defconstant +ci-strs+ 262144)
(defconstant +ci-str-slots+ 524288 "a power of 2, twice the strings")
(defconstant +ci-hosts+ 4096)
(defconstant +ci-objs+ 4096)

(defhost cb-code-put ((w u64)) nil)     ; the next word of the code, kept by the host
(defhost cb-code-get ((i u64)) u64)     ; word I of them, asked for in order
(defhost cb-out-word ((w u64)) nil)     ; the next word of the image's file

(defstore cis *cis*
  (ncode nil (unsigned-byte 64))
  ;; the data's bytes, the sizes of the zeroed part and of the TLS block, and the block's first bytes
  (ndata) (data +ci-data+ (unsigned-byte 8)) (nbss nil (unsigned-byte 64))
  (ntls) (ntlsi) (tls +ci-tls+ (unsigned-byte 8))
  ;; words of the data that are addresses: the place, the section and the place in it
  (nrel) (rat +ci-rels+) (rsec +ci-rels+ (unsigned-byte 8)) (rval +ci-rels+)
  ;; the strings of the data, each once, with their last 0
  (nstr) (sat +ci-strs+) (slen +ci-strs+) (shash +ci-strs+) (sslot +ci-str-slots+)
  ;; the host's functions: the name and the signature (places in the data)
  (nhost) (hname +ci-hosts+) (hsig +ci-hosts+)
  ;; the objects that the image exports
  (nobj) (oname +ci-objs+) (osec +ci-objs+ (unsigned-byte 8)) (oat +ci-objs+)
  ;; where the sections are, once all is there
  (data-at nil (unsigned-byte 64)) (bss-at nil (unsigned-byte 64)) (hosts-at) (out nil (unsigned-byte 64))
  (acc nil (unsigned-byte 64)) (nacc))

(defmacro ci (slot &optional (index nil index-p))
  (let ((reader (intern (format nil "CIS-~A" slot) :ctil)))
    (if index-p `(aref (,reader *cis*) ,index) `(,reader *cis*))))

;;; ---- data ---------------------------------------------------------------------------------------

(defun data-align (n)
  (declare (type u32 n))
  (setf (ci ndata) (wrap 32 (* (ceiling (ci ndata) n) n)))
  (when (> (+ (ci ndata) n) +ci-data+) (cb-fail +cbf-full+ 20) (setf (ci ndata) 0))
  0)

(defun data-byte (b)
  (declare (type u32 b))
  (let ((n (ci ndata)))
    (declare (type u32 n))
    (cond ((>= n +ci-data+) (cb-fail +cbf-full+ 20))
          (t (setf (ci data n) (logand b 255) (ci ndata) (+ n 1))))
    0))

(defun data-room (size align)
  "SIZE zeroed bytes of the initialised data: their place"
  (declare (type u32 size align))
  (data-align align)
  (let ((at (ci ndata)))
    (declare (type u32 at))
    (cond ((> (+ at size) +ci-data+) (cb-fail +cbf-full+ 20) 0)
          (t (dotimes (i size) (setf (ci data (+ at i)) 0))
             (setf (ci ndata) (+ at size))
             at))))

(defun data-put (sec at v bytes)
  "the low BYTES bytes of V at AT of the data or of the TLS block's first bytes"
  (declare (type u32 sec at bytes) (type u64 v))
  (cond ((= sec +sec-data+)
         (dotimes (i bytes) (setf (ci data (+ at i)) (bit-field v (* 8 i) 8))))
        ((= sec +sec-tls+)
         (cond ((> (+ at bytes) +ci-tls+) (cb-fail +cbf-full+ 21))
               (t (dotimes (i bytes) (setf (ci tls (+ at i)) (bit-field v (* 8 i) 8)))
                  (setf (ci ntlsi) (max (ci ntlsi) (+ at bytes))))))
        (t (cb-fail +cbf-form+ 1000)))
  0)

(defun data-address (at sec v)
  "the 8 bytes at AT of the data are the address V of section SEC"
  (declare (type u32 at sec v))
  (let ((n (ci nrel)))
    (declare (type u32 n))
    (cond ((>= n +ci-rels+) (cb-fail +cbf-full+ 22))
          (t (setf (ci rat n) at (ci rsec n) sec (ci rval n) v (ci nrel) (+ n 1))))
    0))

(defun bss-room (size align)
  (declare (type u32 size align))
  (let ((at (* (ceiling (ci nbss) align) align)))
    (declare (type u64 at))
    (when (> (+ at size) #x7FFFFFFF) (cb-fail +cbf-full+ 23) (setq at 0))
    (setf (ci nbss) (+ at size))
    (wrap 32 at)))

(defun tls-room (size align)
  (declare (type u32 size align))
  (let ((at (* (ceiling (ci ntls) align) align)))
    (declare (type u64 at))
    (when (> (+ at size) #x7FFFFFFF) (cb-fail +cbf-full+ 21) (setq at 0))
    (setf (ci ntls) (wrap 32 (+ at size)))
    (wrap 32 at)))

;;; ---- strings ------------------------------------------------------------------------------------

;; a string is made at the end of the data, and given back when the data has it already
(defun str-end (start)
  "the string from START to the data's end, its 0 put: its place, the first one of its bytes"
  (declare (type u32 start))
  (data-byte 0)
  (let* ((len (- (ci ndata) start)) (h 2166136261) (found 0))
    (declare (type u32 len h found))
    (dotimes (i len) (setq h (cb-hash-step h (ci data (+ start i)))))
    (let ((slot (logand (logxor h (ash h -15)) (- +ci-str-slots+ 1))))
      (declare (type u32 slot))
      (loop
        (let ((k (ci sslot slot)))
          (declare (type u32 k))
          (when (= k 0)
            (let ((n (ci nstr)))
              (declare (type u32 n))
              (cond ((>= n +ci-strs+) (cb-fail +cbf-full+ 24))
                    (t (setf (ci sat n) start (ci slen n) len (ci shash n) h (ci sslot slot) (+ n 1)
                             (ci nstr) (+ n 1))))
              (setq found start)
              (return)))
          (let ((n (- k 1)) (same 1))
            (declare (type u32 n same))
            (when (and (= (ci shash n) h) (= (ci slen n) len))
              (dotimes (i len)
                (when (/= (ci data (+ (ci sat n) i)) (ci data (+ start i))) (setq same 0) (return)))
              (when (= same 1)
                (setq found (ci sat n))
                (setf (ci ndata) start)
                (return)))))
        (setq slot (logand (+ slot 1) (- +ci-str-slots+ 1)))))
    found))

(defun str-name (n)
  "the name N as a string"
  (declare (type u32 n))
  (let ((start (ci ndata)))
    (declare (type u32 start))
    (dotimes (i (cb nlen n)) (data-byte (cb nbyte (+ (cb npos n) i))))
    (str-end start)))

;;; ---- the host's functions -----------------------------------------------------------------------

(defun sig-letter (ty result)
  "the host table's letter for a value of type TY (tools/xcc/README.md, \"Calls of the host\"); 0 for none"
  (declare (type u32 ty result))
  (cond ((= ty +ty-void+) 118)          ; v
        ((= ty +ty-f32+) 102)           ; f
        ((= ty +ty-f64+) 100)           ; d
        ((not (type-reg-p ty)) (if (= result 0) 105 118)) ; its address, and a result's as the last argument (HOST-WIDE-P)
        ;; an argument is a whole register, its type's value; a result says its width: b h w, B H W unsigned
        ((or (= result 0) (= (cb tsize ty) 8)) 105)
        ((= ty +ty-i8+) 98) ((= ty +ty-u8+) 66) ((= ty +ty-i16+) 104) ((= ty +ty-u16+) 72)
        ((= ty +ty-i32+) 119) (t 87)))

(defun sig-bytes (f)
  "the signature of the function F at the data's end, without its 0; 0 when a letter is missing"
  (declare (type u32 f))
  (let ((ok 1) (r (sig-letter (cb fret f) 1)))
    (declare (type u32 ok r))
    (when (= r 0) (setq ok 0))
    (data-byte r)
    (data-byte 58)
    (dotimes (i (cb fnpar f))
      (let ((c (sig-letter (cb par (+ (cb fpar f) i)) 0)))
        (declare (type u32 c))
        (when (= c 0) (setq ok 0))
        (data-byte c)))
    (unless (or (type-reg-p (cb fret f)) (= (cb fret f) +ty-void+)) (data-byte 105))
    ok))

(defun host-wide-p (f)
  "1 when the function F takes or returns what no register holds, 128 bits or more. A call of the host passes no struct by
value: the one that is called is F_at, with each of them by its address and the result's last"
  (declare (type u32 f))
  (let ((wide (if (or (type-reg-p (cb fret f)) (= (cb fret f) +ty-void+)) 0 1)))
    (declare (type u32 wide))
    (dotimes (i (cb fnpar f)) (unless (type-reg-p (cb par (+ (cb fpar f) i))) (setq wide 1)))
    wide))

(defun host-name (f)
  "the name of the host's function F at the data's end: its place"
  (declare (type u32 f))
  (let ((start (ci ndata)) (n (cb fname f)))
    (declare (type u32 start n))
    (dotimes (i (cb nlen n)) (data-byte (cb nbyte (+ (cb npos n) i))))
    (when (= (host-wide-p f) 1) (data-byte 95) (data-byte 97) (data-byte 116)) ; _at
    (str-end start)))

(defun host-entry (name sig)
  "a new entry of the host table"
  (declare (type u32 name sig))
  (let ((n (ci nhost)))
    (declare (type u32 n))
    (cond ((>= n +ci-hosts+) (cb-fail +cbf-full+ 25) 0)
          (t (setf (ci hname n) name (ci hsig n) sig (ci nhost) (+ n 1)) n))))

(defun host-fn (f)
  "the number of the host's function F"
  (declare (type u32 f))
  (when (= (cb fhost f) 0)
    (let* ((name (host-name f)) (start (ci ndata)) (ok (sig-bytes f)))
      (declare (type u32 name start ok))
      (when (= ok 0) (cb-fail +cbf-signature+ (cb fname f)))
      (setf (cb fhost f) (+ 1 (host-entry name (str-end start))))))
  (- (cb fhost f) 1))

(defun host-object (name)
  "the number of the host's object NAME: its entry's third word is the object's address, once the image is linked"
  (declare (type u32 name))
  (let* ((n (str-name name)) (start (ci ndata)))
    (declare (type u32 n start))
    (data-byte 42)                      ; *
    (host-entry n (str-end start))))

(defun export-object (name sec at)
  (declare (type u32 name sec at))
  (let ((n (ci nobj)))
    (declare (type u32 n))
    (cond ((>= n +ci-objs+) (cb-fail +cbf-full+ 26))
          (t (setf (ci oname n) name (ci osec n) sec (ci oat n) at (ci nobj) (+ n 1))))
    0))

;;; ---- the end ------------------------------------------------------------------------------------

(defun sec-address (sec v)
  "the address of place V in section SEC"
  (declare (type u32 sec v))
  (cond ((= sec +sec-data+) (+ (ci data-at) v))
        ((= sec +sec-bss+) (+ (ci bss-at) v))
        ((= sec +sec-host+) (+ (ci data-at) (ci hosts-at) (* 24 v) 16))
        ((= sec +sec-fn+)
         (when (= (cb fat v) 0) (cb-fail +cbf-undefined+ (cb fname v)))
         (cb fat v))
        (t (cb-fail +cbf-form+ 1001) 0)))

(defun out-word (w)
  (declare (type u64 w))
  (setf (ci out) (+ (ci out) 1))
  (cb-out-word w)
  0)

(defun out-byte (b)
  (declare (type u32 b))
  (setf (ci acc) (logior (ci acc) (wrap 64 (ash (the u64 (logand b 255)) (* 8 (logand (ci nacc) 7)))))
        (ci nacc) (+ (ci nacc) 1))
  (when (= (ci nacc) 8)
    (out-word (ci acc))
    (setf (ci acc) 0 (ci nacc) 0))
  0)

(defun out-pad () (loop while (/= (ci nacc) 0) do (out-byte 0)) 0)

(defun link-word (w pc)
  "the code word W at PC with its address, when it asks for one"
  (declare (type u64 w pc))
  (let ((sec (bit-field w 48 4)) (v (wrap 32 w)))
    (declare (type u32 sec v))
    (if (= sec 0)
        w
        (let* ((op (wrap 32 (bit-field w 56 8)))
               (at (sec-address sec v))
               ;; call and tail count from their own word; li takes the address
               (imm (if (or (= op #x33) (= op #x38)) (wrap 64 (- at pc)) at)))
          (declare (type u32 op) (type u64 at imm))
          (when (and (= op #x1A) (> at #x7FFFFFFF)) (cb-fail +cbf-full+ 27))
          (logior (logand w #xFFF0FFFF00000000) (wrap 32 imm))))))

(defun image-symbol (at flags name sig-fn)
  "one entry of the symbol table; SIG-FN the function whose signature it has, 0 for an object. One with 128 bits has none:
they are two registers here, and no function of the host's is like it"
  (declare (type u64 at) (type u32 flags name sig-fn))
  (let* ((start (ci ndata)) (ok (if (or (= sig-fn 0) (= (host-wide-p sig-fn) 1)) 0 (sig-bytes sig-fn)))
         (siglen (if (= ok 0) 0 (- (ci ndata) start))))
    (declare (type u32 start ok siglen))
    (out-word at)
    (out-word flags)
    (out-word (cb nlen name))
    (out-word siglen)
    (dotimes (i (cb nlen name)) (out-byte (cb nbyte (+ (cb npos name) i))))
    (out-pad)
    (dotimes (i siglen) (out-byte (ci data (+ start i))))
    (out-pad)
    (setf (ci ndata) start)
    0))

(defun image-write ()
  "the whole file, once every function is there"
  ;; what the runtime (tools/cbcaot/runtime.c) runs first: the functions' addresses, then a 0
  (when (/= (cb fn-first) 0)
    (let ((at (data-room 16 8)))
      (declare (type u32 at))
      (data-address at +sec-fn+ (cb fn-first))
      (export-object (name-of "__xcc_ctors") +sec-data+ at)))
  ;; the host table, then the TLS block's first bytes, at the data's end
  (data-align 16)
  (setf (ci hosts-at) (ci ndata))
  (dotimes (i (ci nhost))
    (let ((at (data-room 24 8)))
      (declare (type u32 at))
      (data-address at +sec-data+ (ci hname i))
      (data-address (+ at 8) +sec-data+ (ci hsig i))))
  (let ((tlsi (data-room (ci ntlsi) 16)) (code (ci ncode)) (nsyms 0) (words 0))
    (declare (type u32 tlsi nsyms) (type u64 code words))
    (dotimes (i (ci ntlsi)) (setf (ci data (+ tlsi i)) (ci tls i)))
    (data-align 8)
    (setf (ci data-at) (* (ceiling (+ +ci-base+ (* 8 code)) +ci-page+) +ci-page+))
    (let* ((end (+ (ci data-at) (ci ndata))) (bss-at (* (ceiling end +ci-page+) +ci-page+)))
      (declare (type u64 end bss-at))
      (setf (ci bss-at) bss-at)
      (setq words (floor (- end +ci-base+) 8))
      (loop for f of-type u32 from 1 below (cb nfn)
            do (when (/= (cb fat f) 0) (setq nsyms (+ nsyms 1))))
      (setq nsyms (+ nsyms (ci nobj)))
      (setf (ci out) 0 (ci acc) 0 (ci nacc) 0)
      (out-word #x3430455845434243)     ; CBCEXE04
      (out-word +ci-base+)
      (out-word 0)                      ; no entry: the host enters it by its functions
      (out-word words)
      ;; the native memory mode (1), the data on a page of its own (2), and cbcgen.lisp's way to call a host function
      ;; (256, +aot-flag-ctil-calls+ of src/rec/aot.lisp): the words after the eighth in memory on every host
      (out-word (+ 1 2 256))
      (out-word (ci ntls))
      (out-word (+ (ci data-at) tlsi))
      (out-word (ci ntlsi))
      (out-word (+ (- bss-at end) (ci nbss)))
      (out-word (+ (ci data-at) (ci hosts-at)))
      (out-word (ci nhost))
      (out-word code)
      (out-word (+ +ci-head+ (* 8 words)))
      (out-word nsyms))
    (loop for i of-type u64 from 0 below code
          do (out-word (link-word (cb-code-get i) (+ +ci-base+ (* 8 i)))))
    (loop for i of-type u64 from (+ +ci-base+ (* 8 code)) below (ci data-at) by 8 do (out-word 0))
    (dotimes (i (ci nrel))
      (data-put +sec-data+ (ci rat i) (sec-address (ci rsec i) (ci rval i)) 8))
    (dotimes (i (ci ndata)) (out-byte (ci data i)))
    (out-pad)
    (loop for f of-type u32 from 1 below (cb nfn)
          do (when (/= (cb fat f) 0)
               (image-symbol (cb fat f) (logior 1 (if (/= (logand (cb fflag f) +ff-static+) 0) 2 0)) (cb fname f) f)))
    (dotimes (i (ci nobj))
      (image-symbol (sec-address (ci osec i) (ci oat i)) 0 (ci oname i) 0))
    0))

(defun image-reset ()
  (setf (ci ncode) 0 (ci ndata) 8 (ci nbss) 0 (ci ntls) 0 (ci ntlsi) 0 (ci nrel) 0 (ci nstr) 0 (ci nhost) 0
        (ci nobj) 0)
  (dotimes (i 8) (setf (ci data i) 0))
  (dotimes (i +ci-str-slots+) (setf (ci sslot i) 0))
  0)
