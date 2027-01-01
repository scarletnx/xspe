;;;; cbccore.lisp - the engine that makes an image of C bitcode (src/isa/cbc) from a program
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; cbctree.lisp is the tree of a function, cbcinline.lisp a small one put where it is called, cbcprim.lisp the
;;;; lowering's own operations as trees, cbcgen.lisp the words of it, cbcimg.lisp the image, cbcread.lisp the tree from
;;;; today's text. tools/ctil/c/cbchost.c calls these entries: START once, TEXT for each piece of the program in order,
;;;; END for the file.

(in-package :ctil)

(defmacro host-declare (slot name result &rest params)
  "the store's SLOT is the host's function NAME, which the generator calls itself"
  `(let* ((n ,name) (f (fn-new n ,result)))
     (declare (type u32 n f))
     (setf (cb ,slot) f (cb fflag f) +ff-host+)
     ,@(loop for p in params collect `(fn-param f ,p))
     (name-declare n +dk-func+ (fn-type f) f)))

(define-engine-entry cbccore cbc-start "start" ()
  "a new program"
  (tree-reset)
  (image-reset)
  (inline-reset)
  ;; the prefix of the program's names
  (name-start)
  (loop (let ((c (cb-prefix (cb mlen)))) (declare (type u32 c)) (when (= c 0) (return)) (name-add c)))
  (setf (cb prefix) (name-end))
  (reader-reset)
  (let ((p (type-ptr +ty-void+)))
    (declare (type u32 p))
    (host-declare fn-trap (name-of "trap" t) +ty-void+ p p)
    (host-declare fn-errno (name-of "errno_at" t) (type-ptr +ty-i32+))
    (host-declare fn-memcpy (name-of "memcpy") p p p +ty-u64+)
    (host-declare fn-memset (name-of "memset") p p +ty-i32+ +ty-u64+)
    (host-declare fn-div128 (name-of "div128_at" t) +ty-void+ p +ty-u64+ +ty-u64+ +ty-u64+ +ty-u64+ +ty-i32+ +ty-i32+))
  (cb failed))

(define-engine-entry cbccore cbc-text "text" (len)
  "the next LEN bytes of the program, whole declarations: 0, or why it stopped"
  (declare (type u64 len))
  (reader-start len)
  (next)
  (loop until (or (= (rd tok) +tk-eof+) (cb-failed-p)) do (read-outer))
  (cb failed))

(define-engine-entry cbccore cbc-knows "knows" (len)
  "0 when the LEN bytes that CB-SRC has are a name that something declared, else 1, once for each name"
  (declare (type u32 len))
  (name-start)
  (dotimes (i len) (let ((c (cb-src i))) (declare (type u32 c)) (if (= c 1) (name-add-prefix) (name-add c))))
  (let ((n (name-end)))
    (declare (type u32 n))
    (cond ((/= (cb dk n) 0) 0)
          (t (setf (cb dk n) +dk-ignored+) 1))))

(define-engine-entry cbccore cbc-end "end" ()
  "the image's file, by CB-OUT-WORD: 0, or why not"
  (unless (cb-failed-p) (image-write))
  (cb failed))

(define-engine-entry cbccore cbc-fail-name "fail_name" (i)
  "byte I of the name that the error is about, 0 past its end"
  (declare (type u32 i))
  (let ((n (cb fail-arg)) (why (cb failed)))
    (declare (type u32 n why))
    (if (and (or (= why +cbf-name+) (= why +cbf-member+) (= why +cbf-args+) (= why +cbf-undefined+) (= why +cbf-signature+))
             (< n (cb nname)) (< i (cb nlen n)))
        (cb nbyte (+ (cb npos n) i))
        0)))

(defmacro fail-says (&rest whys)
  `(case (cb failed) ,@(loop for (why says) in whys collect `(,why (name-of ,says))) (t (name-of "stopped"))))

(define-engine-entry cbccore cbc-fail-text "fail_text" (i)
  "byte I of the error in words, 0 past its end"
  (declare (type u32 i))
  (let ((n (fail-says (#.+cbf-full+ "a store is full, number") (#.+cbf-form+ "a form that is not known here")
                      (#.+cbf-name+ "no such name") (#.+cbf-call+ "a call of no function")
                      (#.+cbf-member+ "no such member") (#.+cbf-type+ "a type that is not taken here")
                      (#.+cbf-args+ "the wrong number of arguments") (#.+cbf-deep+ "nested too deep")
                      (#.+cbf-wide+ "a size or a place past what a word holds")
                      (#.+cbf-undefined+ "called and never written")
                      (#.+cbf-signature+ "a host's function of two types, or of one that no call passes")
                      (#.+cbf-label+ "a label that is never placed"))))
    (declare (type u32 n))
    (if (< i (cb nlen n)) (cb nbyte (+ (cb npos n) i)) 0)))

(define-engine-entry cbccore cbc-fail-fn "fail_fn" (i)
  "byte I of the name of the function that was made, 0 past its end"
  (declare (type u32 i))
  (let ((n (cb fname (cb cur))))
    (declare (type u32 n))
    (if (and (/= (cb cur) 0) (< i (cb nlen n))) (cb nbyte (+ (cb npos n) i)) 0)))

(define-engine-entry cbccore cbc-says "says" (what)
  "a number about the run: 0 the error's argument, 1 its line, 2 the functions, 3 the most nodes of one, 4 words, 5 data,
   7 the place in the text"
  (declare (type u32 what))
  (case what
    (7 (rd unknown))
    (0 (cb fail-arg)) (1 (if (/= (cb fail-line) 0) (cb fail-line) (rd line))) (2 (cb nfn)) (3 (cb most-nodes))
    (4 (wrap 32 (ci ncode))) (5 (ci ndata)) (t (cb cur))))

#+ctil (%engine 'cbccore)
