;;;; trophy.lisp - SceNpTrophyGetGameInfo & TROPCONF.SFM parsing (src/sys/vita/hle/trophy.lisp):
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; title/detail/groups/grade tallies, unlock progress %, error validation, 0-trophy divide-by-zero
;;;; guard, and truncated/missing-closing-tag XML bounds.
(in-package :sys.vita)

(defconstant +t-xml+     #x81100000)
(defconstant +t-details+ #x81101000)
(defconstant +t-data+    #x81102000)

(defparameter *t-cpu* (make-arm))

(defun t-call (fn r0 r1 r2 r3)
  (setq *cpu-pc-set* 0)
  (setf (aref (arm-r *t-cpu*) 0) r0
        (aref (arm-r *t-cpu*) 1) r1
        (aref (arm-r *t-cpu*) 2) r2
        (aref (arm-r *t-cpu*) 3) r3)
  (funcall fn *t-cpu*)
  (aref (arm-r *t-cpu*) 0))

(defun t-put-str (ea s)
  (loop for i below (length s) do (mem-write 8 (+ ea i) (char-code (char s i))))
  (length s))

(defun t-get-str (ea max)
  (with-output-to-string (out)
    (loop for i below max
          for b = (mem-read 8 (+ ea i))
          while (/= b 0)
          do (write-char (code-char b) out))))

(defun t-prep-structs ()
  (dotimes (i 1180) (mem-write 8 (+ +t-details+ i) #xCC))
  (dotimes (i 28) (mem-write 8 (+ +t-data+ i) #xCC))
  (mem-write 32 +t-details+ 1180 :le)
  (mem-write 32 +t-data+ 28 :le))

(defun t-words (ea count)
  (loop for i below count collect (mem-read 32 (+ ea (* 4 i)) :le)))

;; Parse a TROPCONF.SFM with title, detail, 2 groups, and P/G/S/B trophies
(let* ((xml (concatenate 'string
              "<trophyconf version=\"1.1\">"
              "<title-name>Sample Set</title-name>"
              "<title-detail>Four grades across two groups.</title-detail>"
              "<group id=\"000\"><name>Base</name></group>"
              "<group id=\"001\"><name>Extra</name></group>"
              "<trophy id=\"000\" ttype=\"P\"/>"
              "<trophy id=\"001\" ttype=\"G\"/>"
              "<trophy id=\"002\" ttype=\"S\"/>"
              "<trophy id=\"003\" ttype=\"B\"/>"
              "</trophyconf>"))
       (len (t-put-str +t-xml+ xml)))
  (dotimes (i 512) (setf (aref *tro-grade* i) 0))
  (dotimes (i 16) (setf (aref *tro-unlocked* i) 0))
  (let ((rc (tro-conf 0 +t-xml+ len)))
    (format t "parse: rc=~D count=~D groups=~D plat=~D~%"
            rc (aref *tro-count* 0) (aref *tro-groups* 0) (aref *tro-platinum* 0))))

;; Error checks before init & with bad args/context
(setq *tro-init* 0)
(setf (aref *tro-used* 0) 1)
(t-prep-structs)
(format t "err not-init: ~X~%" (t-call #'vhle/scenptrophygetgameinfo 1 1 +t-details+ +t-data+))
(setq *tro-init* 1)
(format t "err both-null: ~X~%" (t-call #'vhle/scenptrophygetgameinfo 1 1 0 0))
(mem-write 32 +t-details+ 1176 :le)
(format t "err bad-details-size: ~X~%" (t-call #'vhle/scenptrophygetgameinfo 1 1 +t-details+ +t-data+))
(t-prep-structs)
(mem-write 32 +t-data+ 24 :le)
(format t "err bad-data-size: ~X~%" (t-call #'vhle/scenptrophygetgameinfo 1 1 +t-details+ +t-data+))
(t-prep-structs)
(format t "err bad-ctx: ~X~%" (t-call #'vhle/scenptrophygetgameinfo 2 1 +t-details+ +t-data+))

;; Initial query (0 unlocked)
(t-prep-structs)
(let ((rc (t-call #'vhle/scenptrophygetgameinfo 1 1 +t-details+ +t-data+)))
  (format t "initial: rc=~D details=~S title=[~A] detail=[~A] data=~S~%"
          rc
          (t-words (+ +t-details+ 4) 6)
          (t-get-str (+ +t-details+ 28) 128)
          (t-get-str (+ +t-details+ 156) 1024)
          (t-words (+ +t-data+ 4) 6)))

;; Unlock gold (1) and silver (2) -> 2/4 = 50%
(setf (aref *tro-unlocked* 0) (logior (ash 1 1) (ash 1 2)))
(t-prep-structs)
(let ((rc (t-call #'vhle/scenptrophygetgameinfo 1 1 0 +t-data+)))
  (format t "unlocked2-data-only: rc=~D data=~S~%" rc (t-words (+ +t-data+ 4) 6)))
(t-prep-structs)
(let ((rc (t-call #'vhle/scenptrophygetgameinfo 1 1 +t-details+ 0)))
  (format t "details-only: rc=~D details=~S~%" rc (t-words (+ +t-details+ 4) 6)))

;; Divide-by-zero guard: active context with 0 trophies
(setf (aref *tro-used* 1) 1 (aref *tro-count* 1) 0 (aref *tro-groups* 1) 0)
(t-prep-structs)
(let ((rc (t-call #'vhle/scenptrophygetgameinfo 2 1 +t-details+ +t-data+)))
  (format t "zero-count: rc=~D details=~S data=~S~%"
          rc (t-words (+ +t-details+ 4) 6) (t-words (+ +t-data+ 4) 6)))

;; Truncated XML without closing tags: must not read past end or leave stale title bytes
(let* ((xml "<title-name>NoClose")
       (len (t-put-str +t-xml+ xml)))
  (mem-write 8 (+ +t-xml+ len) (char-code #\X))
  (mem-write 8 (+ +t-xml+ len 1) (char-code #\Y))
  (let ((rc (tro-conf 0 +t-xml+ len)))
    (format t "truncated: rc=~X title=[~A] detail=[~A]~%"
            rc (t-get-str (tro-title 0) 128) (t-get-str (+ (tro-title 0) 128) 1024))))
