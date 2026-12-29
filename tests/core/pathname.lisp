;;;; pathname.lisp - portable zero-allocation DoD Lisp pathnames (#5980), evaluated and lowered.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tests CORE-PATHNAME parsing, component accessors, formatting, merging, enough-namestring,
;;;; wildcard detection, normalization, confinement, and overflow latching identically across
;;;; slash-separated and drive-letter host path syntaxes under ctil --eval, ECL, and lowered C99.

(in-package :core)

(declaim (type core-pathname *p1* *p2* *p3* *p4* *root*)
         (type pn-buf *b1* *b2* *b3*)
         (type pn-syntax *syn-unc* *syn-tmp*)
         (type u32 *eval-cnt*))
(defvar *p1* (make-core-pathname))
(defvar *p2* (make-core-pathname))
(defvar *p3* (make-core-pathname))
(defvar *p4* (make-core-pathname))
(defvar *root* (make-core-pathname))
(defvar *b1* (make-pn-buf))
(defvar *b2* (make-pn-buf))
(defvar *b3* (make-pn-buf))
(defvar *syn-unc*
  (make-pn-syntax :sep 47 :alt-sep 0 :flags +pns-flag-unc-host+))
(defvar *syn-tmp* (make-pn-syntax))
(defvar *eval-cnt* 0)

;; Eval/compile-time verification of CL string adapters (not lowered into runtime C99).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((tb (make-pn-buf)))
    (unless (= (pn-string->buf "/usr/local/bin/app.elf" tb) 22)
      (error "pn-string->buf length mismatch"))
    (unless (string= (pn-buf->string tb) "/usr/local/bin/app.elf")
      (error "pn-buf->string round-trip mismatch"))
    (unless (= (pn-string->buf "" tb) 0)
      (error "pn-string->buf empty length mismatch"))
    (unless (string= (pn-buf->string tb) "")
      (error "pn-buf->string empty mismatch"))
    (let ((big (make-string (+ +pn-max-path+ 1) :initial-element #\a)))
      (pn-string->buf big tb)
      (unless (and (= (pnb-len tb) +pn-max-path+)
                   (= (pnb-overflow tb) 1))
        (error "pn-string->buf overflow latch failed")))))

(defun say-buf (tag buf)
  (declare (type u32 tag) (type pn-buf buf))
  (host-write-udec tag)
  (host-write-string " [")
  (pn-buf-write-console buf)
  (host-write-string "]")
  (host-newline)
  nil)

(defun say-u32 (tag v)
  (declare (type u32 tag v))
  (host-write-udec tag)
  (host-write-string " ")
  (host-write-udec v)
  (host-newline)
  nil)

(defun say-bool (tag b)
  (declare (type u32 tag))
  (say-u32 tag (if b 1 0)))

(defun show-parts (tag p)
  (declare (type u32 tag) (type core-pathname p))
  (host-write-udec tag)
  (host-write-string " dk=")
  (host-write-udec (pn-directory-kind p))
  (host-write-string " dc=")
  (host-write-udec (pn-directory-count p))
  (host-write-string " dev=")
  (pn-pathname-device *b2* p)
  (pn-buf-write-console *b2*)
  (host-write-string " dir=")
  (pn-directory-namestring *b2* p)
  (pn-buf-write-console *b2*)
  (host-write-string " name=")
  (pn-pathname-name *b2* p)
  (pn-buf-write-console *b2*)
  (host-write-string " type=")
  (pn-pathname-type *b2* p)
  (pn-buf-write-console *b2*)
  (host-write-string " ns=")
  (pn-namestring *b2* p)
  (pn-buf-write-console *b2*)
  (host-newline)
  nil)

(defun check-enough (tag p def syn)
  (declare (type u32 tag) (type core-pathname p def) (type pn-syntax syn))
  (pn-enough-namestring *b2* p def)
  (say-buf tag *b2*)
  ;; CLHS 19.4.12 round-trip invariant: merge(parse(enough(p, d)), d) == merge(p, d)
  (pn-parse *p3* *b2* syn)
  (pn-merge *p3* *p3* def)
  (pn-merge *p4* p def)
  (say-bool (wrap 32 (+ tag 1)) (pn-equal-p *p3* *p4*)))

(define-entry main "main" ()
  ;; ---- 1. Slash-separated (POSIX) parsing, components, and formatting ----
  (pn-parse-literal *p1* *b1* "/usr/local/bin/app.elf" *pn-syntax-slash*)
  (show-parts 10 *p1*)
  (pn-file-namestring *b2* *p1*)
  (say-buf 11 *b2*)
  (pn-directory-seg *b2* *p1* 1)
  (say-buf 12 *b2*)

  ;; Relative path & multi-dot extension
  (pn-parse-literal *p1* *b1* "src/core/foo.tar.gz" *pn-syntax-slash*)
  (show-parts 13 *p1*)

  ;; Hidden dotfiles: ".bashrc" has no extension, ".bashrc.bak" splits on last dot
  (pn-parse-literal *p1* *b1* ".bashrc" *pn-syntax-slash*)
  (show-parts 14 *p1*)
  (pn-parse-literal *p1* *b1* "/home/user/.bashrc.bak" *pn-syntax-slash*)
  (show-parts 15 *p1*)

  ;; Trailing dot preserved in name, trailing slash produces directory-only pathname
  (pn-parse-literal *p1* *b1* "foo." *pn-syntax-slash*)
  (show-parts 16 *p1*)
  (pn-parse-literal *p1* *b1* "a/b/c/" *pn-syntax-slash*)
  (show-parts 17 *p1*)

  ;; Empty path, root path, repeated slashes
  (pn-parse-literal *p1* *b1* "" *pn-syntax-slash*)
  (show-parts 18 *p1*)
  (pn-parse-literal *p1* *b1* "/" *pn-syntax-slash*)
  (show-parts 19 *p1*)
  (pn-parse-literal *p1* *b1* "///var//log///sys.log" *pn-syntax-slash*)
  (show-parts 20 *p1*)

  ;; ---- 2. Drive-letter syntax, mixed separators, volume root, drive-relative, UNC host ----
  (pn-parse-literal *p1* *b1* "C:\\Users\\app\\save.dat" *pn-syntax-drive*)
  (show-parts 30 *p1*)
  (say-bool 31 (pn-drive-letter-p *p1*))

  ;; Mixed '/' and '\' normalize to canonical '\'
  (pn-parse-literal *p1* *b1* "C:/mixed\\dir/file.ext" *pn-syntax-drive*)
  (show-parts 32 *p1*)

  ;; Volume root, bare drive, drive-relative paths
  (pn-parse-literal *p1* *b1* "C:\\" *pn-syntax-drive*)
  (show-parts 33 *p1*)
  (pn-parse-literal *p1* *b1* "C:" *pn-syntax-drive*)
  (show-parts 34 *p1*)
  (pn-parse-literal *p1* *b1* "C:rel\\file.txt" *pn-syntax-drive*)
  (show-parts 35 *p1*)
  (pn-parse-literal *p1* *b1* "C:file.txt" *pn-syntax-drive*)
  (show-parts 36 *p1*)

  ;; UNC double-separator host prefix
  (pn-parse-literal *p1* *b1* "//srv01/share/data.bin" *syn-unc*)
  (pn-pathname-host *b2* *p1*)
  (say-buf 37 *b2*)
  (pn-namestring *b2* *p1*)
  (say-buf 38 *b2*)

  ;; ---- 3. Declarative PN-MAKE-PATHNAME (from scratch & with :defaults) ----
  (pn-make-pathname *p1* *b1*
    :syntax *pn-syntax-slash*
    :directory (:absolute "opt" "kit")
    :name "config"
    :type "ini")
  (pn-namestring *b2* *p1*)
  (say-buf 40 *b2*)

  (pn-make-pathname *p2* *b1*
    :defaults *p1*
    :type "bak")
  (pn-namestring *b2* *p2*)
  (say-buf 41 *b2*)

  (pn-make-pathname *p2* *b1*
    :syntax *pn-syntax-drive*
    :device "D"
    :directory (:absolute "games" "saves")
    :name "slot0"
    :type "bin")
  (pn-namestring *b2* *p2*)
  (say-buf 42 *b2*)

  ;; ---- 4. PN-MERGE (CL MERGE-PATHNAMES semantics) ----
  (pn-parse-literal *p2* *b1* "/a/b/base.dat" *pn-syntax-slash*)
  ;; Relative onto absolute
  (pn-parse-literal *p1* *b1* "sub/file.txt" *pn-syntax-slash*)
  (pn-merge *p3* *p1* *p2*)
  (pn-namestring *b2* *p3*)
  (say-buf 50 *b2*)

  ;; Name-only inherits directory AND type from defaults
  (pn-parse-literal *p1* *b1* "override" *pn-syntax-slash*)
  (pn-merge *p3* *p1* *p2*)
  (pn-namestring *b2* *p3*)
  (say-buf 51 *b2*)

  ;; Type-only inherits directory AND name from defaults
  (pn-make-pathname *p1* *b1* :syntax *pn-syntax-slash* :type "cfg")
  (pn-merge *p3* *p1* *p2*)
  (pn-namestring *b2* *p3*)
  (say-buf 52 *b2*)

  ;; :unspecific type suppresses default type inheritance
  (pn-make-pathname *p1* *b1* :syntax *pn-syntax-slash* :name "plain" :type :unspecific)
  (pn-merge *p3* *p1* *p2*)
  (pn-namestring *b2* *p3*)
  (say-buf 53 *b2*)

  ;; Absolute overrides default directory (still inherits missing type)
  (pn-parse-literal *p1* *b1* "/x/y" *pn-syntax-slash*)
  (pn-merge *p3* *p1* *p2*)
  (pn-namestring *b2* *p3*)
  (say-buf 54 *b2*)

  ;; In-place merge aliasing (dst == path)
  (pn-parse-literal *p1* *b1* "in/place.bin" *pn-syntax-slash*)
  (pn-merge *p1* *p1* *p2*)
  (pn-namestring *b2* *p1*)
  (say-buf 55 *b2*)

  ;; Drive-letter merge: same drive inherits dir, foreign drive does NOT inherit dir
  (pn-parse-literal *p2* *b1* "C:\\root\\base.dat" *pn-syntax-drive*)
  (pn-parse-literal *p1* *b1* "sub\\f.txt" *pn-syntax-drive*)
  (pn-merge *p3* *p1* *p2*)
  (pn-namestring *b2* *p3*)
  (say-buf 56 *b2*)

  (pn-parse-literal *p1* *b1* "c:sub\\f.txt" *pn-syntax-drive*)
  (pn-merge *p3* *p1* *p2*)
  (pn-namestring *b2* *p3*)
  (say-buf 57 *b2*)

  (pn-parse-literal *p1* *b1* "D:sub\\f.txt" *pn-syntax-drive*)
  (pn-merge *p3* *p1* *p2*)
  (pn-namestring *b2* *p3*)
  (say-buf 58 *b2*)

  (pn-parse-literal *p1* *b1* "D:\\other\\f.txt" *pn-syntax-drive*)
  (pn-merge *p3* *p1* *p2*)
  (pn-namestring *b2* *p3*)
  (say-buf 59 *b2*)

  ;; ---- 5. PN-ENOUGH-NAMESTRING + CLHS round-trip invariant ----
  (pn-parse-literal *p2* *b1* "/a/b/" *pn-syntax-slash*)
  (pn-parse-literal *p1* *b1* "/a/b/foo.txt" *pn-syntax-slash*)
  (check-enough 60 *p1* *p2* *pn-syntax-slash*)

  (pn-parse-literal *p1* *b1* "/a/b/c/d/foo.txt" *pn-syntax-slash*)
  (check-enough 62 *p1* *p2* *pn-syntax-slash*)

  (pn-parse-literal *p1* *b1* "/x/y/z.txt" *pn-syntax-slash*)
  (check-enough 64 *p1* *p2* *pn-syntax-slash*)

  (pn-parse-literal *p2* *b1* "/a/b/foo.txt" *pn-syntax-slash*)
  (pn-parse-literal *p1* *b1* "/a/b/foo.txt" *pn-syntax-slash*)
  (check-enough 66 *p1* *p2* *pn-syntax-slash*)

  (pn-parse-literal *p2* *b1* "C:\\root\\" *pn-syntax-drive*)
  (pn-parse-literal *p1* *b1* "c:/ROOT/sub/f.bin" *pn-syntax-drive*)
  (check-enough 68 *p1* *p2* *pn-syntax-drive*)

  (pn-parse-literal *p1* *b1* "D:\\root\\f.bin" *pn-syntax-drive*)
  (check-enough 70 *p1* *p2* *pn-syntax-drive*)

  ;; ---- 6. PN-WILD-P (CL WILD-PATHNAME-P semantics) ----
  (pn-parse-literal *p1* *b1* "/a/b/file.txt" *pn-syntax-slash*)
  (say-bool 80 (pn-wild-p *p1*))

  (pn-parse-literal *p1* *b1* "/a/b/*.txt" *pn-syntax-slash*)
  (say-bool 81 (pn-wild-p *p1*))
  (say-bool 82 (pn-wild-p *p1* +pn-field-name+))
  (say-bool 83 (pn-wild-p *p1* +pn-field-type+))
  (say-bool 84 (pn-wild-p *p1* +pn-field-directory+))

  (pn-parse-literal *p1* *b1* "/a/b/save_?.bin" *pn-syntax-slash*)
  (say-bool 85 (pn-wild-p *p1* +pn-field-name+))

  (pn-parse-literal *p1* *b1* "/a/*/file.*" *pn-syntax-slash*)
  (say-bool 86 (pn-wild-p *p1* +pn-field-directory+))
  (say-bool 87 (pn-wild-p *p1* +pn-field-type+))

  (pn-parse-literal *p1* *b1* "/a/**/file.txt" *pn-syntax-slash*)
  (say-bool 88 (pn-wild-p *p1* +pn-field-directory+))
  (pn-namestring *b2* *p1*)
  (say-buf 89 *b2*)

  ;; ---- 7. PN-NORMALIZE ('.', '..', repeated slashes, root clamping, in-place) ----
  (pn-parse-literal *p1* *b1* "/a/./b/../c//d/../e.txt" *pn-syntax-slash*)
  (pn-normalize *p1* *p1*)
  (pn-namestring *b2* *p1*)
  (say-buf 90 *b2*)

  ;; Root clamping without escaping above '/'
  (pn-parse-literal *p1* *b1* "/../../../etc/hosts" *pn-syntax-slash*)
  (pn-normalize *p2* *p1*)
  (pn-namestring *b2* *p2*)
  (say-buf 91 *b2*)

  (pn-parse-literal *p1* *b1* "/a/b/../../.." *pn-syntax-slash*)
  (pn-normalize *p2* *p1*)
  (pn-namestring *b2* *p2*)
  (say-buf 92 *b2*)

  ;; Relative '..' preserved when above starting directory; empty relative '.' -> "."
  (pn-parse-literal *p1* *b1* "a/../../b/./c.txt" *pn-syntax-slash*)
  (pn-normalize *p2* *p1*)
  (pn-namestring *b2* *p2*)
  (say-buf 93 *b2*)

  (pn-parse-literal *p1* *b1* "./a/.." *pn-syntax-slash*)
  (pn-normalize *p2* *p1*)
  (pn-namestring *b2* *p2*)
  (say-buf 94 *b2*)

  ;; Drive-letter root clamping & separator normalization
  (pn-parse-literal *p1* *b1* "C:/a/b/../../../x.bin" *pn-syntax-drive*)
  (pn-normalize *p2* *p1*)
  (pn-namestring *b2* *p2*)
  (say-buf 95 *b2*)

  ;; ---- 8. PN-CONFINED-P & PN-RESOLVE-UNDER (security confinement matrix) ----
  (pn-parse-literal *root* *b1* "/var/data" *pn-syntax-slash*)

  ;; Inside root & exact root (with or without trailing slash)
  (pn-parse-literal *p1* *b1* "/var/data/saves/slot1.bin" *pn-syntax-slash*)
  (say-bool 100 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "/var/data" *pn-syntax-slash*)
  (say-bool 101 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "/var/data/" *pn-syntax-slash*)
  (say-bool 102 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "/var/data/./saves/s1.bin" *pn-syntax-slash*)
  (say-bool 103 (pn-confined-p *root* *p1*))

  ;; '..' traversal escape & intermediate-symlink '..' traversal attempts
  (pn-parse-literal *p1* *b1* "/var/data/../secret" *pn-syntax-slash*)
  (say-bool 104 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "/var/data/a/../../secret" *pn-syntax-slash*)
  (say-bool 105 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "/var/data/link/../inside" *pn-syntax-slash*)
  (say-bool 106 (pn-confined-p *root* *p1*))

  ;; After explicit normalization: internal collapse is confined, escape stays rejected
  (pn-normalize *p2* *p1*)
  (say-bool 107 (pn-confined-p *root* *p2*))
  (pn-parse-literal *p1* *b1* "/var/data/../secret" *pn-syntax-slash*)
  (pn-normalize *p2* *p1*)
  (say-bool 108 (pn-confined-p *root* *p2*))

  ;; Prefix traps: '/var/data2', '/var/data2/file', '/var/data.bak'
  (pn-parse-literal *p1* *b1* "/var/data2" *pn-syntax-slash*)
  (say-bool 109 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "/var/data2/file.bin" *pn-syntax-slash*)
  (say-bool 110 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "/var/data.bak" *pn-syntax-slash*)
  (say-bool 111 (pn-confined-p *root* *p1*))

  ;; Backslash separator escape attempts on slash syntax
  (pn-parse-literal *p1* *b1* "/var/data/..\\..\\etc" *pn-syntax-slash*)
  (say-bool 112 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "/var/data/sub\\..\\secret" *pn-syntax-slash*)
  (say-bool 113 (pn-confined-p *root* *p1*))

  ;; Relative path & wildcard rejected
  (pn-parse-literal *p1* *b1* "saves/slot1.bin" *pn-syntax-slash*)
  (say-bool 114 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "/var/data/*.bin" *pn-syntax-slash*)
  (say-bool 115 (pn-confined-p *root* *p1*))

  ;; Embedded NUL byte rejected at parse & confinement
  (pn-buf-set-literal *b1* "/var/data/ab")
  (setf (aref (pnb-data *b1*) 11) 0)
  (say-bool 116 (pn-parse *p1* *b1* *pn-syntax-slash*))
  (say-bool 117 (pn-has-nul-p *p1*))
  (say-bool 118 (pn-confined-p *root* *p1*))

  ;; Drive-letter confinement: case-fold match, mixed-sep '..' escape, drive mismatch
  (pn-parse-literal *root* *b1* "C:\\App\\Data" *pn-syntax-drive*)
  (pn-parse-literal *p1* *b1* "c:/app/DATA/save.bin" *pn-syntax-drive*)
  (say-bool 120 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "C:\\App\\Data/..\\secret" *pn-syntax-drive*)
  (say-bool 121 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "D:\\App\\Data\\save.bin" *pn-syntax-drive*)
  (say-bool 122 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "\\App\\Data\\save.bin" *pn-syntax-drive*)
  (say-bool 123 (pn-confined-p *root* *p1*))

  (pn-parse-literal *p1* *b1* "C:\\App\\Data2\\save.bin" *pn-syntax-drive*)
  (say-bool 124 (pn-confined-p *root* *p1*))

  ;; PN-AS-DIRECTORY + PN-RESOLVE-UNDER
  (pn-parse-literal *p1* *b1* "/var/data" *pn-syntax-slash*)
  (pn-as-directory *root* *p1*)
  (pn-namestring *b2* *root*)
  (say-buf 130 *b2*)

  (pn-parse-literal *p1* *b1* "sub/save.bin" *pn-syntax-slash*)
  (say-bool 131 (pn-resolve-under *p2* *root* *p1*))
  (pn-namestring *b2* *p2*)
  (say-buf 132 *b2*)

  (pn-parse-literal *p1* *b1* "../escape.bin" *pn-syntax-slash*)
  (say-bool 133 (pn-resolve-under *p2* *root* *p1*))
  (say-bool 134 (pn-valid-p *p2*))

  (pn-parse-literal *p1* *b1* "/etc/passwd" *pn-syntax-slash*)
  (say-bool 135 (pn-resolve-under *p2* *root* *p1*))
  (say-bool 136 (pn-valid-p *p2*))

  ;; ---- 9. Explicit overflow latch (33 segments > +PN-MAX-SEGS+ = 32) ----
  (pn-init *p1* *pn-syntax-slash*)
  (pn-set-dir-kind *p1* +pn-dir-absolute+)
  (pn-buf-set-literal *b1* "d")
  (dotimes (i 33)
    (pn-dir-push-seg *p1* *b1* +pn-seg-normal+))
  (say-bool 140 (pn-overflow-p *p1*))
  (say-bool 141 (pn-valid-p *p1*))

  ;; ---- 10. Overflow & embedded-NUL rejection across parse & all component setters ----
  (pn-parse-literal *root* *b1* "/var/data" *pn-syntax-slash*)
  (pn-buf-clear *b1*)
  (pn-buf-push *b1* 47)
  (dotimes (i +pn-max-path+)
    (pn-buf-push *b1* 97))
  ;; Overflowed pn-buf rejected by pn-parse and never passes pn-confined-p
  (say-bool 150 (pn-parse *p1* *b1* *pn-syntax-slash*))
  (say-bool 151 (pn-overflow-p *p1*))
  (say-bool 152 (pn-confined-p *root* *p1*))

  ;; Overflowed pn-buf rejected by every component setter
  (pn-parse-literal *p1* *b2* "/var/data/ok" *pn-syntax-slash*)
  (say-bool 153 (pn-set-host *p1* *b1* +pn-comp-lit+))
  (say-bool 154 (and (pn-overflow-p *p1*) (not (pn-valid-p *p1*))))

  (pn-parse-literal *p1* *b2* "/var/data/ok" *pn-syntax-slash*)
  (say-bool 155 (pn-set-device *p1* *b1* +pn-comp-lit+))
  (say-bool 156 (and (pn-overflow-p *p1*) (not (pn-valid-p *p1*))))

  (pn-parse-literal *p1* *b2* "/var/data/ok" *pn-syntax-slash*)
  (say-bool 157 (pn-dir-push-seg *p1* *b1* +pn-seg-normal+))
  (say-bool 158 (and (pn-overflow-p *p1*) (not (pn-valid-p *p1*))))

  (pn-parse-literal *p1* *b2* "/var/data/ok" *pn-syntax-slash*)
  (say-bool 159 (pn-set-name *p1* *b1* +pn-comp-lit+))
  (say-bool 160 (and (pn-overflow-p *p1*) (not (pn-valid-p *p1*))))

  (pn-parse-literal *p1* *b2* "/var/data/ok" *pn-syntax-slash*)
  (say-bool 161 (pn-set-type *p1* *b1* +pn-comp-lit+))
  (say-bool 162 (and (pn-overflow-p *p1*) (not (pn-valid-p *p1*))))

  ;; Embedded NUL in literal component setters latches +PN-FLAG-HAS-NUL+ & rejects confinement
  (pn-buf-set-literal *b1* "ab")
  (setf (aref (pnb-data *b1*) 1) 0)

  (pn-parse-literal *p1* *b2* "/var/data/ok" *pn-syntax-slash*)
  (say-bool 163 (pn-set-host *p1* *b1* +pn-comp-lit+))
  (say-bool 164 (and (pn-has-nul-p *p1*) (not (pn-valid-p *p1*)) (not (pn-confined-p *root* *p1*))))

  (pn-parse-literal *p1* *b2* "/var/data/ok" *pn-syntax-slash*)
  (say-bool 165 (pn-set-device *p1* *b1* +pn-comp-lit+))
  (say-bool 166 (and (pn-has-nul-p *p1*) (not (pn-valid-p *p1*)) (not (pn-confined-p *root* *p1*))))

  (pn-parse-literal *p1* *b2* "/var/data/ok" *pn-syntax-slash*)
  (say-bool 167 (pn-dir-push-seg *p1* *b1* +pn-seg-normal+))
  (say-bool 168 (and (pn-has-nul-p *p1*) (not (pn-valid-p *p1*)) (not (pn-confined-p *root* *p1*))))

  (pn-parse-literal *p1* *b2* "/var/data/ok" *pn-syntax-slash*)
  (say-bool 169 (pn-set-name *p1* *b1* +pn-comp-lit+))
  (say-bool 170 (and (pn-has-nul-p *p1*) (not (pn-valid-p *p1*)) (not (pn-confined-p *root* *p1*))))

  (pn-parse-literal *p1* *b2* "/var/data/ok" *pn-syntax-slash*)
  (say-bool 171 (pn-set-type *p1* *b1* +pn-comp-lit+))
  (say-bool 172 (and (pn-has-nul-p *p1*) (not (pn-valid-p *p1*)) (not (pn-confined-p *root* *p1*))))

  ;; ---- 11. PN-RESOLVE-UNDER aliasing safety (dst == root-dir and dst == candidate) ----
  (pn-parse-literal *root* *b1* "/var/data/" *pn-syntax-slash*)
  (pn-parse-literal *p1* *b1* "/etc/passwd" *pn-syntax-slash*)
  (say-bool 175 (pn-resolve-under *root* *root* *p1*))
  (say-bool 176 (pn-valid-p *root*))

  (pn-parse-literal *root* *b1* "/var/data/" *pn-syntax-slash*)
  (pn-parse-literal *p1* *b1* "sub/ok.bin" *pn-syntax-slash*)
  (say-bool 177 (pn-resolve-under *root* *root* *p1*))
  (pn-namestring *b2* *root*)
  (say-buf 178 *b2*)

  (pn-parse-literal *root* *b1* "/var/data/" *pn-syntax-slash*)
  (pn-parse-literal *p1* *b1* "sub/ok.bin" *pn-syntax-slash*)
  (say-bool 179 (pn-resolve-under *p1* *root* *p1*))
  (pn-namestring *b2* *p1*)
  (say-buf 180 *b2*)

  ;; ---- 12. Forward-slash traversal & raw separators in literal components ----
  (pn-parse-literal *root* *b1* "/var/data/" *pn-syntax-slash*)
  (pn-make-pathname *p1* *b1*
    :syntax *pn-syntax-slash*
    :directory (:absolute "var" "data")
    :name "../escape")
  (say-bool 182 (pn-confined-p *root* *p1*))
  (pn-make-pathname *p2* *b1* :syntax *pn-syntax-slash* :name "../escape")
  (say-bool 183 (pn-resolve-under *p3* *root* *p2*))

  (pn-make-pathname *p1* *b1*
    :syntax *pn-syntax-slash*
    :directory (:absolute "var" "data")
    :name "sub/file")
  (say-bool 184 (pn-confined-p *root* *p1*))

  (pn-make-pathname *p1* *b1*
    :syntax *pn-syntax-slash*
    :directory (:absolute "var" "data" "../etc")
    :name "passwd")
  (say-bool 185 (pn-confined-p *root* *p1*))

  (pn-make-pathname *p1* *b1*
    :syntax *pn-syntax-slash*
    :directory (:absolute "var" "data" "sub/dir")
    :name "f")
  (say-bool 186 (pn-confined-p *root* *p1*))

  (pn-make-pathname *p1* *b1*
    :syntax *pn-syntax-slash*
    :directory (:absolute "var" "data")
    :name "a\\b")
  (say-bool 187 (pn-confined-p *root* *p1*))

  ;; ---- 13. PN-ENOUGH-NAMESTRING relative-on-relative & dir-none CLHS 19.4.12 ----
  (pn-parse-literal *p2* *b1* "a/b/" *pn-syntax-slash*)
  (pn-parse-literal *p1* *b1* "a/b/c.txt" *pn-syntax-slash*)
  (check-enough 190 *p1* *p2* *pn-syntax-slash*)

  (pn-parse-literal *p1* *b1* "a/b/c/d.txt" *pn-syntax-slash*)
  (check-enough 192 *p1* *p2* *pn-syntax-slash*)

  (pn-parse-literal *p2* *b1* "other.txt" *pn-syntax-slash*)
  (pn-parse-literal *p1* *b1* "file.txt" *pn-syntax-slash*)
  (check-enough 194 *p1* *p2* *pn-syntax-slash*)

  (pn-parse-literal *p2* *b1* "file.txt" *pn-syntax-slash*)
  (pn-parse-literal *p1* *b1* "file.txt" *pn-syntax-slash*)
  (check-enough 196 *p1* *p2* *pn-syntax-slash*)

  ;; ---- 14. PN-NORMALIZE: '..' above wildcards & empty relative dir collapse ----
  (pn-parse-literal *p1* *b1* "/a/*/../b" *pn-syntax-slash*)
  (pn-normalize *p2* *p1*)
  (pn-namestring *b2* *p2*)
  (say-buf 200 *b2*)

  (pn-parse-literal *p1* *b1* "/a/**/../../b" *pn-syntax-slash*)
  (pn-normalize *p2* *p1*)
  (pn-namestring *b2* *p2*)
  (say-buf 201 *b2*)

  (pn-parse-literal *p1* *b1* "./file.txt" *pn-syntax-slash*)
  (pn-normalize *p2* *p1*)
  (pn-parse-literal *p3* *b1* "file.txt" *pn-syntax-slash*)
  (say-u32 202 (pn-directory-kind *p2*))
  (say-bool 203 (pn-equal-p *p2* *p3*))
  (pn-namestring *b2* *p2*)
  (say-buf 204 *b2*)

  ;; ---- 15. Cross-host PN-MERGE device isolation (CLHS 19.4.14) ----
  (pn-parse-literal *p2* *b1* "C:\\root\\base.dat" *pn-syntax-drive*)
  (pn-parse-literal *p1* *b1* "//srv2/share/f.txt" *syn-unc*)
  (pn-merge *p3* *p1* *p2*)
  (pn-namestring *b2* *p3*)
  (say-buf 206 *b2*)
  (say-bool 207 (pn-drive-letter-p *p3*))
  (say-u32 208 (pn-dev-kind *p3*))

  ;; Same host inherits defaults's device & drive-letter flag
  (pn-make-pathname *p2* *b1*
    :syntax *pn-syntax-drive*
    :host "srv1"
    :device "C"
    :directory (:absolute "root")
    :name "base"
    :type "dat")
  (pn-make-pathname *p1* *b1*
    :syntax *pn-syntax-drive*
    :host "srv1"
    :name "f"
    :type "txt")
  (pn-merge *p3* *p1* *p2*)
  (say-bool 209 (pn-drive-letter-p *p3*))
  (pn-pathname-device *b2* *p3*)
  (say-buf 210 *b2*)

  ;; ---- 16. +PNS-FLAG-ALT-SEP+ gating & PN-SYNTAX-INIT-* ----
  (pn-syntax-init *syn-tmp* 47 92 0)
  (pn-parse-literal *p1* *b1* "a\\b/c.txt" *syn-tmp*)
  (say-u32 212 (pn-directory-count *p1*))
  (pn-namestring *b2* *p1*)
  (say-buf 213 *b2*)

  (pn-syntax-init *syn-tmp* 47 92 +pns-flag-alt-sep+)
  (pn-parse-literal *p1* *b1* "a\\b/c.txt" *syn-tmp*)
  (say-u32 214 (pn-directory-count *p1*))
  (pn-namestring *b2* *p1*)
  (say-buf 215 *b2*)

  (pn-syntax-init-slash *syn-tmp*)
  (say-bool 216 (and (= (pns-sep *syn-tmp*) 47)
                     (= (pns-alt-sep *syn-tmp*) 0)
                     (= (pns-flags *syn-tmp*) 0)))
  (pn-syntax-init-drive *syn-tmp*)
  (say-bool 217 (and (= (pns-sep *syn-tmp*) 92)
                     (= (pns-alt-sep *syn-tmp*) 47)
                     (logtest (pns-flags *syn-tmp*) +pns-flag-drive-root+)
                     (logtest (pns-flags *syn-tmp*) +pns-flag-alt-sep+)
                     (logtest (pns-flags *syn-tmp*) +pns-flag-case-fold+)))

  ;; ---- 17. Worst-case max-capacity valid pathname formats without truncation ----
  (pn-init *p1* *pn-syntax-slash*)
  (pn-buf-clear *b1*)
  (dotimes (i +pn-max-host+) (pn-buf-push *b1* 104))
  (pn-set-host *p1* *b1* +pn-comp-lit+)
  (pn-buf-clear *b1*)
  (dotimes (i +pn-max-device+) (pn-buf-push *b1* 100))
  (pn-set-device *p1* *b1* +pn-comp-lit+)
  (pn-set-dir-kind *p1* +pn-dir-absolute+)
  (pn-buf-clear *b1*)
  (dotimes (i +pn-max-dir+) (pn-buf-push *b1* 120))
  (pn-dir-push-seg *p1* *b1* +pn-seg-normal+)
  (dotimes (i 31) (pn-dir-push-seg *p1* *b1* +pn-seg-up+))
  (pn-buf-clear *b1*)
  (dotimes (i +pn-max-name+) (pn-buf-push *b1* 110))
  (pn-set-name *p1* *b1* +pn-comp-lit+)
  (pn-buf-clear *b1*)
  (dotimes (i +pn-max-type+) (pn-buf-push *b1* 116))
  (pn-set-type *p1* *b1* +pn-comp-lit+)
  (say-u32 220 (pn-namestring *b2* *p1*))
  (say-u32 221 (pnb-overflow *b2*))

  ;; ---- 18. PN-AS-DIRECTORY classification, normalized flag & :unspecific ----
  (pn-make-pathname *p1* *b1*
    :syntax *pn-syntax-slash*
    :directory (:absolute "a")
    :name "..")
  (pn-normalize *p1* *p1*)
  (pn-as-directory *p2* *p1*)
  (say-u32 225 (pn-directory-seg-kind *p2* 1))
  (say-bool 226 (pn-normalized-p *p2*))
  (pn-namestring *b2* *p2*)
  (say-buf 227 *b2*)

  (pn-make-pathname *p1* *b1*
    :syntax *pn-syntax-slash*
    :directory (:absolute "a")
    :name :wild)
  (pn-normalize *p1* *p1*)
  (pn-as-directory *p2* *p1*)
  (say-u32 228 (pn-directory-seg-kind *p2* 1))
  (say-bool 229 (pn-normalized-p *p2*))

  (pn-make-pathname *p1* *b1*
    :syntax *pn-syntax-slash*
    :directory (:absolute "a")
    :name :unspecific
    :type :unspecific)
  (pn-as-directory *p2* *p1*)
  (say-u32 230 (pn-name-kind *p2*))
  (say-u32 231 (pn-type-kind *p2*))

  ;; ---- 19. Runtime drive-letter-p, :syntax with :defaults, dir mutator norm clear ----
  (pn-init *p1* *pn-syntax-drive*)
  (pn-buf-set-literal *b1* "E")
  (pn-set-device *p1* *b1* +pn-comp-lit+)
  (say-bool 235 (pn-drive-letter-p *p1*))

  (pn-init *p1* *pn-syntax-slash*)
  (pn-set-device *p1* *b1* +pn-comp-lit+)
  (say-bool 236 (pn-drive-letter-p *p1*))

  (pn-init *p1* *pn-syntax-drive*)
  (pn-buf-set-literal *b1* "DEV0")
  (pn-set-device *p1* *b1* +pn-comp-lit+)
  (say-bool 237 (pn-drive-letter-p *p1*))

  (pn-make-pathname *p1* *b1*
    :syntax *pn-syntax-slash*
    :directory (:absolute "opt" "kit")
    :name "config"
    :type "ini")
  (pn-make-pathname *p2* *b1*
    :defaults *p1*
    :syntax *pn-syntax-drive*
    :device "C")
  (pn-namestring *b2* *p2*)
  (say-buf 238 *b2*)
  (say-bool 239 (pn-drive-letter-p *p2*))

  (pn-parse-literal *p1* *b1* "/a/b/" *pn-syntax-slash*)
  (pn-normalize *p1* *p1*)
  (pn-buf-set-literal *b1* "c")
  (pn-dir-push-seg *p1* *b1* +pn-seg-normal+)
  (say-bool 240 (pn-normalized-p *p1*))

  (pn-normalize *p1* *p1*)
  (pn-set-dir-kind *p1* +pn-dir-relative+)
  (say-bool 241 (pn-normalized-p *p1*))

  (pn-normalize *p1* *p1*)
  (pn-dir-clear *p1*)
  (say-bool 242 (pn-normalized-p *p1*))

  ;; ---- 20. Single-eval PN-PARSE-LITERAL, host separator, PN-BUF-EQUAL(-CI)-P ----
  (setq *eval-cnt* 0)
  (pn-parse-literal *p1*
    (progn (setq *eval-cnt* (wrap 32 (+ *eval-cnt* 1))) *b1*)
    "/once/ok.txt"
    *pn-syntax-slash*)
  (say-u32 245 *eval-cnt*)

  (pn-make-pathname *p1* *b1* :syntax *syn-unc* :host "srv01" :name "data" :type "bin")
  (pn-namestring *b2* *p1*)
  (say-buf 246 *b2*)

  (pn-make-pathname *p1* *b1* :syntax *syn-unc* :host "srv01" :directory (:relative "sub") :name "f")
  (pn-namestring *b2* *p1*)
  (say-buf 247 *b2*)

  (pn-make-pathname *p1* *b1* :syntax *syn-unc* :host "srv01")
  (pn-namestring *b2* *p1*)
  (say-buf 248 *b2*)

  (pn-buf-set-literal *b1* "AbC")
  (pn-buf-set-literal *b2* "AbC")
  (pn-buf-set-literal *b3* "aBc")
  (say-bool 250 (pn-buf-equal-p *b1* *b2*))
  (say-bool 251 (pn-buf-equal-p *b1* *b3*))
  (say-bool 252 (pn-buf-equal-ci-p *b1* *b3*))
  (pn-buf-set-literal *b3* "aBd")
  (say-bool 253 (pn-buf-equal-ci-p *b1* *b3*))
  nil)

#-ctil (main)
