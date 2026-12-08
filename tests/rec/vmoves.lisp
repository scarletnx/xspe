;; Every 128-bit move REC-VMOVE-FORM may pick, on each kind of host, is a form
;; the x86 description has: a name only the AVX-512VL hosts read stopped their
;; kit's build while every other host built. Each is looked up as
;; X86-FORM-INDEX looks it up for the recompiler: read in REC, found in ISA.X86.
(in-package :rec)

(dolist (tier *rec-vmove-forms*)
  (dolist (k (cdr tier))
    (format t "~(~A ~A~) ~(~A~): ~A~%" (car tier) (car k) (cdr k)
            (if (x86-form-named (cdr k)) "a form" "NO SUCH FORM"))))
