;;;; adreno.lisp - the command-ISA solver (src/isel/hostisa.lisp) on the Adreno raw present in android_sc's window: every choice priced, the table emitted.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The frame of tests/isa/adreno/presentwin.lisp on the build's Adreno model: the guest's frame, the 2D engine's copy
;;;; submitted to KGSL (src/isa/adreno/wait.lisp, priced by the model's :kgsl-calls), its sync file, then the
;;;; window's show (src/hostisa/window/android_sc.lisp), named as cmake/hostisa-kit.lisp names a scanout's calls.
;;;; Two guests: 6 ms a frame and 14 ms.

(in-package :isel)

(defun adreno-frame (name guest-ns)
  (eval `(defhostframe ,name :isa android-surface :threads android :cpu arm64 :refresh 16666667
           :steps ((guest :work ,guest-ns :jitter 0)
                   (call1 :cmd (adreno-kgsl "IOCTL_KGSL_GPU_COMMAND"))
                   (call2 :cmd (adreno-kgsl "IOCTL_KGSL_TIMESTAMP_EVENT"))
                   (call3 :cmd (android-surface set-buffer))
                   (call4 :cmd (android-surface set-desired-present-time))
                   (present :cmd (android-surface apply) :scanout t))
           :fibers ((machine :gpr 6 :mxcsr t :errno t :canary t :thread 0)
                    (present-tail :gpr 2 :errno t :thread 0)))))

(host-write-string (format nil "the KGSL calls' CPU on ~(~A~): submit ~D ns, sync file ~D ns, wait ~D ns"
                           (isa.adreno::adreno-model)
                           (hostcmd-cpu 'adreno-kgsl "IOCTL_KGSL_GPU_COMMAND")
                           (hostcmd-cpu 'adreno-kgsl "IOCTL_KGSL_TIMESTAMP_EVENT")
                           (hostcmd-cpu 'adreno-kgsl "IOCTL_KGSL_DEVICE_WAITTIMESTAMP_CTXTID")))
(host-newline)
(dolist (g '((adreno-6ms 6000000) (adreno-14ms 14000000)))
  (adreno-frame (first g) (second g))
  (let ((all (hostisa-solve (first g))))
    (host-write-string (format nil "== ~A: ~D choices, the best first" (string-downcase (symbol-name (first g))) (length all)))
    (host-newline)
    (hostisa-print all)
    ;; the kit's table, as cmake/hostisa-kit.lisp writes it for a build of this GPU and window
    (host-write-string "--- C") (host-newline)
    (hostisa-emit-kit (first g))
    (host-write-string "--- C") (host-newline)))
