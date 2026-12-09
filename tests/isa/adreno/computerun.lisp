;;;; computerun.lisp - the raw compute dispatch on a device: our own ir3 program run through KGSL, its buffer read back.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Not a ctest (no device here): built for the phone as presentrun is (src/isa/adreno/README.md, "The raw
;;;; compute dispatch") and run there:
;;;;   computerun GROUPS      GROUPS workgroups of 64 (0: 4)
;;;; It opens KGSL, checks the chip, makes a context, writes csprog.lisp's program, the storage buffer's descriptor
;;;; and the buffer (every word EEEEEEEE), submits the context's init and the dispatch, and reads the buffer back
;;;; through its own mapping: "computerun: N words, every one 3 I + 7", or the first word that is not.

(in-package :isa.adreno)

(defhost host-sleep-usec ((us u64)) nil (declare (ignore us)) nil)

(defvar *dev* (make-kmd))
(declaim (type kmd *dev*))

(define-entry main "main" ()
  (let* ((k *dev*) (groups (if (= (arg-num 0) 0) 4 (arg-num 0))) (n (* groups 64)))
    (declare (type (unsigned-byte 32) groups n))
    (when (and (= (kmd-open-kgsl k) 1) (= (kmd-check-chip k) 1) (= (kmd-context k) 1)
               (= (kmd-alloc k 16384) 0) (= (kmd-alloc k 4096) 1) (= (kmd-alloc k 4096) 2)
               (= (kmd-alloc k (* 4 n)) 3))
      (let ((out (aref (kmd-map k) 3)) (ins (csp-write (aref (kmd-map k) 1) 0)))
        (declare (type (unsigned-byte 32) out ins))
        (dotimes (i n) (host-adreno-map-write32 out (* 4 i) #xeeeeeeee))
        (when (= (adreno-buffer-descriptor (aref (kmd-map k) 2) 0 (aref (kmd-iova k) 3) (* 4 n)) 1)
          ;; the a6xx's timestamped cache events write into the command buffer's last dword
          (let* ((scratch (+ (aref (kmd-iova k) 0) 16380)) (at (adreno-present-init k scratch))
                 (end (if (= at 0) 0
                          (adreno-compute-dispatch k at scratch (aref (kmd-iova k) 1) ins (aref (kmd-iova k) 2)
                                                   groups 1 2 *acs-no-consts* 0))))
            (declare (type (unsigned-byte 32) at end))
            (when (and (/= end 0) (= (kmd-submit k 0 end) 1) (= (kmd-wait k 2000) 1))
              ;; read twice, the second 200 ms on: a count that falls is a write still landing after the wait
              (dotimes (pass 2)
                (when (= pass 1) (host-sleep-usec 200000))
                (let ((bad n) (wrong 0))
                  (declare (type (unsigned-byte 32) bad wrong))
                  (dotimes (i n)
                    (unless (= (host-adreno-map-read32 out (* 4 i)) (ldb (byte 32 0) (+ (* 3 i) 7)))
                      (when (= bad n) (setq bad i))
                      (setq wrong (+ wrong 1))))
                  (host-write-string "computerun: ")
                  (if (= bad n)
                      (progn (host-write-udec n) (host-write-string " words, every one 3 I + 7"))
                      (progn (host-write-udec wrong) (host-write-string " of ") (host-write-udec n)
                             (host-write-string " words wrong, the first ") (host-write-udec bad)
                             (host-write-string " reading ") (host-write-hex (host-adreno-map-read32 out (* 4 bad)) 8)
                             (host-write-string ", not ") (host-write-hex (+ (* 3 bad) 7) 8)))
                  (host-newline))))))))))

#-ctil (main)
