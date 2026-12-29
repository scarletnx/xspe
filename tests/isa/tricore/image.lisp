;;;; image.lisp - TriCore test programs from data cases, and the ELF32 files that carry them to QEMU or a kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No TriCore assembler or linker is needed: TC-ASSEMBLE (src/isa/tricore/
;;;; asm.lisp) gives the bytes and TC-WRITE-ELF the file. A program follows
;;;; the protocol of QEMU's tests/tcg/tricore: it stores 0, or the number of
;;;; the first case that fails, to the test device at #xF0000000, whose write
;;;; ends the machine with that exit status ([QEMU-TRICORE]
;;;; hw/tricore/tricore_testdevice.c). It runs on
;;;;   qemu-system-tricore -M tricore_testboard -cpu tc37x -display none -kernel FILE
;;;;
;;;; A group is (NAME OPTIONS CASE...); OPTIONS are :data (ADDRESS WORD...), a
;;;; data segment, and :fresh T, which sets PSW to its reset value before each
;;;; case instead of RSTV, so that no sticky flag is left. A case is
;;;;   (N INSTRUCTION (ROLE...) (VALUE...) RESULT PSW FIELD VALUE ...)
;;;;     each VALUE, a word or (HIGH LOW), goes to the register of its ROLE:
;;;;     S1 is D0, S2 is D2, S3 is D4; RESULT is what D6 has after, or (HIGH
;;;;     LOW) E6; PSW is not looked at when it is NIL;
;;;;   (N :code FORMS ((REGISTER VALUE) ...))
;;;;     the TC-ASSEMBLE forms, then registers (:d N) or (:a N) with their values.
;;;; D8 to D10 are the program's own.

(in-package :isa.tricore)

(defconstant +image-base+ #x80000000)
(defconstant +image-testdev+ #xF0000000)

(defun image-li (r v)
  "D[R] <- V; no flags."
  `((rlc.mov-u :d ,r :const16 ,(logand v #xFFFF))
    (rlc.addih :d ,r :s1 ,r :const16 ,(logand (ash v -16) #xFFFF))))

(defun image-la (r v)
  "A[R] <- V."
  `((rlc.movh-a :d ,r :const16 ,(logand (ash (+ v #x8000) -16) #xFFFF))
    (bol.lea-longoff :s1d ,r :s2 ,r :off16 ,(logand v #xFFFF))))

(defun image-expect (n reg v)
  "Go to FAIL with N in D8 unless D[REG] is V."
  `(,@(image-li 9 v)
    (rlc.mov :d 8 :const16 ,n)
    (brr.jne :s1 ,reg :s2 9 :disp15 fail)))

(defun image-case (case fresh)
  (destructuring-bind (n name roles values &optional result psw &rest fields) case
    (if (eq name :code)
        `(,@roles
          ,@(loop for ((file r) v) in values
                  append (if (eq file :a)
                             `((rr.mov-d :d 10 :s2 ,r) ,@(image-expect n 10 v))
                             (image-expect n r v))))
        (let ((regs (loop for role in roles
                          append (ecase role (s1 '(:s1 0)) (s2 '(:s2 2)) (s3 '(:s3 4))))))
          `(,@(loop for (nil r) on regs by #'cddr
                    for v in values
                    append (if (consp v)
                               (append (image-li r (second v)) (image-li (+ r 1) (first v)))
                               (image-li r v)))
            ,@(if fresh `(,@(image-li 9 #xB80) (rlc.mtcr :s1 9 :const16 #xFE04)) '((sys.rstv)))
            (,name :d 6 ,@regs ,@fields)
            ,@(when psw `((rlc.mfcr :d 10 :const16 #xFE04)))
            ,@(if (consp result)
                  (append (image-expect n 6 (second result)) (image-expect n 7 (first result)))
                  (image-expect n 6 result))
            ,@(when psw (image-expect n 10 psw)))))))

(defun image-program (group)
  "The forms of GROUP: its cases, then the exit through the test device."
  (destructuring-bind (name (&key fresh &allow-other-keys) &rest cases) group
    (declare (ignore name))
    `(,@(loop for c in cases append (image-case c fresh))
      (rlc.mov :d 8 :const16 0)
      fail
      (rlc.movh-a :d 15 :const16 ,(ash +image-testdev+ -16))
      (bo.st-w-shortoff :s1d 8 :s2 15 :off10 0)
      end
      (b.j :disp24 end))))

(defun image-segments (group)
  "The segments of GROUP's program, ((ADDRESS BYTE...) ...); the first starts at the entry point."
  (let ((data (getf (second group) :data)))
    (cons (cons +image-base+ (tc-assemble (image-program group) +image-base+))
          (when data
            (list (cons (first data)
                        (loop for w in (rest data)
                              append (loop for k below 4 collect (ldb (byte 8 (* 8 k)) w)))))))))

(defun tc-elf-bytes (entry segments)
  "A little-endian ELF32 executable for EM_TRICORE (44) with one PT_LOAD for each of SEGMENTS."
  (flet ((le (n &rest vs) (loop for v in vs append (loop for k below n collect (ldb (byte 8 (* 8 k)) v)))))
    (let* ((count (length segments))
           (off (+ 52 (* 32 count))))
      (append (list #x7F #x45 #x4C #x46 1 1 1 0 0 0 0 0 0 0 0 0)
              (le 2 2 44) (le 4 1 entry 52 0 0) (le 2 52 32 count 0 0 0)
              ;; p_align 1: no segment needs its file offset to agree with its address
              (loop for (addr . bytes) in segments
                    for n = (length bytes)
                    append (le 4 1 off addr addr n n 7 1)
                    do (incf off n))
              (loop for (nil . bytes) in segments append bytes)))))

(defun tc-write-elf (path group)
  "Write GROUP's program to the file PATH."
  (let ((bytes (tc-elf-bytes +image-base+ (image-segments group))))
    (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence (coerce bytes '(vector (unsigned-byte 8))) s))
    (format t "~A.elf: ~D bytes~%" (first group) (length bytes))))

(defun tc-write-elfs (dir groups)
  (dolist (g groups) (tc-write-elf (format nil "~A/~A.elf" dir (first g)) g)))
