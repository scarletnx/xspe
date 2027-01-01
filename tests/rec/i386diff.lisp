;;;; i386diff.lisp - differential test of the zero-file i386 -> x86-64 auto-pair recompiler against i386-step.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs directed IA-32 programs (32-bit ALU + full EFLAGS CF/PF/AF/ZF/SF/OF,
;;;; shifts, ADC/SBB, 8-bit AL..BL native + AH..BH fallback, conditional and
;;;; unconditional branch loops, mixed native + memory fallback, and SMC
;;;; invalidation) with *REC-ENABLED* = 0 (interpreter) and 1 (recompiler),
;;;; checking bit-exact agreement on all 8 GPRs, EFLAGS, EIP, fault, and RAM.

(in-package :rec)

(defconstant +i386-diff-code+ #x1000)
(defconstant +i386-diff-data+ #x2000)

(declaim (type (simple-array u32 (8)) *i386-ref-gprs*)
         (type u32 *i386-ref-eflags* *i386-ref-eip* *i386-ref-data0* *i386-diff-fails*)
         (type u8 *i386-ref-fault*))
(defparameter *i386-ref-gprs* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *i386-ref-eflags* 0)
(defparameter *i386-ref-eip* 0)
(defparameter *i386-ref-data0* 0)
(defparameter *i386-ref-fault* 0)
(defparameter *i386-diff-fails* 0)
(defparameter *i386-diff-cpu* (isa.i386::make-i386))

;; Case 1: 32-bit ALU, shift-by-1, ADC, SBB, INC, CMP, flags (10 native ops)
(declaim (type (simple-array u8 (25)) *i386-prog-alu*))
(defparameter *i386-prog-alu*
  (make-array 25 :element-type 'u8
              :initial-contents
              '(#xB8 #x78 #x56 #x34 #x12   ; mov eax, 0x12345678
                #xB9 #x21 #x43 #x65 #x87   ; mov ecx, 0x87654321
                #x01 #xC8                  ; add eax, ecx
                #x29 #xC2                  ; sub edx, eax
                #x31 #xD3                  ; xor ebx, edx
                #xD1 #xE0                  ; shl eax, 1
                #x11 #xCB                  ; adc ebx, ecx
                #x19 #xD8                  ; sbb eax, ebx
                #x41                       ; inc ecx
                #x39 #xD8)))               ; cmp eax, ebx

;; Case 2: 8-bit AL..BL native + AH..BH fallback
(declaim (type (simple-array u8 (10)) *i386-prog-byte*))
(defparameter *i386-prog-byte*
  (make-array 10 :element-type 'u8
              :initial-contents
              '(#x00 #xC8                  ; add al, cl (native)
                #x00 #xDC                  ; add ah, bl (hi-reg fallback)
                #x31 #xD8                  ; xor eax, ebx (native)
                #x00 #xE2                  ; add dl, ah (hi-reg fallback)
                #x01 #xC8)))               ; add eax, ecx (native)

;; Case 3: multi-block countdown loop with JNE rel8 & JMP rel8
(declaim (type (simple-array u8 (20)) *i386-prog-loop*))
(defparameter *i386-prog-loop*
  (make-array 20 :element-type 'u8
              :initial-contents
              '(#xB9 #x08 #x00 #x00 #x00   ; mov ecx, 8
                #x31 #xC0                  ; xor eax, eax
                #x01 #xC8                  ; loop: add eax, ecx
                #x49                       ; dec ecx
                #x83 #xF9 #x00             ; cmp ecx, 0
                #x75 #xF8                  ; jne -8
                #xEB #x02                  ; jmp +2
                #x01 #xDB                  ; add ebx, ebx (skipped)
                #x40)))                    ; inc eax

;; Case 4: mixed native + memory load/store fallback
(declaim (type (simple-array u8 (13)) *i386-prog-mem*))
(defparameter *i386-prog-mem*
  (make-array 13 :element-type 'u8
              :initial-contents
              '(#xB8 #x11 #x22 #x33 #x44   ; mov eax, 0x44332211 (native)
                #x89 #x07                  ; mov [edi], eax (mem fallback)
                #x01 #xC0                  ; add eax, eax (native)
                #x03 #x07                  ; add eax, [edi] (mem fallback)
                #x31 #xC8)))               ; xor eax, ecx (native)

;; Case 5: SMC invalidation (same-page + cross-page unaligned store)
(declaim (type (simple-array u8 (7)) *i386-prog-smc*))
(defparameter *i386-prog-smc*
  (make-array 7 :element-type 'u8
              :initial-contents
              '(#xB8 #x05 #x00 #x00 #x00   ; mov eax, 5
                #x01 #xC0)))               ; add eax, eax (-> 10)

;; Case 6: native prefix followed by faulting instruction (#DE: div ecx with ecx=0)
(declaim (type (simple-array u8 (9)) *i386-prog-fault*))
(defparameter *i386-prog-fault*
  (make-array 9 :element-type 'u8
              :initial-contents
              '(#xB8 #x0A #x00 #x00 #x00   ; mov eax, 10 (native)
                #x31 #xC9                  ; xor ecx, ecx (native)
                #xF7 #xF1)))               ; div ecx (#DE fault via step)

(defmacro i386-diff-load (arr n)
  `(progn
     ;; Fill past the program with HLT (F4h, :unread): also verifies unread forms never become native NOPs.
     (dotimes (i 64)
       (mem-write 8 (+ +i386-diff-code+ i) #xF4 :le))
     (dotimes (i ,n)
       (mem-write 8 (+ +i386-diff-code+ i) (aref ,arr i) :le))
     nil))

(defun i386-diff-init-cpu (cpu seed)
  (declare (type isa.i386::i386 cpu) (type u32 seed))
  (dotimes (r 8)
    (setf (aref (isa.i386::i386-gprs cpu) r)
          (wrap 32 (+ (* (+ r 1) #x13579BDF) (* seed #x01010101)))))
  (setf (aref (isa.i386::i386-gprs cpu) 4) (+ +i386-diff-data+ #x400) ; ESP
        (aref (isa.i386::i386-gprs cpu) 7) +i386-diff-data+           ; EDI
        (isa.i386::i386-eflags cpu) #x2
        (isa.i386::i386-eip cpu) +i386-diff-code+
        (isa.i386::i386-neip cpu) +i386-diff-code+
        (isa.i386::i386-fault cpu) 0)
  (mem-write 32 +i386-diff-data+ #xCAFEBABE :le)
  nil)

(defun i386-diff-run (steps seed)
  (declare (type u32 steps seed))
  (let ((cpu *i386-diff-cpu*))
    ;; 1. Reference interpreter run
    (i386-diff-init-cpu cpu seed)
    (isa.i386::i386-cache-flush)
    (setq *rec-enabled* 0)
    (rec-run cpu steps)
    (dotimes (r 8) (setf (aref *i386-ref-gprs* r) (aref (isa.i386::i386-gprs cpu) r)))
    (setq *i386-ref-eflags* (isa.i386::i386-eflags cpu)
          *i386-ref-eip* (isa.i386::i386-eip cpu)
          *i386-ref-fault* (isa.i386::i386-fault cpu)
          *i386-ref-data0* (mem-read 32 +i386-diff-data+ :le))
    ;; 2. Recompiler run
    (i386-diff-init-cpu cpu seed)
    (isa.i386::i386-cache-flush)
    (setq *rec-enabled* 1)
    (let ((nat0 (rec-ran-native)))
      (declare (type u64 nat0))
      (rec-run cpu steps)
      (let ((ok t))
        (dotimes (r 8)
          (when (/= (aref (isa.i386::i386-gprs cpu) r) (aref *i386-ref-gprs* r))
            (setq ok nil)))
        (when (or (/= (isa.i386::i386-eflags cpu) *i386-ref-eflags*)
                  (/= (isa.i386::i386-eip cpu) *i386-ref-eip*)
                  (/= (isa.i386::i386-fault cpu) *i386-ref-fault*)
                  (/= (mem-read 32 +i386-diff-data+ :le) *i386-ref-data0*))
          (setq ok nil))
        (if ok
            (progn (host-write-string ": ok (native ")
                   (host-write-udec (- (rec-ran-native) nat0))
                   (host-write-string ")")
                   (host-newline))
            (progn (setq *i386-diff-fails* (+ *i386-diff-fails* 1))
                   (host-write-string ": FAIL eip=")
                   (host-write-hex (isa.i386::i386-eip cpu) 8)
                   (host-write-string " ref=") (host-write-hex *i386-ref-eip* 8)
                   (host-write-string " ef=") (host-write-hex (isa.i386::i386-eflags cpu) 8)
                   (host-write-string " ref=") (host-write-hex *i386-ref-eflags* 8)
                   (host-newline)))))))

(defun i386-diff-main ()
  (i386-diff-load *i386-prog-alu* 25)
  (host-write-string "alu32+flags")
  (i386-diff-run 10 1)

  (i386-diff-load *i386-prog-byte* 10)
  (host-write-string "byte+hireg")
  (i386-diff-run 5 2)

  (i386-diff-load *i386-prog-loop* 20)
  (host-write-string "loop+branches")
  (i386-diff-run 36 3)

  (i386-diff-load *i386-prog-mem* 13)
  (host-write-string "mixed+mem")
  (i386-diff-run 5 4)

  (i386-diff-load *i386-prog-smc* 7)
  (let ((cpu *i386-diff-cpu*))
    (i386-diff-init-cpu cpu 5)
    (isa.i386::i386-cache-flush)
    (setq *rec-enabled* 1)
    (rec-run cpu 2)
    (let ((r1 (aref (isa.i386::i386-gprs cpu) 0)))
      (declare (type u32 r1))
      (mem-write 8 (+ +i386-diff-code+ 1) 21 :le)
      (isa.i386::i386-code-wrote (+ +i386-diff-code+ 1) 1)
      (i386-diff-init-cpu cpu 5)
      (rec-run cpu 2)
      (let ((r2 (aref (isa.i386::i386-gprs cpu) 0)))
        (declare (type u32 r2))
        ;; Cross-page unaligned 4-byte store at +i386-diff-code+ - 2 (0x0FFE..0x1001)
        ;; overwrites the immediate byte at 0x1001 from 21 to 33 while starting on page 0.
        (mem-write 32 (- +i386-diff-code+ 2) #x21B80000 :le)
        (isa.i386::i386-code-wrote (- +i386-diff-code+ 2) 4)
        (i386-diff-init-cpu cpu 5)
        (rec-run cpu 2)
        (let ((r3 (aref (isa.i386::i386-gprs cpu) 0)))
          (declare (type u32 r3))
          (if (and (= r1 10) (= r2 42) (= r3 66))
              (progn (host-write-string "smc: ok (10 -> 42 -> 66)") (host-newline))
              (progn (setq *i386-diff-fails* (+ *i386-diff-fails* 1))
                     (host-write-string "smc: FAIL ") (host-write-udec r1)
                     (host-write-string " -> ") (host-write-udec r2)
                     (host-write-string " -> ") (host-write-udec r3) (host-newline)))))))

  (i386-diff-load *i386-prog-fault* 9)
  (host-write-string "fault+de")
  (i386-diff-run 3 6)

  (host-write-string "fails: ") (host-write-udec *i386-diff-fails*) (host-newline)
  (when (= (rec-ran-native) 0)
    (host-write-string "FAIL: zero native instructions executed") (host-newline))
  (if (and (= *i386-diff-fails* 0) (> (rec-ran-native) 0)) 0 1))

(define-entry main "main" () (i386-diff-main))
