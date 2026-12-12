;;;; sem.lisp - Am29000/Am29050 concrete execution semantics tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

;; 1. Constants, ALU, reverse subtract, shifts, CLZ, extract, byte/halfword ops, cpbyte
(dolist (m (amd29k-models))
  (let ((cpu (setup '((const :gr96 #x5678)
                      (consth :gr96 #x1234)           ; gr96 = #x12345678
                      (constn :gr97 #xFFF0)           ; gr97 = #xFFFFFFF0 (-16)
                      (add :gr98 :gr96 :gr97)         ; #x12345668
                      (subr.i :gr99 :gr97 100)        ; 100 - (-16) = 116
                      (clz :gr100 :gr96)              ; 3 leading zeros (#x12345678)
                      (mtsrim :bp 1)
                      (exbyte.i :gr101 :gr96 0)       ; byte 1 of #x12345678 = #x34
                      (inbyte.i :gr102 :gr96 #xAA)    ; #x12AA5678
                      (mtsrim :bp 2)
                      (exhws :gr103 :gr97)            ; low hw of #xFFFFFFF0 sext -> #xFFFFFFF0
                      (mtsrim :fc 8)
                      (extract :gr104 :gr96 :gr102)   ; (#x12345678:#x12AA5678)<<8 hi32 = #x34567812
                      (cpbyte :gr105 :gr96 :gr102)    ; bytes match -> #x80000000
                      (halt)))))
    (funcall (mfn m "RUN") cpu 32)
    (want m "const-consth" (a29k-read-reg cpu 96) #x12345678)
    (want m "add-constn"   (a29k-read-reg cpu 98) #x12345668)
    (want m "subr-imm"     (a29k-read-reg cpu 99) 116)
    (want m "clz"          (a29k-read-reg cpu 100) 3)
    (want m "exbyte-bp1"   (a29k-read-reg cpu 101) #x00000034)
    (want m "inbyte-bp1"   (a29k-read-reg cpu 102) #x12AA5678)
    (want m "exhws-bp2"    (a29k-read-reg cpu 103) #xFFFFFFF0)
    (want m "extract-fc8"  (a29k-read-reg cpu 104) #x34567812)
    (want m "cpbyte-hit"   (a29k-read-reg cpu 105) #x80000000)))

;; 2. Register stack cache sliding via gr1, indirect pointers (setip/gr0), delayed call/jmpfdec
(let ((cpu (setup '((const :lr0 11)
                    (const :lr1 22)
                    ;; Slide local window down by 2 registers (gr1 -= 8): old lr0..1 become lr2..3!
                    (sub.i :gr1 :gr1 8)
                    (add :lr0 :lr2 :lr3)              ; lr0 = 11 + 22 = 33
                    ;; Test indirect register pointers via SETIP + gr0
                    (const :gr96 40)
                    (const :gr97 2)
                    (setip :gr98 :gr96 :gr97)
                    (add :gr0 :gr0 :gr0)              ; gr98 = gr96 + gr97 = 42
                    ;; Delayed branch loop with jmpfdec: sum 5+4+3+2+1 = 15
                    (const :gr100 4)                  ; counter: 4,3,2,1,0 (5 iters)
                    (const :gr101 0)
                    loop
                    (add.i :gr101 :gr101 1)
                    (jmpfdec :gr100 loop)
                    (add :gr101 :gr101 :gr100)        ; delay slot! executes with decremented gr100 (3,2,1,0,-1)
                    (call :lr10 sub)
                    (const :gr102 10)                 ; delay slot executes BEFORE sub!
                    (jmp done)
                    (nop)
                    sub
                    (jmpi :lr10)
                    (add.i :gr102 :gr102 5)           ; delay slot of return! gr102 = 15
                    done
                    (halt)))))
  (am29050-run cpu 64)
  (want :am29050 "stack-cache-slide" (a29k-read-reg cpu 128) 33)
  (want :am29050 "setip-indirect"    (a29k-read-reg cpu 98) 42)
  ;; loop: iter1 (+1,+3=4), iter2 (+1,+2=7), iter3 (+1,+1=9), iter4 (+1,+0=10), iter5 (+1,-1=10), iter6 (+1, fall-through -2 = 9)
  (want :am29050 "jmpfdec-delay"     (a29k-read-reg cpu 101) 9)
  (want :am29050 "call-delay-slot"   (a29k-read-reg cpu 102) 15))

;; 3. Memory load/store, loadm/storem, loadset, multiply/divide, Am29050 multm/consthz/orn
(let ((cpu (setup '((const :gr96 #x600)
                    (const :gr97 #x1111) (consth :gr97 #xAAAA)
                    (const :gr98 #x2222) (consth :gr98 #xBBBB)
                    (mtsrim :cr 1)                    ; 2 words
                    (storem 0 0 :gr97 :gr96)
                    (mtsrim :cr 1)
                    (loadm 0 0 :gr100 :gr96)          ; gr100=#xAAAA1111, gr101=#xBBBB2222
                    (loadset 0 0 :gr102 :gr96)        ; gr102=#xAAAA1111, mem[#x600]=#xFFFFFFFF
                    (load 0 0 :gr103 :gr96)           ; gr103=#xFFFFFFFF
                    (const :gr104 #x1000) (consth :gr104 #x1000)
                    (const :gr105 32)
                    (multm :gr106 :gr104 :gr105)      ; high32(#x10001000 * 32) = 2
                    (const :gr107 100)
                    (const :gr108 7)
                    (divide :gr109 :gr107 :gr108)     ; quot=14, Q=rem=2
                    (mfsr :gr110 :q)
                    (consthz :gr111 #xCAFE)           ; #xCAFE0000
                    (orn.i :gr112 :gr111 #xF0)        ; #xCAFE0000 | #xFFFFFF0F = #xFFFFFF0F
                    (halt)))))
  (am29050-run cpu 64)
  (want :am29050 "loadm-w0"     (a29k-read-reg cpu 100) #xAAAA1111)
  (want :am29050 "loadm-w1"     (a29k-read-reg cpu 101) #xBBBB2222)
  (want :am29050 "loadset-old"  (a29k-read-reg cpu 102) #xAAAA1111)
  (want :am29050 "loadset-mem"  (a29k-read-reg cpu 103) #xFFFFFFFF)
  (want :am29050 "multm-hi"     (a29k-read-reg cpu 106) 2)
  (want :am29050 "divide-quot"  (a29k-read-reg cpu 109) 14)
  (want :am29050 "divide-rem"   (a29k-read-reg cpu 110) 2)
  (want :am29050 "consthz"      (a29k-read-reg cpu 111) #xCAFE0000)
  (want :am29050 "orn-imm"      (a29k-read-reg cpu 112) #xFFFFFF0F))

;; 4. IEEE 754 FPU (base + Am29050 SQRT, CLASS, FDMUL, FMAC, MFACC/MTACC)
(let ((cpu (setup '((const :gr96 9)
                    (convert :gr97 :gr96 0 0 1 0)     ; 9.0f
                    (sqrt :gr98 :gr97 1)              ; 3.0f
                    (const :gr99 4)
                    (convert :gr100 :gr99 0 0 1 0)    ; 4.0f
                    (fadd :gr101 :gr98 :gr100)        ; 7.0f
                    (convert :gr102 :gr101 0 3 0 1)   ; 7
                    (fgt :gr103 :gr101 :gr100)        ; #x80000000 (7 > 4)
                    ;; FMAC: acc[0] = 0; mtacc 2.0f -> acc[0]; fmac 3.0f * 4.0f -> 14.0f
                    (const :gr104 2)
                    (convert :gr105 :gr104 0 0 1 0)   ; 2.0f
                    (mtacc :gr105 1 0)                ; acc[0] = 2.0f
                    (fmac 0 0 :gr98 :gr100)           ; acc[0] = 2.0 + 3.0*4.0 = 14.0f
                    (mfacc :gr106 1 0)
                    (convert :gr107 :gr106 0 3 0 1)   ; 14
                    ;; FDMUL: 3.0f * 4.0f -> 12.0d in (gr108, gr109)
                    (fdmul :gr108 :gr98 :gr100)
                    (convert :gr110 :gr108 0 3 0 2)   ; 12
                    ;; CLASS of 3.0f: positive normal = #x02
                    (class :gr111 :gr98 1)
                    (halt)))))
  (am29050-run cpu 64)
  (want :am29050 "fpu-sqrt-fadd" (a29k-read-reg cpu 102) 7)
  (want :am29050 "fpu-fgt"       (a29k-read-reg cpu 103) #x80000000)
  (want :am29050 "fpu-fmac"      (a29k-read-reg cpu 107) 14)
  (want :am29050 "fpu-fdmul"     (a29k-read-reg cpu 110) 12)
  (want :am29050 "fpu-class"     (a29k-read-reg cpu 111) #x00000002))

(summary)
