;;;; sem.lisp - Tilera TILE-Gx semantic tests (parallel X/Y bundles, ALU, bitfields, CRC32, atomics, SIMD, FP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tile)

(defun tile-expect (label got want)
  (unless (eql got want)
    (error "tile_sem ~A: got ~S (#x~X), want ~S (#x~X)" label got got want want)))

(defun run-bundle (cpu b)
  (with-isa (tile-x0)
    (setf (tile-pc cpu) #x1000 (tile-exc cpu) 0)
    (set-mem 64 #x1000 b)
    (tile-step cpu)))

(defun run-sem-tests ()
  (let ((cpu (make-tile)) (checks 0))
    (flet ((chk (lbl g w) (tile-expect lbl g w) (setq checks (+ checks 1))))
      ;; 1. Single-bundle parallel register swap using X0 || X1!
      (setf (aref (tile-r cpu) 1) #x1111111111111111
            (aref (tile-r cpu) 2) #x2222222222222222)
      (run-bundle cpu (first (tile-assemble '((x (tile-or 1 2 63) (tile-or 2 1 63))) #x1000)))
      (chk "swap-r1" (tile-r-read cpu 1) #x2222222222222222)
      (chk "swap-r2" (tile-r-read cpu 2) #x1111111111111111)

      ;; 2. 3-issue Y-mode bundle: Y0 ALU || Y1 ALU || Y2 store, then Y2 load!
      (setf (aref (tile-r cpu) 3) #x2000 (aref (tile-r cpu) 4) #xCAFEBABEDEADBEEF
            (aref (tile-r cpu) 5) 10 (aref (tile-r cpu) 6) 20)
      (run-bundle cpu (first (tile-assemble '((y (add 7 5 6) (sub 8 6 5) (st 3 4))) #x1000)))
      (chk "y0-add" (tile-r-read cpu 7) 30)
      (chk "y1-sub" (tile-r-read cpu 8) 10)
      (run-bundle cpu (first (tile-assemble '((y (nop) (nop) (ld 9 3))) #x1000)))
      (chk "y2-ld" (tile-r-read cpu 9) #xCAFEBABEDEADBEEF)

      ;; 3. Bitfields (bfextu, bfexts, bfins, mm), clz, ctz, pcnt, revbytes, CRC-32
      (setf (aref (tile-r cpu) 10) #x0000000012345678)
      (run-bundle cpu (first (tile-assemble '((bfextu 11 10 8 15)) #x1000)))
      (chk "bfextu" (tile-r-read cpu 11) #x56)
      (run-bundle cpu (first (tile-assemble '((bfexts 12 10 4 7)) #x1000)))
      (chk "bfexts" (tile-r-read cpu 12) 7)
      (setf (aref (tile-r cpu) 13) #x00000000FFFFFFFF)
      (run-bundle cpu (first (tile-assemble '((pcnt 14 13)) #x1000)))
      (chk "pcnt" (tile-r-read cpu 14) 32)
      ;; CRC-32 raw update of #xFFFFFFFF with byte #x00 -> #x2DFD1072 (final XOR #xFFFFFFFF = #xD202EF8D)
      (setf (aref (tile-r cpu) 15) #xFFFFFFFF (aref (tile-r cpu) 16) 0)
      (run-bundle cpu (first (tile-assemble '((crc32-8 17 15 16)) #x1000)))
      (chk "crc32-8" (logxor (logand (tile-r-read cpu 17) #xFFFFFFFF) #xFFFFFFFF) #xD202EF8D)

      ;; 4. Multiply, MAC, complex multiply
      (setf (aref (tile-r cpu) 18) #x0000000300000007 (aref (tile-r cpu) 19) #x0000000500000009)
      (run-bundle cpu (first (tile-assemble '((mul-lu-lu 20 18 19)) #x1000))) ; 7*9 = 63
      (chk "mul-lu-lu" (tile-r-read cpu 20) 63)
      (run-bundle cpu (first (tile-assemble '((mula-hs-hs 20 18 19)) #x1000))) ; 63 + 3*5 = 78
      (chk "mula-hs-hs" (tile-r-read cpu 20) 78)
      ;; Complex multiply: (3 + 4i) * (5 + 2i) = (15 - 8) + (6 + 20)i = 7 + 26i
      (setf (aref (tile-r cpu) 21) #x00040003 (aref (tile-r cpu) 22) #x00020005)
      (run-bundle cpu (first (tile-assemble '((cmul 23 21 22)) #x1000)))
      (chk "cmul" (tile-r-read cpu 23) (logior (ash 26 32) 7))

      ;; 5. Atomic CMPEXCH and FETCHADD
      (with-isa (tile-x0) (set-mem 64 #x2100 100))
      (setf (aref (tile-r cpu) 24) #x2100 (aref (tile-r cpu) 25) 100 (aref (tile-r cpu) 26) 555)
      (run-bundle cpu (first (tile-assemble '((mtspr #x2780 25)) #x1000)))
      (run-bundle cpu (first (tile-assemble '((cmpexch 27 24 26)) #x1000)))
      (chk "cmpexch-old" (tile-r-read cpu 27) 100)
      (with-isa (tile-x0) (chk "cmpexch-mem" (mem 64 #x2100) 555))
      (setf (aref (tile-r cpu) 28) 45)
      (run-bundle cpu (first (tile-assemble '((fetchadd 29 24 28)) #x1000)))
      (chk "fetchadd-old" (tile-r-read cpu 29) 555)
      (with-isa (tile-x0) (chk "fetchadd-mem" (mem 64 #x2100) 600))

      ;; 6. Packed SIMD: v1dotpu, v2addsc, v4add
      (setf (aref (tile-r cpu) 30) #x0102030405060708 (aref (tile-r cpu) 31) #x0101010101010101)
      (run-bundle cpu (first (tile-assemble '((v1dotpu 32 30 31)) #x1000))) ; 1+2+3+4+5+6+7+8 = 36
      (chk "v1dotpu" (tile-r-read cpu 32) 36)
      (setf (aref (tile-r cpu) 33) #x7FFF000500020001 (aref (tile-r cpu) 34) #x0001000300040005)
      (run-bundle cpu (first (tile-assemble '((v2addsc 35 33 34)) #x1000)))
      (chk "v2addsc" (tile-r-read cpu 35) #x7FFF000800060006)
      (setf (aref (tile-r cpu) 36) #x0000000A00000014 (aref (tile-r cpu) 37) #x0000000500000006)
      (run-bundle cpu (first (tile-assemble '((v4add 38 36 37)) #x1000)))
      (chk "v4add" (tile-r-read cpu 38) #x0000000F0000001A)

      ;; 7. Hardware FP assist: single (3.0f + 4.0f = 7.0f) and double (2.5 + 1.5 = 4.0)
      (setf (aref (tile-r cpu) 40) #x40400000 (aref (tile-r cpu) 41) #x40800000)
      (run-bundle cpu (first (tile-assemble '((fsingle-add1 42 40 41)) #x1000)))
      (run-bundle cpu (first (tile-assemble '((fsingle-addsub2 42 42 41)) #x1000)))
      (run-bundle cpu (first (tile-assemble '((fsingle-pack1 43 42)) #x1000)))
      (run-bundle cpu (first (tile-assemble '((fsingle-pack2 44 42 43)) #x1000)))
      (chk "fsingle-add" (logand (tile-r-read cpu 44) #xFFFFFFFF) #x40E00000)
      (setf (aref (tile-r cpu) 45) #x4004000000000000 (aref (tile-r cpu) 46) #x3FF8000000000000)
      (run-bundle cpu (first (tile-assemble '((fdouble-add-flags 47 45 46)) #x1000)))
      (run-bundle cpu (first (tile-assemble '((fdouble-pack1 48 45 47)) #x1000)))
      (chk "fdouble-add" (tile-r-read cpu 48) #x4010000000000000)

      (format t "tile_sem checks ~D ok~%" checks))))

(run-sem-tests)
