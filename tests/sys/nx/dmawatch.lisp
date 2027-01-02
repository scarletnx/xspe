;;;; dmawatch.lisp - device DMA writes notify watched pages and code caches (#6639 C3b).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defparameter *marked-pa* 0)
(defparameter *marked-bytes* 0)
(defparameter *marked-calls* 0)
(defparameter *code-calls* 0)
(defparameter *code-last-pa* 0)
(defparameter *code-last-bytes* 0)

(defun soc-marked-code-written (pa bytes)
  (declare (type u64 pa) (type u32 bytes))
  (setq *marked-pa* pa *marked-bytes* bytes *marked-calls* (+ *marked-calls* 1))
  nil)

(defun soc-code-written (pa bytes)
  (declare (type u64 pa) (type u32 bytes))
  (setq *code-last-pa* pa *code-last-bytes* bytes *code-calls* (+ *code-calls* 1))
  nil)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun test-c3b-dma-watch ()
  (soc-reset)
  (let ((buf (stage-alloc #x2020)))
    (dotimes (i 16) (mem-write 8 (+ buf i) (+ #x40 i)))

    ;; 1. dev-dma-from-flat into a watched DRAM page bumps *soc-watch-gen*
    (soc-watch +dram+)
    (let ((g0 *soc-watch-gen*))
      (dev-dma-from-flat +dram+ buf 16)
      (check "dev-dma-from-flat to watched page bumps *soc-watch-gen*" (> *soc-watch-gen* g0) t)
      (check "dev-dma-from-flat wrote expected bytes" (wmem-read 32 +dram+ :le) #x43424140))

    ;; 2. Cross-page dev-dma-from-flat starting on unwatched page 0 and crossing into watched page 1
    (soc-watch (+ +dram+ #x1000))
    (let ((g0 *soc-watch-gen*))
      (dev-dma-from-flat (+ +dram+ #xFF8) buf 16)
      (check "cross-page dev-dma-from-flat into watched page 1 bumps *soc-watch-gen*" (> *soc-watch-gen* g0) t))

    ;; 3. Multi-page (> 4 KiB) dev-dma-from-flat spanning pages 0..2 hits watched page 2
    (soc-watch (+ +dram+ #x2000))
    (let ((g0 *soc-watch-gen*))
      (dev-dma-from-flat +dram+ buf #x2010)
      (check "multi-page dev-dma-from-flat hitting watched page 2 bumps *soc-watch-gen*" (> *soc-watch-gen* g0) t))

    ;; 4. dev-dma-write32 and dev-dma-write8 to watched DRAM and IRAM pages
    (soc-watch (+ +dram+ #x4000))
    (let ((g0 *soc-watch-gen*))
      (dev-dma-write32 (+ +dram+ #x4000) #x11223344)
      (check "dev-dma-write32 to watched DRAM page bumps *soc-watch-gen*" (> *soc-watch-gen* g0) t))

    (soc-watch (+ +dram+ #x5000))
    (let ((g0 *soc-watch-gen*))
      (dev-dma-write8 (+ +dram+ #x5003) #xAB)
      (check "dev-dma-write8 to watched DRAM page bumps *soc-watch-gen*" (> *soc-watch-gen* g0) t))

    (soc-watch +iram+)
    (let ((g0 *soc-watch-gen*))
      (dev-dma-write32 +iram+ #xCAFEBABE)
      (check "dev-dma-write32 to watched IRAM page bumps *soc-watch-gen*" (> *soc-watch-gen* g0) t))

    ;; 5. Cross-page DMA into a soc-watch-code page (ADSP recompiled code) reports exact page chunk
    (setq *marked-calls* 0 *marked-pa* 0 *marked-bytes* 0 *code-calls* 0)
    (soc-watch-code (+ +dram+ #x6000))
    (dev-dma-from-flat (+ +dram+ #x5FFC) buf 12)
    (check "cross-page DMA calls soc-marked-code-written on exact page 6 chunk"
           (list *marked-calls* *marked-pa* *marked-bytes*)
           (list 1 (+ +dram+ #x6000) 8))
    (check "cross-page DMA calls soc-code-written once per page chunk"
           (list *code-calls* *code-last-pa* *code-last-bytes*)
           (list 2 (+ +dram+ #x6000) 8))

    ;; 6. Unwatched page and MMIO scratchpad writes do NOT spuriously bump *soc-watch-gen*
    (soc-watch (+ +dram+ #x9000))
    (let ((g0 *soc-watch-gen*) (cc0 *code-calls*))
      (dev-dma-from-flat (+ +dram+ #xA000) buf 16)
      (check "DMA to unwatched DRAM page does not bump *soc-watch-gen*" (= *soc-watch-gen* g0) t)
      (dev-dma-write32 #x57000000 #x12345678)
      (check "MMIO scratchpad write does not bump *soc-watch-gen* or call soc-code-written"
             (list (= *soc-watch-gen* g0) (- *code-calls* cc0))
             '(t 1)))

    ;; 7. Real Tegra SE RNG DMA (tse-ll-copy -> dev-dma-from-flat) into a watched DRAM page
    (let ((ll (+ +dram+ #x7000))
          (dst (+ +dram+ #x8000)))
      (wmem-write 32 ll 0 :le)          ; 1 LL entry (count - 1 = 0)
      (wmem-write 32 (+ ll 4) dst :le)  ; buffer address
      (wmem-write 32 (+ ll 8) 16 :le)   ; 16 bytes
      (soc-watch dst)
      (let ((g0 *soc-watch-gen*))
        ;; SE: CONFIG = ALG_RNG (2 << 12) | DST_MEMORY (0), RNG_CONFIG = 0, RNG_OUT_SIZE = 0 (1 block), OUT_LL = ll, OP = START
        (soc-write32 #x70012014 (ash 2 12) #xFFFFFFFF)
        (soc-write32 #x70012304 0 #xFFFFFFFF)
        (soc-write32 #x70012318 0 #xFFFFFFFF)
        (soc-write32 #x70012024 ll #xFFFFFFFF)
        (soc-write32 #x70012008 1 #xFFFFFFFF)
        (check "SE RNG DMA to watched DRAM page bumps *soc-watch-gen*" (> *soc-watch-gen* g0) t))))
  (format t "nx_dmawatch: all passed~%"))

(test-c3b-dma-watch)
