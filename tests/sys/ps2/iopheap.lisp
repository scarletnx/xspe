;;;; iopheap.lisp - tests of heaplib (1.1), the IOP kernel's heap allocator, run by an IRX.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One IRX made here (irx.lisp) importing heaplib 1.1 (exports 4-8 and 11-15)
;;;; and sysmem, checking the console's heaplib behaviour ([PS2SDK] heaplib.c):
;;;;  - CreateHeap(size, 0): fixed lowest-memory heap, HeapTotalFreeSize,
;;;;    AllocHeapMemory until full (refuses growth), FreeHeapMemory coalescing,
;;;;    double-free and invalid pointer (-1), DeleteHeap invalidating the heap
;;;;    (-4 / 0) and returning its sysmem block;
;;;;  - CreateHeap(size, 2): highest-memory allocation above a flag-0 heap;
;;;;  - CreateHeap(size, 1): auto-growing heap allocating extra sysmem chunks
;;;;    (both default step and oversized requests), summing free bytes across
;;;;    chunks, auto-releasing emptied extra chunks on FreeHeapMemory, and
;;;;    freeing all remaining chunks on DeleteHeap without leaking sysmem;
;;;;  - null heap errors (0 for Alloc, -4 for Free and HeapTotalFreeSize);
;;;;  - low-level chunk exports: HeapPrepare, heaplib_12_chunk_is_valid,
;;;;    heaplib_13_chunk_do_allocate, heaplib_14_chunk_do_iterate, HeapChunkSize.

(in-package :sys.ps2)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun iop-ram (a) (ram-read32 (+ +iop-flat+ a)))

(defparameter *heap-items*
  `(start
    (addiu 29 29 -32) (sw 31 28 29)
    ;; baseline sysmem free room
    (:call QueryTotalFreeMemSize) (:store 2 sys-base)

    ;; ---- fixed heap (flag 0): CreateHeap(#x1000, 0)
    (:li 4 #x1000) (addiu 5 0 0) (:call CreateHeap) (:store 2 h1)
    (:load 4 h1) (:call HeapTotalFreeSize) (:store 2 h1-free0)
    (:load 4 h1) (:li 5 #x400) (:call AllocHeapMemory) (:store 2 p1)
    (:load 4 h1) (:li 5 #x400) (:call AllocHeapMemory) (:store 2 p2)
    (:load 4 h1) (:li 5 #x400) (:call AllocHeapMemory) (:store 2 p3)
    (:load 4 h1) (:call HeapTotalFreeSize) (:store 2 h1-free3)
    ;; full without growth -> 0
    (:load 4 h1) (:li 5 #x800) (:call AllocHeapMemory) (:store 2 p-over)
    ;; free middle, double-free, bad ptr, free remaining two -> coalesces
    (:load 4 h1) (:load 5 p2) (:call FreeHeapMemory) (:store 2 r-fp2)
    (:load 4 h1) (:load 5 p2) (:call FreeHeapMemory) (:store 2 r-fp2-again)
    (:load 4 h1) (addiu 5 0 #x10) (:call FreeHeapMemory) (:store 2 r-fbad)
    (:load 4 h1) (:load 5 p1) (:call FreeHeapMemory) (:store 2 r-fp1)
    (:load 4 h1) (:load 5 p3) (:call FreeHeapMemory) (:store 2 r-fp3)
    (:load 4 h1) (:call HeapTotalFreeSize) (:store 2 h1-free-all)
    ;; delete heap -> invalidated and sysmem restored
    (:load 4 h1) (:call DeleteHeap)
    (:load 4 h1) (:call HeapTotalFreeSize) (:store 2 h1-del-free)
    (:load 4 h1) (addiu 5 0 16) (:call AllocHeapMemory) (:store 2 h1-del-alloc)
    (:load 4 h1) (:load 5 p1) (:call FreeHeapMemory) (:store 2 h1-del-f)
    (:call QueryTotalFreeMemSize) (:store 2 sys-after-h1)

    ;; ---- lowest (flag 0) vs highest (flag 2)
    (:li 4 #x800) (addiu 5 0 0) (:call CreateHeap) (:store 2 h-low)
    (:li 4 #x800) (addiu 5 0 2) (:call CreateHeap) (:store 2 h-top)
    (:load 4 h-low) (:call DeleteHeap)
    (:load 4 h-top) (:call DeleteHeap)
    (:call QueryTotalFreeMemSize) (:store 2 sys-after-hl)

    ;; ---- auto-growing heap (flag 1): CreateHeap(#x400, 1)
    (:li 4 #x400) (addiu 5 0 1) (:call CreateHeap) (:store 2 hg)
    (:load 4 hg) (:call HeapTotalFreeSize) (:store 2 hg-free0)
    (:load 4 hg) (:li 5 #x300) (:call AllocHeapMemory) (:store 2 g1)
    (:load 4 hg) (:call HeapTotalFreeSize) (:store 2 hg-free1)
    ;; second #x300 grows a 1024-byte chunk
    (:load 4 hg) (:li 5 #x300) (:call AllocHeapMemory) (:store 2 g2)
    (:load 4 hg) (:call HeapTotalFreeSize) (:store 2 hg-free2)
    ;; oversized #x800 grows a 2304-byte (#x900) chunk
    (:load 4 hg) (:li 5 #x800) (:call AllocHeapMemory) (:store 2 g3)
    (:load 4 hg) (:call HeapTotalFreeSize) (:store 2 hg-free3)
    ;; write distinct sentinels and read them back
    (:load 8 g1) (:li 9 #x11111111) (sw 9 0 8)
    (:load 8 g2) (:li 9 #x22222222) (sw 9 0 8)
    (:load 8 g3) (:li 9 #x33333333) (sw 9 0 8)
    (:load 8 g1) (lw 9 0 8) (sll 0 0 0) (:store 9 s1)
    (:load 8 g2) (lw 9 0 8) (sll 0 0 0) (:store 9 s2)
    (:load 8 g3) (lw 9 0 8) (sll 0 0 0) (:store 9 s3)
    ;; free g2 -> chunk 2 returned to sysmem
    (:call QueryTotalFreeMemSize) (:store 2 sys-g-before)
    (:load 4 hg) (:load 5 g2) (:call FreeHeapMemory) (:store 2 r-fg2)
    (:load 4 hg) (:call HeapTotalFreeSize) (:store 2 hg-after-fg2)
    (:call QueryTotalFreeMemSize) (:store 2 sys-g-after-fg2)
    ;; free g3 -> chunk 3 returned to sysmem
    (:load 4 hg) (:load 5 g3) (:call FreeHeapMemory) (:store 2 r-fg3)
    (:load 4 hg) (:call HeapTotalFreeSize) (:store 2 hg-after-fg3)
    (:call QueryTotalFreeMemSize) (:store 2 sys-g-after-fg3)
    ;; free g1 -> initial chunk back to 984
    (:load 4 hg) (:load 5 g1) (:call FreeHeapMemory) (:store 2 r-fg1)
    (:load 4 hg) (:call HeapTotalFreeSize) (:store 2 hg-after-fg1)
    ;; grow again and DeleteHeap with a live block in the extra chunk
    (:load 4 hg) (:li 5 #x600) (:call AllocHeapMemory) (:store 2 g4)
    (:load 4 hg) (:call DeleteHeap)
    (:call QueryTotalFreeMemSize) (:store 2 sys-after-hg)

    ;; ---- null heap checks
    (addiu 4 0 0) (addiu 5 0 32) (:call AllocHeapMemory) (:store 2 r-null-alloc)
    (addiu 4 0 0) (:li 5 #x1000) (:call FreeHeapMemory) (:store 2 r-null-free)
    (addiu 4 0 0) (:call HeapTotalFreeSize) (:store 2 r-null-size)

    ;; ---- low-level chunk exports (11-15)
    (:la 4 cbuf) (:li 5 #x100) (:call HeapPrepare)
    (:la 4 cbuf) (:call ChunkIsValid) (:store 2 c-valid0)
    (:la 4 cbuf) (:call HeapChunkSize) (:store 2 c-size0)
    (:la 4 cbuf) (addiu 5 0 64) (:call ChunkAlloc) (:store 2 cp)
    (:la 4 cbuf) (:call ChunkIsValid) (:store 2 c-valid1)
    (:la 4 cbuf) (:call HeapChunkSize) (:store 2 c-size1)
    (:la 4 cbuf) (:load 5 cp) (:call ChunkFree) (:store 2 c-rf)
    (:la 4 cbuf) (:call ChunkIsValid) (:store 2 c-valid2)
    (:la 4 cbuf) (:call HeapChunkSize) (:store 2 c-size2)

    (lw 31 28 29) (addiu 29 29 32) (jr 31) (addiu 2 0 0)

    (:import "heaplib" #x0101
             (4 CreateHeap) (5 DeleteHeap) (6 AllocHeapMemory) (7 FreeHeapMemory) (8 HeapTotalFreeSize)
             (11 HeapPrepare) (12 ChunkIsValid) (13 ChunkAlloc) (14 ChunkFree) (15 HeapChunkSize))
    (:import "sysmem" #x0101 (8 QueryTotalFreeMemSize))

    sys-base 0 h1 0 h1-free0 0 p1 0 p2 0 p3 0 h1-free3 0 p-over 0
    r-fp2 0 r-fp2-again 0 r-fbad 0 r-fp1 0 r-fp3 0 h1-free-all 0
    h1-del-free 0 h1-del-alloc 0 h1-del-f 0 sys-after-h1 0
    h-low 0 h-top 0 sys-after-hl 0
    hg 0 hg-free0 0 g1 0 hg-free1 0 g2 0 hg-free2 0 g3 0 hg-free3 0
    s1 0 s2 0 s3 0 sys-g-before 0 r-fg2 0 hg-after-fg2 0 sys-g-after-fg2 0
    r-fg3 0 hg-after-fg3 0 sys-g-after-fg3 0 r-fg1 0 hg-after-fg1 0 g4 0 sys-after-hg 0
    r-null-alloc 0 r-null-free 0 r-null-size 0
    c-valid0 0 c-size0 0 cp 0 c-valid1 0 c-size1 0 c-rf 0 c-valid2 0 c-size2 0
    cbuf ,@(make-list 64 :initial-element 0)))

(defun iopheap-main ()
  (stage-reset)
  (iop-cpu-reset)
  (iop-kernel-reset)
  (setq *kern-log* 0)
  (multiple-value-bind (words relocs labels) (irx-assemble *heap-items*)
    (let* ((v (make-irx words #() (* 4 (length words)) relocs "testH" #x0101))
           (id (iop-load-module #x100000 (put-file v #x100000)))
           (base (aref *iop-mod-base* 0)))
      (flet ((at (l) (iop-ram (+ base (irx-label labels l)))))
        (check "the module importing heaplib 1.1 loads" id 1)
        (mem-write 8 #x180010 109) (mem-write 8 #x180011 0)
        (iop-start-module 1 #x180010 1 0 0)
        (iop-run 200000)
        (check "fixed heap: created, 4056 free, three #x400 blocks leave 960, #x800 refused (0)"
               (list (/= (at 'h1) 0) (at 'h1-free0) (/= (at 'p1) 0) (/= (at 'p2) 0) (/= (at 'p3) 0)
                     (at 'h1-free3) (at 'p-over))
               '(t 4056 t t t 960 0))
        (check "fixed heap: free middle 0, double-free and bad ptr -1, free rest coalesces to 4056"
               (list (at 'r-fp2) (sext 32 (at 'r-fp2-again)) (sext 32 (at 'r-fbad))
                     (at 'r-fp1) (at 'r-fp3) (at 'h1-free-all))
               '(0 -1 -1 0 0 4056))
        (check "DeleteHeap invalidates heap (-4, 0, -4) and restores sysmem free room"
               (list (sext 32 (at 'h1-del-free)) (at 'h1-del-alloc) (sext 32 (at 'h1-del-f))
                     (= (at 'sys-after-h1) (at 'sys-base)))
               '(-4 0 -4 t))
        (check "flag 2 allocates from the top of sysmem above flag 0, both freed cleanly"
               (list (< 0 (at 'h-low) (at 'h-top)) (= (at 'sys-after-hl) (at 'sys-base)))
               '(t t))
        (check "growing heap (flag 1): 984 free -> g1 leaves 208 -> g2 grows to 424 -> g3 grows to 640"
               (list (/= (at 'hg) 0) (at 'hg-free0) (/= (at 'g1) 0) (at 'hg-free1)
                     (/= (at 'g2) 0) (at 'hg-free2) (/= (at 'g3) 0) (at 'hg-free3))
               '(t 984 t 208 t 424 t 640))
        (check "growing heap: distinct non-overlapping blocks keep their words"
               (list (at 's1) (at 's2) (at 's3)) '(#x11111111 #x22222222 #x33333333))
        (check "freeing g2 and g3 releases their extra chunks back to sysmem (1024 and 2304 bytes)"
               (list (at 'r-fg2) (at 'hg-after-fg2) (- (at 'sys-g-after-fg2) (at 'sys-g-before))
                     (at 'r-fg3) (at 'hg-after-fg3) (- (at 'sys-g-after-fg3) (at 'sys-g-after-fg2))
                     (at 'r-fg1) (at 'hg-after-fg1))
               '(0 424 1024 0 208 2304 0 984))
        (check "DeleteHeap frees extra grown chunks along with the initial heap"
               (list (/= (at 'g4) 0) (= (at 'sys-after-hg) (at 'sys-base)))
               '(t t))
        (check "null heap: Alloc 0, Free -4, HeapTotalFreeSize -4"
               (list (at 'r-null-alloc) (sext 32 (at 'r-null-free)) (sext 32 (at 'r-null-size)))
               '(0 -4 -4))
        (check "low-level chunk exports (11-15): prepare 232, alloc 64 -> 160 (in use), free -> 232 (empty)"
               (list (at 'c-valid0) (at 'c-size0) (/= (at 'cp) 0) (at 'c-valid1) (at 'c-size1)
                     (at 'c-rf) (at 'c-valid2) (at 'c-size2))
               '(1 232 t 0 160 0 1 232))
        (check "the start returned 0" (aref *iop-mod-start* 0) 0)
        ;; ---- 256-chunk walk bound (#6478): corrupted self-looping chunk list logs once and counts all 4 walks
        (let* ((h (heap-create #x200 0))
               (loop-node (+ h #x100))
               (c0 *heap-walk-caps*))
          (iop-mem-write32 loop-node loop-node)
          (iop-mem-write32 (+ loop-node 8) 0)
          (iop-mem-write32 (+ loop-node 12) 24)
          (iop-mem-write32 (+ loop-node 16) 0)
          (iop-mem-write32 (+ h 8) loop-node)
          (let* ((sz (heap-free-size h)) (c1 *heap-walk-caps*)
                 (al (heap-alloc h 16)) (c2 *heap-walk-caps*)
                 (fr (sext 32 (heap-free h (+ h 32)))) (c3 *heap-walk-caps*))
            (heap-delete h)
            (let ((c4 *heap-walk-caps*))
              (iop-kernel-reset)
              (check "256-chunk walk cap: counted across all 4 walks, logged once, reset on iop-kernel-reset"
                     (list (= c0 0) sz c1 al c2 fr c3 c4 *heap-walk-caps*)
                     '(t 0 1 0 2 -1 3 4 0))))))))
  nil)

(iopheap-main)
