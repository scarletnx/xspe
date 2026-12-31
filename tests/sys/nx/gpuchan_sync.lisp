;;;; gpuchan_sync.lisp - the GPU's address space after an invalidate (src/sys/nx/gpuchan): what changed, and only that.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +bar0+ #x57000000)
(defconstant +bar1+ #x58000000)
(defconstant +mc+ #x70019000)
(defun w32 (pa v) (soc-write32 pa v +all+))

;;; The GPU's device address 4_4000_0000h + X is DRAM at 8100_0000h + X, by one 4 MiB page of the SMMU's ASID 1; the next
;;; 4 MiB are DRAM at 8180_0000h (SMMU-SECOND). X of what is there:
(defconstant +iova+ #x440000000)
(defconstant +pa+ #x81000000)
(defun m (x) (soc-read32 (+ +pa+ x)))
(defun mset (x v) (w32 (+ +pa+ x) v))
(defconstant +inst+ #x04000)
(defconstant +dir+ #x20000)             ; the channel's directory; +DIR2+ another one
(defconstant +dir2+ #x30000)
(defconstant +tab+ #x80000)             ; entry 1's small pages
(defconstant +tab2+ #xC0000)            ; entry 2's
(defconstant +tab3+ #x100000)           ; entry 3's small pages and its big ones
(defconstant +big3+ #x140000)

;; GPU addresses: a directory entry is 128 MiB, a big page 128 KiB
(defconstant +va+ #x8000000)
(defconstant +va-push+ (+ +va+ #x1000))
(defconstant +va-sem+ (+ +va+ #x2000))
(defconstant +va-extra+ (+ +va+ #x3000))
(defconstant +va2+ #x10000000)
(defconstant +va3+ #x18000000)

(defun ptr (x) (ash (+ +iova+ x) -12))
(defun pte (tab i x &optional (kind 0))
  (mset (+ tab (* 8 i)) (logior 1 (ash (ptr x) 4)))
  (mset (+ tab (* 8 i) 4) (ash kind 4)))
(defun pte-clear (tab i) (mset (+ tab (* 8 i)) 0) (mset (+ tab (* 8 i) 4) 0))
(defun pde (dir i &key small big (size 0))
  (mset (+ dir (* 8 i)) (if big (logior 1 (ash size 2) (ash (ptr big) 4)) 0))
  (mset (+ dir (* 8 i) 4) (if small (logior 3 (ash (ptr small) 4)) 0)))
(defun inst-dir (inst dir)
  (mset (+ inst #x200) (logior 3 (logand (+ +iova+ dir) #xFFFFF000)))
  (mset (+ inst #x204) (ash (+ +iova+ dir) -32)))
(defun invalidate () (w32 (+ +bar0+ #x100CBC) #x80000001))
(defun smmu-second (entry)
  "the second 4 MiB of the GPU's device addresses are SMMU entry ENTRY, and the SMMU's TLB is flushed"
  (dev-dma-write32 (+ #x82000000 (* 4 #x101)) entry)
  (w32 (+ +mc+ #x34) 0)
  (w32 (+ +mc+ #x30) 0))

;; where the semaphore's page was as the presenter was told to write what it has, the first time since *FLUSHED* was nil
(defvar *flushed* nil)
(defun dev.gpu.nvgpu:mx-flush-all-targets ()
  (unless *flushed* (setq *flushed* (dev.gpu.nvgpu:gmmu-translate +va-sem+)))
  nil)

(defun pa (x) (+ +pa+ x))
(defun at (va) (dev.gpu.nvgpu:gmmu-translate va))
(defun kind (va) (dev.gpu.nvgpu:gmmu-kind va))

(defvar *put* 0)
(defvar *words* 0)
(defun work (v)
  "the channel writes V to its semaphore -> the pages that the load of its tables changed"
  (let ((entry (* 4 *words*)) (e (* 8 *put*))
        (ws (list (logior #x20000000 (ash 4 16) 4) 0 +va-sem+ v (logior 2 (ash 1 24)))))
    (loop for w in ws for i from 0 do (mset (+ #x06000 entry (* 4 i)) w))
    (mset (+ #x05000 e) (+ +va-push+ entry))
    (mset (+ #x05000 e 4) (ash (length ws) 10))
    (setq *put* (+ *put* 1) *words* (+ *words* (length ws)) *flushed* nil sys.nx.gpuchan::*gpuchan-pages* 0)
    (w32 (+ +bar1+ #x10000 #x200 (* 4 35)) *put*)
    (soc-advance 20)
    sys.nx.gpuchan::*gpuchan-pages*))

(defun walks () "the directory entries whose pages the last load looked at" sys.nx.gpuchan::*gpuchan-walks*)

(defun start ()
  (soc-reset)
  (dev-dma-write32 (+ #x82000000 (* 4 #x100)) (logior #xE0000000 (ash +pa+ -12)))
  (w32 (+ +mc+ #x1C) 1)
  (w32 (+ +mc+ #x20) (logior #xE0000000 (ash #x82000000 -12)))
  (w32 (+ +mc+ #xAAC) 1)
  (w32 (+ +mc+ #x10) 1)
  (smmu-second (logior #xE0000000 (ash #x81800000 -12)))
  ;; BAR1: USERD at 1_0000h
  (pde #x10000 0 :small #x40000)
  (pte #x40000 #x10 #x02000)
  (inst-dir #x01000 #x10000)
  (w32 (+ +bar0+ #x1704) (logior #x80000000 (ptr #x01000)))
  (w32 (+ +bar0+ #x2254) #x10000010)
  ;; channel 1: its GPFIFO, pushbuffer and semaphore pages, and one more
  (pde +dir+ 1 :small +tab+)
  (pte +tab+ 0 #x05000)
  (pte +tab+ 1 #x06000)
  (pte +tab+ 2 #x08000)
  (pte +tab+ 3 #x09000)
  (inst-dir +inst+ +dir+)
  (mset (+ +inst+ (* 4 2)) (logior 3 (logand (+ +iova+ #x02200) #xFFFFFE00)))
  (mset (+ +inst+ (* 4 3)) (ash (+ +iova+ #x02200) -32))
  (mset (+ +inst+ (* 4 18)) +va+)
  (mset (+ +inst+ (* 4 19)) (ash 9 16))
  (w32 (+ +bar0+ #x800008) (logior #xB0000000 (ptr +inst+)))
  (w32 (+ +bar0+ #x80000C) #x400)
  (mset #x0F000 1)
  (mset #x0F004 0)
  (w32 (+ +bar0+ #x2270) (logior #x30000000 (ptr #x0F000)))
  (w32 (+ +bar0+ #x2274) 1))

(start)
(check "the first load has every page" (list (work #x11) (m #x08000)) '(4 #x11))
(check "no invalidate, no load" (list (work #x12) *flushed* (m #x08000)) '(0 nil #x12))
(invalidate)
(check "an invalidate with nothing changed" (list (work #x13) (m #x08000)) '(0 #x13))
(check "no table was walked for it" (walks) 0)

;; one page
(pte +tab+ 2 #x0A000)
(invalidate)
(check "a page elsewhere: that one" (list (work #x22) (m #x08000) (m #x0A000)) '(1 #x13 #x22))
(check "its table alone was walked" (walks) 1)
(check "what the presenter has goes to the old page" *flushed* (pa #x08000))
(pte +tab+ 3 #x09000 #xFE)
(invalidate)
(check "a page of another kind" (list (work #x23) (at +va-extra+) (kind +va-extra+)) (list 1 (pa #x09000) #xFE))
(pte-clear +tab+ 3)
(invalidate)
(check "a page that goes" (list (work #x24) (at +va-extra+)) '(1 0))

;; a directory entry comes, is another table, and goes
(pte +tab2+ 0 #x0B000)
(pte +tab2+ 5 #x0C000)
(pde +dir+ 2 :small +tab2+)
(invalidate)
(check "a table that comes" (list (work #x25) (at +va2+) (at (+ +va2+ #x5000))) (list 2 (pa #x0B000) (pa #x0C000)))
(check "and not the other one" (walks) 1)
(pte +tab3+ 5 #x0D000)
(pde +dir+ 2 :small +tab3+)
(invalidate)
(check "another table in its place" (list (work #x26) (at +va2+) (at (+ +va2+ #x5000))) (list 2 0 (pa #x0D000)))
(pde +dir+ 2)
(invalidate)
(check "a table that goes" (list (work #x27) (at (+ +va2+ #x5000))) '(1 0))

;; big pages over small ones: 128 KiB each, 32 of the small
(pte-clear +tab3+ 5)
(pte +tab3+ 0 #x0B000)
(pte +tab3+ 32 #x0C000)
(pte +big3+ 0 #x160000 #xDB)
(pte +big3+ 512 #x180000)
(pde +dir+ 3 :small +tab3+ :big +big3+)
(invalidate)
(check "a big page hides the small one under it"
       (list (work #x28) (at +va3+) (kind +va3+) (at (+ +va3+ #x1F000)) (at (+ +va3+ #x20000)) (at (+ +va3+ #x21000))
             (at (+ +va3+ (* 512 #x20000))))
       (list 65 (pa #x160000) #xDB (pa #x17F000) (pa #x0C000) 0 (pa #x180000)))
(invalidate)
(check "both tables, nothing changed" (work #x29) 0)
(check "neither is walked" (walks) 0)
(pde +dir+ 3 :small +tab3+ :big +big3+ :size 1)
(invalidate)
(check "a big pages' table that is a half now" (list (work #x2A) (at (+ +va3+ (* 512 #x20000)))) '(32 0))
(pte-clear +big3+ 0)
(invalidate)
(check "without the big page the small one shows"
       (list (work #x2B) (at +va3+) (kind +va3+) (at (+ +va3+ #x1000)))
       (list 32 (pa #x0B000) 0 0))

;; the SMMU's side: its page is elsewhere, and is gone, with the GPU's entry as it was
(pte +tab+ 3 #x400000)
(invalidate)
(check "a page in the SMMU's second 4 MiB" (list (work #x31) (at +va-extra+)) '(1 #x81800000))
(smmu-second (logior #xE0000000 (ash #x82800000 -12)))
(invalidate)
(check "the SMMU's page is elsewhere" (list (work #x32) (at +va-extra+)) '(1 #x82800000))
(check "found by the one table that points there, its entry as it was" (walks) 1)
(smmu-second 0)
(invalidate)
(check "the SMMU's page is gone" (list (work #x33) (at +va-extra+)) '(1 0))
(smmu-second (logior #xE0000000 (ash #x82800000 -12)))
(invalidate)
(check "and there again: a page that had nothing is found too" (list (work #x36) (at +va-extra+) (walks)) '(1 #x82800000 1))
(smmu-second 0)
(invalidate)
(check "and gone" (list (work #x37) (at +va-extra+)) '(1 0))

;; a big page whose memory the SMMU does not have still hides the small one
(pte +big3+ 0 #x400000 #xDB)
(invalidate)
(check "a big page the SMMU has nothing for: nothing, not the small one" (list (work #x34) (at +va3+)) '(1 0))
(pte-clear +big3+ 0)
(invalidate)
(check "and the small one again without it" (list (work #x35) (at +va3+)) (list 1 (pa #x0B000)))

;; the instance block gets another directory that has the same table, with no invalidate; then the first one again
(pde +dir2+ 1 :small +tab+)
(inst-dir +inst+ +dir2+)
(check "another directory with a table of the first" (list (work #x41) (m #x0A000) (at +va3+)) '(3 #x41 0))
(pte +tab+ 2 #x08000)
(inst-dir +inst+ +dir+)
(check "the first one again, all of it as it is now" (list (work #x42) (m #x08000) (m #x0A000) (at +va3+))
       (list 5 #x42 #x41 (pa #x0B000)))

;; a save state is loaded: the puller's GMMU is still the run's, and the tables in memory are the state's
(dev.gpu.nvgpu:gmmu-map #x30000000 #x81900000 #x1000 0)
(pte +tab+ 2 #x0A000)
(soc-gpu-loaded)
(check "a load of a state empties the puller's GMMU first" (list (work #x51) (m #x0A000) (at #x30000000)) '(5 #x51 0))
(check "none of it is in a state" (remove-if (lambda (v) (member v core:*ctil-state-run*))
                                             '(sys.nx.gpuchan::*gpuchan-loaded* sys.nx.gpuchan::*gpuchan-pd-on*
                                               sys.nx.gpuchan::*gpuchan-sum* sys.nx.gpuchan::*gpuchan-regions*
                                               sys.nx.gpuchan::*gpuchan-smmu* sys.nx.gpuchan::*gpuchan-moved*
                                               sys.nx.gpuchan::*gpuchan-entry* sys.nx.gpuchan::*gpuchan-walks*))
       nil)

;; no room for a page that changed: all is read again, into empty tables
(pte +tab+ 3 #x09000)
(let ((map #'dev.gpu.nvgpu:gmmu-map) (refused 0))
  (setf (fdefinition 'dev.gpu.nvgpu:gmmu-map)
        (lambda (gva cpu size kind) (if (= refused 0) (progn (setq refused 1) 0) (funcall map gva cpu size kind))))
  (invalidate)
  (check "a page refused once has room after all" (list (work #x52) refused (at +va-extra+)) (list 6 1 (pa #x09000)))
  (setf (fdefinition 'dev.gpu.nvgpu:gmmu-map) map))

(check "zero unmapped accesses" *soc-unmapped* 0)
(format t "nx_gpuchan_sync: all passed~%")
