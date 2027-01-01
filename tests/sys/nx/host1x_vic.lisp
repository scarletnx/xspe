;;;; host1x_vic.lisp - host1x's channels and the VIC on the Switch's board: push buffers, gathers, waits, a composed picture.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +push+ #x80100000)
(defconstant +gather+ #x80101000)
(defconstant +config+ #x80102000)
(defconstant +source+ #x80103000)
(defconstant +chroma+ #x80104000)
(defconstant +target+ #x80105000)

(defun w32 (pa v) (soc-write32 pa v #xFFFFFFFF))
(defun words (pa &rest vs) (loop for v in vs for a from pa by 4 do (w32 a v)))
(defun syncpt (n) (soc-read32 (+ #x50003080 (* 4 n))))
(defun channel (c reg) (+ #x50000000 (* c #x4000) reg))

(defun start (c)
  "channel C on the push buffer, GET and PUT 0, as [LINUXHOST1X]'s cdma_start does it"
  (w32 (channel c #x24) 1)
  (w32 (channel c #x14) +push+) (w32 (channel c #x18) 0) (w32 (channel c #x20) #x1000)
  (w32 (channel c #x24) 7) (w32 (channel c #x24) 0))

(defun field (at lsb width v)
  "V into the ConfigStruct"
  (let* ((a (+ +config+ at (* 4 (ash lsb -5)))) (s (logand lsb 31))
         (w (logior (soc-read32 a) (ash (soc-read32 (+ a 4)) 32)))
         (new (logior (logandc2 w (ash (- (ash 1 width) 1) s)) (ash v s))))
    (w32 a (ldb (byte 32 0) new)) (w32 (+ a 4) (ash new -32))))

(defun test-channels ()
  (soc-reset)
  (check "a channel is stopped after a reset" (soc-read32 (channel 3 #x24)) 1)
  ;; a class with a value, NONINCR, MASK, IMM in a gather, an inserted gather, RESTART
  (words +gather+ #x40000005 #x40000005)
  (words (+ +gather+ #x100) 5 5 5)
  (words +push+ #x00000041 #x00000005                ; SETCLASS 1 with method 0: sync point 5
                #x20000002 5 5                       ; twice
                #x30000001 5                         ; MASK
                #x60000002 +gather+                  ; two IMMs
                #x60008003 (+ +gather+ #x100)        ; three values for method 0
                #x50000010 0 0 0 0 0)                ; RESTART at 100h
  (words (+ +push+ #x100) #x40000005)
  (start 3)
  (check "nothing runs before PUT moves" (list (syncpt 5) (soc-read32 (channel 3 #x1C))) '(0 0))
  (w32 (channel 3 #x18) #x104)
  (check "every opcode's increments" (syncpt 5) 10)
  (check "GET has reached PUT" (soc-read32 (channel 3 #x1C)) #x104)
  ;; a wait of 24 bits, one of 32: another client's increment, then the CPU's
  (words (+ +push+ #x104) #x10080001 #x06000002 #x40000007 #x204E0001 1 #x40500007 #x40000008)
  (w32 (channel 3 #x18) (+ #x104 28))
  (check "the channel waits for sync point 6" (list (syncpt 7) (soc-read32 (channel 3 0))) '(0 0))
  (th1x-incr *host1x* 6)
  (check "one increment is not enough" (syncpt 7) 0)
  (w32 #x50003060 #x40)
  (check "the second lets it go on, through a wait that is already met" (list (syncpt 7) (syncpt 8) (soc-read32 (channel 3 0)))
         '(1 1 #x800))
  ;; a stopped channel keeps its words
  (words (+ +push+ #x120) #x40000008)
  (w32 (channel 3 #x24) 1) (w32 (channel 3 #x18) #x124)
  (check "a stopped channel takes nothing" (syncpt 8) 1)
  (w32 (channel 3 #x24) 0)
  (check "and goes on" (syncpt 8) 2))

(defun job (&rest methods)
  "a VIC job on channel 0: METHODS are pairs of a method and its value; then sync point 9"
  (let ((a +push+))
    (flet ((put (w) (w32 a w) (incf a 4)))
      (put #x00001740)                  ; SETCLASS 5Dh
      (loop for (m v) on methods by #'cddr do (put #x20100001) (put (ash m -2)) (put #x20110001) (put v))
      (put #x40000109))                 ; when the engine is done
    (start 0)
    (w32 (channel 0 #x18) (- a +push+))))

(defun surface (at format width height pitch)
  (field at 0 7 format) (field at 32 14 (- width 1)) (field at 46 14 (- height 1))
  (field at 64 14 (- pitch 1)) (field at 78 14 (- height 1)))

(defun config (format)
  "a 4x2 target of FORMAT, its background 10-bit 4, 8, 12, and slot 0 off"
  (dotimes (i 388) (w32 (+ +config+ (* 4 i)) 0))
  (surface #x20 format 4 2 4)
  (field #x10 0 3 1) (field #x10 6 10 1023)          ; the background's alpha
  (field #x10 16 10 4) (field #x10 26 6 8) (field #x10 36 10 12)
  (field #x10 80 14 3) (field #x10 112 14 1))

(defun slot (format width height pitch dx0 dy0 dx1 dy1)
  (surface #xD0 format width height pitch)
  (field #x90 0 1 1) (field #xA0 32 10 1023) (field #xA0 42 1 1) (field #xA0 10 10 1023)
  (field #xB0 32 30 (ash (- width 1) 16)) (field #xB0 96 30 (ash (- height 1) 16))
  (field #xC0 0 14 dx0) (field #xC0 16 14 dx1) (field #xC0 32 14 dy0) (field #xC0 48 14 dy1))

(defun rows (&optional (n 2)) (loop for y below n collect (loop for x below 4 collect (soc-read32 (+ +target+ (* 16 y) (* 4 x))))))
(defun run () (job #x200 1 #x704 (ash #x61 16) #x708 (ash +config+ -8) #x400 (ash +source+ -8) #x404 (ash +chroma+ -8)
                   #x720 (ash +target+ -8) #x300 #x100))

(defun test-vic ()
  (soc-reset)
  (config 32)
  (run)
  (check "the background, A8R8G8B8, and the sync point" (list (rows) (syncpt 9))
         '(((#xFF010203 #xFF010203 #xFF010203 #xFF010203) (#xFF010203 #xFF010203 #xFF010203 #xFF010203)) 1))
  ;; a 2x2 picture of R8G8B8A8 at (1, 0) of an A8B8G8R8 target
  (words +source+ #x11223300 #x44556600) (words (+ +source+ 16) #x77889900 #xAABBCC00)
  (config 31) (slot 34 2 2 4 1 0 2 1)
  (run)
  (check "a slot over it, its components in the target's order" (rows)
         '((#xFF030201 #xFF332211 #xFF665544 #xFF030201) (#xFF030201 #xFF998877 #xFFCCBBAA #xFF030201)))
  (field #x10 48 1 1)
  (run)
  (check "turned over X" (first (rows)) '(#xFF030201 #xFF665544 #xFF332211 #xFF030201))
  (field #x10 48 1 0) (field #x10 49 1 1)
  (run)
  (check "turned over Y" (first (rows)) '(#xFF030201 #xFF998877 #xFFCCBBAA #xFF030201))
  ;; turned as a landscape picture is for a portrait panel: over X, then about the diagonal, rows of the height's 2 pixels
  (field #x10 49 1 0) (field #x10 48 1 1) (field #x10 50 1 1)
  (run)
  (check "turned about its diagonal" (loop for i below 8 collect (soc-read32 (+ +target+ (* 4 i))))
         '(#xFF030201 #xFF030201 #xFF665544 #xFFCCBBAA #xFF332211 #xFF998877 #xFF030201 #xFF030201))
  ;; the same job by the composer's own registers
  (dotimes (i 8) (w32 (+ +target+ (* 4 i)) 0))
  (flet ((composer (r v)
           (w32 #x543410AC (ash (logand r #xFF) -2)) (w32 (+ #x54341000 (ash r -6)) v) (w32 #x543410AC 0)))
    (composer #x14000 (ash +config+ -8)) (composer #x14300 (ash +source+ -8)) (composer #x22000 (ash +target+ -8))
    (check "nothing yet" (soc-read32 (+ +target+ 8)) 0)
    (composer #x10000 1))
  (check "a job without the Falcon" (soc-read32 (+ +target+ 8)) #xFF665544)
  ;; scaled to twice its width
  (config 31) (slot 34 2 2 4 0 0 3 1)
  (run)
  (check "scaled" (first (rows)) '(#xFF332211 #xFF332211 #xFF665544 #xFF665544))
  ;; Y8 with U8V8, through a matrix that gives Y, U + 16, V: coefficients in 8.8 fixed point
  (words +source+ #x40302010) (words (+ +source+ 16) #x80706050) (words +chroma+ #xA1A2B1B2)
  (config 31) (slot 67 4 2 16 0 0 3 1)
  (field #xF0 0 20 256) (field #xF0 84 20 256)
  (field #x100 40 20 256) (field #x100 84 20 (* 64 256))
  (field #xF0 127 1 1)
  (run)
  (check "YUV through the slot's matrix" (rows)
         '((#xFFB2C110 #xFFB2C120 #xFFA2B130 #xFFA2B140) (#xFFB2C150 #xFFB2C160 #xFFA2B170 #xFFA2B180)))
  ;; a block-linear target: row 1 is 16 bytes on in its GOB, bytes 32 on at 256
  (config 32) (field #x20 11 4 1)
  (run)
  (check "a block-linear target" (list (soc-read32 (+ +target+ 16)) (soc-read32 (+ +target+ 28))) '(#xFF010203 #xFF010203)))

(defun test-refusals ()
  (soc-reset)
  (config 31) (slot 34 2 2 4 1 0 2 1)
  (words +source+ #x11223300 #x44556600)
  (field #x90 16 4 1)
  (run)
  (check "a slot of fields is said, and taken as a picture" (second (first (rows))) #xFF332211)
  (field #x90 16 4 0) (field #xD0 11 4 2)
  (run)
  (check "a slot of block kind 2 is left out" (second (first (rows))) #xFF030201)
  (w32 +target+ 7) (field #x20 11 4 2)
  (run)
  (check "an output of it drops the job" (soc-read32 +target+) 7)
  ;; method 4C0h, in words: 400h over EXECUTE's
  (config 31)
  (job #x1300 #x100)
  (check "a method beyond the class is not EXECUTE" (soc-read32 +target+) 7))

(defun test-fault ()
  "the SMMU maps 4 MiB from 8000_0000h for host1x: a command's value beyond them has no memory"
  (soc-reset)
  (w32 #x80110800 #xE0080000)
  (w32 #x7001901C 5) (w32 #x70019020 #xE0080110) (w32 #x70019250 #x80000005) (w32 #x70019010 1)
  (words #x803FFFFC #x00000041 5)                    ; SETCLASS 1 with method 0, its value in the next 4 MiB
  (w32 (channel 0 #x24) 1)
  (w32 (channel 0 #x14) #x803FFFFC) (w32 (channel 0 #x18) 0) (w32 (channel 0 #x20) #x1000)
  (w32 (channel 0 #x24) 7) (w32 (channel 0 #x24) 0)
  (w32 (channel 0 #x18) 8)
  (check "the fault stops the channel, and nothing is taken as the value" (list (syncpt 0) (syncpt 5) (soc-read32 (channel 0 #x24))) '(0 0 1)))

(defun test-vic-pages ()
  "a pitch row goes on in a page that is somewhere else, a block linear one begins and ends inside a sector; a job over,
   no address of the host is left"
  (soc-reset)
  (let ((mc #x70019000) (ptd #x80200000) (pt #x80201000)
        (pa1 #x80305000) (pa2 #x80777000) (bg #xFF010203))
    (flet ((pte (va pa)
             (dev-dma-write32 (+ pt (* 4 (logand (ash va -12) 1023)))
                              (logior #xE0000000 (ash pa -12)))))
      (dotimes (i 1024)
        (dev-dma-write32 (+ ptd (* 4 i)) 0)
        (dev-dma-write32 (+ pt (* 4 i)) 0))
      (dev-dma-write32 (+ ptd (* 4 #x200)) (logior #xF0000000 (ash pt -12)))
      (pte +config+ +config+)
      (pte +target+ pa1)
      (pte (+ +target+ #x1000) pa2)
      (w32 (+ mc #x1C) 1)
      (w32 (+ mc #x20) (logior #xE0000000 (ash ptd -12)))
      (w32 (+ mc #x284) (logior #x80000000 1))
      (w32 (+ mc #x10) 1)
      ;; 16 pixels x 2 rows, pitch 1020 pixels = 4080 bytes: row 1 crosses after 16 bytes.
      (dotimes (i 388) (w32 (+ +config+ (* 4 i)) 0))
      (surface #x20 32 16 2 1020)
      (field #x10 0 3 1) (field #x10 6 10 1023)
      (field #x10 16 10 4) (field #x10 26 6 8) (field #x10 36 10 12)
      (field #x10 80 14 15) (field #x10 112 14 1)
      (setf (aref (tvic-methods *vic*) #x1C2) (ash +config+ -8)
            (aref (tvic-methods *vic*) #x1C8) (ash +target+ -8))
      (dev.soc.tegra::tvic-execute *vic*)
      (check "a pitch row goes on in a page that is somewhere else"
             (loop for x below 16 collect (soc-read32 (if (< x 4) (+ pa1 #xFF0 (* 4 x)) (+ pa2 (* 4 (- x 4))))))
             (loop repeat 16 collect bg))
      ;; A 2-pixel part starts at byte 4 and ends at byte 12 inside the first 16-byte sector.
      (dotimes (i 16) (w32 (+ pa1 (* 4 i)) 0))
      (dotimes (i 388) (w32 (+ +config+ (* 4 i)) 0))
      (surface #x20 32 4 1 16)
      (field #x20 11 4 1)
      (field #x10 0 3 1) (field #x10 6 10 1023)
      (field #x10 16 10 4) (field #x10 26 6 8) (field #x10 36 10 12)
      (field #x10 64 14 1) (field #x10 80 14 2) (field #x10 112 14 0)
      (dev.soc.tegra::tvic-execute *vic*)
      (check "a block linear row begins and ends inside a sector"
             (loop for x below 4 collect (soc-read32 (+ pa1 (* 4 x)))) (list 0 bg bg 0))
      (check "no page is kept after a job"
             (list (count 0 (dev.soc.tegra::tvic-page *vic*)) (count 0 (dev.soc.tegra::tvic-span *vic*))) '(18 18)))))

(test-channels)
(test-vic)
(test-vic-pages)
(test-refusals)
(test-fault)
