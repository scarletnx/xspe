;; the words of a list that the front end has read by the time a processor can see what a command did (fifo.lisp,
;; RSX-READ-AHEAD): the PPU writes over them right after, and the old ones run, as many as the console's queue takes.
;; What the RSX waits at is read when it goes on (after util.lisp)

(in-package :isa.rsx)

(defconstant +reg+ #x031C)              ; NV4097_SET_BLEND_COLOR: a value and nothing else happens
(defconstant +new+ #x80000000)          ; what the PPU writes over a value has this bit
(defconstant +far+ #x8000)              ; where a list goes on that jumps or calls

(defun slots (from n) (loop for i below n collect `(NV4097_SET_BLEND_COLOR ,(+ from i))))

(defun place (origin items)
  "ITEMS at IO offset ORIGIN -> the offset behind them"
  (dolist (w (rsx-assemble origin items) origin)
    (mem-write 32 (+ +io-base+ origin) w)
    (incf origin 4)))

(defun write-over (origin n)
  "the PPU writes over the values of the N slots at ORIGIN"
  (dotimes (i n)
    (let ((a (+ +io-base+ origin (* 8 i) 4)))
      (mem-write 32 a (logior (mem-read 32 a) +new+)))))

(defparameter *set-up*
  '((NV406E_SET_CONTEXT_DMA_SEMAPHORE #x66606660 #x20)
    (NV4097_SET_CONTEXT_DMA_SEMAPHORE #x66606660) (NV4097_SET_SEMAPHORE_OFFSET #x10)
    (NV4097_SET_CONTEXT_DMA_REPORT #x66626660)
    (NV3062_SET_CONTEXT_DMA_IMAGE_DESTIN #xFEED0001) (NV3062_SET_COLOR_FORMAT 11 #x10001000)
    (NV3062_SET_OFFSET_DESTIN #x100000)
    (NV308A_POINT 0 #x10001 #x10001)))

(defun begin (&rest commands)
  "a new RSX at COMMANDS after the set-up, all of it run but the last one -> the RSX, the offset behind them"
  (let* ((r (new-rsx)) (items (append *set-up* commands)) (end (place 0 items)))
    (mem-write 32 (+ +control+ 4) 0)
    (set-put end)
    (rsx-run r (- (length items) 1))
    (values r end)))

(defun next-value (r)
  "the value of the next slot; the commands between are run as well"
  (let ((before (aref (rsx-regs r) (ash +reg+ -2))))
    (loop repeat 8 do
      (rsx-run r 1)
      (let ((v (aref (rsx-regs r) (ash +reg+ -2)))) (unless (= v before) (return v))))))

(defun say-values (what r n)
  "run the next N slots: how many are the old ones before the first new one, how many new, and old again (never)"
  (let ((old 0) (new 0) (again 0))
    (dotimes (i n)
      (let ((v (next-value r)))
        (cond ((null v) (format t "~A: no value at slot ~D~%" what i) (return))
              ((logtest v +new+) (incf new))
              ((> new 0) (incf again))
              (t (incf old)))))
    (format t "~A: ~D old, ~D new~:[, ~D OLD AGAIN~;~*~], ~A~%" what old new (= again 0) again (status-name (rsx-status r)))))

(defun behind (what &rest commands)
  "COMMANDS and 600 slots; the PPU writes over the slots once the last of COMMANDS has run"
  (multiple-value-bind (r at) (apply #'begin commands)
    (set-put (place at (slots 1 600)))
    (rsx-run r 1)
    (write-over at 600)
    (say-values what r 600)))

(behind "a back end's semaphore" '(NV4097_BACK_END_WRITE_SEMAPHORE_RELEASE 7))
(behind "a texture read's semaphore" '(NV4097_TEXTURE_READ_SEMAPHORE_RELEASE 7))
(behind "the front end's semaphore" '(NV406E_SEMAPHORE_RELEASE 7))
(behind "the reference" '(NV406E_SET_REFERENCE 7))
(behind "a report" '(NV4097_GET_REPORT #x02000000))
(behind "a word into main memory" '((NV308A_COLOR 0) 7))
;; the queue's handler gets a call, and the driver's area says so
(behind "a buffer queued for a flip" '(GCM_DRIVER_QUEUE 0))
(behind "a word into local memory" '(NV3062_SET_CONTEXT_DMA_IMAGE_DESTIN #xFEED0000) '((NV308A_COLOR 0) 7))
(behind "a word to where no memory is" '(NV3062_SET_CONTEXT_DMA_IMAGE_DESTIN 0) '((NV308A_COLOR 0) 7))
(behind "nothing that a processor sees" '(:nop))

;; a method that no command wrote has nothing behind it: PUT is not looked at, wherever the control registers are
(let ((r (new-rsx)) (looked nil))
  (setf (rsx-control r) #xFFFFFFF0)
  (handler-case (rsx-read-ahead r) (error () (setq looked t)))
  (format t "a method of no command: PUT ~:[not looked at~;LOOKED AT~], ~D words ahead~%" looked (rsa-count (rsx-ahead r))))

;; the queue is filled again at the second release, from where it was
(multiple-value-bind (r at) (begin '(NV406E_SEMAPHORE_RELEASE 7))
  (let* ((second (+ at (* 8 100))) (more (place second '((NV406E_SEMAPHORE_RELEASE 8)))))
    (place at (slots 1 100))
    (set-put (place more (slots 101 600)))
    (rsx-run r 1)
    (write-over at 100)
    (say-values "a release, 100 slots" r 100)
    (rsx-run r 1)
    (write-over more 600)
    (say-values "and a second one" r 600)))

;;; ---- the console's numbers ----------------------------------------------------------------------------
;;; Amberlith's suite rsxfifo, run on a console on 2026-12-28 (1.32.0, 11415e8): a label, a wait that holds the RSX, and
;;; slots. How many words and arguments behind the label had been read, up to the last slot of them

(defconstant +list+ #x40000)            ; where a case's list starts, a multiple of 128
(defconstant +part+ #x60000)            ; and its second part
(defconstant +sink+ #x200000)           ; what the pixels write to
(defparameter *slots* nil)              ; (its number's address, where that lands, the words and arguments up to it), newest first
(defparameter *words* 0)
(defparameter *arguments* 0)

(defun add (at arguments &rest items)
  (let ((end (place at items)))
    (incf *words* (ash (- end at) -2))
    (incf *arguments* arguments)
    end))

(defun pixels (at row n)
  "a row of N pixels at IO offset AT, each a slot"
  (let* ((sink (+ +sink+ (* 1024 row))) (size (logior #x10000 n)) (first (length *slots*)) (words *words*) (arguments *arguments*)
         (end (add at (+ 7 n) '(NV3062_SET_CONTEXT_DMA_IMAGE_DESTIN #xFEED0001) `(NV3062_SET_OFFSET_DESTIN ,sink)
                   '(NV3062_SET_COLOR_FORMAT 11 #x10001000) `(NV308A_POINT 0 ,size ,size)
                   `((NV308A_COLOR 0) ,@(loop for i below n collect (+ first i 1))))))
    (dotimes (i n end)
      (push (list (+ +io-base+ (- end (* 4 (- n i)))) (+ +io-base+ sink (* 4 i)) (+ words 13 i) (+ arguments 8 i)) *slots*))))

(defun labels-at (at empty)
  "180 labels, each a slot, with three more behind it or EMPTY headers"
  (dotimes (i 180 at)
    (let ((offset (* 16 (+ 72 i))))
      (setq at (add at 2 `(NV4097_SET_SEMAPHORE_OFFSET ,offset ,(+ (length *slots*) 1))))
      (push (list (+ +io-base+ (- at 4)) (+ +labels+ offset) *words* *arguments*) *slots*)
      (setq at (if empty
                   (apply #'add at 0 (loop repeat 29 collect '(:nop)))
                   (apply #'add at 6 (loop for k below 3 collect `(NV4097_SET_SEMAPHORE_OFFSET ,(* 16 69) ,k))))))))

(defun console-case (what words arguments shift slots &optional put-first)
  "SLOTS writes the slots at an IO offset -> the offset behind them; the console had read WORDS and ARGUMENTS"
  (let ((r (begin '(:nop))) (list (+ +list+ shift)) (put 0))
    (rsx-run r 10)
    (setq *slots* nil *words* 0 *arguments* 0)
    (let ((at (place list '((NV4097_SET_SEMAPHORE_OFFSET #x400) (NV4097_BACK_END_WRITE_SEMAPHORE_RELEASE 1)))))
      (setq at (add at 2 '(NV406E_SEMAPHORE_OFFSET #x410) '(NV406E_SEMAPHORE_ACQUIRE 1)))
      (mem-write 32 (+ +labels+ #x410) 0)
      (setq put (funcall slots at))
      (mem-write 32 (+ +control+ 4) list)
      (set-put (or put-first put))
      (rsx-run r 2)                     ; the label
      (dolist (s *slots*) (mem-write 32 (first s) (logior (mem-read 32 (first s)) +new+)))
      (set-put put)
      (mem-write 32 (+ +labels+ #x410) 1)
      (rsx-run r 100000))
    (let ((last nil) (lost 0) (again 0) (new nil))
      (dolist (s (reverse *slots*))
        (let ((v (mem-read 32 (second s))) (old (logand (mem-read 32 (first s)) (- +new+ 1))))
          (cond ((= (logand v #x7FFFFFFF) 0) (incf lost))
                ((/= (logandc2 (if (< (second s) +io-base+) (swap-label v) v) +new+) old) (incf lost))
                ((logtest (if (< (second s) +io-base+) (swap-label v) v) +new+) (setq new t))
                (new (incf again))
                (t (setq last s)))))
      (format t "~A: ~D words, ~D arguments~:[ BUT ~D AND ~D ON THE CONSOLE~;, as on the console~*~*~]~:[; ~D lost, ~D old again~;~*~*~], ~A~%"
              what (third last) (fourth last) (and (= (third last) words) (= (fourth last) arguments)) words arguments
              (and (= lost 0) (= again 0)) lost again (status-name (rsx-status r))))))

(defun swap-label (v)
  "a back end's semaphore has bytes 0 and 2 of its value changed over"
  (logior (logand v #xFF00FF00) (ash (logand v #xFF) 16) (logand (ash v -16) #xFF)))

(defun rows (at first count n) (loop for row from first below (+ first count) do (setq at (pixels at row n))) at)

(console-case "pixels" 508 496 0 (lambda (at) (rows at 0 8 240)))
(console-case "labels" 727 484 0 (lambda (at) (labels-at at nil)))
(console-case "a list 32 bytes on" 500 488 32 (lambda (at) (rows at 0 8 240)))
(console-case "a list 100 bytes on" 508 496 100 (lambda (at) (rows at 0 8 240)))
(console-case "past a jump" 609 496 0
              (lambda (at)
                (add (pixels at 0 16) 0 `(:jump ,+part+))
                (rows +part+ 1 59 16)))
(console-case "through a call" 594 485 0
              (lambda (at)
                (let ((behind (add (pixels at 0 16) 0 `(:call ,+part+))))
                  (add (pixels +part+ 1 16) 0 '(:return))
                  (rows behind 2 58 16))))
(console-case "PUT in the middle" 88 71 0 (lambda (at) (rows at 0 60 16)) (+ +list+ 16 16 (* 4 28 3)))
;; empty headers take no place, and still the reading ended: here in 14 of 16 rounds, at 1799 and 2599 words in two
(console-case "labels and empty headers" 1191 78 0 (lambda (at) (labels-at at t)))

;; the way of the list: ten slots, then it goes on elsewhere
(multiple-value-bind (r at) (begin '(NV406E_SEMAPHORE_RELEASE 7))
  (place (place at (slots 1 10)) `((:jump ,+far+)))
  (set-put (place +far+ (slots 11 20)))
  (rsx-run r 1)
  (write-over at 10)
  (write-over +far+ 20)
  (say-values "through a jump" r 30))
(multiple-value-bind (r at) (begin '(NV406E_SEMAPHORE_RELEASE 7))
  (let ((after (place (place at (slots 1 10)) `((:call ,+far+)))))
    (place +far+ (append (slots 11 10) '((:return))))
    (set-put (place after (slots 21 10)))
    (rsx-run r 1)
    (write-over at 10)
    (write-over +far+ 10)
    (write-over after 10)
    (say-values "through a call and its return" r 30)))
(multiple-value-bind (r at) (begin `(:call ,+far+))
  (place +far+ (append '((NV406E_SEMAPHORE_RELEASE 7)) (slots 1 10) '((:return))))
  (set-put (place at (slots 11 10)))
  (rsx-run r 2)
  (write-over (+ +far+ 8) 10)
  (write-over at 10)
  (say-values "from within a called list" r 20))

;; where the RSX stands until the PPU lets it go on, nothing behind is read before
(multiple-value-bind (r at) (begin '(NV406E_SEMAPHORE_RELEASE 7))
  (let ((put (place at (slots 1 5))))
    (set-put put)
    (rsx-run r 1)
    (set-put (place put (slots 6 5)))
    (write-over at 10)
    (say-values "PUT after five slots" r 10)))
(multiple-value-bind (r at) (begin '(NV406E_SEMAPHORE_RELEASE 7))
  (let ((stop (place at (slots 1 5))))
    (set-put (place stop `((:jump ,stop) ,@(slots 6 5))))
    (rsx-run r 1)
    (write-over at 5)
    (say-values "up to a jump to itself" r 5)
    (rsx-run r 10)
    (format t "at the jump: ~A~%" (status-name (rsx-status r)))
    (write-over (+ stop 4) 5)
    (mem-write 32 (+ +io-base+ stop) 0)
    (say-values "once it is written over" r 5)))

;; a call to itself stops it too, and leaves no call open: a call that the PPU writes there is followed
(multiple-value-bind (r at) (begin '(NV406E_SEMAPHORE_RELEASE 7))
  (let* ((stop (place (place at (slots 1 5)) '((NV406E_SEMAPHORE_RELEASE 8)))) (after (place stop `((:call ,stop)))))
    (place +far+ (append (slots 6 10) '((:return))))
    (set-put (place after (slots 16 5)))
    (rsx-run r 1)
    (write-over at 5)
    (say-values "up to a call to itself" r 5)
    (place stop `((:call ,+far+)))
    (rsx-run r 1)
    (write-over +far+ 10)
    (write-over after 5)
    (say-values "through the call written over it" r 15)))

;; an acquire that was read keeps the value that it had
(multiple-value-bind (r at) (begin '(NV406E_SEMAPHORE_RELEASE 7))
  (let ((slots (place at '((NV406E_SEMAPHORE_ACQUIRE 9)))))
    (set-put (place slots (slots 1 5)))
    (rsx-run r 1)
    (mem-write 32 (+ +io-base+ at 4) 10)
    (write-over slots 5)
    (mem-write 32 (+ +labels+ #x20) 10)
    (rsx-run r 1)
    (format t "the acquire of 9, the label 10: ~A~%" (status-name (rsx-status r)))
    (mem-write 32 (+ +labels+ #x20) 9)
    (say-values "the label 9" r 5)))

;; a command longer than the queue: its first arguments are the old ones, the rest is read when it runs
(multiple-value-bind (r at) (begin '(NV406E_SEMAPHORE_RELEASE 7))
  (set-put (place at `((NV4097_SET_TRANSFORM_CONSTANT_LOAD 0) (NV4097_SET_BLEND_COLOR 1)
                       (:ni NV4097_SET_BLEND_COLOR ,@(loop for i below 600 collect (+ i 2))))))
  (rsx-run r 1)
  (dotimes (i 600) (let ((a (+ +io-base+ at 20 (* 4 i)))) (mem-write 32 a (logior (mem-read 32 a) +new+))))
  (rsx-run r 2)
  (rsx-run r 1)
  (format t "a command of 600 arguments: ~A, the last ~X, ~D words ahead~%" (status-name (rsx-status r))
          (aref (rsx-regs r) (ash +reg+ -2)) (rsa-count (rsx-ahead r))))

;; GET put somewhere else: what was read ahead is of no use
(multiple-value-bind (r at) (begin '(NV406E_SEMAPHORE_RELEASE 7))
  (set-put (place at (slots 1 10)))
  (rsx-run r 1)
  (write-over at 10)
  (mem-write 32 (+ +control+ 4) (+ at 8))
  (say-values "GET moved by one slot" r 9))
