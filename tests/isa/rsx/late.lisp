;;;; late.lisp - reports whose counts the card does not have yet, and what the FIFO does behind them: a copy of the
;;;; reports, labels, REF, a notifier and GET reach guest memory in order once the card is done, and the FIFO goes on
;;;; meanwhile. The presenter here has a card that is done when the test says so (after util.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rsx)

(defvar *marks* 0)     ; reports taken
(defvar *sent* 0)      ; of them, submitted to the card
(defvar *done* 0)      ; of them, done by the card
(defvar *waits* 0)     ; times the RSX stood still for the card

(defun publish-done ()
  (let ((n (or (position-if (lambda (i) (and (= (aref *rsx-zpass-kind* i) +rsx-late-report+)
                                             (>= (- (aref *rsx-zpass-value* i) 100) *done*)))
                            (loop for i below *rsx-zpass-n* collect i))
               *rsx-zpass-n*)))
    (when (> n 0) (rsx-late-publish n))))

(defun rsx-event (rsx kind)
  (cond ((= kind +rsx-event-zpass-report+) (rsx-zpass-enqueue rsx (+ 100 *marks*)) (incf *marks*))
        ((= kind +rsx-event-report-send+) (setq *sent* *marks*) (publish-done))
        ((= kind +rsx-event-report-poll+) (publish-done))
        ((and (= kind +rsx-event-report-sync+) (> *rsx-zpass-n* 0)
              (or (= *rsx-report-addr* 0) (rsx-late-meets-p *rsx-report-addr* 16)))
         (incf *waits*)
         (setq *sent* *marks* *done* *marks*)
         (rsx-zpass-publish)))
  nil)

(defconstant +reports+ (+ +labels+ #x1400))
(defconstant +copy+ (+ +io-base+ #x50000))
(defconstant +label+ (+ +labels+ #x40))
(defvar *bad* 0)
(defun want (what got expected)
  (unless (equal got expected) (incf *bad*))
  (format t "~:[WRONG~;ok   ~] ~A: ~S~@[, not ~S~]~%" (equal got expected) what got
          (and (not (equal got expected)) expected)))

(defun start (source)
  "a new RSX at the commands of SOURCE, all of them there"
  (let ((r (new-rsx)) (words (rsx-assemble #x1000 source)))
    (dotimes (i 64)
      (mem-write 32 (+ +reports+ (* 4 i)) #xAAAAAAAA)
      (mem-write 32 (+ +copy+ (* 4 i)) #xBBBBBBBB))
    (mem-write 32 +label+ 0)
    (mem-write 32 (+ +control+ 8) 0)
    (load-commands #x1000 words)
    (set-put (+ #x1000 (* 4 (length words))))
    (setq *marks* 0 *sent* 0 *done* 0 *waits* 0 *rsx-zpass-n* 0 *rsx-late-get-at* 0)
    r))
(defun get-told () (mem-read 32 (+ +control+ 4)))
(defun report-value (i) (mem-read 32 (+ +reports+ (* 16 i) 8)))
(defun copy-value (i) (mem-read 32 (+ +copy+ (* 16 i) 8)))
(defun same-as-reports-p (n)
  (dotimes (i (* 4 n) t)
    (unless (= (mem-read 32 (+ +copy+ (* 4 i))) (mem-read 32 (+ +reports+ (* 4 i)))) (return nil))))

(defun report (i) `(NV4097_GET_REPORT ,(logior (ash 1 24) (* 16 i))))
(defun nops (n) (loop repeat n collect '(NV4097_NO_OPERATION 0)))
(defun copy (bytes)
  `((NV0039_SET_CONTEXT_DMA_BUFFER_IN #x66626660) (NV0039_SET_CONTEXT_DMA_BUFFER_OUT #xFEED0001)
    (NV0039_OFFSET_IN 0) (NV0039_OFFSET_OUT #x50000) (NV0039_PITCH_IN ,bytes) (NV0039_PITCH_OUT ,bytes)
    (NV0039_LINE_LENGTH_IN ,bytes) (NV0039_LINE_COUNT 1) (NV0039_FORMAT #x0101) (NV0039_BUFFER_NOTIFY 0)))
(defparameter *head*
  '((NV4097_SET_CONTEXT_DMA_REPORT #x66626660)
    (NV4097_SET_CONTEXT_DMA_SEMAPHORE #x66606660) (NV4097_SET_SEMAPHORE_OFFSET #x40)
    (NV406E_SET_CONTEXT_DMA_SEMAPHORE #x66606660) (NV406E_SEMAPHORE_OFFSET #x40)))

;; three reports, their copy to main memory and the label that tells of it, then the FIFO goes on
(let ((r (start `(,@*head* ,(report 0) ,(report 1) ,(report 2) ,@(copy 48)
                  (NV4097_BACK_END_WRITE_SEMAPHORE_RELEASE #x00112233) ,@(nops 100)))))
  (rsx-run r 40)
  (want "the FIFO went on, no wait" (list (status-name (rsx-status r)) *waits*) '("limit" 0))
  (want "the card has the reports" *sent* 3)
  (want "none of it is told yet" (list (report-value 0) (copy-value 0) (mem-read 32 +label+)) '(#xAAAAAAAA #xBBBBBBBB 0))
  (want "nor GET" (get-told) #x1000)
  (let ((before (rsx-commands r)))
    (rsx-run r 8)
    (want "the next run begins where this one ended" (list (- (rsx-commands r) before) *marks*) '(8 3)))
  (setq *done* 1)
  (rsx-run r 16)
  (want "one report done, one told" (list (report-value 0) (report-value 1) (copy-value 0) (mem-read 32 +label+))
        '(100 #xAAAAAAAA #xBBBBBBBB 0))
  (setq *done* 3)
  (rsx-run r 16)
  (want "all told, in a run that did not wait" (list (report-value 1) (report-value 2) *waits*) '(101 102 0))
  (want "the copy has the reports" (same-as-reports-p 3) t)
  (want "the label" (mem-read 32 +label+) #x00332211)
  (want "GET goes on" (> (get-told) #x1000) t)
  (rsx-run r 1000)
  (want "idle" (list (status-name (rsx-status r)) (= (get-told) (mem-read 32 +control+)) *waits*) '("idle" t 0)))

;; the FIFO runs dry while they wait: then all is told
(let ((r (start `(,@*head* ,(report 0) ,@(copy 16) (NV406E_SEMAPHORE_RELEASE 7) (NV406E_SET_REFERENCE 9)))))
  (rsx-run r 1000)
  (want "dry: one wait, all told" (list (status-name (rsx-status r)) *waits* (report-value 0) (same-as-reports-p 1)
                                        (mem-read 32 +label+) (mem-read 32 (+ +control+ 8)))
        '("idle" 1 100 t 7 9))
  (want "dry: GET" (= (get-told) (mem-read 32 +control+)) t))

;; the RSX waits for a label that it released itself
(let ((r (start `(,@*head* ,(report 0) (NV406E_SEMAPHORE_RELEASE 7) (NV406E_SEMAPHORE_ACQUIRE 7) ,@(nops 20)))))
  (rsx-run r 12)
  (want "its own label" (list (status-name (rsx-status r)) *waits* (mem-read 32 +label+)) '("limit" 1 7)))
;; and one that it is about to change: the old value is no longer the label's
(let ((r (start `(,@*head* ,(report 0) (NV406E_SEMAPHORE_RELEASE 7) (NV406E_SEMAPHORE_ACQUIRE 0) ,@(nops 20)))))
  (rsx-run r 12)
  (want "its own label, the old value" (status-name (rsx-status r)) "blocked"))

;; a copy of more than reports reads memory as the FIFO left it: it is waited for
(let ((r (start `(,@*head* ,(report 0) ,@(copy 64) ,@(nops 40)))))
  (rsx-run r 20)
  (want "a copy of more than reports" (list (status-name (rsx-status r)) *waits* (same-as-reports-p 4) (copy-value 0))
        '("limit" 1 t 100)))
;; a second copy that reads what the first is yet to write
(let ((r (start `(,@*head* ,(report 0) ,@(copy 16) (NV0039_SET_CONTEXT_DMA_BUFFER_IN #xFEED0001) (NV0039_OFFSET_IN #x50000)
                  (NV0039_OFFSET_OUT #x50080) (NV0039_BUFFER_NOTIFY 0) ,@(nops 40)))))
  (rsx-run r 24)
  (want "a copy of the copy" (list *waits* (copy-value 0) (copy-value 8)) '(1 100 100)))

;; WAIT_FOR_IDLE waits; a notifier waits behind the reports
(let ((r (start `(,@*head* ,(report 0) (NV4097_WAIT_FOR_IDLE 0) ,@(nops 20)))))
  (rsx-run r 8)
  (want "wait for idle" (list *waits* (report-value 0)) '(1 100)))
(let ((r (start `(,@*head* (NV4097_SET_CONTEXT_DMA_NOTIFIES #xFEED0001) ,(report 0) (NV4097_NOTIFY 0) ,@(nops 40)))))
  (mem-write 32 (+ +io-base+ 12) #xCCCCCCCC)
  (rsx-run r 10)
  (want "a notifier behind them" (list *waits* *sent* (mem-read 32 (+ +io-base+ 12))) '(0 1 #xCCCCCCCC))
  (setq *done* 1)
  (rsx-run r 20)
  (want "and told" (list *waits* (report-value 0) (mem-read 32 (+ +io-base+ 12)) (mem-read 32 (+ +io-base+ 8))) '(0 100 0 0)))

;; more signals than the queue holds: none is lost, the last is the last
(let ((r (start `(,@*head* ,(report 0) ,@(loop for i from 1 to 300 collect `(NV406E_SET_REFERENCE ,i)) ,@(nops 40)))))
  (rsx-run r 320)
  (want "a full queue" (list (status-name (rsx-status r)) *waits* (report-value 0) (mem-read 32 (+ +control+ 8))) '("limit" 1 100 300)))

(format t "~D wrong~%" *bad*)
(when (> *bad* 0) (error "rsx_late: ~D wrong" *bad*))
