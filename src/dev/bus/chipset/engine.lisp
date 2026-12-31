;;;; engine.lisp - the chips of the board being run: their registers, and the memory map and ports those make.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The descriptions (DEFCHIP) are one table of words, *CHIP-TAB*; *CHIP-DIR* has each chip's place in it. A board
;;;; adds its chips (CHIPS-ADD); every function of a PCI device and every bank of index registers gets 256 bytes of
;;;; registers here. A write that changes something runs the chips' rules again (CHIPS-CHANGED).

(in-package :dev.bus.chipset)

(defconstant +chips-max+ 16)
(defconstant +banks-max+ 64)
(defconstant +out-ide0+ 0)
(defconstant +out-ide1+ 1)
(defconstant +out-bios-timer+ 12)       ; 1: the ISA bridge's BIOS timer answers at its base
(defconstant +out-bios-write+ 11)       ; 1: the firmware's chip sees writes ([PIIX3] XBCS, 4Eh bit 2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun run-words (r)
    (list (logior (first r) (ash (second r) 8) (ash (third r) 16) (ash (fourth r) 24)) (or (fifth r) 0)))
  (defun bit-word (b)
    (destructuring-bind (reg bit &optional (fn 0) (card 0)) b
      (if (eq fn :index) (logior reg (ash bit 8) (ash 15 20)) (logior reg (ash bit 8) (ash fn 12) (ash card 20)))))
  (defun bank-words (kind card fn rest runs)
    "a bank: its key, what a register of no run reads, its runs"
    (list* (logior fn (ash card 8) (ash kind 16)) rest (length runs) (mapcan #'run-words runs)))
  (defun chip-words (c)
    (let ((banks nil) (nb 0) (index (list 0)) (rules nil) (nr 0) (outs nil) (no 0))
      (dolist (p (cddr c))
        (destructuring-bind (key v) p
          (ecase key
            (:pci (let ((kind (or (position (first v) *chip-kinds*) (error "DEFCHIP ~S: no kind ~S" (caar c) (first v)))))
                    (dolist (f (cddr v))
                      (setq banks (append banks (bank-words kind (second v) (first f) 0 (rest f))))
                      (incf nb))))
            (:index
             (let ((l (cddr v)) (ldn #xFFFF) (kp 0) (keys nil) (twice 0) (lock 0))
               (loop while (keywordp (car l))
                     do (ecase (car l) (:ldn (setq ldn (second l))) (:key-port (setq kp (second l)))
                          (:keys (setq keys (second l))) (:twice (setq twice 1))
                          (:lock (setq lock (logior #x10000 (ash (second (second l)) 8) (first (second l))))))
                        (setq l (cddr l)))
               (setq index (list 1 (first v) (second v) ldn kp (length keys) twice
                                 (or (first keys) 0) (or (second keys) 0) lock))
               (dolist (b l)
                 (let* ((rest (if (eq (second b) :rest) (third b) #xFF)) (runs (if (eq (second b) :rest) (cdddr b) (cdr b))))
                   (setq banks (append banks (bank-words 255 0 (first b) rest runs)))
                   (incf nb)))))
            (:rows)                      ; *CHIP-ROWS*
            (:ram
             (dolist (r v)
               (unless (eq (fourth r) :complex)
                 (destructuring-bind (rw base size bits truth) r
                   (setq rules (append rules
                                       (list (logior (ash base -12) (ash (ash size -12) 8) (if (eq rw :write) #x10000 0)) (length bits))
                                       (mapcar #'bit-word bits)
                                       (loop for w below (ceiling (ash 1 (length bits)) 32) collect (ldb (byte 32 (* 32 w)) truth))))
                   (incf nr)))))
            (:out
             (dolist (o v)
               (destructuring-bind (name default bits &optional vals) o
                 (when (eq bits :complex) (setq bits nil vals nil))
                 (setq outs (append outs (list (or (position name *chip-outs*) (error "DEFCHIP: no output ~S" name)) default (length bits))
                                    (mapcar #'bit-word bits) (if bits vals nil)))
                 (incf no)))))))
      (append index (list nb) banks (list nr) rules (list no) outs)))
  (defun chip-rows (c)
    "the registers of the RAM rows' ends: their unit, style and number, then up to 8"
    (let ((v (second (assoc :rows (cddr c)))))
      (append (list (if v (logior (second v) (ash (or (position (first v) '(:byte :ext :wide :wide-last)) (error "DEFCHIP: ~S" v)) 8)
                                  (ash (length (cddr v)) 16))
                        0))
              (cddr v) (make-list (- 8 (length (cddr v))) :initial-element 0))))
  (defun chip-image ()
    "(directory . words)"
    (let ((dir nil) (words nil) (n 0))
      (dolist (c (chip-list))
        (push n dir)
        (dolist (w (chip-words c)) (push w words) (incf n)))
      (cons (reverse dir) (reverse words)))))

(defmacro define-chip-tables ()
  (let ((i (chip-image)))
    `(progn
       (declaim (type (simple-array u32 (,(length (car i)))) *chip-dir*) (type (simple-array u32 (,(length (cdr i)))) *chip-tab*))
       (defparameter *chip-dir* (make-array ,(length (car i)) :element-type 'u32 :initial-contents ',(car i)))
       (declaim (type (simple-array u32 (,(* 9 (length (car i))))) *chip-rows*))
       (defparameter *chip-rows* (make-array ,(* 9 (length (car i))) :element-type 'u32
                                                                     :initial-contents ',(mapcan #'chip-rows (chip-list))))
       (defparameter *chip-tab* (make-array ,(length (cdr i)) :element-type 'u32 :initial-contents ',(cdr i))))))
(define-chip-tables)

(defmacro def-u32s (name n) `(progn (declaim (type (simple-array u32 (,n)) ,name))
                                    (defparameter ,name (make-array ,n :element-type 'u32 :initial-element 0))))
(defmacro def-u8s (name n) `(progn (declaim (type (simple-array u8 (,n)) ,name))
                                   (defparameter ,name (make-array ,n :element-type 'u8 :initial-element 0))))
(declaim (type u32 *chips-n* *banks-n*))
(defparameter *chips-n* 0)
(defparameter *banks-n* 0)
(def-u32s *chip-of* 16)                 ; the description of each chip of the board
(def-u32s *chip-rules* 16)              ; where its rules start in *CHIP-TAB*
(def-u32s *chip-ip* 16)                 ; its index register
(def-u32s *chip-keys* 16)               ; how many of its key's bytes came
(def-u32s *chip-open* 16)               ; its index and data ports answer
(def-u32s *chip-second* 16)             ; the next write of the data port is the second one
(def-u32s *bank-chip* 64)
(def-u32s *bank-key* 64)
(def-u32s *bank-runs* 64)
(def-u8s *reg* 16384)
(def-u8s *mask* 16384)
(def-u8s *w1c* 16384)
(def-u32s *ram-map* 8)                  ; 80000h-FFFFFh in pages: four words the CPU reads RAM, four it writes RAM
(def-u32s *out* 13)

(defmacro tab (i) `(aref *chip-tab* ,i))
(defmacro bk-fn (b) `(logand (aref *bank-key* ,b) #xFF))
(defmacro bk-card (b) `(ldb (byte 8 8) (aref *bank-key* ,b)))
(defmacro bk-kind (b) `(ldb (byte 8 16) (aref *bank-key* ,b)))

(defun chips-clear () (setq *chips-n* 0 *banks-n* 0) nil)

(defun chips-add (chip)
  "the board has the chip whose description is CHIP -> 1, or 0 when there is no room for it"
  (declare (type u32 chip))
  (let* ((c *chips-n*) (at (aref *chip-dir* chip)) (p (+ at (if (= (tab at) 1) 10 1))) (nb (tab p)))
    (declare (type u32 c at p nb))
    (when (or (>= c +chips-max+) (> (+ *banks-n* nb) +banks-max+)) (return-from chips-add 0))
    (setq p (+ p 1))
    (dotimes (k nb)
      (let ((b *banks-n*))
        (declare (type u32 b))
        (setf (aref *bank-chip* b) c (aref *bank-key* b) (tab p) (aref *bank-runs* b) p)
        (setq *banks-n* (+ b 1) p (+ p 3 (* 2 (tab (+ p 2)))))))
    (setf (aref *chip-of* c) chip (aref *chip-rules* c) p)
    (setq *chips-n* (+ c 1))
    1))

(defun bank-find (chip kind card fn)
  "the bank of a chip's card and function (KIND 255: its index bank FN), or 255"
  (declare (type u32 chip kind card fn))
  (dotimes (b *banks-n*)
    (when (and (= (aref *bank-chip* b) chip) (= (bk-fn b) fn) (= (bk-card b) card)
               (if (= kind 255) (= (bk-kind b) 255) (/= (bk-kind b) 255)))
      (return-from bank-find b)))
  255)

(defun bits-value (chip p n)
  "the number that the N bits described from word P of the table make"
  (declare (type u32 chip p n))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (k n)
      (let* ((w (tab (+ p k))) (card (ldb (byte 4 20) w)) (fn (ldb (byte 8 12) w)) (b (if (= card 15) 255 (bank-find chip 0 card fn))))
        (declare (type u32 w card fn b))
        (when (= b 255) (setq b (bank-find chip 255 0 fn)))
        (when (and (/= b 255) (logbitp (ldb (byte 3 8) w) (aref *reg* (+ (* 256 b) (logand w #xFF)))))
          (setq v (logior v (ash 1 k))))))
    v))

(defun chips-changed ()
  "the memory map and the outputs the registers now make"
  (dotimes (k 8) (setf (aref *ram-map* k) 0))
  (dotimes (k 13) (setf (aref *out* k) (if (or (< k 2) (= k 11)) 1 0)))
  (dotimes (c *chips-n*)
    (let* ((p (aref *chip-rules* c)) (nr (tab p)) (no 0))
      (declare (type u32 p nr no))
      (setq p (+ p 1))
      (dotimes (k nr)
        (let* ((h (tab p)) (n (tab (+ p 1))) (v (bits-value c (+ p 2) n)) (tr (+ p 2 n)))
          (declare (type u32 h n v tr))
          (when (logbitp (logand v 31) (tab (+ tr (ash v -5))))
            (let ((first (- (logand h #xFF) #x80)) (pages (ldb (byte 8 8) h)) (w (if (logbitp 16 h) 4 0)))
              (declare (type u32 first pages w))
              (dotimes (i pages)
                (let ((g (+ first i)))
                  (declare (type u32 g))
                  (setf (aref *ram-map* (+ w (ash g -5))) (logior (aref *ram-map* (+ w (ash g -5))) (ash 1 (logand g 31))))))))
          (setq p (+ tr (ceiling (ash 1 n) 32)))))
      (setq no (tab p) p (+ p 1))
      (dotimes (k no)
        (let* ((o (tab p)) (n (tab (+ p 2))))
          (declare (type u32 o n))
          (setf (aref *out* o) (if (= n 0) (tab (+ p 1)) (tab (+ p 3 n (bits-value c (+ p 3) n)))))
          (setq p (+ p 3 n (if (= n 0) 0 (ash 1 n))))))))
  nil)

(defun chips-power-on ()
  "every register at its power-on value"
  (dotimes (b *banks-n*)
    (let* ((p (aref *bank-runs* b)) (rest (tab (+ p 1))) (n (tab (+ p 2))) (o (* 256 b)))
      (declare (type u32 p rest n o))
      (dotimes (k 256) (setf (aref *reg* (+ o k)) (wrap 8 rest) (aref *mask* (+ o k)) 0 (aref *w1c* (+ o k)) 0))
      (dotimes (k n)
        (let* ((w (tab (+ p 3 (* 2 k)))) (c (tab (+ p 4 (* 2 k)))) (a (logand w #xFF)))
          (declare (type u32 w c a))
          (loop while (<= a (ldb (byte 8 8) w)) do
            (setf (aref *mask* (+ o a)) (wrap 8 (ash w -16)) (aref *reg* (+ o a)) (wrap 8 (ash w -24))
                  (aref *w1c* (+ o a)) (wrap 8 c))
            (setq a (+ a 1)))))))
  (dotimes (c *chips-n*)
    (setf (aref *chip-ip* c) 0 (aref *chip-keys* c) 0 (aref *chip-second* c) 0
          (aref *chip-open* c) (if (and (= (tab (aref *chip-dir* (aref *chip-of* c))) 1)
                                        (= (tab (+ (aref *chip-dir* (aref *chip-of* c)) 5)) 0))
                                   1 0)))
  (chips-changed)
  nil)

;;; ---- the RAM rows ----

(def-u32s *sockets* 8)                  ; MiB in each pair of rows

(defun power-of-2 (n) (declare (type u32 n)) (ash 1 (- (integer-length n) 1)))

(defun fill-sockets (n mib unit most)
  "MIB of RAM in N sockets as somebody would fill them: the greatest modules first, then halves in what stays empty ([86BOX]
src/mem/spd.c)"
  (declare (type u32 n mib unit most))
  (dotimes (k 8) (setf (aref *sockets* k) 0))
  (dotimes (k n)
    (when (> mib 0)
      (let ((m (power-of-2 (min mib most))))
        (declare (type u32 m))
        (setf (aref *sockets* k) m mib (- mib m)))))
  (when (> mib 0) (return-from fill-sockets nil))
  (loop
    (let ((free n) (big n))
      (declare (type u32 free big))
      (dotimes (k n)
        (when (and (= free n) (= (aref *sockets* k) 0)) (setq free k))
        (when (and (= big n) (> (aref *sockets* k) (* 2 unit))) (setq big k)))
      (when (or (= free n) (= big n)) (return nil))
      (let ((half (ash (aref *sockets* big) -1)) (k free))
        (declare (type u32 half k))
        (setf (aref *sockets* big) half (aref *sockets* free) half)
        ;; the greatest first again
        (loop while (and (> k 0) (< (aref *sockets* (- k 1)) (aref *sockets* k))) do
          (rotatef (aref *sockets* (- k 1)) (aref *sockets* k))
          (setq k (- k 1)))
        (loop while (and (< (+ big 1) n) (< (aref *sockets* big) (aref *sockets* (+ big 1)))) do
          (rotatef (aref *sockets* big) (aref *sockets* (+ big 1)))
          (setq big (+ big 1)))))))

(defun wire (b r v) (declare (type u32 b r) (type u8 v)) (setf (aref *reg* (+ (* 256 b) r)) v (aref *mask* (+ (* 256 b) r)) 0) nil)

(defun chips-wire-rows (mib most)
  "the row registers of the board's chips tell of MIB of RAM, on a board that takes MOST"
  (declare (type u32 mib most))
  (dotimes (c *chips-n*)
    (let* ((p (* 9 (aref *chip-of* c))) (w (aref *chip-rows* p)) (unit (logand w #xFF)) (style (ldb (byte 8 8) w)) (n (ash w -16))
           (b 0) (end 0) (v 0) (r 0))
      (declare (type u32 p w unit style n b end v r))
      (when (> n 0)
        (loop while (/= (aref *bank-chip* b) c) do (setq b (+ b 1)))
        (fill-sockets (max 1 (ash n -1)) mib unit (power-of-2 (max unit (floor most (max 1 (ash n -1))))))
        (dotimes (k n)
          (setq end (+ end (if (< (ash k -1) (ash n -1)) (floor (ash (aref *sockets* (ash k -1)) -1) unit) 0))
                v (if (= style 3) (logand (- end 1) #xFFF) end)
                r (aref *chip-rows* (+ p 1 k)))
          (wire b r (logand v #xFF))
          (cond ((= style 1)
                 (let ((x (+ (aref *chip-rows* (+ p 1)) 8 (ash k -1))))
                   (declare (type u32 x))
                   (wire b x (wrap 8 (if (= (logand k 1) 0)
                                         (logand (ash v -8) 3)
                                         (logior (aref *reg* (+ (* 256 b) x)) (ash (logand (ash v -8) 3) 4)))))))
                ((>= style 2) (wire b (+ r 1) (logand (ash v -8) 15))))))))
  nil)

(defun reg-write (b r v)
  "register R of bank B written V -> 1 when it changed"
  (declare (type u32 b r) (type u8 v))
  (let* ((i (+ (* 256 b) r)) (old (aref *reg* i)) (m (aref *mask* i))
         (new (logand (logior (logand old (logxor m #xFF)) (logand v m)) (logxor (logand v (aref *w1c* i)) #xFF))))
    (declare (type u32 i) (type u8 old m new))
    (setf (aref *reg* i) new)
    (if (= old new) 0 1)))

;;; ---- what the board asks ----

(defun chips-ram-p (pa write)
  "does the CPU's read (WRITE 0) or write (1) of PA, 80000h to FFFFFh, go to RAM?"
  (declare (type u32 pa write))
  (let ((g (- (ash pa -12) #x80)))
    (declare (type u32 g))
    (logbitp (logand g 31) (aref *ram-map* (+ (* 4 write) (ash g -5))))))

(defun chips-out (o) (declare (type u32 o)) (aref *out* o))

(defun chips-smram-at (pa smm)
  "is PA in the window that shows SMRAM now, SMM 1 in system management mode?"
  (declare (type u32 pa smm))
  (and (/= (aref *out* 6) 0) (or (= smm 1) (/= (aref *out* 10) 0))
       (>= pa (aref *out* 7)) (< pa (+ (aref *out* 7) (aref *out* 9)))))
(defun chips-smram-to (pa) (declare (type u32 pa)) (+ (- pa (aref *out* 7)) (aref *out* 8)))

;;; ---- PCI ----

(defun chips-card (kind nth)
  "chip + 256 card of the NTH device of KIND on the board, or FFFFFFFFh"
  (declare (type u32 kind nth))
  (let ((seen 0) (last #xFFFFFFFF))
    (declare (type u32 seen last))
    (dotimes (b *banks-n*)
      (let ((id (+ (aref *bank-chip* b) (* 256 (bk-card b)))))
        (declare (type u32 id))
        (when (and (= (bk-kind b) kind) (/= id last))
          (when (= seen nth) (return-from chips-card id))
          (setq seen (+ seen 1) last id))))
    #xFFFFFFFF))

(defun chips-pci-bank (kind nth fn)
  (declare (type u32 kind nth fn))
  (let ((id (chips-card kind nth)))
    (declare (type u32 id))
    (if (= id #xFFFFFFFF) 255 (bank-find (logand id #xFF) 0 (ash id -8) fn))))

(defun chips-pci-present-p (kind nth fn) (declare (type u32 kind nth fn)) (/= (chips-pci-bank kind nth fn) 255))

(defun chips-pci-read (kind nth fn reg)
  "the aligned word at REG of the configuration space"
  (declare (type u32 kind nth fn reg))
  (let ((b (chips-pci-bank kind nth fn)) (v 0))
    (declare (type u32 b v))
    (if (= b 255)
        #xFFFFFFFF
        (progn (dotimes (k 4) (setq v (logior v (ash (aref *reg* (+ (* 256 b) (logand reg #xFC) k)) (* 8 k))))) v))))

(defun chips-pci-write (kind nth fn reg v mask)
  (declare (type u32 kind nth fn reg v mask))
  (let ((b (chips-pci-bank kind nth fn)) (changed 0))
    (declare (type u32 b changed))
    (unless (= b 255)
      (dotimes (k 4)
        (when (logbitp (* 8 k) mask)
          (setq changed (logior changed (reg-write b (+ (logand reg #xFC) k) (ldb (byte 8 (* 8 k)) v))))))
      (when (= changed 1) (chips-changed))))
  nil)

(defun chips-pci-reg (kind fn reg)
  "a byte of the first device of KIND, 0 with none"
  (declare (type u32 kind fn reg))
  (let ((b (chips-pci-bank kind 0 fn)))
    (declare (type u32 b))
    (if (= b 255) 0 (aref *reg* (+ (* 256 b) reg)))))
(defun chips-set-reg (kind fn reg v)
  "a register the board wires (a RAM size detected)"
  (declare (type u32 kind fn reg) (type u8 v))
  (let ((b (chips-pci-bank kind 0 fn)))
    (declare (type u32 b))
    (unless (= b 255) (setf (aref *reg* (+ (* 256 b) reg)) v (aref *mask* (+ (* 256 b) reg)) 0)))
  nil)

;;; ---- index and data ports ----

(defmacro ix (c k) `(tab (+ (aref *chip-dir* (aref *chip-of* ,c)) ,k)))   ; the words of :INDEX

(defun chips-port-owner (port)
  "the chip that answers PORT, or 255"
  (declare (type u32 port))
  (dotimes (c *chips-n*)
    (when (and (= (ix c 0) 1)
               (or (and (= (aref *chip-open* c) 1) (or (= port (ix c 1)) (= port (ix c 2))))
                   (and (/= (ix c 5) 0) (= port (ix c 4)))))
      (return-from chips-port-owner c)))
  255)
(defun chips-port-p (port) (declare (type u32 port)) (/= (chips-port-owner port) 255))

(defun index-bank (c r)
  "the bank register R of chip C is in: the logical device's from 30h on, else the first"
  (declare (type u32 c r))
  (let ((ldn (ix c 3)))
    (declare (type u32 ldn))
    (if (or (= ldn #xFFFF) (< r #x30))
        (bank-find c 255 0 0)
        (bank-find c 255 0 (aref *reg* (+ (* 256 (bank-find c 255 0 0)) ldn))))))

(defun chips-port-read (port)
  (declare (type u32 port))
  (let ((c (chips-port-owner port)))
    (declare (type u32 c))
    (cond ((= c 255) #xFF)
          ((and (= port (ix c 2)) (= (aref *chip-open* c) 1))
           (let ((b (index-bank c (aref *chip-ip* c))))
             (declare (type u32 b))
             (setf (aref *chip-second* c) 0)
             (if (= b 255) #xFF (aref *reg* (+ (* 256 b) (aref *chip-ip* c))))))
          ((and (= port (ix c 1)) (= (aref *chip-open* c) 1)) (aref *chip-ip* c))
          (t #xFF))))

(defun index-write (c v)
  "the data port of chip C written V"
  (declare (type u32 c) (type u8 v))
  (let* ((r (aref *chip-ip* c)) (b (index-bank c r)))
    (declare (type u32 r b))
    (when (and (= (ix c 6) 1) (= (aref *chip-second* c) 0))
      (setf (aref *chip-second* c) 1)
      (return-from index-write nil))
    (setf (aref *chip-second* c) 0)
    ;; the lock: 10000h + 100h value + register
    (when (and (/= (ix c 9) 0) (/= r (logand (ix c 9) #xFF))
               (/= (aref *reg* (+ (* 256 (bank-find c 255 0 0)) (logand (ix c 9) #xFF))) (ldb (byte 8 8) (ix c 9))))
      (return-from index-write nil))
    (cond ((and (/= (ix c 3) #xFFFF) (= r (ix c 3)))
           (setf (aref *reg* (+ (* 256 (bank-find c 255 0 0)) r)) v))
          ((/= b 255) (when (= (reg-write b r v) 1) (chips-changed)))))
  nil)

(defun chips-port-write (port v)
  (declare (type u32 port) (type u8 v))
  (let ((c (chips-port-owner port)))
    (declare (type u32 c))
    (unless (= c 255)
      (cond
        ((and (/= (ix c 5) 0) (= (aref *chip-open* c) 0))
         ;; the key: its bytes in a row
         (let ((k (aref *chip-keys* c)))
           (declare (type u32 k))
           (setf (aref *chip-keys* c) (cond ((= v (ix c (+ 7 k))) (+ k 1)) ((= v (ix c 7)) 1) (t 0)))
           (when (= (aref *chip-keys* c) (ix c 5)) (setf (aref *chip-open* c) 1 (aref *chip-keys* c) 0))))
        ((and (/= (ix c 5) 0) (= v #xAA) (= port (ix c 1)) (/= (ix c 7) #xAA)) (setf (aref *chip-open* c) 0))
        ((and (/= (ix c 5) 0) (= v #x55) (= port (ix c 1)) (= (ix c 7) #xAA)) (setf (aref *chip-open* c) 0))
        ((= port (ix c 1)) (setf (aref *chip-ip* c) v (aref *chip-second* c) 0))
        ((= port (ix c 2)) (index-write c v)))))
  nil)
