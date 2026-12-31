;;;; facts.lisp - what this build's PCs are, from their rows (models.lisp): PC-HAS, PC-VALUE and the run-time tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (pc-has :pci) and (pc-value :ram-max) are constants when every PC of the build agrees, so a build of one PC
;;;; has no choice left at run time; else they look the PC (*PC*) up in a table.

(in-package :sys.pc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *pc-feature-names*
    '(;; the board's class
      :qemu            ; an emulator's PC: fw_cfg, a standard VGA, 32-bit firmware at the top of 4 GiB
      :board           ; a real board: firmware files of --roms, its chipset as src/dev/bus/chipset has it
      :xt              ; PC/XT I/O map: one 8259A, 8255 at 60h-63h, no RTC of its own
      :ps2-kbc         ; the keyboard controller has a mouse's port too: commands A7h-A9h, D3h, D4h
      :at              ; PC/AT I/O map: two 8259As, 8042 at 60h/64h, MC146818 at 70h/71h
      ;; the emulated PC's parts
      :pci :i440fx :piix3 :apic :acpi :fwcfg :vga :pflash :xen-platform :isa-only
      ;; parts of real boards
      :chipset :superio :fdc :ide-pri :ide-sec :uart :lpt :port-92 :rtc
      :kbc :flash :cga :mda :pc-switches :xt-switches :xt-clone :xt-portc)
    "every feature a row or a device can give")
  (defvar *pc-keys*
    '((:pci-hole #xE0000000) (:ram-min 0) (:ram-max 0) (:ram-step 1) (:ram-default 0) (:nvram 128)
      (:vga-devfn 0) (:ide-devfn 0) (:pm-devfn 0) (:kbc-p1 #xFF) (:gpio #xFFFFFFFF) (:gpio-acpi #xFFFFFFFF)
      (:address-bits 32) (:ticks-per-insn 1) (:ticks-per-port 0) (:ticks-div8 0) (:ticks-div16 0)
      (:flash-part 0) (:flash-inv 0) (:hwmon 0)
      (:strap-port 0) (:strap-reset 0) (:strap-and 0) (:strap-or 0) (:kbc-maker 0) (:kbc-revision 0))
    "the numbers a row has (KiB for RAM), with their defaults")

  (defvar *pc-socket-models*
    '(;; NEC's V20 and V30, which go in an 8088's or 8086's socket, run the 80186's instructions
      (:8088 :i8086 :i80186) (:80c88 :i8086 :i80186) (:8086 :i8086 :i80186) (:8086-mazovia :i8086 :i80186)
      (:8086-vtech :i8086 :i80186) (:8088-europc :i8086 :i80186) (:8088-vtech :i8086 :i80186) (:186 :i80186) (:286 :i286) (:386sx :i386) (:386dx :i386) (:386dx-deskpro386 :i386)
      (:386ex :i386) (:m6117 :i386) (:386slc-ibm :i386) (:486slc-ibm :i486) (:486dlc :i486) (:486bl :i486)
      (:socket1 :i486) (:socket2 :i486) (:socket3 :i486) (:socket3-pc330 :i486) (:stpc :i486)
      (:socket4 :i586) (:socket5-7 :i586) (:gxm :i586) (:socket8 :i686) (:slot1 :pentium2) (:slot2 :pentium2)
      (:socket370 :pentium2) (:any nil))
    "a socket and the CPU models of src/isa/x86/ia32 that go in it (:any takes every model)")

  (defun row-real-p (row) (not (member :qemu (row-prop row :features))))

  (defun row-devices (row)
    "every device on ROW's board, each as (NAME OPTION..)"
    (loop for d in (append (when (row-prop row :kbc) (list (row-prop row :kbc)))
                           (loop for k in '(:video :sound :net :ide :scsi)
                                 when (row-prop row k) collect (row-prop row k))
                           (row-prop row :devices))
          collect (if (listp d) d (list d))))

  (defun device-facts (dev)
    "the facts device form DEV = (NAME OPTION..) gives, or NIL when nothing here knows it"
    (or (gethash (car dev) *pc-device-facts*)
        (and (dev.bus.chipset:chip-known-p dev) '(:known t :features (:chipset)))))

  (defun row-chips (row)
    "the descriptions (their places) of ROW's chips that are registers"
    (loop for d in (row-devices row) for i = (dev.bus.chipset:chip-index d) when i collect i))

  (defun row-flag-p (row &rest flags) (some (lambda (f) (member f (row-prop row :flags))) flags))

  (defvar *port-92-chips*
    '(:acc2036 :acc2168 :ali1429 :ali1429g :cs4031 :ct-82c100 :headland-gc10x :headland-gc113 :headland-ht18b
      :headland-ht18c :opti283 :opti291 :opti493 :opti495slc :opti495sx :opti498 :opti499 :opti802g :opti895
      :scat :scat-4 :scat-sx :sis-85c401 :sis-85c460 :sis-85c461 :sis-85c471 :via-vt82c49x :vl82c480 :vl82c486
      :vlsi-scamp :wd76c10)
    "the ISA and VLB chipsets that have port 92h themselves; a PCI board's bridge to ISA always does ([86BOX] src/chipset)")
  (defun row-port-92-p (row)
    (or (row-prop row :pci-slots)
        (some (lambda (d) (member (if (consp d) (car d) d) *port-92-chips*)) (row-prop row :devices))))

  (defun row-class-features (row)
    (when (row-real-p row)
      (append '(:board)
              (if (member (row-prop row :type) '(:8088 :8086 :186)) '(:xt) '(:at :rtc))
              (when (row-prop row :pci-slots) '(:pci))
              (when (row-port-92-p row) '(:port-92))
              (when (or (member :ps2-ports (row-prop row :bus)) (row-flag-p row :ps2-kbc)) '(:ps2-kbc))
              (when (row-flag-p row :ide-pri :ide-internal) '(:ide-pri))
              (when (row-flag-p row :ide-sec) '(:ide-sec)))))

  (defun row-features (row)
    (let ((l (append (row-prop row :features) (row-class-features row)
                     (loop for d in (row-devices row) append (getf (device-facts d) :features)))))
      (dolist (f l) (unless (member f *pc-feature-names*) (error "PC ~A: no feature ~S (facts.lisp)" (car row) f)))
      (remove-duplicates l)))

  (defun row-ram-default (row)
    "a size every program of the class knows: 640 KiB, 4, 16 or 64 MiB, in the row's limits and steps"
    (destructuring-bind (lo hi step) (row-prop row :ram)
      (let ((want (case (row-prop row :type) ((:8088 :8086 :186) 640) ((:286 :386sx) 2048)
                    ((:386dx :386ex :m6117 :486slc :386dx-486) 4096)
                    ((:socket1 :socket2 :socket3 :socket3-pci :stpc :misc) 16384) (t 32768))))
        (max lo (min hi (+ lo (* step (floor (max 0 (- want lo)) (max step 1)))))))))

  (defun row-address-bits (row)
    (case (row-prop row :type) ((:8088 :8086 :186) 20) ((:286 :386sx :m6117 :486slc) 24) (:386ex 26) (t 32)))

  (defun row-clock (row)
    "the clock a board starts with, in Hz: its slowest, 8 MHz where the row has none"
    (or (find-if (lambda (c) (> c 0)) (row-prop row :clock)) 8000000))

  (defun row-ticks (row)
    "100 MHz ticks an instruction takes, about: clocks an instruction by class, a mean over its published timings and
     the wait states of its boards *(unverified)*"
    (let ((k (case (row-prop row :type) (:286 5) ((:386sx :386ex :m6117) 6) ((:386dx :386dx-486 :486slc) 5)
               ((:socket1 :socket2 :socket3 :socket3-pci :stpc) 2) (t 0))))
      (cond ((member (row-prop row :type) '(:8088 :8086 :186)) 200)
            ((= k 0) 2)
            (t (max 2 (round (* k 100000000) (row-clock row)))))))

  (defun row-div-ticks (row word)
    "what DIV by a byte or a WORD takes beyond a mean instruction: 14 and 22 clocks on the 80286 and Intel386, 16 and 24
     on the i486, 17 and 25 on the Pentium ([I486PRM], [I386PRM] *(unverified)*). Firmware times a loop of each to learn the CPU's clock"
    (let ((k (case (row-prop row :type) ((:286 :386sx :386ex :m6117 :386dx :386dx-486 :486slc) (if word 22 14))
               ((:socket1 :socket2 :socket3 :socket3-pci :stpc) (if word 24 16)) (t (if word 25 17)))))
      (if (= k 0) 0 (max 0 (- (round (* k 100000000) (row-clock row)) (row-ticks row))))))

  (defun row-port-ticks (row)
    "what a byte of an ISA port takes beyond its instruction: 8 clocks of the bus, which is no faster than 8 MHz
     ([IBMAT]: 6 clocks a byte's cycle, and the recovery *(unverified)*)"
    (if (member (row-prop row :type) '(:8088 :8086 :186)) 0 (round 800000000 (min 8000000 (row-clock row)))))

  (defvar *kbc-makers* '((:kbc-ven-generic)
                         (:kbc-ven-ami :kbc-ven-ami-trigem :kbc-ven-ali :kbc-ven-sis :kbc-ven-umc) (:kbc-ven-award) (:kbc-ven-phoenix)
                         (:kbc-ven-holtek) (:kbc-ven-via) (:kbc-ven-chips) (:kbc-ven-quadtel) (:kbc-ven-olivetti)
                         (:kbc-ven-acer)))
  (defvar *chip-kbcs*
    '((:pc87306 (:pcx730x-phoenix-42 :kbc-ven-phoenix #x13700) (:pcx730x-phoenix-42i :kbc-ven-phoenix #x41600) (t :kbc-ven-ami #x3500))
      (:pc87307 (:pcx730x-phoenix-42 :kbc-ven-phoenix #x13700) (:pcx730x-phoenix-42i :kbc-ven-phoenix #x41600) (t :kbc-ven-ami #x3500))
      (:pc87309 (:pcx730x-phoenix-42 :kbc-ven-phoenix #x13700) (:pcx730x-phoenix-42i :kbc-ven-phoenix #x41600) (t :kbc-ven-ami #x3500))
      (:pc97317 (:pcx730x-phoenix-42 :kbc-ven-phoenix #x13700) (:pcx730x-phoenix-42i :kbc-ven-phoenix #x41600) (t :kbc-ven-ami #x3500))
      (:fdc37c67x (:fdc37xxx2 :kbc-ven-ami #x3500) (:fdc37xxx5 :kbc-ven-phoenix #x13800) (:fdc37xxx7 :kbc-ven-phoenix #x41600) (t :kbc-ven-generic))
      (:fdc37c93x (:fdc37xxx2 :kbc-ven-ami #x3500) (:fdc37xxx5 :kbc-ven-phoenix #x13800) (:fdc37xxx7 :kbc-ven-phoenix #x41600) (t :kbc-ven-generic))
      (:fdc37mx0x (:fdc37xxx2 :kbc-ven-ami #x3500) (:fdc37xxx5 :kbc-ven-phoenix #x13800) (:fdc37xxx7 :kbc-ven-phoenix #x41600) (t :kbc-ven-generic))
      (:w83977 (:w83977-ami :kbc-ven-ami #x4800) (:w83977-phoenix :kbc-ven-phoenix #x41900))
      (:it8661f (t :kbc-ven-ami #x4800)) (:it8671f (t :kbc-ven-ami #x4800)) (:vl82c113 (t :kbc-ven-generic))
      (:ali1489 (t :kbc-ven-ali #x4600)) (:ali1543 (t :kbc-ven-ali #x4600)) (:ali1543c (t :kbc-ven-ali #x4600))
      (:sis-530 (t :kbc-ven-sis #x4800)) (:sis-5571 (t :kbc-ven-sis #x4800)) (:sis-5581 (t :kbc-ven-sis #x4800))
      (:sis-5591-1997 (t :kbc-ven-sis #x4800)) (:sis-5600 (t :kbc-ven-sis #x4800)) (:sis-620 (t :kbc-ven-sis #x4800))
      (:umc-8886af (t :kbc-ven-umc #x4800)) (:umc-8886bf (t :kbc-ven-umc #x4800)) (:umc-8886f (t :kbc-ven-umc #x4800))
      (:ut85c50x (t :kbc-ven-ami #x4600))
      (:via-vt82c586b (:via-pipc-no-kbc) (t :kbc-ven-via #x444600)) (:via-vt82c596a (:via-pipc-no-kbc) (t :kbc-ven-via #x434600))
      (:via-vt82c596b (:via-pipc-no-kbc) (t :kbc-ven-via #x444600))
      (:via-vt82c686a (:via-pipc-no-kbc) (t :kbc-ven-via #x454600)) (:via-vt82c686b (:via-pipc-no-kbc) (t :kbc-ven-via #x454600)))
    "the chips with a keyboard controller inside, whose firmware it runs by the chip's option (T: any), as 86Box's models
     have them ([86BOX] src/sio, src/chipset); an option alone means none")

  (defun row-kbc (row)
    "ROW's keyboard controller: the board's own, or the one inside a chip of the board"
    (or (row-prop row :kbc)
        (some (lambda (d)
                (let ((e (find-if (lambda (o) (or (eq (car o) t) (member (car o) (cdr d)))) (cdr (assoc (car d) *chip-kbcs*)))))
                  (and (cdr e) (cons :kbc-at (cdr e)))))
              (row-devices row))))

  (defun row-kbc-maker (row)
    "whose firmware the keyboard controller has: a place in *KBC-MAKERS*, 0 for the others"
    (let ((k (row-kbc row)))
      (or (and (consp k) (position-if (lambda (m) (intersection m k)) *kbc-makers*)) 0)))

  (defun row-value (row key)
    (let ((own (getf (cddr row) key :none)))
      (cond ((not (assoc key *pc-keys*)) (error "no PC key ~S (facts.lisp)" key))
            ((not (eq own :none)) own)
            ((and (row-prop row :ram) (position key '(:ram-min :ram-max :ram-step)))
             (nth (position key '(:ram-min :ram-max :ram-step)) (row-prop row :ram)))
            ((and (row-real-p row) (eq key :ram-default)) (row-ram-default row))
            ((and (row-real-p row) (eq key :address-bits)) (row-address-bits row))
            ((and (row-real-p row) (eq key :ticks-per-insn)) (row-ticks row))
            ((and (row-real-p row) (eq key :ticks-per-port)) (row-port-ticks row))
            ((and (row-real-p row) (eq key :ticks-div8)) (row-div-ticks row nil))
            ((and (row-real-p row) (eq key :ticks-div16)) (row-div-ticks row t))
            ((and (row-kbc row) (eq key :kbc-maker)) (row-kbc-maker row))
            ((and (row-kbc row) (eq key :kbc-revision))
             (or (find-if #'integerp (let ((k (row-kbc row))) (if (consp k) k nil))) 0))
            (t (dolist (d (row-devices row) (second (assoc key *pc-keys*)))
                 (let ((v (getf (device-facts d) key :none)))
                   (unless (eq v :none) (return v))))))))

  (defun form-name (x)
    (typecase x
      (string x) (symbol (string-downcase (symbol-name x))) (integer (format nil "~(~X~)h" x))
      (cons (format nil "~{~A~^/~}" (mapcar #'form-name x)))
      (t (format nil "~A" x))))

  (defun row-missing (row)
    "the names of ROW's devices no file here describes, in the board's order"
    (when (row-real-p row)
      (append
       (loop for d in (row-devices row) for f = (device-facts d)
             when (or (null f) (getf f :missing)) collect (or (getf f :missing) (form-name (car d))))
       (when (and (row-flag-p row :video :video-only) (not (row-prop row :video))) '("on-board-video"))
       (unless (or (row-kbc row) (some (lambda (d) (member :kbc (getf (device-facts d) :features))) (row-devices row)))
         '("keyboard-controller"))
       (when (every (lambda (rom) (null (cddr rom))) (row-prop row :bios)) '("firmware files")))))

  (defun build-cpu-model () (intern (string-upcase (symbol-name (isa.i386::i386-model))) :keyword))

  (defun row-cpus (row)
    "the CPU models ROW's sockets take, or :ANY"
    (let ((l (loop for s in (row-prop row :cpu)
                   for e = (assoc s *pc-socket-models*)
                   do (unless e (error "PC ~A: no socket ~S (facts.lisp)" (car row) s))
                   append (or (cdr e) (list :any)))))
      (when (equal l '(nil)) (setq l '(:any)))
      (if (or (member nil l) (member :any l)) :any (remove-duplicates l))))

  ;; the build's text and tables
  (defvar *pc-tables* nil)
  (defun pc-tables ()
    "(:text bytes :str ids :rom r :ver v :slot s :row rows), made once"
    (or *pc-tables*
        (let ((bytes nil) (n 0) (ids (make-hash-table :test 'equal)) (strs nil) (sn 0)
              (roms nil) (rn 0) (vers nil) (vn 0) (slots nil) (ln 0) (rows nil) (chips nil) (cn 0))
          (labels ((str (s)
                     (or (gethash s ids)
                         (progn (loop for c across s do (push (min 126 (char-code c)) bytes))
                                (push n strs) (push (length s) strs)
                                (incf n (length s)) (incf sn)
                                (setf (gethash s ids) (- sn 1))))))
            (str "")
            (dolist (row (pc-rows))
              (let ((v0 vn) (l0 ln) (c0 cn) (missing (row-missing row)) (cpus (row-cpus row)))
                (dolist (b (row-prop row :bios))
                  (let ((r0 rn))
                    (dolist (f (cddr b))
                      (destructuring-bind (mode &rest r) f
                        (let* ((intel (member mode '(:intel :intel-inverted)))
                               (size (if intel (first r) (second r)))
                               (addr (if intel (- #x100000 size) (first r)))
                               (r (if intel (cdr r) (cddr r)))
                               (at (if (eq (car r) :at) (second r) 0))
                               (files (if (eq (car r) :at) (cddr r) r)))
                          (dolist (x (list (position mode *pc-rom-modes*) addr size at (length files)
                                           (str (or (nth 0 files) "")) (str (or (nth 1 files) ""))
                                           (str (or (nth 2 files) "")) (str (or (nth 3 files) ""))))
                            (push x roms))
                          (incf rn))))
                    (dolist (x (list (str (or (first b) "")) (str (or (second b) "")) r0 (- rn r0))) (push x vers))
                    (incf vn)))
                (dolist (s (row-prop row :pci-slots))
                  (destructuring-bind (dev kind &optional (a 0) (b 0) (c 0) (d 0)) s
                    (push (logior dev (ash (pci-slot-kind kind) 8)) slots)
                    (push (logior (logand a #xFF) (ash (logand b #xFF) 8)
                                  (ash (logand c #xFF) 16) (ash (logand d #xFF) 24))
                          slots)
                    (incf ln)))
                (dolist (c (row-chips row)) (push c chips) (incf cn))
                (dolist (x (list (str (first row)) (str (second row)) (str (format nil "~{~A~^ ~}" missing))
                                 (str (if (eq cpus :any) "" (format nil "~{~(~A~)~^ ~}" cpus)))
                                 (if (or (eq cpus :any) (member (build-cpu-model) cpus)) 1 0)
                                 (str (form-name (row-prop row :type))) (str (form-name (row-prop row :chipset)))
                                 v0 (- vn v0) l0 (- ln l0) (length missing) c0 (- cn c0)))
                  (push x rows))))
            (setq *pc-tables* (list :text (or (reverse bytes) '(0)) :str (reverse strs) :rom (or (reverse roms) '(0))
                                    :ver (or (reverse vers) '(0)) :slot (or (reverse slots) '(0)) :row (reverse rows)
                                    :chip (or (reverse chips) '(0))))))))

  (defvar *pc-rom-modes*
    '(:linear :linearr :aux-linear :linear-inverted :interleaved :interleavedr :aux-interleaved :quad :intel :intel-inverted))
  (defun pci-slot-kind (k) (or (position k dev.bus.chipset::*chip-kinds*) (error "no PCI slot kind ~S (facts.lisp)" k)))

  (defun feature-words ()
    (loop for row in (pc-rows) for l = (row-features row)
          append (loop for w below (ceiling (length *pc-feature-names*) 32)
                       collect (loop for b below 32 for f = (nth (+ (* w 32) b) *pc-feature-names*)
                                     sum (if (and f (member f l)) (ash 1 b) 0)))))
  (defun key-words ()
    (loop for row in (pc-rows) append (loop for (k) in *pc-keys* collect (row-value row k)))))

(declaim (type u32 *pc*))
(defparameter *pc* 0)                   ; the PC being run: its place among the build's rows

(defmacro def-pc-table (name type list)
  (let ((l (eval list)))
    `(progn (declaim (type (simple-array ,type (,(length l))) ,name))
            (defparameter ,name (make-array ,(length l) :element-type ',type :initial-contents ',l)))))

(def-pc-table *pc-text* u8 (getf (pc-tables) :text))
(def-pc-table *pc-str* u32 (getf (pc-tables) :str))
(def-pc-table *pc-rom* u32 (getf (pc-tables) :rom))
(def-pc-table *pc-ver* u32 (getf (pc-tables) :ver))
(def-pc-table *pc-slot* u32 (getf (pc-tables) :slot))
(def-pc-table *pc-chip* u32 (getf (pc-tables) :chip))
(def-pc-table *pc-row* u32 (getf (pc-tables) :row))
(def-pc-table *pc-feature-words* u32 (feature-words))
(def-pc-table *pc-key-words* u32 (key-words))

(defmacro pc-count () (length (pc-rows)))
(defmacro pc-row-field (field &optional (row '*pc*))
  "a column of *PC-ROW*: strings are ids of *PC-STR*"
  (let ((l '(:id :name :missing :cpus :cpu-ok :type :chipset :ver :vers :slot :slots :missing-n :chip :chips)))
    `(aref *pc-row* (+ (* ,row ,(length l)) ,(or (position field l) (error "no row field ~S" field))))))

(defmacro pc-has (feature)
  "true when the PC being run has FEATURE: a constant when every PC of the build agrees"
  (let* ((rows (pc-rows)) (i (or (position feature *pc-feature-names*) (error "no PC feature ~S (facts.lisp)" feature)))
         (n (count-if (lambda (r) (member feature (row-features r))) rows)))
    (cond ((= n 0) nil)
          ((= n (length rows)) t)
          (t `(logbitp ,(mod i 32) (aref *pc-feature-words*
                                         (+ (* *pc* ,(ceiling (length *pc-feature-names*) 32)) ,(floor i 32))))))))

(defmacro pc-value (key)
  "the PC's number KEY (*PC-KEYS*): a constant when every PC of the build agrees"
  (let ((l (mapcar (lambda (r) (row-value r key)) (pc-rows))))
    (if (every (lambda (v) (eql v (car l))) l)
        (car l)
        `(aref *pc-key-words* (+ (* *pc* ,(length *pc-keys*)) ,(position key *pc-keys* :key #'car))))))

;;; ---- text of the tables ----

(defun str-ea (s)
  "string S of *PC-STR*, copied to staging memory (0 terminated)"
  (declare (type u32 s))
  (let* ((o (aref *pc-str* (* 2 s))) (n (aref *pc-str* (+ (* 2 s) 1))) (ea (stage-alloc (+ n 1))))
    (declare (type u32 o n ea))
    (dotimes (k n) (mem-write 8 (+ ea k) (aref *pc-text* (+ o k))))
    (mem-write 8 (+ ea n) 0)
    ea))
(defun str-len (s) (declare (type u32 s)) (aref *pc-str* (+ (* 2 s) 1)))

(defun str-put (s)
  (declare (type u32 s))
  (let ((o (aref *pc-str* (* 2 s))))
    (declare (type u32 o))
    (dotimes (k (str-len s)) (host-write-char (aref *pc-text* (+ o k)))))
  nil)

(defun str-is (s ea n)
  "true when string S is the N bytes at EA"
  (declare (type u32 s ea n))
  (let ((o (aref *pc-str* (* 2 s))))
    (declare (type u32 o))
    (unless (= n (str-len s)) (return-from str-is nil))
    (dotimes (k n) (unless (= (mem-read 8 (+ ea k)) (aref *pc-text* (+ o k))) (return-from str-is nil)))
    t))

(defun pc-find (ea n)
  "the row whose id is the N bytes at EA, or -1"
  (declare (type u32 ea n))
  (dotimes (r (pc-count)) (when (str-is (pc-row-field :id r) ea n) (return-from pc-find (sext 32 r))))
  -1)

(defun pc-list ()
  "every PC of the build, one a line: id|name|type|chipset|the CPUs its socket takes|missing devices"
  (dotimes (r (pc-count))
    (str-put (pc-row-field :id r)) (host-write-char 124)
    (str-put (pc-row-field :name r)) (host-write-char 124)
    (str-put (pc-row-field :type r)) (host-write-char 124)
    (str-put (pc-row-field :chipset r)) (host-write-char 124)
    (str-put (pc-row-field :cpus r)) (host-write-char 124)
    (str-put (pc-row-field :missing r))
    (host-newline))
  nil)
