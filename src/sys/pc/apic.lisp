;;;; apic.lisp - PC Local APIC, I/O APIC, and PIIX4 ACPI PM block.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pc)

(declaim (type lapic *lapic*)
         (type ioapic *ioapic*)
         (type acpipm *pm*))
(defparameter *lapic* (make-lapic))
(defparameter *ioapic* (make-ioapic))
(defparameter *pm* (make-acpipm))

(defun apmc-smi-p ()
  "does a write to the APM control port (B2h) raise SMI#? DEVACTB's APMC_EN and, at the I/O base's 28h, GLBCTL's
   SMI_EN (bit 0) ([PIIX4] 7.1, 7.2)"
  (and (pc-has :acpi) (logbitp 25 (pci-cfg-read *pm-cfg* +devactb+)) (logbitp 0 (acpipm-gen *pm*))))

(defun apic-deliver ()
  "Deliver pending I/O APIC interrupt messages to the Local APIC."
  (progn
    (when (pc-has :apic)
      (loop (let ((m (ioapic-take *ioapic*)))
              (declare (type u64 m))
              (when (= m 0) (return))
              (let ((mode (ldb (byte 3 8) m)))
                (declare (type u32 mode))
                (when (<= mode 1)
                  (lapic-accept *lapic* (ldb (byte 8 0) m) (ldb (byte 1 15) m))))))))
  nil)

(defun ioapic-mmio-read (off size)
  (declare (type u32 off size) (ignorable size))
  (ldb (byte (* 8 size) (* 8 (logand off 3))) (ioapic-read *ioapic* (logand off #xFFC))))

(defun ioapic-mmio-write (off size v)
  (declare (type u32 off size v))
  (when (= (logand off 3) 0)
    (ioapic-write *ioapic* off (if (= size 4) v (logand v #xFF))))
  (apic-deliver)
  nil)

(defun lapic-base ()
  (let ((b (i386-apicbase *cpu*)))
    (declare (type u64 b))
    (if (logbitp 11 b) (logand b #xFFFFF000) 0)))

(defun lapic-mmio-read (pa size)
  (declare (type u64 pa) (type u32 size))
  (lapic-advance *lapic* *ticks*)
  (ldb (byte (* 8 size) (* 8 (logand pa 3))) (lapic-read *lapic* (wrap 32 (logand pa #xFFC)))))

(defun lapic-mmio-write (pa size v)
  (declare (type u64 pa) (type u32 size v))
  (lapic-advance *lapic* *ticks*)
  (when (= (logand pa 3) 0)
    (lapic-write *lapic* (wrap 32 (logand pa #xFFC)) v))
  (let ((e (lapic-take-eoi *lapic*)))
    (declare (type u32 e))
    (when (/= e 0)
      (progn
        (when (pc-has :apic)
          (ioapic-eoi *ioapic* (- e 256))
          (apic-deliver)))))
  nil)

(defun pm-io-read (off size)
  (declare (type u32 off size))
  (acpipm-advance *pm* (pm-now))
  (acpipm-read *pm* off size))

(defun pm-io-write (off size v)
  (declare (type u32 off size v))
  (acpipm-advance *pm* (pm-now))
  (acpipm-write *pm* off size v)
  nil)

(defun pic-update ()
  "Sync dual 8259A inputs from ISA lines and PIIX3 PIRQ[A:D] routing."
  (let ((lines *isa-lines*))
    (declare (type u32 lines))
    (progn
      (when (pc-has :piix3)
        (dotimes (i 4)
          (let ((irq (piix3-pirq-irq *piix3* i)))
            (declare (type u32 irq))
            (when (and (< irq 16) (logbitp i *pci-lines*))
              (setq lines (logior lines (ash 1 irq))))))))
    (dotimes (n 8) (i8259-set-line *pic-s* n (ldb (byte 1 (+ n 8)) lines)))
    (dotimes (n 8) (unless (= n 2) (i8259-set-line *pic-m* n (ldb (byte 1 n) lines))))
    (i8259-set-line *pic-m* 2 (if (>= (i8259-pending *pic-s*) 0) 1 0)))
  nil)

(defun pc-isa-irq (n level)
  "Drive ISA IRQ line N (0..15) to LEVEL (0 or 1) across 8259A and I/O APIC."
  (declare (type u32 n level))
  (setq *isa-lines* (if (= level 1)
                        (logior *isa-lines* (ash 1 n))
                        (logand *isa-lines* (wrap 32 (lognot (ash 1 n))))))
  (pic-update)
  (progn
    (when (pc-has :apic)
      ;; ACPI MADT IRQ0 -> GSI 2 override ([QEMU-PC] *(unverified)*)
      (let ((gsi (if (= n 0) 2 n)))
        (declare (type u32 gsi))
        (ioapic-set-line *ioapic* gsi level)
        (apic-deliver))))
  nil)

(defun irq-pulse (n)
  (declare (type u32 n))
  (pc-isa-irq n 1)
  (pc-isa-irq n 0)
  nil)

(defun apic-reset ()
  (lapic-reset *lapic* 0)
  (progn
    (when (pc-has :apic)
      (ioapic-reset *ioapic*))
    (when (pc-has :acpi)
      (acpipm-reset *pm*)))
  nil)
