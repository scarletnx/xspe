;;;; rail.lisp - the console's two rails: a Joy-Con on each, its UART and its detect pin; on and off while it runs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The right rail is on UART-B, the left on UART-C ([SWITCHBREW] "Bus
;;;; services", UartPort: 2 UART-B "Joy-Con(R)", 3 UART-C "Joy-Con(L)";
;;;; [HEKATE] bdk/input/joycon.c). The Joy-Con is src/dev/input/joycon's. Its
;;;; pins ([SWITCHBREW] "Bus services", the GPIO pads):
;;;;
;;;;   * ExtconDetU PH6 (right), ExtconDetS PE6 (left), "IsAttached": on
;;;;     the UART's own TXD contact, pulled up by the console, low while a Joy-Con is there. A UART that
;;;;     drives TXD drives the pin too; the model leaves that out: the pin
;;;;     says only whether a Joy-Con is there *(the model's simplification)*;
;;;;   * ExtUart2Cts PG3 (right), ExtUart3Cts PD4 (left), "checked low": low
;;;;     with a Joy-Con, high without *(high without one: unverified)*. The
;;;;     UART's CTS stays asserted either way;
;;;;   * ExtconChgU PK3, ExtconChgS PCC3, the 5 V to the Joy-Con ([HEKATE]
;;;;     drives them high for it): not followed. A Joy-Con has its own
;;;;     battery, here a full one.
;;;;
;;;; The Joy-Cons are there from the start unless --rails none: a console is
;;;; sold with them, its first start asks for them on the rails, and without
;;;; them nothing here could press a button. Their buttons and sticks are the host's
;;;; first pad's (HOST-HID-SAMPLE, the pad script and the control mode with
;;;; it), sampled when a report goes.
;;;;
;;;; *RAIL-WANT* is this run's (in no state), *RAIL-ON* the machine's: while
;;;; they differ the Joy-Cons are slid on or off a second later
;;;; (+RAIL-HAND-US+: a hand's time, the model's value). So a state with
;;;; nothing on the rails, or from before there were rails (*RAIL-KNOWN*
;;;; stays 0 over its load), goes on empty and then sees them come. A Joy-Con
;;;; keeps what is in its flash over a restart of the console.

(in-package :sys.nx.soc)

(defconstant +rail-hand-us+ 1000000)

(defun soc-rail-wire ()
  "the pins and the lines as what is on the rails has them"
  (let ((off (if (= *rail-on* 1) 0 1)))
    (declare (type u32 off))
    (tgpio-drive *gpio* +port-h+ #x40 off)
    (tgpio-drive *gpio* +port-e+ #x40 off)
    (tgpio-drive *gpio* +port-g+ #x08 off)
    (tgpio-drive *gpio* +port-d+ #x10 off)
    (setf (sl-rts-off (tuart-link *uartb*)) *rail-on* (sl-rts-off (tuart-link *uartc*)) *rail-on*))
  nil)

(defun soc-rail-set (on)
  "both Joy-Cons on the rails (1) or off them (0), at once"
  (declare (type u32 on))
  (setq *rail-on* on *rail-left* 0)
  (cond ((= on 1)
         (jc-plug *jcr* (tuart-link *uartb*))
         (jc-plug *jcl* (tuart-link *uartc*)))
        (t
         (jc-unplug *jcr* (tuart-link *uartb*))
         (jc-unplug *jcl* (tuart-link *uartc*))))
  (soc-rail-wire)
  nil)

(defun soc-rail-power-on ()
  "a console switched on: new Joy-Cons, on the rails when this run wants them"
  (jc-setup *jcr* +jc-right+)
  (jc-setup *jcl* +jc-left+)
  (soc-rail-set *rail-want*)
  nil)

(defun soc-rail-forget ()
  "a state is about to be loaded: one with rails sets *RAIL-KNOWN*"
  (setq *rail-known* 0)
  nil)

(defun soc-rail-resume ()
  "the run goes on, after a load too: a state from before there were rails has nothing on them"
  (when (= *rail-known* 0)
    (setq *rail-known* 1)
    ;; the pins go to where they end at once: one that fell and rose would leave an edge's interrupt
    (jc-setup *jcr* +jc-right+)
    (jc-setup *jcl* +jc-left+)
    (soc-rail-set 0))
  (soc-rail-wire)
  nil)

(defun soc-rail-input ()
  "the host's pad to both Joy-Cons, at rest when there is none"
  (let ((raw (host-hid-sample 0)))
    (declare (type u64 raw))
    (cond ((logbitp 32 raw)
           (let ((b (hid-pad-buttons rail-pad raw 0)))
             (declare (type u32 b))
             (jc-input *jcl* b (hid-pad-axis rail-pad lx 0 raw) (hid-pad-axis rail-pad ly 0 raw))
             (jc-input *jcr* b (hid-pad-axis rail-pad rx 0 raw) (hid-pad-axis rail-pad ry 0 raw))))
          (t (jc-input *jcl* 0 0 0)
             (jc-input *jcr* 0 0 0))))
  nil)

(defmacro soc-rail-bytes (jc u)
  `(when (> (serial-dev-n (tuart-link ,u)) 0)
     (jc-service ,jc (tuart-link ,u))
     (tuart-pump ,u)))

(defun soc-rail-serial ()
  "what the console sent to the Joy-Cons, taken"
  (soc-rail-bytes *jcr* *uartb*)
  (soc-rail-bytes *jcl* *uartc*)
  nil)

(defun soc-rail-tick (us)
  "US microseconds pass: the Joy-Cons' answers that are due, a hand that slides them on or off"
  (declare (type u64 us))
  (when (= *rail-on* 1)
    (when (or (jc-due-p *jcr* us) (jc-due-p *jcl* us)) (soc-rail-input))
    (jc-tick *jcr* (tuart-link *uartb*) us)
    (jc-tick *jcl* (tuart-link *uartc*) us))
  (when (= *rail-on* *rail-want*) (setq *rail-left* 0))     ; a state saved while a hand was at them
  (when (/= *rail-on* *rail-want*)
    (cond ((= *rail-left* 0) (setq *rail-left* +rail-hand-us+))
          ((> *rail-left* us) (setq *rail-left* (- *rail-left* us)))
          (t (soc-rail-set *rail-want*)
             (if (= *rail-want* 1)
                 (say 1 "nx: the Joy-Cons are slid onto the rails")
                 (say 1 "nx: the Joy-Cons are taken off the rails")))))
  nil)

(defun soc-rail-next-us (us)
  "of the next US microseconds, how many can pass at once: up to the one before an answer or a hand is due"
  (declare (type u64 us))
  (let ((k us))
    (declare (type u64 k))
    (when (= *rail-on* 1)
      (when (/= (jc-left *jcr*) 0) (setq k (min k (- (jc-left *jcr*) 1))))
      (when (/= (jc-left *jcl*) 0) (setq k (min k (- (jc-left *jcl*) 1)))))
    (when (and (/= *rail-on* *rail-want*) (/= *rail-left* 0)) (setq k (min k (- *rail-left* 1))))
    k))
