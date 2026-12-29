;;;; cpu.lisp - the LoongArch virt machine's run: the core step by step, the devices' time, an idle core's wait skipped.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.virt.loong)

(defun la-virt-boot ()
  "power on or reset: the devices, the images, the core at flash 0 -> FMT-OK, or an error (said)"
  (board-reset)
  (la-reset *cpu*)
  (boot-images))

(defun console-feed ()
  "the staged input to the first UART, as its FIFO has room"
  (let ((moved 0))
    (declare (type u32 moved))
    (loop while (and (< *input-at* *input-size*)
                     (= (uart-receive *uart0* (mem-read 8 (+ *input-ea* *input-at*))) 1))
          do (setq *input-at* (+ *input-at* 1) moved 1))
    (when (= moved 1) (uart-level 0)))
  nil)

(defun devices-turn ()
  "what the devices do without an access: the clock's alarms, the console, a virtio device's work left"
  (rtc-sync)
  (console-feed)
  (when (/= *blk-event* +vio-ev-none+) (virtio-event +slot-blk+ *blk-event*))
  (when (/= *rng-event* +vio-ev-none+) (virtio-event +slot-rng+ *rng-event*))
  (settle)
  nil)

(defun idle-ticks (left)
  "the timer ticks, LEFT at most, until the core's timer or an alarm: nothing else ends an idle core's wait"
  (declare (type u64 left))
  (let ((timer (la-ticks-to-event *cpu*)) (alarm (ls7artc-next *rtc*)) (n left))
    (declare (type u64 timer alarm n))
    (when (/= timer 0) (setq n (min n timer)))
    (when (< alarm #xFFFFFFFF) (setq n (min n (+ (floor (* alarm 390625) 128) 1))))
    (max n 1)))

(defun la-virt-run-slice (budget)
  "BUDGET timer ticks, of which an instruction takes one -> why the run stopped, +STOP-NONE+ when it did not"
  (declare (type u32 budget))
  (let ((c *cpu*) (left budget) (turn 0))
    (declare (type u64 left turn))
    (devices-turn)
    (loop while (and (> left 0) (= *stop-why* +stop-none+)) do
      (cond ((and (= (loongarch-halted c) 1) (= (la-irq-pending c) 0))
             (let ((n (idle-ticks left)))
               (declare (type u64 n))
               (la-clock c n)
               (setq *cycles* (+ *cycles* n) left (- left n))
               (devices-turn)))
            (t
             (la-step c)
             (setq *insns* (+ *insns* 1) *cycles* (+ *cycles* 1) left (- left 1) turn (+ turn 1))
             (when (= turn 4096) (setq turn 0) (devices-turn))))))
  *stop-why*)
