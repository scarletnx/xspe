;;;; ccwvirt.lisp - QEMU s390-ccw-virtio machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; z/Architecture Channel Subsystem (CSS) + VirtIO-CCW + SCLP console + IPL
;;;; following [VIRTIO12] Section 4.3 and QEMU hw/s390x/s390-virtio-ccw.c *(unverified)* [QEMU].

(in-package :sys.virt.s390x)

(defmodel ccwvirt :family virt_s390x :role :machine
  :doc "s390-ccw-virtio (z/Architecture, CSS, VirtIO-CCW blk/rng/net, SCLP console, DIAG 500/308, IPL)"
  :features (:zarch :css :virtio-ccw :sclp :diag500 :diag308 :ipl)
  :ram-default-mib 128
  :blk-devno #x0000
  :rng-devno #x0001
  :net-devno #x0002
  :parmblock #x00010400
  :default-entry #x00010000)
