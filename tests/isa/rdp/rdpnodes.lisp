;;;; rdpnodes.lisp - the nodes of the N64 RDP's rows and pixels, as a kit's build writes them (cmake/kit.cmake), for the tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)
(dump-pixel-nodes 'core::rdp-rdp-row-nodes 'isa.rdp::rdp-row)
(dump-pixel-nodes 'core::rdp-rdp-pixel-nodes 'isa.rdp::rdp-pixel)
