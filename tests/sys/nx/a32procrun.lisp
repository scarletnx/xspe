;;;; a32procrun.lisp - nx_a32proc: a32proc.lisp's program under the interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.horizon.kernel)

(a32proc-tests)
(if (= *fail* 0)
    (say 0 "PASS nx_a32proc")
    (say 0 "FAIL nx_a32proc (" (udec *fail*) " failures)"))
