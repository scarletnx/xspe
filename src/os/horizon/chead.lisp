;;;; chead.lisp - the C headers of Horizon, derived from src/os/horizon/gen/svc.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.cc)

;; Horizon SVC numbers, derived once from os.horizon:*svc-decls*, plus ephemeral SVC wrappers
(defcc-header horizon "horizon/svc.h"
  (with-output-to-string (out)
    (format out "#include <stdint.h>~%")
    (dolist (d os.horizon::*svc-decls*)
      (format out "#define HZ_SVCNO_~A ~D~%" (third d) (first d)))
    (format out "_Noreturn void svcExitProcess(void);~%void svcSleepThread(int64_t ns);~%")))

(defcc-header horizon "string.h"
  "size_t strlcpy(char *__restrict d, const char *__restrict s, size_t n);
size_t strlcat(char *__restrict d, const char *__restrict s, size_t n);
char *stpcpy(char *__restrict d, const char *__restrict s);
int memset_s(void *d, size_t destsz, int c, size_t n);
")
