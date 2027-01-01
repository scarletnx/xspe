;;;; chead.lisp - the C headers of LV2 (PS3 GameOS), derived from src/os/lv2/svc.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.cc)

;; LV2 syscall numbers and argument counts, derived once from os.lv2:*svc-decls*
(defcc-header lv2 "lv2/sys.h"
  (with-output-to-string (out)
    (format out "#include <stdint.h>~%")
    (dolist (d os.lv2:*svc-decls*)
      (format out "#define LV2_NR_~A ~D~%#define LV2_ARGS_~A ~D~%"
              (third d) (first d) (third d) (length (getf (fourth d) :args))))))

(defcc-header lv2 "sys/process.h"
  "_Noreturn void sys_process_exit(int status);
")

(defcc-header lv2 "sys/timer.h"
  "#include <stdint.h>
int sys_timer_usleep(uint64_t usec);
int sys_timer_sleep(unsigned sec);
")

(defcc-header lv2 "sys/sys_time.h"
  "#include <stdint.h>
int sys_time_get_current_time(int64_t *sec, int64_t *nsec);
")

(defcc-header lv2 "sys/tty.h"
  "#include <stdint.h>
int sys_tty_write(int ch, const void *buf, uint32_t len, uint32_t *pwritelen);
")

(defcc-header lv2 "string.h"
  "size_t strlcpy(char *__restrict d, const char *__restrict s, size_t n);
size_t strlcat(char *__restrict d, const char *__restrict s, size_t n);
char *stpcpy(char *__restrict d, const char *__restrict s);
void explicit_bzero(void *s, size_t n);
")
