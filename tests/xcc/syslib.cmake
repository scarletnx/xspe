# SPDX-License-Identifier: GPL-3.0-or-later
# xcc's C library alone and with --syslib (tools/xcc/README.md, "The C library and the system"): in the first a header
# and a name of the systems' are not there, for a configure script's probe as for a program, each with an error that
# names the option, and the names are the program's own; with the option the system's own are, and only its own.
# cmake -DXCC=... -DOUT=<a directory> [-DRUN=ON, where the executables of the link run] -P syslib.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(bad)
# run(WANT-SUCCESS WHAT-STDERR-OR-STDOUT-SAYS ARGUMENTS...)
function(run ok want)
    execute_process(COMMAND ${ARGN} WORKING_DIRECTORY ${OUT} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(rc EQUAL 0)
        set(was ON)
    else()
        set(was OFF)
    endif()
    string(FIND "${o}${e}" "${want}" at)
    if(want STREQUAL "")
        set(at 0)    # nothing is asked of the text; some CMakes find no empty text in an empty one
    endif()
    if(NOT was STREQUAL ok OR at EQUAL -1)
        set(bad "${bad}${ARGN}\ngave ${rc}, not '${want}':\n${o}${e}\n" PARENT_SCOPE)
    endif()
endfunction()

file(WRITE ${OUT}/hdr.c "#include <unistd.h>\nint main(void) { return 0; }\n")
file(WRITE ${OUT}/none.c "#include <no_such.h>\n")
file(WRITE ${OUT}/has.c "#if __has_include(<unistd.h>)\nyes\n#else\nno\n#endif\n")
file(WRITE ${OUT}/call.c "#include <string.h>\nint main(void) { return (int)strnlen(\"abc\", 2); }\n")
file(WRITE ${OUT}/macro.c "#include <stdio.h>\nint main(void) { return O_CREAT; }\n")
file(WRITE ${OUT}/probe.c "char gettimeofday();\nint main(void) { return gettimeofday(); }\n")
file(WRITE ${OUT}/defs.c "#include <errno.h>\n#include <math.h>\n#include <signal.h>\n#include <stdio.h>\n#include <stdlib.h>\n\
#include <string.h>\n#include <time.h>\n#if defined M_PI || defined EPERM || defined SIGHUP || defined CLOCK_REALTIME\n\
bad\n#endif\n#if !defined EDOM || !defined SIGINT || !defined SIG_IGN\nbad\n#endif\nint alloca, fileno, kill, off_t, ssize_t, strtok_r;\n")
run(OFF "#include <unistd.h>: cannot read it: it is not of the C standard, and --syslib gives" ${XCC} -c hdr.c -o hdr.o)
run(OFF "#include <no_such.h>: cannot read it\n" ${XCC} -c none.c -o none.o)
run(ON "no" ${XCC} -E -P has.c)
run(OFF "'strnlen' is not declared: it is not of the C standard, and --syslib gives" ${XCC} -c call.c -o call.o)
run(OFF "'O_CREAT' is not declared: it is not of the C standard, and --syslib gives" ${XCC} -c macro.c -o macro.o)
run(OFF "no file defines gettimeofday, which is not of the C standard: --syslib gives" ${XCC} probe.c -o probe)
run(ON "" ${XCC} -Werror -c defs.c -o defs.o)
# the option, and the last of it and --no-syslib
run(ON "" ${XCC} --syslib -c hdr.c -o hdr.o)
run(ON "yes" ${XCC} --syslib -E -P has.c)
run(ON "yes" ${XCC} --no-syslib --syslib -E -P has.c)
run(ON "no" ${XCC} --syslib --no-syslib -E -P has.c)
run(ON "" ${XCC} --syslib -c call.c -o call.o)
run(OFF "#include <no_such.h>: cannot read it\n" ${XCC} --syslib -c none.c -o none.o)
# each system has its own, and what it derives from
file(WRITE ${OUT}/own.c "#include <errno.h>\n#include <stdlib.h>\n#include <unistd.h>\n#if __has_include(<sys/prctl.h>)\nprctl\n#endif\n\
#ifdef program_invocation_name\ngnu\n#endif\n#ifdef EPERM\neperm\n#endif\n")
foreach(c "linux|prctl gnu eperm" "freebsd|eperm" "orbis|eperm" "macos|eperm" "none|prctl gnu eperm")
    string(REPLACE "|" ";" c "${c}")
    list(GET c 0 os)
    list(GET c 1 want)
    execute_process(COMMAND ${XCC} --os=${os} --syslib -E -P own.c WORKING_DIRECTORY ${OUT} OUTPUT_VARIABLE o RESULT_VARIABLE rc)
    string(REGEX MATCHALL "(prctl|gnu|eperm)\n" w "${o}")
    string(REGEX REPLACE "[;\n]+" " " w "${w}")
    string(STRIP "${w}" w)
    if(NOT rc EQUAL 0 OR NOT w STREQUAL want)
        string(APPEND bad "--os=${os} --syslib: '${w}', not '${want}'\n")
    endif()
    string(FIND "${o}" "getprogname" at)
    if((os MATCHES "freebsd|orbis|none" AND at EQUAL -1) OR (os MATCHES "linux|macos" AND NOT at EQUAL -1))
        string(APPEND bad "--os=${os} --syslib: getprogname at ${at}\n")
    endif()
endforeach()

if(RUN)
    # the systems' names are a C program's own; signal, raise, system and getenv are C's
    file(WRITE ${OUT}/mine.c "#include <signal.h>\n#include <stdio.h>\n#include <stdlib.h>\n#include <time.h>\n\
static int got;\nstatic void on(int s) { got = s; }\nint open(int a) { return a + 1; }\nint select(int a) { return 2 * a; }\n\
int fork(void) { return 7; }\nint kill, sigaction;\nvoid getpid(void) { kill++; }\n\
int main(void) { getpid(); signal(SIGINT, on); raise(SIGINT);\n\
printf(\"%d %d %d %d %d %d %d\\n\", open(1), select(3), fork(), kill, got == SIGINT, system(\"exit 3\") != 0, time(0) > 0 && getenv(\"PATH\") != 0);\n\
return 0; }\n")
    run(ON "" ${XCC} mine.c -o mine)
    run(ON "2 6 7 1 1 1 1\n" ${OUT}/mine)
    file(WRITE ${OUT}/sys.c "#include <errno.h>\n#include <fcntl.h>\n#include <stdio.h>\n#include <stdlib.h>\n#include <string.h>\n#include <sys/stat.h>\n\
#include <sys/time.h>\n#include <time.h>\n#include <unistd.h>\n#include <utime.h>\n\
int main(void) { char n[] = \"tmpXXXXXX\"; int fd; struct timeval t; struct stat s; struct utimbuf u = {1000, 2000}; FILE *f = fopen(\"sys.txt\", \"w\");\n\
fputs(\"x\", f); fclose(f);\n\
if (utime(\"sys.txt\", &u) || stat(\"sys.txt\", &s) || s.st_atime != 1000 || s.st_mtime != 2000) return 1;\n\
if (utime(\"sys.txt\", 0) || stat(\"sys.txt\", &s) || s.st_mtime < 1000000) return 2;\n\
if (gettimeofday(&t, 0) || t.tv_sec - time(0) > 1 || time(0) - t.tv_sec > 1 || t.tv_usec < 0 || t.tv_usec > 999999) return 3;\n\
if (utime(\"no/such\", 0) != -1 || errno != ENOENT) return 4;\n\
setenv(\"XCC_T\", \"v\", 1); if (strcmp(getenv(\"XCC_T\"), \"v\")) return 5;\n\
unsetenv(\"XCC_T\"); if (getenv(\"XCC_T\")) return 6;\n\
fd = mkstemp(n); if (fd < 0 || fchown(fd, -1, -1) || truncate(n, 5) || fstat(fd, &s) || s.st_size != 5) return 7;\n\
if (chown(n, s.st_uid, s.st_gid) || chown(n, s.st_uid + 1, -1) != -1 || errno != ENOSYS) return 8;\n\
if (isatty(fd) || isatty(open(\"/dev/null\", 0)) || errno != ENOTTY || unlink(n) || usleep(1000) || sleep(0)) return 9;\n\
printf(\"%s \", getprogname()); setprogname(\"a/b\");\n\
printf(\"%s %s %d\\n\", getprogname(), program_invocation_short_name, strchr(program_invocation_name, '/') != 0); return 0; }\n")
    run(ON "" ${XCC} --os=none --syslib sys.c -o sys)
    run(ON "sys b sys 1\n" ${OUT}/sys)
    # an object made with the option gives the link the library it needs
    run(ON "" ${XCC} --os=none --syslib -c sys.c -o sys.o)
    run(ON "" ${XCC} --os=none sys.o -o sys2)
    run(ON "sys2 b sys2 1\n" ${OUT}/sys2)
endif()
if(bad)
    message(FATAL_ERROR "${bad}")
endif()
