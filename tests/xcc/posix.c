/* SPDX-License-Identifier: GPL-3.0-or-later */
/* The POSIX calls of ctil's unix path (tools/btil/src/worker.c, runcache.c, under __unix__) that xcc's built-in
 * headers declare: getppid, futimens, the st_mtime family, <dirent.h>, prctl (<sys/prctl.h>),
 * the thread's signal mask (unix.c's fastmem unblocks its two). With --native a call of one is a call of
 * the host's by name, so a structure it hands back is the host C library's: struct dirent as glibc lays it out
 * on x86-64. Lowered with -k: each call a name no file defines, nothing refused. */
#include <dirent.h>
#include <signal.h>
#include <sys/prctl.h>
#include <sys/stat.h>
#include <unistd.h>

/* glibc's x86-64 struct dirent: d_ino 8 bytes, d_off 8, d_reclen 2, d_type 1, d_name 256 from byte 19, 280 in all */
_Static_assert(sizeof(struct dirent) == 280, "struct dirent: 280 bytes as glibc's");
_Static_assert(sizeof(((struct dirent *)0)->d_name) == 256, "struct dirent: d_name as glibc's");

long
newest(const char *dir)
{
	DIR *d = opendir(dir);
	struct dirent *e;
	struct stat st;
	long t = 0;
	if (!d)
		return -1;
	while ((e = readdir(d)))
		if (e->d_name[0] != '.' && stat(e->d_name, &st) == 0 && st.st_mtime > t)
			t = (long)st.st_mtime + (long)st.st_atime * 0 + (long)st.st_ctime * 0;
	closedir(d);
	return t;
}

int
touch_parent(int fd)
{
	if (prctl(PR_SET_PDEATHSIG, (unsigned long)SIGTERM, 0UL, 0UL, 0UL) != 0)
		return -1;
	return futimens(fd, NULL) == 0 ? (int)getppid() : -1;
}

int
unblock_faults(void)
{
	sigset_t ss;

	sigemptyset(&ss);
	sigaddset(&ss, SIGSEGV);
	sigaddset(&ss, SIGBUS);
	return pthread_sigmask(SIG_UNBLOCK, &ss, NULL);
}
