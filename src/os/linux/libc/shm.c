/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * shm.c: POSIX shared memory objects. Linux has no call for them: an object
 * is a file of /dev/shm, a memory file system, as in the other C libraries.
 * open() takes no O_NOFOLLOW: who must own the object asks for O_EXCL.
 */
#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

#define SHM_DIR "/dev/shm/"
#define SHM_NAME_MAX 255

/* the file of the object NAME, "/" and one file's name -> 0, or errno's number */
static int
shm_path(char *path, const char *name)
{
	size_t n;

	while (*name == '/')
		name++;
	n = strlen(name);
	if (n == 0 || strchr(name, '/') || strcmp(name, ".") == 0 || strcmp(name, "..") == 0)
		return EINVAL;
	if (n > SHM_NAME_MAX)
		return ENAMETOOLONG;
	memcpy(path, SHM_DIR, sizeof SHM_DIR - 1);
	memcpy(path + sizeof SHM_DIR - 1, name, n + 1);
	return 0;
}

int
shm_open(const char *name, int flags, mode_t mode)
{
	char path[sizeof SHM_DIR + SHM_NAME_MAX];
	int e = shm_path(path, name);

	if (e) {
		errno = e;
		return -1;
	}
	return open(path, flags | O_CLOEXEC, mode);
}

int
shm_unlink(const char *name)
{
	char path[sizeof SHM_DIR + SHM_NAME_MAX];
	int e = shm_path(path, name);

	if (e) {
		errno = e;
		return -1;
	}
	return unlink(path);
}
