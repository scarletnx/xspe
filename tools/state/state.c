/* SPDX-License-Identifier: GPL-3.0-or-later */
/* state.c - where persistent state goes: one resolver, one table per platform (docs/design.md)
 *
 * The macOS row follows Apple's File System Programming Guide, "File System
 * Basics" (2018-04-09) [APPLEFS]: Application Support holds the app's data and
 * configuration, Caches holds what the app can make again, and Logs holds its
 * log. The folder is the bundle identifier, dev.xspe.gui, because the guide
 * asks for it: "All content in this directory should be placed in a custom
 * subdirectory whose name is that of your app's bundle identifier or your
 * company."
 *
 * Portable mode (XSPE_FILE_SPEC_COMPLIANT=0) keeps the folder the user
 * extracted: the source, the builds and the kits stay beside the executable
 * while that folder is writable and is not a bundle. The config is the one
 * per-user exception, at $XDG_CONFIG_HOME/xspe else ~/.config/xspe.
 *
 * Spec mode (XSPE_FILE_SPEC_COMPLIANT=1) writes nothing beside the executable.
 * It is implemented on macOS only. Issue #1800 owns that row. The other
 * platforms keep their portable paths until their own issue (#1799, #1801,
 * #1802) adds the row.
 */

#include "xspe_state.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>

#if defined(_WIN32)
#include <direct.h>
#include <io.h>
#include <process.h>
#define state_stat _stat
#define state_stat_t struct _stat
#define state_access _access
#define state_getpid _getpid
#else
#include <unistd.h>
#define state_stat stat
#define state_stat_t struct stat
#define state_access access
#define state_getpid getpid
#endif

#ifndef PATH_MAX
#define PATH_MAX 4096
#endif

#ifndef S_ISDIR
#define S_ISDIR(m) (((m) & S_IFMT) == S_IFDIR)
#endif

#if XSPE_FILE_SPEC_COMPLIANT && !defined(__APPLE__)
#error "XSPE_FILE_SPEC_COMPLIANT is implemented on macOS only (#1800)"
#endif

/* ---- small path helpers ---- */

static int copy_out(char *out, size_t size, const char *s)
{
	if (!out || size == 0)
		return -1;
	int n = snprintf(out, size, "%s", s);
	return n >= 0 && (size_t)n < size ? 0 : -1;
}

static int join_out(char *out, size_t size, const char *a, const char *b)
{
	if (!out || size == 0)
		return -1;
	int n = snprintf(out, size, "%s%s%s", a, a[0] && a[strlen(a) - 1] == '/' ? "" : "/", b);
	return n >= 0 && (size_t)n < size ? 0 : -1;
}

static int join3_out(char *out, size_t size, const char *a, const char *b, const char *c)
{
	char t[PATH_MAX];
	if (join_out(t, sizeof t, a, b) != 0)
		return -1;
	return join_out(out, size, t, c);
}

/* the folder of PATH, in OUT. "." when PATH has no slash. */
static int dir_of(const char *path, char *out, size_t size)
{
	const char *slash = strrchr(path, '/');
	if (!slash) {
		if (!path[0])
			return -1;
		return copy_out(out, size, ".");
	}
	size_t n = (size_t)(slash - path);
	if (n == 0)
		n = 1; /* "/" */
	if (n >= size)
		return -1;
	memcpy(out, path, n);
	out[n] = 0;
	return 0;
}

static int is_dir(const char *path)
{
	state_stat_t st;
	return state_stat(path, &st) == 0 && S_ISDIR(st.st_mode);
}

/* 0 when PATH is a directory or does not exist yet, -1 when it is a file */
static int dir_or_absent(const char *path)
{
	state_stat_t st;
	if (state_stat(path, &st) != 0)
		return errno == ENOENT ? 0 : -1;
	return S_ISDIR(st.st_mode) ? 0 : -1;
}

/* the user's home: HOME, or USERPROFILE on Windows. Absolute and a directory. */
static int home_dir(char *out, size_t size)
{
	const char *h = getenv("HOME");
#if defined(_WIN32)
	if (!h || !h[0])
		h = getenv("USERPROFILE");
#endif
	if (!h || !h[0])
		return -1;
	if (h[0] != '/'
#if defined(_WIN32)
	    && !(h[0] && h[1] == ':')
#endif
	   )
		return -1;
	if (!is_dir(h))
		return -1;
	return copy_out(out, size, h);
}

/* the base of an XDG variable: VAR when it is an absolute directory (or does
   not exist yet), else FALLBACK. A relative VAR is ignored. A VAR that names a
   file is refused, because the specification says it is a directory. */
static int xdg_base(const char *var, const char *fallback, char *out, size_t size)
{
	const char *v = getenv(var);
	if (v && v[0]) {
		if (v[0] != '/')
			return copy_out(out, size, fallback);
		if (dir_or_absent(v) != 0)
			return -1;
		return copy_out(out, size, v);
	}
	return copy_out(out, size, fallback);
}

#if !defined(__APPLE__)
static int home_base(const char *tail, char *out, size_t size)
{
	char h[PATH_MAX];
	if (home_dir(h, sizeof h) != 0)
		return -1;
	return join_out(out, size, h, tail);
}
#endif

/* the portable config base: $XDG_CONFIG_HOME, else ~/.config */
static int portable_config_base(char *out, size_t size)
{
	char h[PATH_MAX];
	if (home_dir(h, sizeof h) != 0)
		return -1;
	char fallback[PATH_MAX];
	if (join_out(fallback, sizeof fallback, h, ".config") != 0)
		return -1;
	return xdg_base("XDG_CONFIG_HOME", fallback, out, size);
}

/* the portable config file of PROG, without creating anything */
#if XSPE_FILE_SPEC_COMPLIANT
static int portable_conf(const char *prog, char *out, size_t size)
{
	char base[PATH_MAX], name[PATH_MAX];
	if (portable_config_base(base, sizeof base) != 0)
		return -1;
	if (snprintf(name, sizeof name, "%s.cfg", prog) < 0)
		return -1;
	return join3_out(out, size, base, "xspe", name);
}
#endif

/* ---- the platform bases ---- */

int state_base(enum state_kind kind, char *out, size_t size)
{
#if defined(__APPLE__)
	char h[PATH_MAX];
	if (kind == ST_RUNTIME) {
		const char *t = getenv("TMPDIR");
		if (!t || !t[0] || t[0] != '/' || dir_or_absent(t) != 0)
			return -1;
		return copy_out(out, size, t);
	}
	if (home_dir(h, sizeof h) != 0)
		return -1;
	switch (kind) {
	case ST_DATA:
		return join_out(out, size, h, "Library/Application Support");
	case ST_CACHE:
		return join_out(out, size, h, "Library/Caches");
	case ST_LOG:
		return join_out(out, size, h, "Library/Logs");
	case ST_CONFIG:
#if XSPE_FILE_SPEC_COMPLIANT
		return join_out(out, size, h, "Library/Application Support");
#else
		return portable_config_base(out, size);
#endif
	case ST_RUNTIME:
		break; /* handled above */
	}
	return -1;
#else
	/* The Unix row (Linux and the BSDs), which the portable build already
	   used for its data and config, and the Windows row when #1801 adds it.
	   Spec mode is refused on these platforms above. */
	switch (kind) {
	case ST_DATA: {
		char fallback[PATH_MAX];
		if (home_base(".local/share", fallback, sizeof fallback) != 0)
			return -1;
		return xdg_base("XDG_DATA_HOME", fallback, out, size);
	}
	case ST_CONFIG:
		return portable_config_base(out, size);
	case ST_CACHE: {
		char fallback[PATH_MAX];
		if (home_base(".cache", fallback, sizeof fallback) != 0)
			return -1;
		return xdg_base("XDG_CACHE_HOME", fallback, out, size);
	}
	case ST_LOG: {
		char fallback[PATH_MAX];
		if (home_base(".local/state", fallback, sizeof fallback) != 0)
			return -1;
		return xdg_base("XDG_STATE_HOME", fallback, out, size);
	}
	case ST_RUNTIME: {
		const char *r = getenv("XDG_RUNTIME_DIR");
		if (r && r[0] == '/' && dir_or_absent(r) == 0)
			return copy_out(out, size, r);
		const char *t = getenv("TMPDIR");
		if (t && t[0] == '/' && dir_or_absent(t) == 0)
			return copy_out(out, size, t);
		return -1;
	}
	}
	return -1;
#endif
}

int state_app(enum state_kind kind, char *out, size_t size)
{
	char base[PATH_MAX];
	if (state_base(kind, base, sizeof base) != 0)
		return -1;
#if defined(__APPLE__)
	const char *name = "dev.xspe.gui";
#if !XSPE_FILE_SPEC_COMPLIANT
	if (kind == ST_CONFIG)
		name = "xspe";
#endif
	return join_out(out, size, base, name);
#else
	if (kind == ST_LOG)
		return join3_out(out, size, base, "xspe", "log");
	return join_out(out, size, base, "xspe");
#endif
}

/* ---- directories ---- */

static int mkdir_one(const char *path, int mode)
{
#if defined(_WIN32)
	(void)mode;
	return _mkdir(path);
#else
	return mkdir(path, (mode_t)mode);
#endif
}

/* create PATH and its missing parents with MODE, never changing an existing
   directory's mode. */
static int mkdir_parents(const char *path, int mode)
{
	char p[PATH_MAX];
	if (!path || !path[0] || copy_out(p, sizeof p, path) != 0)
		return -1;
	for (char *s = p + 1; *s; s++) {
		if (*s != '/')
			continue;
		*s = 0;
		if (mkdir_one(p, mode) != 0 && errno != EEXIST)
			return -1;
		*s = '/';
	}
	if (mkdir_one(p, mode) != 0 && errno != EEXIST)
		return -1;
	return is_dir(p) ? 0 : -1;
}

int state_mkdir(const char *path)
{
	if (state_in_bundle(path)) {
		fprintf(stderr, "state: %s is inside an app bundle, which is never written to\n", path);
		return -1;
	}
	return mkdir_parents(path, 0700);
}

int state_mkapp(enum state_kind kind)
{
	char base[PATH_MAX], app[PATH_MAX];
	if (state_base(kind, base, sizeof base) != 0)
		return -1;
	if (mkdir_parents(base, 0755) != 0)
		return -1;
	if (state_app(kind, app, sizeof app) != 0)
		return -1;
	if (mkdir_one(app, 0700) != 0 && errno != EEXIST)
		return -1;
	return is_dir(app) ? 0 : -1;
}

/* ---- the bundle guard ---- */

#if defined(__APPLE__)
/* PATH with its symlinks resolved; a path that does not exist yet resolves its
   parent, so a clone target is checked before it is made. */
static int real_path(const char *path, char *out, size_t size)
{
	char buf[PATH_MAX];
	if (realpath(path, buf))
		return copy_out(out, size, buf);
	char dir[PATH_MAX];
	if (dir_of(path, dir, sizeof dir) != 0 || !realpath(dir, buf))
		return -1;
	const char *slash = strrchr(path, '/');
	const char *base = slash ? slash + 1 : path;
	return join_out(out, size, buf, base);
}
#endif

int state_in_bundle(const char *path)
{
#if defined(__APPLE__)
	char real[PATH_MAX];
	if (!path || !path[0] || real_path(path, real, sizeof real) != 0)
		return 0;
	size_t n = strlen(real);
	if (strstr(real, "/Contents/"))
		return 1;
	if (n >= 9 && strcmp(real + n - 9, "/Contents") == 0)
		return 1;
	char dir[PATH_MAX], plist[PATH_MAX];
	if (dir_of(real, dir, sizeof dir) == 0 && join_out(plist, sizeof plist, dir, "Info.plist") == 0
	    && state_access(plist, F_OK) == 0)
		return 1;
	return 0;
#else
	(void)path;
	return 0;
#endif
}

/* ---- the source tree ---- */

int state_is_tree(const char *dir)
{
	char p[PATH_MAX];
	if (join3_out(p, sizeof p, dir, "src", "sys") != 0 || !is_dir(p))
		return 0;
	if (join_out(p, sizeof p, dir, "CMakeLists.txt") != 0)
		return 0;
	return state_access(p, R_OK) == 0;
}

#if defined(__APPLE__)
/* the clone of a local build before the bundle identifier: ~/Library/Application Support/xspe */
static int old_data(char *out, size_t size)
{
	char h[PATH_MAX];
	if (home_dir(h, sizeof h) != 0)
		return -1;
	return join_out(out, size, h, "Library/Application Support/xspe");
}
#endif

/* the platform root, else an old clone used in place, else the platform root
   as the place to clone into. */
static int src_platform(char *out, size_t size)
{
	char root[PATH_MAX], newsrc[PATH_MAX];
	if (state_app(ST_DATA, root, sizeof root) != 0)
		return -1;
	if (join_out(newsrc, sizeof newsrc, root, "src") != 0)
		return -1;
	if (state_is_tree(newsrc))
		return copy_out(out, size, newsrc);
#if defined(__APPLE__)
	char oldroot[PATH_MAX], oldsrc[PATH_MAX];
	if (old_data(oldroot, sizeof oldroot) == 0 && join_out(oldsrc, sizeof oldsrc, oldroot, "src") == 0
	    && state_is_tree(oldsrc)) {
		static int said;
		if (!said) {
			fprintf(stderr,
				"using the source tree at %s. Move it to %s to follow the platform layout\n",
				oldsrc, newsrc);
			said = 1;
		}
		return copy_out(out, size, oldsrc);
	}
#endif
	return copy_out(out, size, newsrc);
}

int state_src(const char *self, char *out, size_t size)
{
#if XSPE_FILE_SPEC_COMPLIANT
	(void)self;
	return src_platform(out, size);
#else
	if (self && self[0]) {
		char exedir[PATH_MAX], exesrc[PATH_MAX];
		if (dir_of(self, exedir, sizeof exedir) == 0 && join_out(exesrc, sizeof exesrc, exedir, "src") == 0) {
			if (state_is_tree(exesrc))
				return copy_out(out, size, exesrc);
			if (!state_in_bundle(exesrc) && state_access(exedir, W_OK) == 0)
				return copy_out(out, size, exesrc);
		}
	}
	return src_platform(out, size);
#endif
}

/* ---- the config file ---- */

#if XSPE_FILE_SPEC_COMPLIANT
static int copy_atomic(const char *from, const char *to)
{
	char tmp[PATH_MAX];
	if (snprintf(tmp, sizeof tmp, "%s.tmp.%ld", to, (long)state_getpid()) < 0)
		return -1;
	FILE *in = fopen(from, "rb");
	if (!in)
		return -1;
	FILE *out = fopen(tmp, "wb");
	if (!out) {
		fclose(in);
		return -1;
	}
	char buf[8192];
	size_t n;
	int ok = 1;
	while ((n = fread(buf, 1, sizeof buf, in)) > 0)
		if (fwrite(buf, 1, n, out) != n) {
			ok = 0;
			break;
		}
	if (ferror(in))
		ok = 0;
	if (fclose(out) != 0)
		ok = 0;
	fclose(in);
	if (!ok) {
		remove(tmp);
		return -1;
	}
	if (rename(tmp, to) != 0) {
		remove(tmp);
		return -1;
	}
	return 0;
}
#endif

int state_conf(const char *prog, int create, char *out, size_t size)
{
	char dir[PATH_MAX], file[PATH_MAX];
	if (state_app(ST_CONFIG, dir, sizeof dir) != 0)
		return -1;
	char name[PATH_MAX];
	if (snprintf(name, sizeof name, "%s.cfg", prog) < 0)
		return -1;
	if (join_out(file, sizeof file, dir, name) != 0)
		return -1;
#if XSPE_FILE_SPEC_COMPLIANT
	/* the portable config is copied once, so an update loses nothing. The old
	   file stays where it is. A read creates the folder only to migrate. */
	if (state_access(file, F_OK) != 0) {
		char old[PATH_MAX];
		int have_old = portable_conf(prog, old, sizeof old) == 0 && state_access(old, R_OK) == 0
			       && !is_dir(old);
		if ((create || have_old) && state_mkapp(ST_CONFIG) == 0 && have_old)
			copy_atomic(old, file);
	} else if (create) {
		state_mkapp(ST_CONFIG);
	}
#else
	if (create && state_mkapp(ST_CONFIG) != 0)
		return -1;
#endif
	return copy_out(out, size, file);
}

/* ---- the build tree ---- */

int state_out(const char *src, const char *machine, const char *mode, char *out, size_t size)
{
#if XSPE_FILE_SPEC_COMPLIANT
	(void)src;
	char cache[PATH_MAX], dir[PATH_MAX], name[PATH_MAX];
	if (state_app(ST_CACHE, cache, sizeof cache) != 0 || join_out(dir, sizeof dir, cache, "build") != 0)
		return -1;
	if (snprintf(name, sizeof name, "%s.%s", machine, mode) < 0)
		return -1;
	return join_out(out, size, dir, name);
#else
	int n = snprintf(out, size, "%s/build-kit/%s.%s", src, machine, mode);
	return n >= 0 && (size_t)n < size ? 0 : -1;
#endif
}
