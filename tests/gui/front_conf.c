/* SPDX-License-Identifier: GPL-3.0-or-later */
/* front_conf.c: fault-injected regression tests for tools/gui/front.c's conf_text, conf_merge,
   fe_conf_load, fe_conf_save, and fe_conf_again (#4382). Verifies that a read error (ferror) is
   never mistaken for a missing, cut, or externally-edited file, and that a transient read error
   recovers cleanly on the next try. */
#include "port.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

static int fault_mode; /* 0: off, 1: error on second fread, 2: error on first fread */
static size_t fault_limit;
static int fault_errno;
static FILE *fault_stream;
static int fault_err_set;

static size_t test_fread(void *ptr, size_t size, size_t nmemb, FILE *stream)
{
	if (fault_mode && size == 1) {
		if (fault_stream == stream) {
			fault_err_set = 1;
			errno = fault_errno;
			return 0;
		}
		size_t want = nmemb;
		if (want > fault_limit)
			want = fault_limit;
		size_t got = want ? fread(ptr, 1, want, stream) : 0;
		fault_stream = stream;
		if (fault_mode == 2 || got == 0) {
			fault_err_set = 1;
			errno = fault_errno;
		}
		return got;
	}
	return fread(ptr, size, nmemb, stream);
}

static int test_ferror(FILE *stream)
{
	if (fault_mode && fault_stream == stream && fault_err_set)
		return 1;
	return ferror(stream);
}

static int test_fclose(FILE *stream)
{
	if (fault_stream == stream) {
		fault_stream = NULL;
		fault_err_set = 0;
	}
	return fclose(stream);
}

#define fread test_fread
#define ferror test_ferror
#define fclose test_fclose
#include "front.c"
#undef fread
#undef ferror
#undef fclose

static char last_say[1024];
static int say_count;

static void capture_say(void *ui, const char *s, int kind)
{
	(void)ui;
	(void)kind;
	snprintf(last_say, sizeof last_say, "%s", s ? s : "");
	say_count++;
}

static void write_text(const char *path, const char *text)
{
	FILE *f = fopen(path, "w");
	if (!f) {
		fprintf(stderr, "FAIL: fopen(%s) for write: %s\n", path, strerror(errno));
		exit(1);
	}
	fputs(text, f);
	fclose(f);
}

static char *slurp_raw(const char *path)
{
	FILE *f = fopen(path, "r");
	if (!f)
		return NULL;
	size_t cap = 4096, n = 0, got;
	char *s = xmalloc(cap);
	while ((got = fread(s + n, 1, cap - n - 1, f)) > 0)
		if ((n += got) + 1 == cap)
			s = xrealloc(s, cap *= 2);
	s[n] = 0;
	fclose(f);
	return s;
}

static int file_exists(const char *path)
{
	struct stat st;
	return stat(path, &st) == 0;
}

static int fails;

static void check(int cond, const char *what)
{
	if (!cond) {
		fprintf(stderr, "FAIL: %s\n", what);
		fails++;
	}
}

static void init_fe(Fe *a, const char *dir, const char *conf)
{
	memset(a, 0, sizeof *a);
	a->say = capture_say;
	last_say[0] = 0;
	say_count = 0;
	fe_init(a, "xmb", "xmb", dir, conf, 1, 1, NULL);
}

int main(void)
{
	char dir[256], conf[512], was[512];
	snprintf(dir, sizeof dir, "front-conf-test-%ld", (long)getpid());
	mkdir(dir, 0700);
	snprintf(conf, sizeof conf, "%s/test.cfg", dir);
	snprintf(was, sizeof was, "%s/test.cfg.was", dir);

	const char *initial =
		"games.0=/games/a\n"
		"jobs=4\n"
		"ui.theme=Forest\n"
		"opt.ps1.hle.--bios=/a/bios.bin\n";

	/* 1. Mid-read error (< half of file) during fe_conf_again: must NOT treat as cut, write .was, or overwrite */
	remove(was);
	write_text(conf, initial);
	Fe a;
	init_fe(&a, dir, conf);
	check(a.nconf == 4, "case1: loaded 4 settings");

	const char *external =
		"games.0=/games/a\n"
		"jobs=4\n"
		"ui.theme=Sunset\n"
		"opt.ps1.hle.--bios=/a/bios.bin\n";
	write_text(conf, external);

	fault_mode = 1;
	fault_limit = 10; /* < half of file */
	fault_errno = EIO;
	last_say[0] = 0;
	fe_conf_again(&a);
	fault_mode = 0;

	check(!a.conf_cut, "case1: read error (< half) must not set conf_cut");
	check(!file_exists(was), "case1: read error (< half) must not create .was");
	check(strstr(last_say, "Could not read") != NULL || strstr(last_say, "could not read") != NULL,
	      "case1: menu reports read error");
	char *disk = slurp_raw(conf);
	check(disk && strcmp(disk, external) == 0, "case1: on-disk file stays intact after fe_conf_again read error");
	free(disk);
	fe_quit(&a);

	/* 2. Mid-read error (> half of file, on first fread with errno=0 -> EIO) during fe_conf_put:
	      must NOT drop settings from tail, must NOT overwrite file, must return 0 */
	remove(was);
	write_text(conf, initial);
	init_fe(&a, dir, conf);
	write_text(conf, external);

	fault_mode = 2;
	fault_limit = 55; /* > half of file, cuts off opt.ps1.hle.--bios */
	fault_errno = 0;  /* verify CONF_ERR falls back to EIO when libc leaves errno=0 */
	last_say[0] = 0;
	int ok = fe_conf_put(&a, "jobs", "5");
	fault_mode = 0;

	check(ok == 0, "case2: fe_conf_put returns 0 on read error (> half)");
	check(fe_conf_get(&a, "opt.ps1.hle.--bios") != NULL,
	      "case2: settings past the read error point must not be dropped from memory");
	check(!a.conf_cut, "case2: conf_cut stays 0");
	check(strstr(last_say, "could not read") != NULL || strstr(last_say, "Could not read") != NULL,
	      "case2: menu reports read error on save");
	disk = slurp_raw(conf);
	check(disk && strcmp(disk, external) == 0, "case2: on-disk file stays intact after save read error");
	free(disk);

	/* 3. Transient read error clears on the second try: save succeeds, merges external ui.theme=Sunset, keeps jobs=5 */
	last_say[0] = 0;
	ok = fe_conf_put(&a, "jobs", "5");
	check(ok == 1, "case3: retry after transient read error succeeds");
	check(!a.conf_bad, "case3: conf_bad resets to 0 on successful retry");
	check(fe_conf_get(&a, "ui.theme") && strcmp(fe_conf_get(&a, "ui.theme"), "Sunset") == 0,
	      "case3: external change merged on retry");
	check(fe_conf_get(&a, "jobs") && strcmp(fe_conf_get(&a, "jobs"), "5") == 0,
	      "case3: local change kept on retry");
	check(fe_conf_get(&a, "opt.ps1.hle.--bios") &&
	      strcmp(fe_conf_get(&a, "opt.ps1.hle.--bios"), "/a/bios.bin") == 0,
	      "case3: untouched setting preserved on retry");
	disk = slurp_raw(conf);
	check(disk && strstr(disk, "ui.theme=Sunset\n") && strstr(disk, "jobs=5\n") &&
	      strstr(disk, "opt.ps1.hle.--bios=/a/bios.bin\n"),
	      "case3: on-disk file has merged settings after retry");
	free(disk);
	fe_quit(&a);

	/* 4. Read error at startup (fe_conf_load): refuses to overwrite file on later save */
	write_text(conf, initial);
	fault_mode = 1;
	fault_limit = 12;
	fault_errno = EIO;
	init_fe(&a, dir, conf);
	fault_mode = 0;

	check(strstr(last_say, "Could not read") != NULL || strstr(last_say, "could not read") != NULL,
	      "case4: startup read error is reported");
	last_say[0] = 0;
	ok = fe_conf_put(&a, "jobs", "9");
	check(ok == 0, "case4: save refused after startup read error");
	disk = slurp_raw(conf);
	check(disk && strcmp(disk, initial) == 0, "case4: startup read error never overwrites file");
	free(disk);
	fe_quit(&a);

	/* 5. Missing file at startup (ENOENT) is NOT a read error: saving creates the file cleanly */
	remove(conf);
	init_fe(&a, dir, conf);
	ok = fe_conf_put(&a, "jobs", "6");
	check(ok == 1, "case5: missing file at startup still allows saving");
	disk = slurp_raw(conf);
	check(disk && strstr(disk, "jobs=6\n") != NULL, "case5: new file written cleanly");
	free(disk);
	fe_quit(&a);

	/* 6. fe_conf_again EIO followed by conf_hold=1 save (fe_game_start -> fe_commit_next -> fe_conf_save):
	      must refuse overwrite while conf_hold is active, and recover once read succeeds */
	write_text(conf, initial);
	init_fe(&a, dir, conf);
	write_text(conf, external);
	fault_mode = 1;
	fault_limit = 10;
	fault_errno = EIO;
	fe_conf_again(&a);
	fault_mode = 0;
	a.conf_hold = 1;
	ok = fe_conf_put(&a, "jobs", "7");
	a.conf_hold = 0;
	check(ok == 0, "case6: conf_hold save after fe_conf_again EIO must return 0");
	disk = slurp_raw(conf);
	check(disk && strcmp(disk, external) == 0,
	      "case6: on-disk file stays intact after fe_conf_again EIO + conf_hold save");
	free(disk);
	/* Retry once read succeeds: merges external ui.theme=Sunset and writes jobs=7 */
	ok = fe_conf_put(&a, "jobs", "7");
	check(ok == 1, "case6: retry after conf_hold EIO succeeds");
	disk = slurp_raw(conf);
	check(disk && strstr(disk, "ui.theme=Sunset\n") && strstr(disk, "jobs=7\n"),
	      "case6: merged settings saved after transient EIO clears");
	free(disk);
	fe_quit(&a);

	/* 7. Lines without '=' (user comments and blank lines) stay intact across saves (#4267) */
	const char *with_notes =
		"# my settings\n"
		"games.0=/games/a\n"
		"\n"
		"# build jobs\n"
		"jobs=4\n"
		"# trailing note\n";
	write_text(conf, with_notes);
	init_fe(&a, dir, conf);
	check(a.nconf == 2, "case7: notes do not count as settings");
	ok = fe_conf_put(&a, "jobs", "8");
	check(ok == 1, "case7: save with notes succeeds");
	disk = slurp_raw(conf);
	check(disk &&
	      strcmp(disk,
		     "# my settings\n"
		     "games.0=/games/a\n"
		     "\n"
		     "# build jobs\n"
		     "jobs=8\n"
		     "# trailing note\n") == 0,
	      "case7: comments and blank lines preserved in place after edit");
	free(disk);
	fe_quit(&a);

	remove(conf);
	remove(was);
	rmdir(dir);

	if (fails) {
		fprintf(stderr, "front_conf: %d failure(s)\n", fails);
		return 1;
	}
	printf("front_conf: all 7 cases passed\n");
	return 0;
}
