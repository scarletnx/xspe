/* btil's driver: the bootstrap of ctil, which lowers ctil's own parts (docs/ctil.md, "Engines") into the first ctil.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *   btil --read FILE...                      print every form read
 *   btil --eval FILE...                      load the prelude, then evaluate the files
 *   btil --emit OUT.c --engine NAME [--prefix NAME] FILE...
 *                                            evaluate the files, then lower the entries of engine NAME to C99
 *
 * Before a mode: --set NAME=VALUE, a setting the Lisp reads with (%SETTING "NAME"). There is no other option: the
 * plans of loops, the caches, the workers, the resolutes and the kits are ctil's (tools/ctil/c/main.c).
 */
#include "lisp.h"
#include "lower.h"

#include <stdlib.h>
#include <string.h>

struct ctil_opts ctil_opt = {.workers = 1, .independent = "serial"};

const char *ctil_setting(const char *name)
{
	int k;
	for (k = 0; k < ctil_opt.nsets; k++)
		if (strlen(name) == ctil_opt.set_name_len[k] && !strncmp(ctil_opt.set_name[k], name, ctil_opt.set_name_len[k]))
			return ctil_opt.set_value[k];
	return NULL;
}

static void usage(void)
{
	fputs("usage: btil [--set NAME=VALUE] --read FILE...\n"
	      "       btil [--set NAME=VALUE] --eval FILE...\n"
	      "       btil [--set NAME=VALUE] --emit OUT.c --engine NAME [--prefix NAME] FILE...\n",
	      stderr);
	exit(2);
}

static void set_option(const char *v)
{
	const char *eq = strchr(v, '=');
	if (!eq || eq == v)
		usage();
	if (ctil_opt.nsets == CTIL_SETS_MAX) {
		fprintf(stderr, "btil: --set %s: %d settings are the most (CTIL_SETS_MAX)\n", v, CTIL_SETS_MAX);
		exit(2);
	}
	ctil_opt.set_name[ctil_opt.nsets] = v;
	ctil_opt.set_name_len[ctil_opt.nsets] = (size_t)(eq - v);
	ctil_opt.set_value[ctil_opt.nsets++] = eq + 1;
}

static void read_files(int n, char **files)
{
	int i;
	L x;
	for (i = 0; i < n; i++)
		for (x = read_file(files[i]); CONSP(x); x = CDR(x)) {
			prin1(stdout, CAR(x));
			putchar('\n');
		}
}

int main(int argc, char **argv)
{
	const char *mode = NULL, *out = NULL, *engine = NULL;
	jmp_buf jb;
	int i;
	for (i = 1; i < argc && !strncmp(argv[i], "--", 2); i++) {
		if (!strcmp(argv[i], "--read") || !strcmp(argv[i], "--eval")) {
			mode = argv[i];
			continue;
		}
		if (i + 1 == argc)
			usage();
		if (!strcmp(argv[i], "--set"))
			set_option(argv[++i]);
		else if (!strcmp(argv[i], "--emit"))
			mode = argv[i], out = argv[++i];
		else if (!strcmp(argv[i], "--engine"))
			engine = argv[++i];
		else if (!strcmp(argv[i], "--prefix"))
			ctil_prefix = argv[++i];
		else
			usage();
	}
	if (!mode || i == argc || (out && !engine))
		usage();
	gc_init(&jb);
	lisp_init_symbols();
	add_feature(":CTIL");
	ctil_err_jmp = &jb;
	if (CTIL_SETJMP(jb)) {
		fflush(stdout);
		fprintf(stderr, "btil: %s\n", ctil_err_msg);
		if (out)
			remove(out);
		return 1;
	}
	if (!strcmp(mode, "--read")) {
		SYM_VALUE(intern("*PACKAGE*")) = pkg_user->obj;
		read_files(argc - i, argv + i);
		if (fflush(stdout) != 0 || ferror(stdout))
			ctil_error(ABSENT, "cannot write stdout");
		return 0;
	}
	eval_init();
	builtins_init();
	builtin_natives_init();
	engine_init();
	eval_prims_init();
	lower_init();
	load_file(ctil_lisp_paths[0]);
	load_file(ctil_lisp_paths[1]);
	SYM_VALUE(intern("*PACKAGE*")) = pkg_user->obj;
	for (; i < argc; i++)
		load_file(argv[i]);
	if (out) {
		int bad;
		FILE *f = fopen(out, "wb");
		if (!f)
			ctil_error(ABSENT, "cannot write %s", out);
		lower_program(f, "", engine);
		bad = (fflush(f) != 0) | (ferror(f) != 0);
		if (fclose(f) != 0 || bad)
			ctil_error(ABSENT, "cannot write %s", out);
	} else if (fflush(stdout) != 0 || ferror(stdout)) {
		ctil_error(ABSENT, "cannot write stdout");
	}
	return 0;
}
