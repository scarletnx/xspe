/* SPDX-License-Identifier: GPL-3.0-or-later
   climain.c: the Android app's program for its builds, options and syncs, lib/<abi>/libxspe_cli.so (tools/dist/dist.sh):
   xmb.c's main, which dist.sh renames xspe_gui_main for the app, as a program of its own. The app (libmain.so in
   app_process) cannot run itself again; it runs this one from its native library folder, the one folder an app may
   run programs from (tools/gui/front.c, self_path), with the command line it gave its own children. */
#include <dlfcn.h>
#include <stdio.h>
#include <string.h>

extern char **environ;
int xspe_gui_main(int argc, char **argv);

static int load_error(const char *path)
{
	const char *err = dlerror();
	fprintf(stderr, "%s: %s\n", path, err ? err : "unknown error");
	return 1;
}

int main(int argc, char **argv)
{
	/* The child owns the runtime and the kit for its whole lifetime. */
	if (argc >= 2 && !strcmp(argv[1], "--run-kit")) {
		if (argc < 3) {
			fprintf(stderr, "usage: %s --run-kit KIT [ARGS...]\n", argv[0]);
			return 2;
		}
		/* Only this executable has the APK library directory in its RUNPATH. */
		const char *runtime = "libcbcaot_lib_a64.so";
		if (!dlopen(runtime, RTLD_NOW))
			return load_error(runtime);
		void *kit = dlopen(argv[2], RTLD_NOW);
		if (!kit)
			return load_error(argv[2]);
		void *symbol = dlsym(kit, "cbc_aot_main");
		if (!symbol)
			return load_error(argv[2]);
		int (*entry)(int, char **, char **);
		memcpy(&entry, &symbol, sizeof entry);
		return entry(argc - 2, argv + 2, environ);
	}
	return xspe_gui_main(argc, argv);
}
