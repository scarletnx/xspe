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

int main(int argc, char **argv)
{
	/* The child owns the runtime and the kit for its whole lifetime. */
	if (argc >= 3 && !strcmp(argv[1], "--run-kit")) {
		/* Only this executable has the APK library directory in its RUNPATH. */
		void *runtime = dlopen("libcbcaot_lib_a64.so", RTLD_NOW);
		void *kit = runtime ? dlopen(argv[2], RTLD_NOW) : NULL;
		int (*entry)(int, char **, char **) = kit ? dlsym(kit, "cbc_aot_main") : NULL;
		if (!entry) {
			fprintf(stderr, "%s: %s\n", argv[2], dlerror());
			return 1;
		}
		return entry(argc - 2, argv + 2, environ);
	}
	return xspe_gui_main(argc, argv);
}
