/* SPDX-License-Identifier: GPL-3.0-or-later */
/* state.h - where persistent state goes: one resolver, one table per platform (docs/design.md) */

#ifndef XSPE_STATE_H
#define XSPE_STATE_H

#include <stddef.h>

#ifndef XSPE_FILE_SPEC_COMPLIANT
#define XSPE_FILE_SPEC_COMPLIANT 0
#endif

enum state_kind {
	ST_DATA,    /* the source clone and the kits */
	ST_CONFIG,  /* <prog>.cfg */
	ST_CACHE,   /* build trees and the two cmake caches */
	ST_LOG,     /* log.txt */
	ST_RUNTIME, /* temporary files */
};

/* the platform base for KIND, or -1 with a message. The only reader of the environment. */
int state_base(enum state_kind kind, char *out, size_t size);

/* BASE/<app>, where <app> is "xspe", or "dev.xspe.gui" on macOS in spec mode */
int state_app(enum state_kind kind, char *out, size_t size);

/* create BASE with 0755 and BASE/<app> with 0700, and never change the mode of an existing directory */
int state_mkapp(enum state_kind kind);

/* create PATH and its missing parents with 0700, and never change the mode of an existing directory */
int state_mkdir(const char *path);

/* 1 when PATH is inside a .app: it holds Contents/, or its parent holds Info.plist */
int state_in_bundle(const char *path);

/* 1 when DIR is a source tree of xspe */
int state_is_tree(const char *dir);

/* the source tree to use when --src and the walk found none: <exe>/src when the
   folder is writable and not a bundle, else the platform root, else an old clone
   used in place. The result is a tree that exists, or a path to clone into. */
int state_src(const char *self, char *out, size_t size);

/* the config file of PROG: creates its folder when CREATE is set, and copies the
   portable file once when the spec file is absent. The old file stays. */
int state_conf(const char *prog, int create, char *out, size_t size);

/* the build tree of SRC for MACHINE.MODE */
int state_out(const char *src, const char *machine, const char *mode, char *out, size_t size);

#endif
