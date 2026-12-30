/* engfile.c - which file has the entries of each engine (docs/ctil.md, "Engines").
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "lisp.h"

#include <string.h>

/* the file that called (%engine 'NAME) last, for each name: where the engine's entries are, which --emit --engine
 * lowers and takes the SHA-256 of */
#define ENGINE_NAMES 64
static struct {
	char name[64];
	int file;
} engine_files[ENGINE_NAMES];

int engine_file(const char *name)
{
	int i;
	for (i = 0; i < ENGINE_NAMES && engine_files[i].file; i++)
		if (!strcmp(engine_files[i].name, name))
			return engine_files[i].file;
	return 0;
}

void engine_note_file(L name, L form)
{
	int i;
	if (!SYMBOLP(name) || strlen(SYM_NAME(name)) >= sizeof engine_files[0].name)
		ctil_error(form, "%%ENGINE: %s is not an engine's name (a symbol of %d characters at most)", print_to_string(name, 1),
			   (int)sizeof engine_files[0].name - 1);
	for (i = 0; i < ENGINE_NAMES && engine_files[i].file && strcmp(engine_files[i].name, SYM_NAME(name)); i++)
		;
	if (i == ENGINE_NAMES)
		ctil_error(form, "%%ENGINE %s: %d engines are named already, the most engfile.c keeps (ENGINE_NAMES)",
			   SYM_NAME(name), ENGINE_NAMES);
	strcpy(engine_files[i].name, SYM_NAME(name));
	engine_files[i].file = (int)OBJ_FILE(form);
}
