/* framelook.c - the kit's look of the frame wait's test (tests/hostisa/framewait.c), in a file of its own as a kit's
 * is: on macOS framewait.h defines a weak present_look, which the link replaces with this one.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
void test_look(void);
void t_present_look(void);
void t_present_look(void) { test_look(); }
