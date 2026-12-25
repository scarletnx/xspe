#include "t.h"
static void hello(void) { T("7", "seven", "%d", 7); E0; T("57005", "err", "%u", E); }
GROUPS({"hello", hello});
