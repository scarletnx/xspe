// LIBS: -lkernel32
/* moving, deleting and sizing files, each line with files of its own made by CreateFile (no CopyFile before it) */
#include "t.h"
static void mk(const char *n, const char *s) { DWORD w; HANDLE h = CreateFileA(n, GENERIC_WRITE, 0, 0, CREATE_ALWAYS, 0, 0); WriteFile(h, s, t_slen(s), &w, 0); CloseHandle(h); }
static char b[64]; static const char *rd(const char *n) { DWORD r = 0; HANDLE h = CreateFileA(n, GENERIC_READ, 1, 0, OPEN_EXISTING, 0, 0); if (h == INVALID_HANDLE_VALUE) return "(none)"; ReadFile(h, b, 63, &r, 0); b[r] = 0; CloseHandle(h); return b; }
static void moves(void) {
  mk("m_a", "aaa"); E0; T("1", "MoveFile", "%d", MoveFileA("m_a", "m_b")); T("aaa", "target has the content", "%s", rd("m_b")); T("(none)", "source is gone", "%s", rd("m_a"));
  mk("m_c", "ccc"); E0; T("0 183", "MoveFile onto an existing file", "%d %u", MoveFileA("m_c", "m_b"), E); T("aaa", "that file is unchanged", "%s", rd("m_b")); T("ccc", "the source too", "%s", rd("m_c"));
  mk("m_d", "ddd"); mk("m_e", "eeeeee"); T("1", "MoveFileEx REPLACE_EXISTING", "%d", MoveFileExA("m_d", "m_e", MOVEFILE_REPLACE_EXISTING)); T("ddd", "the new content, no old tail", "%s", rd("m_e")); T("(none)", "source is gone 2", "%s", rd("m_d"));
  mk("m_f", "fff"); T("1", "MoveFileEx REPLACE_EXISTING onto itself", "%d", MoveFileExA("m_f", "m_f", MOVEFILE_REPLACE_EXISTING)); T("fff", "it keeps its content", "%s", rd("m_f"));
  mk("m_g", "ggg"); T("1", "MoveFile onto itself", "%d", MoveFileA("m_g", "m_g")); T("ggg", "it keeps its content 2", "%s", rd("m_g"));
  mk("m_h", "hhh"); T("1", "MoveFile, only the case changes", "%d", MoveFileA("m_h", "M_H")); T("hhh", "it keeps its content 3", "%s", rd("m_h"));
  CreateDirectoryA("m_dir", 0); mk("m_dir\\x", "xxx"); T("1", "MoveFile of a directory", "%d", MoveFileA("m_dir", "m_dir2")); T("xxx", "its file came along", "%s", rd("m_dir2\\x"));
  E0; T("0 2", "MoveFile, source missing", "%d %u", MoveFileA("m_none", "m_z"), E); mk("m_i", "iii"); E0; T("0 3", "MoveFile into a missing directory", "%d %u", MoveFileA("m_i", "m_nodir\\i"), E); T("iii", "the source stays", "%s", rd("m_i")); }
static void sizes(void) { DWORD r, w; LARGE_INTEGER p; mk("s_a", "0123456789"); HANDLE h = CreateFileA("s_a", GENERIC_READ | GENERIC_WRITE, 0, 0, OPEN_EXISTING, 0, 0);
  SetFilePointer(h, 4, 0, FILE_BEGIN); T("1", "SetEndOfFile, smaller", "%d", SetEndOfFile(h)); T("4", "GetFileSize", "%u", GetFileSize(h, 0)); SetFilePointer(h, 8, 0, FILE_BEGIN); T("1", "SetEndOfFile, larger", "%d", SetEndOfFile(h)); T("8", "GetFileSize 2", "%u", GetFileSize(h, 0)); CloseHandle(h);
  mk("s_b", "ab"); h = CreateFileA("s_b", FILE_APPEND_DATA, 0, 0, OPEN_EXISTING, 0, 0); WriteFile(h, "cd", 2, &w, 0); CloseHandle(h); T("abcd", "FILE_APPEND_DATA writes at the end", "%s", rd("s_b"));
  mk("s_c", "abc"); h = CreateFileA("s_c", GENERIC_READ, 0, 0, OPEN_EXISTING, 0, 0); OVERLAPPED o = {0}; o.Offset = 100; r = 9; E0; T("0 38 0", "ReadFile with OVERLAPPED past the end", "%d %u %u", ReadFile(h, b, 4, &r, &o), E, r); r = 9; SetFilePointer(h, 0, 0, FILE_END); T("1 0", "ReadFile at the end", "%d %u", ReadFile(h, b, 4, &r, 0), r);
  E0; T("0 5", "WriteFile on a handle opened to read", "%d %u", WriteFile(h, "zz", 2, &w, 0), E); CloseHandle(h); T("abc", "the file is unchanged", "%s", rd("s_c")); }
static void shares(void) { mk("h_a", "aaa"); HANDLE h = CreateFileA("h_a", GENERIC_READ, 0, 0, OPEN_EXISTING, 0, 0), g; E0; g = CreateFileA("h_a", GENERIC_READ, 0, 0, OPEN_EXISTING, 0, 0); T("-1 32", "a second open when the first shares nothing", "%p %u", g, E); if (g != INVALID_HANDLE_VALUE) CloseHandle(g);
  E0; T("0 32", "DeleteFile of an open file", "%d %u", DeleteFileA("h_a"), E); CloseHandle(h); T("aaa", "it is still there", "%s", rd("h_a"));
  mk("h_b", "bbb"); h = CreateFileA("h_b", GENERIC_READ | DELETE, FILE_SHARE_READ | FILE_SHARE_DELETE, 0, OPEN_EXISTING, FILE_FLAG_DELETE_ON_CLOSE, 0); T("nz", "FILE_FLAG_DELETE_ON_CLOSE", "%p", h); CloseHandle(h); T("(none)", "gone after the close", "%s", rd("h_b"));
  mk("h_c", "ccc"); E0; h = CreateFileA("h_c", GENERIC_WRITE, 0, 0, CREATE_NEW, 0, 0); T("-1 80", "CREATE_NEW on an existing file", "%p %u", h, E); E0; h = CreateFileA("h_c", GENERIC_WRITE, 0, 0, OPEN_ALWAYS, 0, 0); T("nz 183", "OPEN_ALWAYS on an existing file", "%p %u", h, E); CloseHandle(h); T("ccc", "OPEN_ALWAYS keeps the content", "%s", rd("h_c")); E0; h = CreateFileA("h_c", GENERIC_WRITE, 0, 0, CREATE_ALWAYS, 0, 0); T("nz 183", "CREATE_ALWAYS on an existing file", "%p %u", h, E); CloseHandle(h); }
GROUPS({"moves", moves}, {"sizes", sizes}, {"sharing and creation", shares});
