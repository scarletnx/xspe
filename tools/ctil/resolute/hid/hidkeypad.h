/* hidkeypad.h - the keyboard as slot 0's pad: made by tools/isagen/keypad.lisp from src/lib/hidkeys.lisp's
 * solve (lib_hidkeypad checks it). Do not edit. */
static const struct {
	unsigned short usage;
	unsigned char kind, index;
} ctil_hid_keypad_keys[] = {
	{0x52, 0, 4}, /* up */
	{0x50, 0, 7}, /* left */
	{0x51, 0, 6}, /* down */
	{0x4F, 0, 5}, /* right */
	{0x0C, 0, 12}, /* north */
	{0x0D, 0, 15}, /* west */
	{0x0E, 0, 14}, /* south */
	{0x0F, 0, 13}, /* east */
	{0x1A, 1, 1}, /* ly- */
	{0x04, 1, 0}, /* lx- */
	{0x16, 2, 1}, /* ly+ */
	{0x07, 2, 0}, /* lx+ */
	{0x17, 1, 3}, /* ry- */
	{0x09, 1, 2}, /* rx- */
	{0x0A, 2, 3}, /* ry+ */
	{0x0B, 2, 2}, /* rx+ */
	{0x15, 0, 10}, /* l1 */
	{0x18, 0, 11}, /* r1 */
	{0x21, 0, 8}, /* l2 */
	{0x25, 0, 9}, /* r2 */
	{0x19, 0, 1}, /* l3 */
	{0x11, 0, 2}, /* r3 */
	{0x28, 0, 3}, /* start */
	{0x2A, 0, 0}, /* select */
	{0x05, 0, 16}, /* home */
	{0x1C, 0, 17}, /* misc1 */
};
