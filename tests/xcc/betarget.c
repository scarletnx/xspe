/* betarget.c: a program for targets that a part of the toolchain refuses by name (betarget.cmake). */
static int value = 3;
void __xcc_start(void) { }
int main(void) { return value - 3; }
