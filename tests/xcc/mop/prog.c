#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
struct p { char n[8]; double v; long long k; };
static int by(const void *a, const void *b) { double x = ((const struct p *)a)->v, y = ((const struct p *)b)->v; return (x > y) - (x < y); }
int main(int argc, char **argv)
{
	struct p *q = malloc(5 * sizeof *q); char s[64]; int i; FILE *f;
	for (i = 0; i < 5; i++) { snprintf(q[i].n, 8, "n%d", i); q[i].v = sin(i * 1.5) * 100; q[i].k = -7000000000LL * i; }
	qsort(q, 5, sizeof *q, by);
	for (i = 0; i < 5; i++) printf("%-4s %9.4f %lld %08x\n", q[i].n, q[i].v, q[i].k, (unsigned)q[i].k);
	sprintf(s, "%g %e %s", strtod("2.5e-3", 0), 1e100, strchr("abc/def", '/'));
	puts(s); printf("%d %s\n", argc, argv[0] ? "arg" : "none"); fprintf(stderr, "err\n"); free(q);
	f = fopen("t.txt", "w"); fputs("one\n", f); fclose(f);
	f = fopen("t.txt", "a"); fputs("two\n", f); fclose(f);
	f = fopen("t.txt", "r"); while (fgets(s, sizeof s, f)) printf("read %s", s);
	fseek(f, 4, SEEK_SET); printf("at 4: %c\n", fgetc(f)); fclose(f);
	printf("%d %d\n", remove("t.txt"), fopen("t.txt", "r") == NULL);
	return 7;
}
