/* SPDX-License-Identifier: GPL-3.0-or-later */
/* binary trees of depth 4 to 16, made and freed: malloc and free, recursion */
#include <stdio.h>
#include <stdlib.h>
struct node { struct node *l, *r; };
static struct node *make(int d)
{
	struct node *n = malloc(sizeof *n);
	n->l = d ? make(d - 1) : 0;
	n->r = d ? make(d - 1) : 0;
	return n;
}
static long check(struct node *n) { return 1 + (n->l ? check(n->l) + check(n->r) : 0); }
static void drop(struct node *n)
{
	if (n->l) { drop(n->l); drop(n->r); }
	free(n);
}
int main(void)
{
	long total = 0;
	int d, i;
	for (d = 4; d <= 16; d += 2)
		for (i = 0; i < (1 << (16 - d + 4)); i++) {
			struct node *t = make(d);
			total += check(t);
			drop(t);
		}
	printf("trees %ld\n", total);
	return 0;
}
