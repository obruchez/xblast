/* w_random.c - random.c of the original, plus the dump of its state (GPL-2.0-or-later). */
#include "random.c"
#include "oracle.h"

void
Oracle_DumpRandom (void)
{
	int k;

	Oracle_Field ("random.gRand");
	Oracle_Put ((int)gRand);
	Oracle_Field ("random.i97");
	Oracle_Put (i97);
	Oracle_Field ("random.j97");
	Oracle_Put (j97);
	Oracle_Field ("random.c");
	Oracle_PutDouble (c);
	Oracle_Field ("random.u");
	for (k = 0; k < 97; k++) {
		Oracle_PutDouble (u[k]);
	}
}
