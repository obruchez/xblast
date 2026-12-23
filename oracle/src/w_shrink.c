/* w_shrink.c - shrink.c of the original, plus the dump of its state (GPL-2.0-or-later). */
#include "shrink.c"
#include "oracle.h"

void
Oracle_DumpShrink (void)
{
	Oracle_Field ("shrink.type");
	Oracle_Put (shrinkType);
	/* positions of the two cursors in the shrink table (-1: no table) */
	Oracle_Field ("shrink.ptr");
	Oracle_Put ((shrink_data != NULL && shrink_ptr != NULL) ? (int)(shrink_ptr - shrink_data) : -1);
	Oracle_Field ("shrink.ptr1");
	Oracle_Put ((shrink_data != NULL && shrink_ptr1 != NULL) ? (int)(shrink_ptr1 - shrink_data) : -1);
	Oracle_Field ("shrink.soundFlipflop");
	Oracle_Put ((int)soundFlipflop);
}

void
Oracle_DumpShrinkConfig (void)
{
	const ShrinkGeneric *ptr;
	int n = 0;

	Oracle_Field ("shrink.type");
	Oracle_Put (shrinkType);
	/* the shrink table, up to and including its last entry (time = 2 * GAME_TIME) */
	for (ptr = shrink_ptr; ptr != NULL; ptr++) {
		n++;
		if (ptr->time == 2 * GAME_TIME) {
			break;
		}
	}
	Oracle_Field ("shrink.tableSize");
	Oracle_Put (n);
	Oracle_Field ("shrink.table");
	for (ptr = shrink_ptr; n > 0; ptr++, n--) {
		Oracle_Put (ptr->time);
		Oracle_Put ((int)ptr->block);
		Oracle_Put (ptr->x);
		Oracle_Put (ptr->y);
	}
}
