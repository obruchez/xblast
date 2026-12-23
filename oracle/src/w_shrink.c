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
