/* w_player.c - player.c of the original, plus the dump of its level configuration (GPL-2.0-or-later). */
#include "player.c"
#include "oracle.h"

void
Oracle_DumpPlayerConfig (void)
{
	int k;

	Oracle_Field ("player.minRange");
	Oracle_Put (minRange);
	Oracle_Field ("player.minBombs");
	Oracle_Put (minBombs);
	Oracle_Field ("player.recLives");
	Oracle_Put (recLives);
	Oracle_Field ("player.specialBombs");
	Oracle_Put (specialBombs);
	Oracle_Field ("player.reviveHealth");
	Oracle_Put (reviveHealth);
	Oracle_Field ("player.initHealth");
	Oracle_Put (initHealth);
	Oracle_Field ("player.initFlags");
	Oracle_Put ((int)initFlags);
	Oracle_Field ("player.revFlags");
	Oracle_Put ((int)revFlags);
	Oracle_Field ("player.playersAllowed");
	Oracle_Put (playersAllowed);
	Oracle_Field ("player.pos0Cnt");
	Oracle_Put (pos0Cnt);
	/* start positions of the level file, before they are shuffled */
	Oracle_Field ("player.pos0");
	for (k = 0; k < pos0Cnt; k++) {
		Oracle_Put (pos0[k].x);
		Oracle_Put (pos0[k].y);
	}
}
