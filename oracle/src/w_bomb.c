/* w_bomb.c - bomb.c of the original, plus the dump of its state (GPL-2.0-or-later). */
#include "xblast.h"

/* "bombMaze" becomes a pointer to a table with zeros before and after (see w_map.c): a
   player who walks out of the map on the left comes back on the right, one square after
   the last column, and can drop a bomb there. The text of bomb.c is not modified. */
#define bombMaze (*Oracle_bombMaze)
/* CheckDistribExpl uses the row of each bomb as an index in a table of 13 rows. A bomb that
   jumped out of the map has a row outside this table. The function of the original gets
   another name, and the one below gives it a copy of the table with zeros around it. */
#define CheckDistribExpl Oracle_OriginalCheckDistribExpl
#include "bomb_body.c"
#undef CheckDistribExpl
#include "oracle.h"

int
CheckDistribExpl (unsigned *distExtra, int freeBlocks)
{
	static struct
	{
		unsigned before[ORACLE_GUARD];
		unsigned table[MAZE_H];
		unsigned after[ORACLE_GUARD];
	} memory;

	memset (&memory, 0, sizeof (memory));
	memcpy (memory.table, distExtra, sizeof (memory.table));
	freeBlocks = Oracle_OriginalCheckDistribExpl (memory.table, freeBlocks);
	memcpy (distExtra, memory.table, sizeof (memory.table));
	return freeBlocks;
}

static struct
{
	Explosion *before[ORACLE_GUARD];
	Explosion *table[MAZE_W][MAZE_H];
	Explosion *after[ORACLE_GUARD];
} bombMemory;

void
Oracle_InitBombMemory (void)
{
	Oracle_bombMaze = &bombMemory.table;
}

void
Oracle_DumpBombs (void)
{
	const Explosion *ptr;
	int n;

	Oracle_Field ("bomb.slowMotionBurst");
	Oracle_Put (slowMotionBurst);
	Oracle_Field ("bomb.nextNasty");
	Oracle_Put (nextNasty);
	Oracle_Field ("bomb.ceilNasty");
	Oracle_Put (ceilNasty);
	Oracle_Field ("bomb.curBombTime");
	Oracle_Put (curBombTime);
	Oracle_Field ("bomb.numExpl");
	Oracle_Put (numExpl);
	/* the list of bombs has a variable length: it comes last */
	n = 0;
	for (ptr = exploList; ptr != NULL; ptr = ptr->next) {
		n++;
	}
	Oracle_Field ("bomb.count");
	Oracle_Put (n);
	Oracle_Field ("bomb.list");
	for (ptr = exploList; ptr != NULL; ptr = ptr->next) {
		Oracle_Put (ptr->player != NULL ? (int)(ptr->player - player_stat) : -1);
		Oracle_Put (ptr->range);
		Oracle_Put (ptr->x);
		Oracle_Put (ptr->y);
		Oracle_Put (ptr->dx);
		Oracle_Put (ptr->dy);
		Oracle_Put ((int)ptr->dir);
		Oracle_Put ((int)ptr->malfunction);
		Oracle_Put (ptr->count);
		Oracle_Put (ptr->countslower);
		Oracle_Put (ptr->countslower2);
		Oracle_Put (ptr->blink);
		Oracle_Put ((int)ptr->type);
		Oracle_Put (ptr->typeExtr);
		Oracle_Put ((int)ptr->burnOut);
		Oracle_Put (ptr->anime);
		Oracle_Put (ptr->nextAnime);
		Oracle_Put ((int)ptr->isMorphed);
		Oracle_Put (ptr->isSniping);
		Oracle_Put (ptr->stop);
		Oracle_Put (ptr->jump);
	}
}

static int
ClickIndex (XBBombClickFunc func)
{
	int i;

	for (i = 0; bombClickTable[i].key != NULL; i++) {
		if (bombClickTable[i].value == (void *)func) {
			return i;
		}
	}
	return -1;
}

void
Oracle_DumpBombConfig (void)
{
	/* the three click functions, as their first position in bombClickTable */
	Oracle_Field ("bomb.bombClick");
	Oracle_Put (ClickIndex (doBombClick));
	Oracle_Field ("bomb.wallClick");
	Oracle_Put (ClickIndex (doWallClick));
	Oracle_Field ("bomb.playerClick");
	Oracle_Put (ClickIndex (doPlayerClick));
	Oracle_Field ("bomb.initialBombDir");
	Oracle_Put (initialBombDir);
	Oracle_Field ("bomb.curBombTime");
	Oracle_Put (curBombTime);
	Oracle_Field ("bomb.hauntFactor");
	Oracle_Put (hauntFactor);
	Oracle_Field ("bomb.defaultBMT");
	Oracle_Put (defaultBMT);
	Oracle_Field ("bomb.specialBMT");
	Oracle_Put (specialBMT);
	Oracle_Field ("bomb.evilBMT");
	Oracle_Put (evilBMT);
	Oracle_Field ("bomb.ceilNasty");
	Oracle_Put (ceilNasty);
	Oracle_Field ("bomb.gentleNasty");
	Oracle_Put (gentleNasty);
	Oracle_Field ("bomb.rangeNasty");
	Oracle_Put (rangeNasty);
	Oracle_Field ("bomb.nextNasty");
	Oracle_Put (nextNasty);
	Oracle_Field ("bomb.slowMotionBurst");
	Oracle_Put (slowMotionBurst);
}
