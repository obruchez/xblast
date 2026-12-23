/*
 * w_bot.c - bot.c of the original, with a fixed place in memory for its tables
 *
 * The bots use their tables without checking x and y, like the game does with the map
 * (see w_map.c): a grenade next to the edge writes outside "laby_perf", a level without
 * a wall around it sends the search outside "laby_visit". They also read
 * "fuse_times[curBombTime]" with a time (32, 64 or 128) as index of a table of 3, and
 * copy all the bombs to a table of 100.
 *
 * So these tables get zeros around them: what the bots read outside a table is 0, and
 * what they write there stays there. The text of bot.c does not change: its own
 * declarations become pointers, set by Oracle_InitBotMemory.
 */
#define laby_perf (*Oracle_laby_perf)
#define laby_visit (*Oracle_laby_visit)
#define laby_shrink (*Oracle_laby_shrink)
#define bombes_tmp (*Oracle_bombes_tmp)
#define fuse_times (*Oracle_fuse_times)
#include "bot.c"
#include "oracle.h"

static struct
{
	int before[ORACLE_GUARD];
	int perf[MAZE_W][MAZE_H];
	int between1[ORACLE_GUARD];
	int visit[MAZE_W][MAZE_H];
	int between2[ORACLE_GUARD];
	int shrink[MAZE_W][MAZE_H];
	int after[ORACLE_GUARD];
} labyMemory;

static struct
{
	Explosion table[100];
	Explosion after[ORACLE_GUARD];
} bombesMemory;

static struct
{
	int table[NUM_FUSES];
	int after[ORACLE_GUARD];
} fuseMemory = { {SHORT_FUSE, BOMB_TIME, LONG_FUSE} };

void
Oracle_InitBotMemory (void)
{
	Oracle_laby_perf = &labyMemory.perf;
	Oracle_laby_visit = &labyMemory.visit;
	Oracle_laby_shrink = &labyMemory.shrink;
	Oracle_bombes_tmp = &bombesMemory.table;
	Oracle_fuse_times = &fuseMemory.table;
}
