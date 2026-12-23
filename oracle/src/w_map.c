/* w_map.c - map.c of the original, plus the dump of its state (GPL-2.0-or-later). */
#include "xblast.h"

/* The original reads and writes outside its tables (an explosion at the edge of the map
   looks at the squares next to it). What it finds there depends on where the compiler
   puts the variables. The oracle fixes it: "maze" and "extra" become pointers into one
   block of memory, "maze", then "extra", with zeros before and after. The two tables of
   the explosions get zeros around them too. The text of map.c is not modified. */
#define maze (*Oracle_maze)
#define extra (*Oracle_extra)
/* The flags that say which squares to draw again are written without a check too
   (MarkMazeTile): a flame that leaves the map at the bottom sets a flag far after the end
   of "redrawStat". They get zeros around them, so that they never touch the game. */
#define redrawMaze (*Oracle_redrawMaze)
#define redrawStat (*Oracle_redrawStat)
/* map.c without its #include line (made by build.sh): the headers must come before the
   two names above change */
#include "map_body.c"
#include "oracle.h"

static struct
{
	BMMapTile before[ORACLE_GUARD];
	BMMapTile mazeTable[MAZE_W + 1][MAZE_H + 1];
	BMMapTile extraTable[MAZE_W][MAZE_H];
	BMMapTile after[ORACLE_GUARD];
} mapMemory;

static struct
{
	col before[ORACLE_GUARD];
	col first[MAZE_W];
	col middle[ORACLE_GUARD];
	col second[MAZE_W];
	col after[ORACLE_GUARD];
} explMemory;

static struct
{
	unsigned before[ORACLE_GUARD];
	unsigned mazeFlags[MAZE_H];
	unsigned statFlags[STAT_H + 1];
	unsigned after[ORACLE_GUARD];
} redrawMemory;

void
Oracle_InitMapMemory (void)
{
	Oracle_redrawMaze = &redrawMemory.mazeFlags;
	Oracle_redrawStat = &redrawMemory.statFlags;
	Oracle_maze = &mapMemory.mazeTable;
	Oracle_extra = &mapMemory.extraTable;
	explMaze = explMemory.first;
	oldExplMaze = explMemory.second;
}

void
Oracle_DumpMap (void)
{
	int x, y;

	Oracle_Field ("map.maze");
	for (x = 0; x < MAZE_W + 1; x++) {
		for (y = 0; y < MAZE_H + 1; y++) {
			Oracle_Put ((int)maze[x][y]);
		}
	}
	Oracle_Field ("map.extra");
	for (x = 0; x < MAZE_W; x++) {
		for (y = 0; y < MAZE_H; y++) {
			Oracle_Put ((int)extra[x][y]);
		}
	}
	Oracle_Field ("map.explMaze");
	for (x = 0; x < MAZE_W; x++) {
		for (y = 0; y < MAZE_H; y++) {
			Oracle_Put ((int)explMaze[x][y]);
		}
	}
	Oracle_Field ("map.oldExplMaze");
	for (x = 0; x < MAZE_W; x++) {
		for (y = 0; y < MAZE_H; y++) {
			Oracle_Put ((int)oldExplMaze[x][y]);
		}
	}
	/* kexplMaze is written but never read by the original: it is not part of the state */
	Oracle_Field ("map.explDirty");
	Oracle_Put ((int)explDirty);
	Oracle_Field ("map.explOldDirty");
	Oracle_Put ((int)explOldDirty);
	Oracle_Field ("map.distribExtras");
	Oracle_Put (distribExtras);
}

void
Oracle_DumpMapConfig (void)
{
	Oracle_Field ("map.extraProb");
	Oracle_Put (extraProb.bomb);
	Oracle_Put (extraProb.range);
	Oracle_Put (extraProb.ill);
	Oracle_Put (extraProb.invinc);
	Oracle_Put (extraProb.evil);
	Oracle_Field ("map.distribExtras");
	Oracle_Put (distribExtras);
}

/* what the square shows when it is drawn from the memory of the map: its flames (as they
   were when the frame was drawn: ClearRedrawMap has put them aside since), or its block.
   An explosion is 256 more than its picture, like in the scene. */
int
Oracle_MapPicture (int x, int y)
{
	if (oldExplMaze[x][y] & 0x10) {
		return 256 + (oldExplMaze[x][y] & 0xf);
	}
	return (int)maze[x][y];
}
