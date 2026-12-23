/* w_map.c - map.c of the original, plus the dump of its state (GPL-2.0-or-later). */
#include "map.c"
#include "oracle.h"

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
