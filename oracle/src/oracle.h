/*
 * oracle.h - state dump of the oracle
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 2; or (at your option) any later version.
 */
#ifndef ORACLE_H
#define ORACLE_H

/* append one value to the state of the current frame */
extern void Oracle_Put (int value);
/* append one double, as its 64 bits (low word first) */
extern void Oracle_PutDouble (double value);
/* name the values that follow (only recorded while the schema is built) */
extern void Oracle_Field (const char *name);

/* one dump function per module, in the order of the state */
extern void Oracle_DumpRandom (void);
extern void Oracle_DumpMap (void);
extern void Oracle_DumpShrink (void);
extern void Oracle_DumpBombs (void);

/* the tables of the map get a fixed place in memory, with this many zeros before and
   after each of them (see w_map.c); to call once, before anything else */
#define ORACLE_GUARD 1024
extern void Oracle_InitMapMemory (void);
extern void Oracle_InitBombMemory (void);
extern void Oracle_InitBotMemory (void);

/* what the screen shows and the sounds (null_gui.c, w_sprite.c) */
extern void Oracle_DumpScene (void);
extern void Oracle_DumpSprites (void);
extern void Oracle_ClearSounds (void);
extern int Oracle_MapPicture (int x, int y);
extern void Oracle_Media (const char *line);
extern void Oracle_DumpGraphics (void);
extern long Oracle_StaleSquares (void);

/* configuration of the level: what ConfigLevel computed from the level file */
extern void Oracle_DumpPlayerConfig (void);
extern void Oracle_DumpMapConfig (void);
extern void Oracle_DumpShrinkConfig (void);
extern void Oracle_DumpFuncConfig (void);
extern void Oracle_DumpBombConfig (void);

#endif
