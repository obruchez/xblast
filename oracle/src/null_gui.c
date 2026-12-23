/*
 * null_gui.c - display, sound and network back end of the oracle: it does nothing.
 *
 * The original game talks to the machine through gui.h, snd.h and socket.h. This
 * file implements these three interfaces without any display, sound or socket, so
 * that the unmodified game logic of XBlast TNT 2.10.4 runs as a command-line
 * program. The atom functions are copied from sdl_atom.c, without the SDL header.
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 2; or (at your option) any later version.
 */

#include "xblast.h"
#include "oracle.h"

/*
 * atoms (same behaviour as sdl_atom.c)
 */
#define MAX_ATOMS 20000

typedef struct
{
	XBAtom atom;
	const char *name;
} AtomsTableStr;

static AtomsTableStr atomsTable[MAX_ATOMS];
static int atomsCount;

static int
AtomsTableCompare (const void *a, const void *b)
{
	return strcmp (((const AtomsTableStr *) a)->name, ((const AtomsTableStr *) b)->name);
}

XBBool
GUI_InitAtoms (void)
{
	atomsCount = 0;
	return XBTrue;
}

XBAtom
GUI_StringToAtom (const char *string)
{
	AtomsTableStr key;
	XBAtom atom;
	AtomsTableStr *found;

	assert (NULL != string);
	key.name = string;
	found = bsearch (&key, atomsTable, atomsCount, sizeof (AtomsTableStr), AtomsTableCompare);
	if (found) {
		atom = found->atom;
	}
	else {
		assert (atomsCount < MAX_ATOMS);
		atom = atomsCount + 1;
		atomsTable[atomsCount].atom = atom;
		atomsTable[atomsCount].name = strdup (string);
		atomsCount++;
		qsort (atomsTable, atomsCount, sizeof (AtomsTableStr), AtomsTableCompare);
	}
	return atom;
}

XBAtom
GUI_FormatToAtom (const char *fmt, ...)
{
	char tmp[256];
	va_list argList;

	assert (NULL != fmt);
	va_start (argList, fmt);
	vsprintf (tmp, fmt, argList);
	va_end (argList);
	return GUI_StringToAtom (tmp);
}

XBAtom
GUI_IntToAtom (int value)
{
	return GUI_FormatToAtom ("%d", value);
}

const char *
GUI_AtomToString (XBAtom atom)
{
	int i;

	for (i = 0; i < atomsCount; i++) {
		if (atomsTable[i].atom == atom) {
			return atomsTable[i].name;
		}
	}
	return NULL;
}

int
GUI_AtomToInt (XBAtom atom)
{
	const char *s;
	int value;

	s = GUI_AtomToString (atom);
	if (NULL == s) {
		return -1;
	}
	if (1 != sscanf (s, "%d", &value)) {
		return -1;
	}
	return value;
}

/*
 * configuration of the display: nothing to load or save
 */
void
GUI_LoadConfig (void)
{
}

void
GUI_SaveConfig (void)
{
}

void
GUI_FinishConfig (void)
{
}

/*
 * init, events
 */
XBBool
GUI_Init (int argc, char *argv[])
{
	return XBTrue;
}

void
GUI_Finish (void)
{
}

void
GUI_OnQuit (XBQuitFunction quitFunc)
{
}

void
GUI_UpdateKeyTables (void)
{
}

void
GUI_SetTimer (long msec, XBBool periodic)
{
}

void
GUI_SetKeyboardMode (XBKeyboardMode _mode)
{
}

void
GUI_SetMouseMode (XBBool _enable)
{
}

/* the oracle drives the game itself: nobody may wait for an event */
XBEventCode
GUI_WaitEvent (XBEventData * data)
{
	fprintf (stderr, "oracle: unexpected call to GUI_WaitEvent\n");
	abort ();
	return XBE_NONE;
}

XBEventCode
GUI_PeekEvent (XBEventData * data)
{
	return XBE_NONE;
}

void
GUI_SendEventValue (XBEventCode code, int value)
{
}

void
GUI_SendEventPointer (XBEventCode code, void *pointer)
{
}

void
GUI_Sync (void)
{
}

void
GUI_Bell (void)
{
}

int
GUI_NumJoysticks (void)
{
	return 0;
}

void
GUI_AddPollFunction (XBPollFunction func)
{
}

void
GUI_SubtractPollFunction (XBPollFunction func)
{
}

void
GUI_ShowCursor (XBBool enable)
{
}

/*
 * drawing
 */
void
GUI_AddMazeRectangle (int x, int y)
{
}

void
GUI_AddStatRectangle (int x, int y)
{
}

void
GUI_AddChatRectangle (int x, int y)
{
}

void
GUI_AddTilesRectangle (int x, int y)
{
}

void
GUI_FlushPixmap (XBBool flag)
{
}

void
GUI_FlushScoreBoard (void)
{
}

void
GUI_ClearPixmap (void)
{
}

void
GUI_InitFade (XBFadeMode mode, int maxLines)
{
}

XBBool
GUI_DoFade (void)
{
	return XBFalse;
}

XBBool
GUI_LoadPlayerSprite (int player, int anime, const CFGPlayerGraphics * config)
{
	return XBTrue;
}

void
GUI_LoadIconSprite (int index, XBColor color)
{
}

void
GUI_DrawExplosionSprite (int x, int y, int block)
{
}

void
GUI_DrawPlayerSprite (const Sprite * spl)
{
}

void
GUI_DrawBombSprite (const Sprite * spl)
{
}

void
GUI_DrawIconSprite (const Sprite * spl)
{
}

void
GUI_DrawTextSprite (const Sprite * spl)
{
}

/*
 * the scene: what the screen of the original shows, as far as its drawing calls say.
 * The functions below only remember their last call for each place.
 */
#define SCENE_ROWS (MAZE_H + 4)
#define SCENE_BOXES 64
#define SCENE_TEXT 128
#define SCENE_SOUNDS 256
#define SCENE_NONE (-1)

static XBBool sceneReady = XBFalse;
static int sceneBlock[MAZE_W][SCENE_ROWS];
static int sceneScore[STAT_W][4];
static int sceneLed[4 * MAZE_W];
static struct
{
	int x, y, w, h;
	unsigned flags;
	char text[SCENE_TEXT];
} sceneBox[SCENE_BOXES];
static int sceneBoxes = 0;
static int sceneSound[SCENE_SOUNDS][3];
static int sceneSounds = 0;
static long sceneStale = 0;

static void
SceneInit (void)
{
	int x, y;

	if (sceneReady) {
		return;
	}
	for (x = 0; x < MAZE_W; x++) {
		for (y = 0; y < SCENE_ROWS; y++) {
			sceneBlock[x][y] = SCENE_NONE;
		}
	}
	for (x = 0; x < STAT_W; x++) {
		for (y = 0; y < 4; y++) {
			sceneScore[x][y] = SCENE_NONE;
		}
	}
	for (x = 0; x < 4 * MAZE_W; x++) {
		sceneLed[x] = SCENE_NONE;
	}
	sceneReady = XBTrue;
}

static void
SceneText (const char *text, unsigned flags, const BMRectangle * rect)
{
	int i;

	SceneInit ();
	for (i = 0; i < sceneBoxes; i++) {
		if (sceneBox[i].x == rect->x && sceneBox[i].y == rect->y &&
			sceneBox[i].w == rect->w && sceneBox[i].h == rect->h) {
			break;
		}
	}
	if (i == sceneBoxes) {
		assert (sceneBoxes < SCENE_BOXES);
		sceneBoxes++;
		sceneBox[i].x = rect->x;
		sceneBox[i].y = rect->y;
		sceneBox[i].w = rect->w;
		sceneBox[i].h = rect->h;
	}
	sceneBox[i].flags = flags;
	snprintf (sceneBox[i].text, SCENE_TEXT, "%s", text != NULL ? text : "");
}

static void
SceneSound (int kind, int id, int position)
{
	if (sceneSounds < SCENE_SOUNDS) {
		sceneSound[sceneSounds][0] = kind;
		sceneSound[sceneSounds][1] = id;
		sceneSound[sceneSounds][2] = position;
		sceneSounds++;
	}
}

/* the sounds asked since the last scene are forgotten: to call when a level starts */
void
Oracle_ClearSounds (void)
{
	sceneSounds = 0;
	sceneStale = 0;
}

/* how many times, since the level started, a square of the screen did not show what the
   memory of the map says (counted once per square and per frame) */
long
Oracle_StaleSquares (void)
{
	return sceneStale;
}

/* the scene as numbers: the squares of the map, the status bar, the text boxes, the sprites
   and the sounds asked since the last scene */
void
Oracle_DumpScene (void)
{
	int x, y, i;
	const char *c;

	SceneInit ();
	/* the map as its memory says. The original only draws again the squares that it marked,
	   and it forgets some: these squares are counted, not written */
	for (y = 0; y < MAZE_H; y++) {
		for (x = 0; x < MAZE_W; x++) {
			int picture = Oracle_MapPicture (x, y);

			if (sceneBlock[x][y] != picture) {
				sceneStale++;
			}
			Oracle_Put (picture);
		}
	}
	for (y = 0; y < STAT_H; y++) {
		for (x = 0; x < STAT_W; x++) {
			Oracle_Put (sceneScore[x][y]);
		}
	}
	for (x = 0; x < 4 * MAZE_W; x++) {
		Oracle_Put (sceneLed[x]);
	}
	Oracle_Put (sceneBoxes);
	for (i = 0; i < sceneBoxes; i++) {
		Oracle_Put (sceneBox[i].x);
		Oracle_Put (sceneBox[i].y);
		Oracle_Put (sceneBox[i].w);
		Oracle_Put (sceneBox[i].h);
		Oracle_Put ((int)sceneBox[i].flags);
		Oracle_Put ((int)strlen (sceneBox[i].text));
		for (c = sceneBox[i].text; *c != '\0'; c++) {
			Oracle_Put ((unsigned char)*c);
		}
	}
	Oracle_DumpSprites ();
	Oracle_Put (sceneSounds);
	for (i = 0; i < sceneSounds; i++) {
		Oracle_Put (sceneSound[i][0]);
		Oracle_Put (sceneSound[i][1]);
		Oracle_Put (sceneSound[i][2]);
	}
	sceneSounds = 0;
}

void
GUI_DrawSimpleTextbox (const char *text, unsigned flags, const BMRectangle * rect)
{
	SceneText (text, flags, rect);
}

void
GUI_DrawTextbox (const char *text, unsigned flags, const BMRectangle * rect)
{
	SceneText (text, flags, rect);
}

void
GUI_DrawPolygon (int x, int y, int w, int h, int lw, const BMPoint * points, int npoints,
				 XBBool black_white)
{
}

void
GUI_DrawBlock (int x, int y, int block)
{
	SceneInit ();
	if (x >= 0 && x < MAZE_W && y >= 0 && y < SCENE_ROWS) {
		sceneBlock[x][y] = block;
	}
}

/* an explosion: 256 more than its picture, to tell it from a block */
void
GUI_DrawExplosion (int x, int y, int block)
{
	SceneInit ();
	if (x >= 0 && x < MAZE_W && y >= 0 && y < SCENE_ROWS) {
		sceneBlock[x][y] = 256 + block;
	}
}

void
GUI_FlushBlocks (void)
{
}

void
GUI_InitExplosionBlocks (void)
{
}

/* the pictures that the level asks for its blocks: part of the configuration */
static struct
{
	char name[64];
	int fg, bg, add;
} sceneTile[MAX_BLOCK];

void
GUI_LoadBlockRgb (int id, const char *name)
{
	GUI_LoadBlockCch (id, name, COLOR_INVALID, COLOR_INVALID, COLOR_INVALID);
}

void
GUI_LoadBlockCch (int id, const char *name, XBColor fg, XBColor bg, XBColor add)
{
	assert (id >= 0 && id < MAX_BLOCK);
	snprintf (sceneTile[id].name, sizeof (sceneTile[id].name), "%s", name);
	sceneTile[id].fg = (int)fg;
	sceneTile[id].bg = (int)bg;
	sceneTile[id].add = (int)add;
}

/* for each kind of block: its three colours (0xffff: the picture as it is), the length of
   the name of its picture and the name */
void
Oracle_DumpGraphics (void)
{
	int i;
	const char *s;

	Oracle_Field ("graphics.block");
	for (i = 0; i < MAX_BLOCK; i++) {
		Oracle_Put (sceneTile[i].fg);
		Oracle_Put (sceneTile[i].bg);
		Oracle_Put (sceneTile[i].add);
		Oracle_Put ((int)strlen (sceneTile[i].name));
		for (s = sceneTile[i].name; *s != '\0'; s++) {
			Oracle_Put ((int)(unsigned char)*s);
		}
	}
}

void
GUI_FreeBlock (int block)
{
}

void
GUI_FreeExplosionBlocks (void)
{
}

void
GUI_LoadPlayerScoreTiles (int player, const CFGPlayerGraphics * config)
{
}

void
GUI_DrawScoreBlock (int x, int y, int block)
{
	SceneInit ();
	if (x >= 0 && x < STAT_W && y >= 0 && y < 4) {
		sceneScore[x][y] = block;
	}
}

void
GUI_DrawTimeLed (int x, int block)
{
	SceneInit ();
	if (x >= 0 && x < 4 * MAZE_W) {
		sceneLed[x] = block;
	}
}

void
GUI_ErrorMessage (const char *fmt, ...)
{
	va_list argList;

	va_start (argList, fmt);
	fprintf (stderr, "oracle: error message of the game: ");
	vfprintf (stderr, fmt, argList);
	fprintf (stderr, "\n");
	va_end (argList);
}

/* as in the SDL back end */
XBColor
GUI_ParseColor (const char *name)
{
	return COLOR_INVALID;
}

/*
 * sound
 */
XBBool
SND_Init (const CFGSoundSetup * setup)
{
	return XBTrue;
}

XBBool
SND_Stop (SND_Id id)
{
	SceneSound (0, (int)id, 0);
	return XBTrue;
}

XBBool
SND_Play (SND_Id id, int position)
{
	SceneSound (1, (int)id, position);
	return XBTrue;
}

XBBool
SND_Load (SND_Id id)
{
	return XBTrue;
}

XBBool
SND_Unload (SND_Id id)
{
	return XBTrue;
}

void
SND_Flush (void)
{
}

void
SND_Finish (void)
{
}

void
SND_Beep (void)
{
}

/*
 * sockets: there is no network
 */
XBBool
Socket_Init (void)
{
	return XBTrue;
}

void
Socket_Finish (void)
{
}

int
Socket_Fd (const XBSocket * pSocket)
{
	return -1;
}

int
Socket_Family (const XBSocket * pSocket)
{
	return -1;
}

const char *
Socket_HostName (const XBSocket * pSocket, XBBool peer)
{
	return NULL;
}

unsigned
Socket_HostPort (const XBSocket * pSocket, XBBool peer)
{
	return 0;
}

XBSocket *
Socket_Alloc (int family)
{
	return NULL;
}

void
Socket_Free (XBSocket * pSocket)
{
}

XBBool
Socket_SetAddressInet (XBSocket * pSocket, XBBool peer, const char *hostName, unsigned short port)
{
	return XBFalse;
}

XBBool
Socket_SetBroadcast (XBSocket * pSocket, XBBool enable)
{
	return XBFalse;
}

XBBool
Socket_SetReuse (XBSocket * pSocket)
{
	return XBFalse;
}

void
Socket_RegisterWrite (XBSocket * pSocket)
{
}

void
Socket_RegisterRead (XBSocket * pSocket)
{
}

void
Socket_UnregisterWrite (XBSocket * pSocket)
{
}

void
Socket_UnregisterRead (XBSocket * pSocket)
{
}

XBBool
Socket_Open (XBSocket * pSocket, int type)
{
	return XBFalse;
}

XBBool
Socket_Connect (XBSocket * pSocket)
{
	return XBFalse;
}

XBBool
Socket_Bind (XBSocket * pSocket)
{
	return XBFalse;
}

XBBool
Socket_Accept (XBSocket * pSocket, const XBSocket * pListen)
{
	return XBFalse;
}

XBBool
Socket_Listen (XBSocket * pSocket)
{
	return XBFalse;
}

void
Socket_Close (XBSocket * pSocket)
{
}

void
Socket_ShutdownWrite (XBSocket * pSocket)
{
}

int
Socket_Send (const XBSocket * pSocket, const void *buf, size_t len)
{
	return -1;
}

int
Socket_Receive (const XBSocket * pSocket, void *buf, size_t len)
{
	return -1;
}

int
Socket_SendTo (XBSocket * pSocket, const void *buf, size_t len, const char *host,
			   unsigned short port)
{
	return -1;
}

int
Socket_ReceiveFrom (XBSocket * pSocket, void *buf, size_t len, const char **host,
					unsigned short *port)
{
	return -1;
}

const XBSocketInterface *
Socket_GetInterfaces (size_t * num)
{
	if (NULL != num) {
		*num = 0;
	}
	return NULL;
}

const char *
Socket_GetAutoInterface (XBSocket * pSocket, const char *name)
{
	return NULL;
}
