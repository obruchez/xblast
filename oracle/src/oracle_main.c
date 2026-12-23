/*
 * oracle_main.c - runs levels of the original XBlast TNT 2.10.4 without display
 *                 and records the state of the game after every frame
 *
 * The game logic is the unmodified C code of reference/xblast-2.10.4. This file
 * replaces xblast.c (menus and event loop) by a loop that plays one level per job,
 * in the same order as the server loop of the original (game_server.c):
 *
 *     gameTime++, bots, GameTurn, actions of the players, GameEvalAction, display
 *
 * Jobs are read from stdin, one per line, as key=value pairs:
 *
 *     out=FILE level=NAME seed=N players=N lives=N teams=LIST randompos=0|1
 *     input=bots|random|none inputseed=N maxframes=N full=0|1
 *     dirpct=N bombpct=N specialpct=N quiet=N
 *
 * With input=random, each player changes direction with a probability of dirpct
 * percent per frame, drops a bomb with bombpct percent and presses the special key
 * with specialpct percent; no bomb and no special key before frame quiet.
 *
 * The format of the trace files is described in oracle/README.md.
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 2; or (at your option) any later version.
 */

#include "xblast.h"

#include <execinfo.h>
#include <signal.h>
#include <sys/wait.h>

#include "atom.h"
#include "bomb.h"
#include "bot.h"
#include "cfg_level.h"
#include "cfg_player.h"
#include "game.h"
#include "info.h"
#include "level.h"
#include "map.h"
#include "player.h"
#include "scramble.h"
#include "status.h"

#include "oracle.h"

#define TRACE_VERSION 2
#define MAX_STATE 65536
#define MAX_SCHEMA 16384

/* names of the default players of the original (cfg_player.c) */
static const char *playerName[6] = { "Olli", "Norbert", "Rodi", "Harald", "Alex", "Olaf" };

/*
 * state buffer and schema
 */
static int state[MAX_STATE];
static int stateLen;
static XBBool buildSchema;
static char schema[MAX_SCHEMA];
static int schemaLen;

void
Oracle_Put (int value)
{
	assert (stateLen < MAX_STATE);
	state[stateLen++] = value;
}

void
Oracle_PutDouble (double value)
{
	uint64_t bits;

	memcpy (&bits, &value, sizeof (bits));
	Oracle_Put ((int)(uint32_t) (bits & 0xFFFFFFFFu));
	Oracle_Put ((int)(uint32_t) (bits >> 32));
}

void
Oracle_Field (const char *name)
{
	if (buildSchema) {
		schemaLen += snprintf (schema + schemaLen, MAX_SCHEMA - schemaLen, "%s%s@%d",
							   schemaLen ? "," : "", name, stateLen);
		assert (schemaLen < MAX_SCHEMA);
	}
}

/*
 * players and scrambling: their state is global in the original
 */
static void
DumpPlayers (int numPlayers)
{
	int i;
	const BMPlayer *ps;

	Oracle_Field ("player.count");
	Oracle_Put (numPlayers);
	Oracle_Field ("player.list");
	for (i = 0, ps = player_stat; i < numPlayers; i++, ps++) {
		Oracle_Put (ps->y);
		Oracle_Put (ps->x);
		Oracle_Put (ps->id);
		Oracle_Put (ps->team);
		Oracle_Put (ps->disp);
		Oracle_Put ((int)ps->d_soll);
		Oracle_Put ((int)ps->d_ist);
		Oracle_Put ((int)ps->d_look);
		Oracle_Put (ps->invincible);
		Oracle_Put (ps->dying);
		Oracle_Put (ps->stunned);
		Oracle_Put ((int)ps->health);
		Oracle_Put ((int)ps->illness);
		Oracle_Put (ps->speed);
		Oracle_Put (ps->illtime);
		Oracle_Put (ps->junkie);
		Oracle_Put (ps->lives);
		Oracle_Put (ps->stop);
		Oracle_Put (ps->evilill);
		Oracle_Put (ps->score);
		Oracle_Put (ps->range);
		Oracle_Put (ps->choice_bomb_type);
		Oracle_Put (ps->bombs);
		Oracle_Put (ps->suck_button);
		Oracle_Put ((int)ps->iniextra_flags);
		Oracle_Put ((int)ps->revextra_flags);
		Oracle_Put (ps->special_bombs);
		Oracle_Put ((int)ps->remote_control);
		Oracle_Put ((int)ps->kick);
		Oracle_Put (ps->air_button);
		Oracle_Put (ps->victories);
		Oracle_Put ((int)ps->teleport);
		Oracle_Put (ps->cloaking);
		Oracle_Put (ps->num_extras);
		Oracle_Put ((int)ps->abort);
		Oracle_Put ((int)ps->morphed);
		Oracle_Put (ps->num_morph);
		Oracle_Put ((int)ps->in_active);
		Oracle_Put (ps->jump_button);
		Oracle_Put (ps->revive);
		Oracle_Put (ps->frogger);
		Oracle_Put (ps->laola);
		Oracle_Put (ps->looser);
		Oracle_Put (ps->ghost);
		Oracle_Put (ps->num_snipe);
		Oracle_Put (ps->sniping);
		Oracle_Put (ps->daleif);
		Oracle_Put (ps->daleifing);
		Oracle_Put (ps->farted);
		Oracle_Put (ps->farter);
		Oracle_Put (ps->bfarter);
		Oracle_Put (ps->smelly);
		Oracle_Put (ps->electrify);
		Oracle_Put (ps->throughCount);
		Oracle_Put (ps->through);
		Oracle_Put (ps->phantom);
	}
}

static void
DumpScramble (void)
{
	int y;

	Oracle_Field ("scramble.draw");
	Oracle_Put (scrambleDraw.time);
	for (y = 0; y < MAZE_H; y++) {
		Oracle_Put ((int)scrambleDraw.row[y]);
	}
	Oracle_Field ("scramble.del");
	Oracle_Put (scrambleDel.time);
	for (y = 0; y < MAZE_H; y++) {
		Oracle_Put ((int)scrambleDel.row[y]);
	}
}

/* collect the whole state of the game; the list of bombs comes last */
static void
CollectState (int numPlayers)
{
	stateLen = 0;
	Oracle_DumpRandom ();
	DumpPlayers (numPlayers);
	Oracle_DumpMap ();
	Oracle_DumpShrink ();
	DumpScramble ();
	Oracle_DumpBombs ();
}

/* collect the configuration of the level; the shrink table comes last */
static void
CollectConfig (void)
{
	stateLen = 0;
	Oracle_Field ("info.gameMode");
	Oracle_Put ((int)GetGameModeInfo ());
	Oracle_DumpPlayerConfig ();
	Oracle_DumpMapConfig ();
	Oracle_DumpFuncConfig ();
	Oracle_DumpBombConfig ();
	Oracle_DumpGraphics ();
	Oracle_DumpShrinkConfig ();
}

/* FNV-1a, 64 bits, over the values of the state as 4 bytes each, low byte first */
static uint64_t
HashState (void)
{
	uint64_t h = 14695981039346656037ULL;
	int i, b;

	for (i = 0; i < stateLen; i++) {
		uint32_t v = (uint32_t) state[i];
		for (b = 0; b < 4; b++) {
			h ^= (v >> (8 * b)) & 0xFF;
			h *= 1099511628211ULL;
		}
	}
	return h;
}

/*
 * output, low byte first
 */
static void
PutU8 (FILE * fp, unsigned v)
{
	fputc ((int)(v & 0xFF), fp);
}

static void
PutU32 (FILE * fp, uint32_t v)
{
	int b;

	for (b = 0; b < 4; b++) {
		fputc ((int)((v >> (8 * b)) & 0xFF), fp);
	}
}

static void
PutU64 (FILE * fp, uint64_t v)
{
	PutU32 (fp, (uint32_t) (v & 0xFFFFFFFFu));
	PutU32 (fp, (uint32_t) (v >> 32));
}

static uint64_t
PutState (FILE * fp, XBBool full)
{
	uint64_t h = HashState ();
	int i;

	PutU64 (fp, h);
	PutU32 (fp, (uint32_t) stateLen);
	if (full) {
		for (i = 0; i < stateLen; i++) {
			PutU32 (fp, (uint32_t) state[i]);
		}
	}
	return h;
}

/*
 * random inputs: a generator of its own, independent of the game
 */
static uint32_t inputState;

static uint32_t
InputNext (void)
{
	inputState ^= inputState << 13;
	inputState ^= inputState >> 17;
	inputState ^= inputState << 5;
	return inputState;
}

static void
RandomActions (int numPlayers, PlayerAction * pa, int gameTime, int dirPct, int bombPct,
			   int specialPct, int quiet, int rare)
{
	static const BMDirection dirs[9] = {
		GoStop, GoUp, GoUp, GoLeft, GoLeft, GoDown, GoDown, GoRight, GoRight
	};
	int i;

	for (i = 0; i < numPlayers; i++) {
		if ((int)(InputNext () % 100) < dirPct) {
			pa[i].dir = dirs[InputNext () % 9];
		}
		if ((int)(InputNext () % 100) < bombPct && gameTime >= quiet) {
			pa[i].bomb = XBTrue;
		}
		if ((int)(InputNext () % 100) < specialPct && gameTime >= quiet) {
			pa[i].special = XBTrue;
		}
		/* the keys that are seldom used, "rare" times out of 10000 */
		if (rare > 0 && (int)(InputNext () % 10000) < rare) {
			switch (InputNext () % 10) {
			case 0:
				/* the byte of a suicide has no room for a direction */
				pa[i].suicide = XBTrue;
				pa[i].dir = GoDefault;
				break;
			case 1:
			case 2:
				pa[i].laola = XBTrue;
				break;
			case 3:
			case 4:
				pa[i].looser = XBTrue;
				break;
			case 5:
				pa[i].abort = ABORT_CANCEL;
				break;
			default:
				pa[i].abort = ABORT_TRUE;
				break;
			}
		}
	}
}

/*
 * a job
 */
typedef struct
{
	char out[512];
	char level[128];
	unsigned seed;
	int players;
	int lives;
	char teams[16];				/* one digit per player: 0 none, 1 red, 2 green, 3 blue */
	int randompos;
	char input[16];
	unsigned inputseed;
	int maxframes;
	int full;
	int dirpct;
	int bombpct;
	int specialpct;
	int quiet;
	int rare;
	int scene;
	int info;
	int reclives;				/* 1: the lives that the level recommends, if it does */
	char then[1024];			/* the levels played after the first one, with commas */
	char drop[128];				/* LEVEL:PLAYER with commas: who leaves the game before a level */
} Job;

static void
ParseJob (char *line, Job * job)
{
	char *tok;

	memset (job, 0, sizeof (*job));
	job->seed = 1;
	job->players = 2;
	job->lives = 1;
	strcpy (job->input, "bots");
	job->inputseed = 1;
	job->maxframes = GAME_TIME;
	job->dirpct = 12;
	job->bombpct = 6;
	job->specialpct = 3;
	for (tok = strtok (line, " \t\r\n"); tok != NULL; tok = strtok (NULL, " \t\r\n")) {
		char *eq = strchr (tok, '=');
		if (NULL == eq) {
			continue;
		}
		*eq++ = '\0';
		if (0 == strcmp (tok, "out")) {
			snprintf (job->out, sizeof (job->out), "%s", eq);
		}
		else if (0 == strcmp (tok, "level")) {
			snprintf (job->level, sizeof (job->level), "%s", eq);
		}
		else if (0 == strcmp (tok, "seed")) {
			job->seed = (unsigned)strtoul (eq, NULL, 10);
		}
		else if (0 == strcmp (tok, "players")) {
			job->players = atoi (eq);
		}
		else if (0 == strcmp (tok, "lives")) {
			job->lives = atoi (eq);
		}
		else if (0 == strcmp (tok, "teams")) {
			snprintf (job->teams, sizeof (job->teams), "%s", eq);
		}
		else if (0 == strcmp (tok, "randompos")) {
			job->randompos = atoi (eq);
		}
		else if (0 == strcmp (tok, "input")) {
			snprintf (job->input, sizeof (job->input), "%s", eq);
		}
		else if (0 == strcmp (tok, "inputseed")) {
			job->inputseed = (unsigned)strtoul (eq, NULL, 10);
		}
		else if (0 == strcmp (tok, "maxframes")) {
			job->maxframes = atoi (eq);
		}
		else if (0 == strcmp (tok, "full")) {
			job->full = atoi (eq);
		}
		else if (0 == strcmp (tok, "dirpct")) {
			job->dirpct = atoi (eq);
		}
		else if (0 == strcmp (tok, "bombpct")) {
			job->bombpct = atoi (eq);
		}
		else if (0 == strcmp (tok, "specialpct")) {
			job->specialpct = atoi (eq);
		}
		else if (0 == strcmp (tok, "quiet")) {
			job->quiet = atoi (eq);
		}
		else if (0 == strcmp (tok, "scene")) {
			job->scene = atoi (eq);
		}
		else if (0 == strcmp (tok, "info")) {
			job->info = atoi (eq);
		}
		else if (0 == strcmp (tok, "rare")) {
			job->rare = atoi (eq);
		}
		else if (0 == strcmp (tok, "reclives")) {
			job->reclives = atoi (eq);
		}
		else if (0 == strcmp (tok, "then")) {
			snprintf (job->then, sizeof (job->then), "%s", eq);
		}
		else if (0 == strcmp (tok, "drop")) {
			snprintf (job->drop, sizeof (job->drop), "%s", eq);
		}
	}
}

/* number of teams still in the game, as GetActivePlayers of game_server.c */
static int
CountActive (int numPlayers, XBBool teamMode)
{
	int i, n = 0;
	unsigned seen = 0;

	for (i = 0; i < numPlayers; i++) {
		if (player_stat[i].in_active) {
			continue;
		}
		if (teamMode) {
			if (!(seen & (1u << player_stat[i].team))) {
				seen |= 1u << player_stat[i].team;
				n++;
			}
		}
		else {
			n++;
		}
	}
	return n;
}

/*
 * one level of a job. "index" is its place in the job, from 0; "out" is its trace.
 * Gives XBFalse when the level could not be played.
 */
static XBBool
RunLevel (const Job * job, int index, const char *levelName, const char *out,
		  PlayerAction * action, XBBool teamMode)
{
	const DBRoot *level;
	FILE *fp = NULL;
	XBBool bots = (0 == strcmp (job->input, "bots"));
	XBBool randomInput = (0 == strcmp (job->input, "random"));
	XBBool series = (job->then[0] != '\0');
	XBBool ok = XBFalse;
	char header[2 * MAX_SCHEMA + 2048];
	char dropped[64];
	char part[600];
	static char configSchema[MAX_SCHEMA];
	uint64_t hConfig, hStart;
	int headerLen;
	int i, gameTime, numActive, lastTeam;
	unsigned seed = job->seed + (unsigned)index;
	uint64_t h = 0;
	uint64_t hScene = 14695981039346656037ULL;
	const char *s;

	/* players who leave the game before this level: as UpdatePlayerLink of game_server.c
	   does for the players whose connection is lost */
	dropped[0] = '\0';
	for (s = job->drop; *s != '\0';) {
		int l = atoi (s);
		const char *colon = strchr (s, ':');
		const char *comma = strchr (s, ',');
		if (NULL != colon && l == index) {
			int p = atoi (colon + 1);
			if (p >= 0 && p < job->players && !player_stat[p].in_active) {
				player_stat[p].in_active = XBTrue;
				player_stat[p].lives = 0;
				snprintf (dropped + strlen (dropped), sizeof (dropped) - strlen (dropped), "%s%d",
						  dropped[0] ? "," : "", p);
			}
		}
		if (NULL == comma) {
			break;
		}
		s = comma + 1;
	}
	level = LoadLevelFile (GUI_StringToAtom (levelName));
	if (NULL == level) {
		printf ("ERR load-level level=%s\n", levelName);
		return XBFalse;
	}
	SeedRandom (seed);
	if (!ConfigLevel (level)) {
		printf ("SKIP config-level level=%s\n", levelName);
		goto Finish;
	}
	if (job->info) {
		/* not a game: the lines that the original shows before the level, in its three
		   boxes (player, level, extras), as ConfigLevel has just written them */
		const char **lines;
		int n, k;
		printf ("%s", levelName);
		for (k = 0; k < 3; k++) {
			lines = (k == 0) ? GetPlayerInfo (&n) : (k == 1) ? GetLevelInfo (&n) : GetExtraInfo (&n);
			printf ("\t");
			for (i = 0; i < n; i++) {
				printf ("%s%s", i ? "|" : "", lines[i]);
			}
		}
		printf ("\n");
		ok = XBTrue;
		goto Finish;
	}
	ResetStatusBar (player_stat, GetLevelName (level), XBTrue);
	WelcomePlayers ();
	DrawMaze ();
	numActive = CountActive (job->players, teamMode);
	/* schemas of the configuration and of the state, then header */
	buildSchema = XBTrue;
	schemaLen = 0;
	schema[0] = '\0';
	CollectConfig ();
	strcpy (configSchema, schema);
	schemaLen = 0;
	schema[0] = '\0';
	CollectState (job->players);
	buildSchema = XBFalse;
	headerLen = snprintf (header, sizeof (header),
						  "version=%d\nsource=xblast-2.10.4\nlevel=%s\nseed=%u\nplayers=%d\n"
						  "lives=%d\nteams=%s\nrandompos=%d\ninput=%s\ninputseed=%u\nfull=%d\n"
						  "dirpct=%d\nbombpct=%d\nspecialpct=%d\nquiet=%d\nconfigschema=%s\nschema=%s\n",
						  TRACE_VERSION, levelName, seed, job->players, job->lives,
						  job->teams, job->randompos, job->input, job->inputseed, job->full,
						  job->dirpct, job->bombpct, job->specialpct, job->quiet, configSchema, schema);
	/* written only when used, so that the traces made before these options do not change */
	if (job->rare > 0) {
		headerLen += snprintf (header + headerLen, sizeof (header) - headerLen, "rare=%d\n",
							   job->rare);
	}
	if (job->reclives) {
		headerLen += snprintf (header + headerLen, sizeof (header) - headerLen, "reclives=1\n");
	}
	if (job->scene) {
		headerLen += snprintf (header + headerLen, sizeof (header) - headerLen, "scene=1\n");
	}
	if (series) {
		headerLen += snprintf (header + headerLen, sizeof (header) - headerLen,
							   "index=%d\nfirst=%s\nthen=%s\ndropped=%s\n", index, job->level,
							   job->then, dropped);
	}
	/* the trace gets its name when it is complete: a crash leaves no half trace */
	snprintf (part, sizeof (part), "%s.part", job->out);
	fp = fopen (part, "wb");
	if (NULL == fp) {
		printf ("ERR open-out level=%s out=%s\n", levelName, out);
		goto Finish;
	}
	fwrite ("XBORACL1", 1, 8, fp);
	PutU32 (fp, (uint32_t) headerLen);
	fwrite (header, 1, (size_t) headerLen, fp);
	/* configuration of the level: always written in full */
	CollectConfig ();
	PutU8 (fp, 'C');
	PutU32 (fp, 0);
	hConfig = PutState (fp, XBTrue);
	/* state before the first frame */
	CollectState (job->players);
	PutU8 (fp, 'S');
	PutU32 (fp, 0);
	hStart = PutState (fp, job->full);
	/* the level, frame by frame */
	Oracle_ClearSounds ();
	gameTime = 0;
	do {
		ClearPlayerAction (action);
		gameTime++;
		if (bots) {
			Player_BotAction (action);
		}
		GameTurn (gameTime, job->players, &numActive);
		if (randomInput) {
			RandomActions (job->players, action, gameTime, job->dirpct, job->bombpct,
						   job->specialpct, job->quiet, job->rare);
		}
		PutU8 (fp, 'F');
		PutU32 (fp, (uint32_t) gameTime);
		PutU8 (fp, (unsigned)job->players);
		for (i = 0; i < job->players; i++) {
			PutU8 (fp, PlayerActionToByte (action + i));
		}
		(void)GameEvalAction (job->players, action);
		GameUpdateWindow ();
		CollectState (job->players);
		h = PutState (fp, job->full);
		if (job->scene) {
			/* what the screen shows after this frame */
			stateLen = 0;
			Oracle_DumpScene ();
			PutU8 (fp, 'D');
			PutU32 (fp, (uint32_t) gameTime);
			hScene = hScene * 1099511628211ULL ^ PutState (fp, job->full);
		}
	} while (gameTime < GAME_TIME && gameTime < job->maxframes &&
			 numActive > 0 && (numActive > 1 || NumberOfExplosions () != 0));
	/* result */
	LevelResult (gameTime, &lastTeam, job->players, level, XBFalse);
	CollectState (job->players);
	PutU8 (fp, 'E');
	PutU32 (fp, (uint32_t) gameTime);
	PutU32 (fp, (uint32_t) lastTeam);
	h = PutState (fp, job->full);
	if (series) {
		/* the original then asks for the result again, to count the victories
		   (game_local.c, game_server.c) */
		LevelResult (gameTime, &lastTeam, job->players, level, XBTrue);
		CollectState (job->players);
		PutU8 (fp, 'R');
		PutU32 (fp, (uint32_t) gameTime);
		PutU32 (fp, (uint32_t) lastTeam);
		h = PutState (fp, job->full);
	}
	fclose (fp);
	rename (part, out);
	printf ("OK level=%s frames=%d lastTeam=%d hash=%016llx config=%016llx start=%016llx",
			levelName, gameTime, lastTeam, (unsigned long long)h, (unsigned long long)hConfig,
			(unsigned long long)hStart);
	if (job->scene) {
		printf (" scene=%016llx stale=%ld", (unsigned long long)hScene, Oracle_StaleSquares ());
	}
	printf ("%s\n", series ? " series" : "");
	if (series) {
		/* the levels played before a crash keep their line and their trace */
		fflush (stdout);
	}
	ok = XBTrue;
  Finish:
	FinishLevel ();
	DeleteAllExplosions ();
	return ok;
}

/*
 * one job: a game of one level, or of several levels played one after the other by the
 * same players ("then"). The trace of the first level is "out"; for "x.trace", the
 * traces of the next levels are "x+1.trace", "x+2.trace"...
 */
static void
RunJob (const Job * job)
{
	static CFGGame game;
	static PlayerAction action[MAX_PLAYER];
	static char then[1024];
	XBBool teamMode = XBFalse;
	XBBool bots = (0 == strcmp (job->input, "bots"));
	char out[600];
	char *name;
	int i, index;

	if (job->players < 2 || job->players > MAX_PLAYER || job->out[0] == '\0' ||
		job->level[0] == '\0') {
		printf ("ERR bad-job level=%s\n", job->level);
		return;
	}
	/* game setup */
	memset (&game, 0, sizeof (game));
	game.setup.ifRecLives = job->reclives ? XBTrue : XBFalse;
	game.setup.numLives = job->lives;
	game.setup.numWins = 9;
	game.setup.frameRate = 20;
	game.setup.allLevels = XBTrue;
	game.setup.randomPlayers = job->randompos ? XBTrue : XBFalse;
	game.setup.bot = bots;
	game.players.num = job->players;
	for (i = 0; i < job->players; i++) {
		int team = (i < (int)strlen (job->teams)) ? job->teams[i] - '0' : 0;
		game.players.player[i] = GUI_StringToAtom (playerName[i]);
		game.players.control[i] = XBPC_RightKeyboard;
		game.players.host[i] = XBPH_Local;
		game.players.team[i] = (team >= 1 && team <= 3) ? (XBPlayerTeam) (XBPT_None + team) : XBPT_None;
		game.players.teamColor[i] = COLOR_INVALID;
		if (game.players.team[i] != XBPT_None) {
			teamMode = XBTrue;
		}
	}
	game.setup.teamMode = teamMode ? XBTM_Team : XBTM_None;
	if (!InitGame (XBPH_Local, CT_Local, &game, action)) {
		printf ("ERR init-game level=%s\n", job->level);
		return;
	}
	srand (job->inputseed);
	inputState = job->inputseed ? job->inputseed : 1;
	/* the levels */
	if (RunLevel (job, 0, job->level, job->out, action, teamMode)) {
		strcpy (then, job->then);
		index = 1;
		for (name = strtok (then, ","); name != NULL; name = strtok (NULL, ",")) {
			size_t stem = strlen (job->out);
			if (stem > 6 && 0 == strcmp (job->out + stem - 6, ".trace")) {
				stem -= 6;
			}
			snprintf (out, sizeof (out), "%.*s+%d%s", (int)stem, job->out, index, job->out + stem);
			if (!RunLevel (job, index, name, out, action, teamMode)) {
				break;
			}
			index++;
		}
	}
	FinishGame (&game);
}

/* a crash of the original must not be silent: say where it happened */
static void
CrashHandler (int sig)
{
	void *frames[32];
	int n = backtrace (frames, 32);

	backtrace_symbols_fd (frames, n, STDERR_FILENO);
	_exit (128 + sig);
}

int
main (int argc, char *argv[])
{
	char line[2048];
	Job job;
	pid_t pid;
	int status;

	Oracle_InitMapMemory ();
	Oracle_InitBombMemory ();
	Oracle_InitBotMemory ();
	InitConfig ();
	if (!Socket_Init ()) {
		return 1;
	}
	if (!GUI_Init (argc, argv)) {
		return 1;
	}
	while (NULL != fgets (line, sizeof (line), stdin)) {
		if (line[0] == '#' || line[0] == '\n') {
			continue;
		}
		if (0 == strncmp (line, "media ", 6)) {
			/* not a game: one image file, as the original reads it (see media.c) */
			Oracle_Media (line);
			fflush (stdout);
			continue;
		}
		ParseJob (line, &job);
		/* one process per job: every job starts from the same state, whatever ran
		   before it, and a crash of the original stops this job only */
		fflush (stdout);
		fflush (stderr);
		pid = fork ();
		if (pid < 0) {
			perror ("fork");
			return 1;
		}
		if (pid == 0) {
			signal (SIGSEGV, CrashHandler);
			signal (SIGBUS, CrashHandler);
			signal (SIGFPE, CrashHandler);
			signal (SIGABRT, CrashHandler);
			/* a game takes a fraction of a second; one that takes 30 seconds will not end */
			alarm (30);
			fprintf (stderr, "oracle: job level=%s out=%s\n", job.level, job.out);
			RunJob (&job);
			fflush (stdout);
			_exit (0);
		}
		if (waitpid (pid, &status, 0) < 0 || !WIFEXITED (status) || WEXITSTATUS (status) != 0) {
			/* the trace of a crashed level is incomplete: remove it */
			char part[600];
			snprintf (part, sizeof (part), "%s.part", job.out);
			remove (part);
			if (job.then[0] == '\0') {
				remove (job.out);
			}
			if (WIFSIGNALED (status) && WTERMSIG (status) == SIGALRM) {
				printf ("HANG level=%s out=%s\n", job.level, job.out);
			}
			else {
				printf ("CRASH level=%s out=%s status=%d\n", job.level, job.out,
						WIFEXITED (status) ? WEXITSTATUS (status) : -1);
			}
		}
		fflush (stdout);
	}
	return 0;
}
