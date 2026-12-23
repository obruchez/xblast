/*
 * media.c: what the original reads from its image files.
 *
 * A line "media KIND DIR NAME" on the standard input of the oracle makes it read one
 * file of /data/DIR with the functions of the original (util.c, color.c), and print
 * its size and hashes of its pixels:
 *
 *   ppm DIR NAME WIDTH HEIGHT PIXELS RECOLOURED1 RECOLOURED2
 *   pbm DIR NAME WIDTH HEIGHT BITS
 *   epm DIR NAME WIDTH HEIGHT DEPTH LAYERS COLOURED1 COLOURED2
 *
 * or "KIND DIR NAME FAIL" when the original cannot read the file. The recoloured
 * pixels come from CchToPpm (blocks, status bar) and EpmToPpm (players), with the fixed
 * colours below. The hash is FNV-1a 64 of the bytes.
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>

#include "xblast.h"
#include "oracle.h"

#define MEDIA_COLOURS 7

/* colours for CchToPpm: a black base like in the game, then a base that is not black */
static const XBColor cchColour[2][3] = {
	{COLOR_BLACK, SET_COLOR (31, 20, 0), SET_COLOR (8, 13, 28)},
	{SET_COLOR (17, 8, 2), SET_COLOR (4, 17, 4), COLOR_WHITE},
};

/* colours for EpmToPpm */
static const XBColor epmColour[2][MEDIA_COLOURS] = {
	{SET_COLOR (31, 0, 0), SET_COLOR (31, 20, 15), SET_COLOR (8, 13, 28), SET_COLOR (31, 31, 0),
	 SET_COLOR (4, 17, 4), SET_COLOR (24, 24, 24), COLOR_WHITE},
	{SET_COLOR (0, 0, 17), SET_COLOR (26, 22, 17), SET_COLOR (31, 2, 18), SET_COLOR (0, 31, 15),
	 SET_COLOR (31, 26, 0), SET_COLOR (10, 17, 17), SET_COLOR (31, 31, 28)},
};

static uint64_t
HashBytes (const unsigned char *data, size_t len)
{
	uint64_t h = 14695981039346656037ULL;
	size_t i;

	for (i = 0; i < len; i++) {
		h ^= data[i];
		h *= 1099511628211ULL;
	}
	return h;
}

void
Oracle_Media (const char *line)
{
	char kind[16], sub[256], name[256];
	char dir[300];
	int width = 0, height = 0, depth = 0;
	int k, i;

	if (3 != sscanf (line, "media %15s %255s %255s", kind, sub, name)) {
		printf ("ERR bad media line\n");
		return;
	}
	/* like imgPathBlock and the others in image.c */
	snprintf (dir, sizeof (dir), "%s/%s", GAME_DATADIR, sub);
	if (0 == strcmp (kind, "ppm")) {
		unsigned char *ppm = ReadPpmFile (dir, name, &width, &height);
		size_t len;

		if (NULL == ppm) {
			printf ("ppm %s %s FAIL\n", sub, name);
			return;
		}
		len = (size_t) 3 *width * height;
		printf ("ppm %s %s %d %d %016llx", sub, name, width, height,
				(unsigned long long)HashBytes (ppm, len));
		for (k = 0; k < 2; k++) {
			unsigned char *copy = malloc (len);

			memcpy (copy, ppm, len);
			CchToPpm (copy, width, height, cchColour[k][0], cchColour[k][1], cchColour[k][2]);
			printf (" %016llx", (unsigned long long)HashBytes (copy, len));
			free (copy);
		}
		printf ("\n");
		free (ppm);
	}
	else if (0 == strcmp (kind, "pbm")) {
		unsigned char *pbm = ReadPbmFile (dir, name, &width, &height);

		if (NULL == pbm) {
			printf ("pbm %s %s FAIL\n", sub, name);
			return;
		}
		printf ("pbm %s %s %d %d %016llx\n", sub, name, width, height,
				(unsigned long long)HashBytes (pbm, ((size_t) width * height + 7) / 8));
		free (pbm);
	}
	else if (0 == strcmp (kind, "epm")) {
		unsigned char *epm = ReadEpmFile (dir, name, &width, &height, &depth);
		size_t pixels;

		if (NULL == epm) {
			printf ("epm %s %s FAIL\n", sub, name);
			return;
		}
		pixels = (size_t) width *height;
		printf ("epm %s %s %d %d %d %016llx", sub, name, width, height, depth,
				(unsigned long long)HashBytes (epm, pixels * depth));
		for (k = 0; k < 2; k++) {
			XBColor colour[64];
			unsigned char *ppm = malloc (3 * pixels);

			for (i = 0; i < depth && i < 64; i++) {
				colour[i] = epmColour[k][i % MEDIA_COLOURS];
			}
			EpmToPpm (epm, ppm, width, height, depth, colour);
			printf (" %016llx", (unsigned long long)HashBytes (ppm, 3 * pixels));
			free (ppm);
		}
		printf ("\n");
		free (epm);
	}
	else {
		printf ("ERR unknown media kind %s\n", kind);
	}
}
