/* w_func.c - func.c of the original, plus the dump of its level configuration (GPL-2.0-or-later). */
#include "func.c"
#include "oracle.h"

void
Oracle_DumpFuncConfig (void)
{
	int i, extra = -1, key = -1;

	/* the special extra and the special key, as their position in the tables of func.c */
	for (i = 0; extraTable[i].value != NULL; i++) {
		if (extraTable[i].value == (void *)specialExtraFunc) {
			extra = i;
			break;
		}
	}
	for (i = 0; keyTable[i].value != NULL; i++) {
		if (keyTable[i].value == (void *)specialKeyFunc) {
			key = i;
			break;
		}
	}
	Oracle_Field ("func.extra");
	Oracle_Put (extra);
	Oracle_Field ("func.key");
	Oracle_Put (key);
}
