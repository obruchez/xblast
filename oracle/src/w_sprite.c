/* w_sprite.c - sprite.c of the original, plus the dump of its list of sprites
   (GPL-2.0-or-later). */
#include "sprite.c"
#include "oracle.h"

/* all the sprites, in the order in which the original draws them */
void
Oracle_DumpSprites (void)
{
	const AnySprite *ptr;
	const char *c;
	int n = 0;

	for (ptr = spriteFirst; ptr != NULL; ptr = ptr->next) {
		n++;
	}
	Oracle_Put (n);
	for (ptr = spriteFirst; ptr != NULL; ptr = ptr->next) {
		const Sprite *spr = (const Sprite *)ptr;

		Oracle_Put ((int)ptr->type);
		Oracle_Put (ptr->mode);
		Oracle_Put (ptr->x);
		Oracle_Put (ptr->y);
		Oracle_Put (ptr->ysort);
		Oracle_Put ((int)ptr->anime);
		switch (ptr->type) {
		case STPlayer:
			Oracle_Put (spr->player.player);
			break;
		case STBomb:
			Oracle_Put (spr->bomb.bomb);
			break;
		case STText:
			Oracle_Put (spr->text.w);
			Oracle_Put (spr->text.h);
			Oracle_Put (spr->text.text != NULL ? (int)strlen (spr->text.text) : -1);
			if (spr->text.text != NULL) {
				for (c = spr->text.text; *c != '\0'; c++) {
					Oracle_Put ((unsigned char)*c);
				}
			}
			break;
		default:
			break;
		}
	}
}
