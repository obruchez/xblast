# Assets

## `levels/`

The 1188 level files of XBlast TNT (`.xal`, text, ISO-8859-1), not modified.

- Source: Debian source package `xblast-tnt-levels`, file
  `xblast-tnt-levels_20050106+repack.orig.tar.xz`
  (`http://deb.debian.org/debian/pool/main/x/xblast-tnt-levels/`).
- SHA-256: `86a60c9319b481e788b9f2c5040a7319e405b72f580b2210fadb96690c4f08d8`
- Licence: GPL-2.0-or-later, as packaged by Debian.

## `image/`

The image files of XBlast TNT, not modified, in the directories where the game looks for
them: `block/` (the blocks of the levels), `explosion/` (bombs and flames), `misc/` (title,
text, icons), `score/` (status bar) and `sprite/` (the players: 20 shapes of 31 pictures).

| Format | Content |
|---|---|
| `.ppm` | a picture, 3 bytes per pixel. For most blocks, red, green and blue are not colours but amounts of the three colours that the level gives to the block |
| `.pbm` | a mask, one bit per pixel: which pixels of a bomb, a flame or a player are drawn |
| `.epm` | a picture in 7 layers, one byte per pixel and per layer: each layer gets one of the colours of the player (helmet, face, body, hands and feet, arms and legs, backpack, white) |

The Scala code that reads them is in `media/`; it is checked against the original (see
"The image files" in `oracle/README.md`).

- Sources: Debian source packages `xblast-tnt-images` (file
  `xblast-tnt-images_20050106.orig.tar.gz`) for `block/`, `explosion/`, `misc/` and
  `score/`, and `xblast-tnt-models` (file `xblast-tnt-models_20050106.orig.tar.gz`) for
  `sprite/` (`http://deb.debian.org/debian/pool/main/x/`). Only the `.ppm`, `.pbm` and
  `.epm` files are here, not the `Imakefile` and `.pos` files.
- SHA-256: `24b627af1d4884fa39cbfb4ad2d953661aa5283f96ee678137ba554b67423542` (images),
  `daed0d50c0371afe187159c7692d7d26d124e80e9c3208043d83a5b6ca610f77` (models)
- Licence: GPL-2.0-or-later, as packaged by Debian.

## `sounds/`

The 50 sound files of XBlast TNT (`.raw`), not modified.

- Source: Debian source package `xblast-tnt-sounds`, file
  `xblast-tnt-sounds_20040429.orig.tar.gz`
  (`http://deb.debian.org/debian/pool/main/x/xblast-tnt-sounds/`).
- SHA-256: `310c89592139df617e6e981ab5bf3bfca84a7778d5191334bda8eb069c924b61`
- Licence: GPL-2.0-or-later, as packaged by Debian.
