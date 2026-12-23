#!/bin/sh
# Builds the oracle inside the container: the original game logic of
# reference/xblast-2.10.4, a display that does nothing and the trace writer.
# Usage (in the container): build.sh OUTPUT_BINARY
set -eu

SRC=/repo/reference/xblast-2.10.4
ORA=/repo/oracle/src
OUT=${1:-/out/xblast-oracle}
OBJ=$(mktemp -d)

# Files of the original compiled as they are (everything but the X11, SDL and
# Windows back ends, and xblast.c, which holds main).
ORIGINAL="util str_util intro introdat color status action event image
info ini_file atom scramble demo debug level game_local game_demo game_server
game_client game menu menu_player menu_level menu_control menu_game menu_network
menu_extras mi_tool mi_base mi_button mi_color mi_combo mi_cyclic mi_host mi_int
mi_keysym mi_label mi_player mi_string mi_tag mi_toggle mi_map mi_stat client server
network com browse com_to_server com_listen com_to_client com_stream com_dg_client
com_dg_server com_dgram com_query com_browse com_reply com_base net_socket net_tele
net_dgram central com_newgame com_to_central com_from_central com_central user
dat_rating cfg_main cfg_level cfg_player cfg_game cfg_control cfg_stat cfg_demo
cfg_xblast chat menu_edit version"

# Files of the original included by a wrapper that adds a dump function
# (w_NAME.c includes NAME.c), and the files of the oracle itself.
ORACLE="w_random w_map w_shrink w_bomb w_player w_func w_bot w_sprite null_gui media oracle_main"

# -O0, no contraction of floating point operations and wrapping integers: the
# behaviour must not depend on the optimiser.
CFLAGS="-std=gnu89 -O0 -g -w -fcommon -fwrapv -ffp-contract=off -DHAVE_CONFIG_H -I$ORA -I$SRC"

# map.c and bomb.c without their '#include "xblast.h"' line: w_map.c and w_bomb.c include
# the headers themselves, give the tables of the map a fixed place in memory, then
# include these bodies (see w_map.c).
for f in map bomb; do
  grep -v '^#include "xblast.h"$' "$SRC/$f.c" > "$OBJ/${f}_body.c"
  [ "$(wc -l < "$SRC/$f.c")" -eq "$(($(wc -l < "$OBJ/${f}_body.c") + 1))" ]
done
CFLAGS="$CFLAGS -I$OBJ"

for f in $ORIGINAL; do
  gcc $CFLAGS -c "$SRC/$f.c" -o "$OBJ/$f.o"
done
for f in $ORACLE; do
  gcc $CFLAGS -c "$ORA/$f.c" -o "$OBJ/$f.o"
done
gcc -rdynamic -o "$OUT" "$OBJ"/*.o -lm
rm -rf "$OBJ"
echo "built $OUT"
