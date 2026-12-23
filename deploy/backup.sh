#!/bin/sh
# A copy of the accounts and of the replays, for a daily cron job on the machine of the server:
#
#   deploy/backup.sh /var/backups/xblast
#
# The copy of the database is made by SQLite itself, so it is right also while the server runs.
# The copies of the last 14 days are kept. Nothing is sent anywhere: copy the directory to
# another machine with the tool that you use for the rest.
set -eu

to=${1:?usage: backup.sh DIRECTORY}
here=$(cd "$(dirname "$0")" && pwd)
day=$(date +%Y-%m-%d)
# XBLAST_COMPOSE: the compose files of the server, if they are not compose.yaml alone
compose="docker compose ${XBLAST_COMPOSE:--f $here/compose.yaml}"

mkdir -p "$to"
$compose exec -T xblast rm -f /data/backup.db
$compose exec -T xblast java -cp '/app/lib/*' org.bruchez.olivier.xblast.server.Admin \
  /data/accounts.db backup /data/backup.db
$compose cp xblast:/data/backup.db "$to/accounts-$day.db"
$compose exec -T xblast rm -f /data/backup.db
$compose exec -T xblast tar -C /data -cf - replays | gzip > "$to/replays-$day.tar.gz"

# a copy that cannot be read is not a copy
test -s "$to/accounts-$day.db"
gzip -t "$to/replays-$day.tar.gz"

find "$to" -name 'accounts-*.db' -mtime +14 -delete
find "$to" -name 'replays-*.tar.gz' -mtime +14 -delete
echo "copies of $day are in $to"
