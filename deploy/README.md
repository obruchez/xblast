# Running the server on a machine of your own

These files run the XBlast server in a Docker container, behind a reverse proxy that has the
certificate. Nothing here sends anything anywhere: you build the image on the machine, or you
copy it there yourself.

## Files

- `Dockerfile`: the image, from the files that `sbt server/dist` writes into `target/dist`.
- `compose.yaml`: the container, with as few rights as possible.
- `compose.proxy.yaml`: what changes when the reverse proxy runs in a container too.
- `Caddyfile.example`: an example for Caddy as the reverse proxy.
- `backup.sh`: a copy of the accounts, of the replays and of the journal, for a daily cron job.

## Steps

1. Choose a name for the site, for example `xblast.example.org`, and point it to the machine.
   A name of its own is better than a path of another site: the pages of the other site then
   cannot touch the game, and the other way around.
2. Write this name in a file `deploy/.env`, as `XBLAST_ORIGINS=https://xblast.example.org`,
   and in the configuration of the proxy.
3. Build and start:

   ```sh
   sbt server/dist
   docker compose -f deploy/compose.yaml up -d --build
   ```

4. Add the site to the reverse proxy. It must pass the WebSocket on, and give the address of
   the client in `X-Forwarded-For`. Caddy and nginx (`$proxy_add_x_forwarded_for`) do both.
5. Open the site in a browser.

The server listens on `127.0.0.1:8787` of the machine only.

### A proxy that runs in a container

A proxy in a container cannot reach `127.0.0.1` of the machine. Give the proxy and the game a
Docker network of their own. The game then has no port on the machine, sees no other
container, and cannot open a connection to the Internet:

```sh
docker network create --internal xblast-proxy
docker compose -f deploy/compose.yaml -f deploy/compose.proxy.yaml up -d --build
```

In the compose file of the proxy, add the network to the service of the proxy, next to the
networks that it has already, and declare it:

```yaml
services:
  caddy:
    networks:
      - xblast-proxy

networks:
  xblast-proxy:
    external: true
```

The proxy reaches the game as `xblast:8787`. Use the two files also for the other commands
(`logs`, `exec`, `down`); `backup.sh` does it when `XBLAST_COMPOSE` says so (see below).

### Building on another machine

The image has no compiled code of its own: only Java files. Run `sbt server/dist` where sbt
is, copy `target/dist` and `deploy` to the server with the same layout, and build there:

```sh
rsync -aR target/dist deploy SERVER:xblast/
```

`XBLAST_PROXY=1` tells the server to trust `X-Forwarded-For`. Use it only when nobody can reach
the server without going through the proxy, as here.

## What protects the server

- The container: a user without rights, files that cannot be written, no Linux capability,
  limits for memory, CPU and processes, a network of its own. Only `/data` is written.
- Only the pages of the site can open the WebSocket (`Origin` is checked).
- Every message of a client is checked and has a size limit. A client sends only what its
  player does: it cannot change the state of the game.
- Limits: 16 connections per address at the same time and 60 new ones per minute, messages
  per second per connection, rooms, logins that wait, 5 wrong passwords per minute per account.
- The pages run only the code and the styles of the server itself (`Content-Security-Policy`),
  and cannot be shown inside another page.
- The passwords are kept as argon2id hashes, in a table of their own.
- The server writes no address and no name of a client in its log. The example for Caddy
  writes no access log either. Every 10 minutes, if something changed, the log gets one line
  of numbers (`docker compose logs`): the connections, rooms and matches of now, and the
  matches, new accounts, refused logins and refused connections since the start. Many refused
  logins or connections in a short time are what an attack looks like.
- The journal of the server (below) is a file in the volume. It has the names that the players
  chose and the codes of the rooms, and never an address.
- There is no page for the administrator. The accounts are managed from the command line.

## The accounts

```sh
docker compose -f deploy/compose.yaml exec xblast \
  java -cp '/app/lib/*' org.bruchez.olivier.xblast.server.Admin /data/accounts.db list
```

The other commands are `games NAME`, `password NAME` (the new password is asked for),
`delete NAME` and `backup TO`.

## The journal

The server writes who came, for how long, and what matches were played, in `/data/journal.tsv`:
one line of text per event, with the time (UTC). The file stays when the server is installed
again. It does not grow without end: at 20 megabytes it becomes `journal.tsv.1`.

```sh
docker compose -f deploy/compose.yaml exec xblast \
  java -cp '/app/lib/*' org.bruchez.olivier.xblast.server.Journal /data/journal.tsv
```

This shows one line per day: the visits, how many names they had, the time of the visits that
ended, the matches, and the time of the matches. With `names` at the end, one line per name;
with `day 2026-12-29`, everything that happened on that day.

A game against the bots without the server ("New game" in the page) is played in the browser
alone: the server does not see it, and the journal does not have it.

## Copies

```sh
deploy/backup.sh /var/backups/xblast
```

With a proxy in a container, say which compose files are used:

```sh
XBLAST_COMPOSE="-f deploy/compose.yaml -f deploy/compose.proxy.yaml" deploy/backup.sh /var/backups/xblast
```

This writes `accounts-DAY.db`, `replays-DAY.tar.gz` and `journal-DAY.tar.gz`, and keeps the
last 14 days. To go back
to a copy: stop the server, put the database file in the volume as `/data/accounts.db`, unpack
the replays into `/data/replays`, start the server. To check a copy without the server:

```sh
java -cp 'target/dist/lib/*' org.bruchez.olivier.xblast.server.Admin accounts-DAY.db list
```

## Updates

Build again and start again. The matches that are on are lost; the accounts, the rankings and
the replays stay. Build the image again from time to time also without a change of the game:
the base image gets security fixes.

XBlast is under the GPL. If the server is open to others, the page must say where the source
code of this version is: the foot of the page has a link to the repository, and to the commit
when the page is built from files without changes. For a version of your own, change
`sourceUrl` in `build.sbt`.
