# The XBlast server with the files of the browser client.
#
# Build the files first, then the image, from the root of the project:
#
#   sbt server/dist
#   docker build -f deploy/Dockerfile -t xblast-server target/dist
#
# The image is made to run with files that cannot be written, as a user without rights:
# see deploy/compose.yaml. Only /data is written (the accounts and the replays).
FROM eclipse-temurin:21-jre

# amd64 or arm64: Docker sets it
ARG TARGETARCH

RUN groupadd --system --gid 10001 xblast \
 && useradd --system --uid 10001 --gid 10001 --no-create-home --shell /usr/sbin/nologin xblast \
 && mkdir /data \
 && chown 10001:10001 /data

COPY lib/ /app/lib/
COPY web/ /app/web/
COPY levels/ /app/levels/
COPY native/${TARGETARCH}/libsqlitejdbc.so /app/native/libsqlitejdbc.so
COPY COPYING /app/COPYING

USER 10001:10001
WORKDIR /app

# The library of SQLite is in the image: the jar has no place to unpack it at run time.
ENV JAVA_TOOL_OPTIONS="-XX:MaxRAMPercentage=60 -XX:-UsePerfData -XX:+ExitOnOutOfMemoryError -Dorg.sqlite.lib.path=/app/native -Dorg.sqlite.lib.name=libsqlitejdbc.so" \
    XBLAST_HOST=0.0.0.0 \
    XBLAST_PORT=8787 \
    XBLAST_LEVELS=/app/levels \
    XBLAST_WEB=/app/web \
    XBLAST_REPLAYS=/data/replays \
    XBLAST_ACCOUNTS=/data/accounts.db \
    XBLAST_JOURNAL=/data/journal.tsv

VOLUME /data
EXPOSE 8787

ENTRYPOINT ["java", "-cp", "/app/lib/*", "org.bruchez.olivier.xblast.server.Main"]
