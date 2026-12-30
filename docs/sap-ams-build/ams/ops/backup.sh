#!/bin/sh
# One backup of AMS: the database, then the photos and papers. In this order every row in the backup finds its file, because
# a file is written before its row is stored for good.
#   DATABASE_URL=postgres://ams_owner@db.example.com/ams AMS_FILES=/var/lib/ams/files BACKUPS=/backup/ams ops/backup.sh
set -eu
umask 077                                             # it holds passwords (hashed) and amounts
: "${DATABASE_URL:?}" "${AMS_FILES:?}" "${BACKUPS:?}"

to="$BACKUPS/$(date +%Y-%m-%d-%H%M%S)"
mkdir -p "$to.part"
pg_dump --format=custom --file="$to.part/ams.dump" "$DATABASE_URL"
tar -C "$AMS_FILES" -cf "$to.part/files.tar" .
(cd "$to.part" && sha256sum ams.dump files.tar > sums)
mv "$to.part" "$to"                                   # only a complete backup gets its real name
echo "$to"

# thirty days are kept here. Copy the folder to another place as well: a fire takes the server and its backups
find "$BACKUPS" -mindepth 1 -maxdepth 1 -type d -name '20??-??-??-*' -mtime +30 -exec rm -r {} +
