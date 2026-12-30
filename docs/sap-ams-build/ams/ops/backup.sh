#!/bin/sh
# One backup of AMS: the database, then the photos and papers. In this order every row in
# the backup finds its file, because a file is written before its row is stored for good.
#   DATABASE_URL=postgres://ams_owner@db.example.com/ams AMS_FILES=/var/lib/ams/files BACKUPS=/backup/ams ops/backup.sh
# Every night ams-backup.service starts it with /etc/ams/backup.env (ops/backup.env.example).
set -eu
umask 077                                             # it holds passwords (hashed) and amounts
: "${DATABASE_URL:?}" "${AMS_FILES:?}" "${BACKUPS:?}"
. "$(dirname "$0")/no-password.sh"

# AMS makes the folder with the first photo. No folder but photos: this is not the folder of AMS
if [ ! -d "$AMS_FILES" ]; then
  photos=$(psql -At -c 'select count(*) from ams_file' "$DATABASE_URL")
  if [ "$photos" != 0 ]; then
    echo "AMS has $photos files, but there is no folder $AMS_FILES. Correct AMS_FILES." >&2
    exit 1
  fi
  mkdir -p "$AMS_FILES"
fi

to="$BACKUPS/$(date +%Y-%m-%d-%H%M%S)"
mkdir -p "$to.part"
pg_dump --format=custom --file="$to.part/ams.dump" "$DATABASE_URL"
# 1: somebody added a photo while tar was reading. Its row is not in the dump, so nobody misses it
tar -C "$AMS_FILES" -cf "$to.part/files.tar" . || [ $? -eq 1 ]
(cd "$to.part" && sha256sum ams.dump files.tar > sums)
mv "$to.part" "$to"                                   # only a complete backup gets its real name
echo "$to"

# thirty days are kept here. Copy the folder to another place as well: a fire takes the server and its backups
find "$BACKUPS" -mindepth 1 -maxdepth 1 -type d -name '20??-??-??-*' -mtime +30 -exec rm -r {} +
