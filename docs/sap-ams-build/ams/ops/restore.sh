#!/bin/sh
# Brings a backup back into an empty database and an empty folder. AMS must not be running.
#   DATABASE_URL=postgres://ams_owner@db.example.com/ams AMS_FILES=/var/lib/ams/files ops/restore.sh /backup/ams/2027-03-02-233000
set -eu
: "${DATABASE_URL:?}" "${AMS_FILES:?}" "${1:?which backup?}"
here=$(cd "$(dirname "$0")" && pwd)
. "$here/no-password.sh"

(cd "$1" && sha256sum --check --quiet sums)
if [ -n "$(ls -A "$AMS_FILES" 2>/dev/null)" ]; then
  echo "$AMS_FILES is not empty. Move it away first." >&2
  exit 1
fi
# all or nothing. In a database that is not empty the first table fails, and nothing has changed
pg_restore --single-transaction --exit-on-error --no-owner --no-privileges --dbname="$DATABASE_URL" "$1/ams.dump"
mkdir -p "$AMS_FILES"
tar -C "$AMS_FILES" -xf "$1/files.tar"
psql --quiet --set=ON_ERROR_STOP=1 --output=/dev/null --file="$here/after-restore.sql" --file="$here/roles.sql" "$DATABASE_URL"
echo "Restored. Read ops/after-restore.sql: some things have to be checked by people."
