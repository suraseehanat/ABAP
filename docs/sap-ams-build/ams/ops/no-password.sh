# Read by backup.sh and restore.sh. Everybody on the computer can see the command line of a running
# program (ps). So a password in DATABASE_URL goes to PostgreSQL through the environment, which only
# the same user and root can read.
address=${DATABASE_URL#*://}                          # ams_owner:secret@db.example.com/ams
login=${address%%@*}
case "$login" in
  "$address" | */*) ;;                                # no user in it, so no password either
  *:*%*)
    echo "The password in DATABASE_URL has a % in it. Leave it out and use PGPASSFILE," >&2
    echo "see ops/backup.env.example." >&2
    exit 1 ;;
  *:*)
    export PGPASSWORD="${login#*:}"
    DATABASE_URL="${DATABASE_URL%%://*}://${login%%:*}@${address#*@}" ;;
esac
