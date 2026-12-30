-- One row each time the sender looks into the queue, also when
-- nothing waits there. An old last row means: it stands still.
create table ams_send_round (
  round_id    bigint generated always as identity primary key,
  started_at  timestamptz not null,
  finished_at timestamptz,
  sent        integer, waiting integer, refused integer              -- how its messages ended
);
-- The conflict that stopped a message, or the one whose decision made it.
alter table ams_outbox add column conflict_id bigint references ams_conflict;
create index on ams_outbox (conflict_id);
-- Two people, or the sender twice, cannot write the same
-- freeze. Otherwise it would have to be released twice.
create unique index one_open_freeze on ams_freeze (company_code, reason) where released_at is null;
