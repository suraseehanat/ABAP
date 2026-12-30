-- The names that stopped a run, because too many of them were missing
-- in SAP at once. The administrator confirms these and no others.
alter table ams_sync_log add column missing text[];
