-- What a run was about when it did not read the whole company: 200012-0, or the period 01/2027.
alter table ams_sync_log add column about varchar(20);
create index on ams_sync_log (started_at);
create index on ams_sap_event (run_id);
