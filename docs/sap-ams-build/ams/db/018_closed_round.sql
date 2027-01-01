-- What the pages of a closed round show: who followed each line and what its answer was, and the
-- date of each SAP number. Afterwards requests are still withdrawn and numbers retired, but the
-- round stays as it was. Empty for a round that was closed before this version.
alter table ams_count_round
  add column closed_follow jsonb,
  add column closed_dates  jsonb;
