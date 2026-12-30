-- After a restore AMS has forgotten the last hours, but SAP, the paper and the labels on the machines have
-- not. Numbers that were given out in these hours must not come a second time, so every counter jumps ahead.

-- SAP remembers each message number together with its work (ZAMS_MESSAGE).
-- The same number with the same work gets the old answer, and nothing is
-- written: messages of the backup that were sent since then simply go again.
-- The same number with other work is refused (ZAMS/005), so new messages
-- must not get a number of the hours that AMS has forgotten.
select setval(pg_get_serial_sequence('ams_outbox', 'message_id'), (select coalesce(max(message_id), 0) + 10000 from ams_outbox));
select setval('ams_request_no', last_value + 100) from ams_request_no;
select setval('ams_tag_bd', last_value + 100) from ams_tag_bd;
select setval('ams_tag_mc', last_value + 100) from ams_tag_mc;
select setval('ams_tag_vh', last_value + 100) from ams_tag_vh;
select setval('ams_tag_it', last_value + 100) from ams_tag_it;
select setval('ams_tag_fn', last_value + 100) from ams_tag_fn;
delete from ams_session;                              -- everybody logs on again

-- For people: read the whole company from SAP and look at the conflicts, they show moves AMS has forgotten.
-- Ask the keepers which requests they have finished since the backup, and which labels they have printed.
