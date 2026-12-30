-- Who may write what. As ams_owner, after every npm run migrate:  psql -U ams_owner -f ops/roles.sql ams
-- A mistake in a page, or somebody who breaks in through it, can then do only what AMS does itself.
revoke all on all tables    in schema public from ams_web, ams_reader;
revoke all on all sequences in schema public from ams_web, ams_reader;
grant usage  on schema public to ams_web, ams_reader;
grant select on all tables    in schema public to ams_web;
grant usage  on all sequences in schema public to ams_web;

-- history: AMS adds rows and can neither change nor delete them
grant insert on ams_move, ams_audit, ams_tag_print, ams_sap_event, ams_count_expected, ams_count_line, ams_count_note
  to ams_web;
-- What has a status, or is overwritten by the next reading from SAP. In this book one program answers the
-- pages and reads SAP, so the pages could write the copy too (ams_sap_asset). The asset accounting handbook
-- keeps them apart: there ams_reader is the user of the reading program, here it is the user for reports
grant insert, update on ams_tag, ams_request, ams_request_item, ams_file, ams_conflict, ams_outbox, ams_send_round,
  ams_freeze, ams_sync_log, ams_sap_asset, ams_ref_plant, ams_ref_location, ams_ref_cost_center, ams_count_round,
  ams_count_phone to ams_web;
-- replaced as a whole: the areas of a round before it starts, the amounts of a period that is confirmed again
grant insert, update, delete on ams_count_area, ams_period to ams_web;
-- a round opened by mistake. Once it has started, its list and its lines hold on to it
grant delete on ams_count_round to ams_web;
grant insert, delete on ams_session to ams_web;
grant insert on ams_room to ams_web;
-- Only these fields. This book has no page that enters new things and their SAP numbers:
-- the first load does it as ams_owner, and a page for new goods needs insert on both tables
grant update (tag_no, name, category, serial_no, status, plant, location, room, holder_no, ready_on, warranty_end)
  on ams_item to ams_web;
grant update (valid_to)         on ams_sap_link to ams_web;
grant update (last_closed_year) on ams_company  to ams_web;
-- nothing for ams_user and ams_user_role: whoever gets into AMS cannot give himself a role

grant select on all tables in schema public to ams_reader;
revoke select on ams_session, ams_user from ams_reader;
grant select (user_id, name, employee_no, active) on ams_user to ams_reader;
