alter table ams_request
  add column planned_on    date,                      -- the day the requester has in mind, the real day stands in ams_move
  add column closed_by     varchar(20),               -- who refused or withdrew the request, when and why
  add column closed_at     timestamptz,
  add column closed_reason varchar(200),
  add check ((status in ('ไม่อนุมัติ', 'ยกเลิก')) = (closed_by is not null));
create index on ams_request_item (item_id);
create index on ams_move (item_id, moved_on, move_id);
