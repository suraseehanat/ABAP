create table ams_request (
  request_no     varchar(15)  primary key,
  type           varchar(20)  not null check (type in ('ย้ายที่', 'ส่งมอบ', 'เปลี่ยน cost center', 'ตัดออก')),
  status         varchar(20)  not null                      -- no page of this book writes a ร่าง
                 check (status in ('ร่าง', 'รออนุมัติ', 'รอบัญชี', 'เสร็จ', 'ไม่อนุมัติ', 'ยกเลิก')),
  reason         varchar(200) not null,
  to_plant varchar(4), to_location varchar(10), to_room varchar(8), to_holder varchar(8),
  to_cost_center varchar(10),
  requested_by   varchar(20)  not null, requested_on date not null,
  approved_by    varchar(20), approved_on date,
  confirmed_by   varchar(20), confirmed_at timestamptz,
  posted_by      varchar(20), effective_on date,
  company_code   varchar(4), fiscal_year smallint, sap_doc_no varchar(10),
  check (approved_by <> requested_by),                       -- an empty name passes
  check (posted_by not in (requested_by, approved_by)),
  foreign key (to_plant, to_location, to_room) references ams_room
);
create table ams_request_item (
  request_no varchar(15) references ams_request,
  item_id    varchar(12) references ams_item,
  prev_item_status varchar(20),
  primary key (request_no, item_id)
);
create sequence ams_request_no;

-- History of every move and handover: rows are added, never changed.
create table ams_move (
  move_id     bigint generated always as identity primary key,
  item_id     varchar(12) not null references ams_item,
  from_plant  varchar(4), from_location varchar(10), from_room varchar(8), from_holder varchar(8),
  to_plant    varchar(4) not null, to_location varchar(10), to_room varchar(8), to_holder varchar(8),
  moved_on    date        not null,
  recorded_at timestamptz not null,
  request_no  varchar(15) references ams_request
);

create table ams_outbox (
  message_id   bigint generated always as identity primary key,
  kind         varchar(30) not null check (kind in ('ย้ายและส่งมอบ', 'เลขป้ายและ serial number', 'ผลตรวจนับ')),
  company_code varchar(4)  not null, asset_no varchar(12) not null, sub_no varchar(4) not null,
  effective_on date        not null,
  request_no   varchar(15) references ams_request,
  payload      jsonb       not null,
  status       varchar(20) not null default 'รอส่ง'
               check (status in ('รอส่ง', 'ส่งแล้ว', 'SAP ไม่รับ', 'ยกเลิก')),
  tries        smallint    not null default 0,
  created_at   timestamptz not null,
  sent_at      timestamptz,
  sap_msg_id   varchar(20), sap_msg_no varchar(3), last_error varchar(220)
);
create index on ams_outbox (company_code, asset_no, sub_no, message_id) where status in ('รอส่ง', 'SAP ไม่รับ');

create table ams_conflict (
  conflict_id bigint generated always as identity primary key,
  item_id     varchar(12) not null references ams_item,
  field       varchar(30) not null check (field in ('location', 'room', 'holder_no', 'tag_no', 'serial_no')),
  ams_value   varchar(30), sap_value varchar(30),
  found_at    timestamptz not null,
  seen_value  varchar(30), seen_by varchar(20), seen_at timestamptz,
  status      varchar(20) not null default 'รอดูของ' check (status in ('รอดูของ', 'รอตัดสิน', 'ปิดแล้ว')),
  decision    varchar(20) check (decision in ('AMS ถูก', 'SAP ถูก')),
  decided_by  varchar(20)
);
create unique index one_open_conflict on ams_conflict (item_id, field) where status <> 'ปิดแล้ว';
