create table ams_count_round (
  round_no  varchar(15) primary key,                  -- goes into the inventory note of SAP, 15 characters
  plant     varchar(4)  not null references ams_ref_plant,
  status    varchar(20) not null default 'เตรียม' check (status in ('เตรียม', 'กำลังนับ', 'ตามของ', 'ปิดแล้ว')),
  opened_by varchar(20) not null,
  opened_at timestamptz not null,
  locked_at timestamptz,
  closed_at timestamptz
);
create unique index one_open_round on ams_count_round (plant) where status <> 'ปิดแล้ว';
create table ams_count_area (
  round_no    varchar(15) references ams_count_round,
  location    varchar(10),
  counter     varchar(20)[] not null check (cardinality(counter) >= 1),
  finished_at timestamptz, finished_by varchar(20),
  signed_by   varchar(20), signed_at timestamptz,
  primary key (round_no, location)
);
create table ams_count_expected (                     -- the list as it was at the lock
  round_no    varchar(15) references ams_count_round,
  item_id     varchar(12) references ams_item,
  location    varchar(10), room varchar(8), holder_no varchar(8),
  item_status varchar(20) not null,
  primary key (round_no, item_id)
);
create table ams_count_line (                         -- rows are added, never changed
  line_id       uuid primary key,                     -- made by the phone: sending twice gives one row
  round_no      varchar(15) not null references ams_count_round,
  item_id       varchar(12) references ams_item,
  result        varchar(20) not null check (result in ('ตรง', 'ผิดที่', 'หาไม่เจอ', 'นอกทะเบียน')),
  found_location varchar(10), found_room varchar(8),
  condition     varchar(20) check (condition in ('ใช้งานอยู่', 'ไม่ได้ใช้', 'ชำรุด')),
  confirm_method varchar(10) check (confirm_method in ('สแกน', 'รูป', 'เอกสาร')),
  note          varchar(200),
  counted_by    varchar(20) not null, counted_at timestamptz not null,
  received_at   timestamptz not null,
  recount_of    uuid references ams_count_line,
  check (item_id is not null or result = 'นอกทะเบียน')
);
create index on ams_count_line (round_no, item_id, counted_at);

create table ams_file (
  file_id    bigint generated always as identity primary key,
  item_id    varchar(12) references ams_item,
  request_no varchar(15) references ams_request,
  line_id    uuid        references ams_count_line,
  kind       varchar(40) not null,
  taken_on   date,
  doc_no varchar(40), doc_date date,
  mime       varchar(40) not null,
  path       varchar(200) not null,                   -- the picture itself lies outside the database
  added_by   varchar(20) not null, added_at timestamptz not null,
  check (num_nonnulls(item_id, request_no, line_id) >= 1)
);
