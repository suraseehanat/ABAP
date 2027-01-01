-- Codes copied from SAP. Nobody edits them in AMS; a code
-- that disappears keeps its row and changes its status.
create extension if not exists btree_gist;

create table ams_company (
  company_code     varchar(4) primary key,
  main_area        varchar(2) not null,
  last_closed_year smallint   not null,
  started_on       date       not null
);
create table ams_ref_plant (
  plant        varchar(4)  primary key,
  company_code varchar(4)  not null references ams_company,
  name         varchar(30) not null,
  status       varchar(20) not null default 'ใหม่ รอเปิดใช้'
               check (status in ('ใหม่ รอเปิดใช้', 'ใช้อยู่', 'ปิดไม่ให้เลือก'))
);
create table ams_ref_location (
  plant    varchar(4)  not null references ams_ref_plant,
  location varchar(10) not null,
  name     varchar(40) not null,
  status   varchar(20) not null default 'ใหม่ รอเปิดใช้'
           check (status in ('ใหม่ รอเปิดใช้', 'ใช้อยู่', 'ปิดไม่ให้เลือก')),
  primary key (plant, location)
);
create table ams_ref_cost_center (
  controlling_area varchar(4)  not null,
  cost_center      varchar(10) not null,
  valid_to         date        not null,             -- CSKS-DATBI, 9999-12-31 is part of the key
  valid_from       date        not null,
  name             varchar(20) not null,
  status           varchar(20) not null default 'ใหม่ รอเปิดใช้'
                   check (status in ('ใหม่ รอเปิดใช้', 'ใช้อยู่', 'ปิดไม่ให้เลือก')),
  primary key (controlling_area, cost_center, valid_to)
);
-- Rooms belong to AMS: SAP accepts any text of 8 characters.
create table ams_room (
  plant    varchar(4)  not null,
  location varchar(10) not null,
  room     varchar(8)  not null,
  primary key (plant, location, room),
  foreign key (plant, location) references ams_ref_location
);

create table ams_tag (
  tag_no        varchar(25) primary key check (tag_no ~ '^TC-[A-Z]{2}-[0-9]{4}$'),
  reserved_for  varchar(60) not null,
  reserved_by   varchar(20) not null,
  reserved_at   timestamptz not null,
  closed_on     date,
  closed_reason varchar(60),
  check ((closed_on is null) = (closed_reason is null))
);
create table ams_tag_print (
  tag_no     varchar(25) not null references ams_tag,
  copy_no    smallint    not null check (copy_no >= 1),
  reason     varchar(40) not null check (reason in ('ใบแรก', 'ไหม้', 'หลุด')),
  printed_by varchar(20) not null,
  printed_at timestamptz not null,
  primary key (tag_no, copy_no)
);

create table ams_item (
  item_id        varchar(12)  primary key,
  parent_item_id varchar(12)  references ams_item,
  tag_no         varchar(25)  unique references ams_tag,
  name           varchar(100) not null,
  category       varchar(40),
  serial_no      varchar(30),
  status         varchar(20)  not null check (status in          -- no page of this book sets ส่งซ่อม or ให้ยืม
                 ('ยังไม่ส่งมอบ', 'พร้อมใช้', 'ส่งซ่อม', 'ให้ยืม', 'หาไม่เจอ', 'รอตัดออก', 'ตัดออกแล้ว')),
  plant          varchar(4)   not null references ams_ref_plant,
  location       varchar(10),
  room           varchar(8),
  holder_no      varchar(8),
  received_on    date,
  ready_on       date,
  warranty_end   date,
  no_sap_reason  varchar(20)  check (no_sap_reason in ('รอบัญชี', 'ของเช่า', 'ลงเป็นค่าใช้จ่าย')),
  foreign key (plant, location)       references ams_ref_location,
  foreign key (plant, location, room) references ams_room,
  check (room is null or location is not null)       -- with an empty location the foreign key checks nothing
);

-- Which SAP number an item uses, and in which period. Many items may share one number (50 chairs).
create table ams_sap_link (
  item_id      varchar(12) not null references ams_item,
  company_code varchar(4)  not null references ams_company,
  asset_no     varchar(12) not null check (length(asset_no) = 12 or asset_no ~ '[^0-9]'),
  sub_no       varchar(4)  not null check (sub_no ~ '^[0-9]{4}$'),
  valid_from   date        not null,
  valid_to     date,
  reason       varchar(40) not null,
  check (valid_to >= valid_from),
  exclude using gist (
    item_id with =, company_code with =, asset_no with =, sub_no with =,
    daterange(valid_from, valid_to, '[]') with &&)
);
create index on ams_sap_link (company_code, asset_no, sub_no);
