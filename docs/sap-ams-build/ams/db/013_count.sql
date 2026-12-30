-- What counting with phones needs on top of the tables of the asset accounting handbook.
alter table ams_count_expected                        -- decided at the lock, the rule is in shared/count.ts
  add column room_matters boolean not null default true;
alter table ams_count_line                            -- the label as it was read, also when no item has it
  add column tag_no varchar(25);
alter table ams_count_line                            -- what the line is about: an item, a label without one, or a find
  add column thing varchar(36) generated always as (coalesce(item_id, tag_no, line_id::text)) stored;
alter table ams_file                                  -- made by the phone: sending a photo twice gives one file
  add column phone_key uuid unique;

-- Which phones work in an area and how many lines they still hold. The area is finished when the last of them is done.
create table ams_count_phone (
  round_no varchar(15), location varchar(10),
  phone_id uuid,
  user_id  varchar(20) not null references ams_user,
  waiting  integer     not null check (waiting >= 0),
  done     boolean     not null,
  heard_at timestamptz not null,
  primary key (round_no, location, phone_id),
  foreign key (round_no, location) references ams_count_area
);

-- Where somebody looked and whom he asked. Accounting needs this when the item is written off later.
create table ams_count_note (
  note_id  bigint generated always as identity primary key,
  line_id  uuid         not null references ams_count_line,
  note     varchar(200) not null,
  noted_by varchar(20)  not null, noted_at timestamptz not null
);
create trigger keep before update or delete on ams_count_note for each row execute function ams_no_rewrite();

-- The line that counts for each thing: the newest one that nobody has counted again. หาไม่เจอ is only written when nobody
-- saw the item, so the line of somebody who did see it comes first, even when it arrives late from a phone without signal.
create view ams_count_last as
select distinct on (round_no, thing) *
from   ams_count_line l
where  not exists (select 1 from ams_count_line again where again.recount_of = l.line_id)
order  by round_no, thing, result = 'หาไม่เจอ', counted_at desc, received_at desc;
