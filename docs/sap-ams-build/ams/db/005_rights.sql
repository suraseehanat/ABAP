create table ams_user (
  user_id       varchar(20) primary key,
  name          varchar(60) not null,
  employee_no   varchar(8)  unique,                   -- the number in ANLZ-PERNR, empty for people without assets
  password_hash varchar(200),                         -- only for the built-in login of the book, empty with the login of the company
  active        boolean     not null default true
);
create table ams_session (
  token_hash varchar(64) primary key,
  user_id    varchar(20) not null references ams_user,
  expires_at timestamptz not null
);
create table ams_user_role (
  user_id      varchar(20) not null references ams_user,
  role         varchar(20) not null check (role in
               ('ผู้ถือครอง', 'ผู้ดูแลพื้นที่', 'หัวหน้าแผนก', 'บัญชีสินทรัพย์', 'ผู้ดูแลระบบ AMS', 'ผู้ตรวจสอบ')),
  company_code varchar(4), plant varchar(4), location varchar(10), cost_center varchar(10),
  valid_from   date not null, valid_to date,
  check (location is null or plant is not null)
);
create table ams_audit (
  table_name varchar(40) not null, row_key varchar(100) not null, field varchar(30) not null,
  old_value text, new_value text,
  changed_by varchar(20) not null, changed_at timestamptz not null
);

-- History can be added to, not rewritten, whoever is logged on to the database.
create function ams_no_rewrite() returns trigger language plpgsql as $$
begin raise exception '% keeps history: rows are added, never changed', tg_table_name; end $$;
create trigger keep before update or delete on ams_move       for each row execute function ams_no_rewrite();
create trigger keep before update or delete on ams_count_line for each row execute function ams_no_rewrite();
create trigger keep before update or delete on ams_audit      for each row execute function ams_no_rewrite();
