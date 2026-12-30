create table ams_sync_log (
  run_id        bigint generated always as identity primary key,
  started_at    timestamptz not null,
  finished_at   timestamptz,                          -- empty: still running, or it crashed
  mode          varchar(10) not null check (mode in ('master', 'posted', 'year_end', 'single', 'codes')),
  read_count    integer,
  changed_count integer,
  error         text
);
create unique index one_run_at_a_time on ams_sync_log (mode) where finished_at is null and mode <> 'single';

-- What SAP said the last time we asked. Only the reader writes here.
create table ams_sap_asset (
  company_code varchar(4), asset_no varchar(12), sub_no varchar(4), area varchar(2),
  value_type varchar(6) check (value_type in ('posted', 'plan')), value_date date,
  asset_class varchar(8) not null, description varchar(50) not null, cost_center varchar(10),
  plant varchar(4), location varchar(10), room varchar(8), holder_no varchar(8),
  tag_no varchar(25), serial_no varchar(18), quantity numeric(13,3),
  first_acq_date date, deactivation_date date,
  completeness smallint check (completeness between 0 and 4),
  dep_key varchar(4), life_years smallint, life_periods smallint, dep_start date,
  apc numeric(23,2) not null, nbv numeric(23,2) not null,
  period_dep numeric(23,2) check (period_dep is null or value_type = 'posted'),
  read_at timestamptz not null,
  primary key (company_code, asset_no, sub_no, area, value_type, value_date)
);

create table ams_sap_event (
  event_id     bigint generated always as identity primary key,
  company_code varchar(4) not null, asset_no varchar(12) not null, sub_no varchar(4) not null,
  kind         varchar(30) not null,
  field        varchar(30),
  old_value    varchar(100), new_value varchar(100),
  event_date   date,
  amount       numeric(23,2),
  run_id       bigint not null references ams_sync_log
);

create table ams_period (
  company_code varchar(4) references ams_company, area varchar(2),
  fiscal_year smallint, period smallint check (period between 1 and 12), asset_class varchar(8),
  dep_amount   numeric(23,2) not null,
  confirmed_by varchar(20) not null, confirmed_at timestamptz not null, published_at timestamptz,
  primary key (company_code, area, fiscal_year, period, asset_class)
);

create table ams_freeze (
  freeze_id    bigint generated always as identity primary key,
  company_code varchar(4)  not null references ams_company,
  reason       varchar(60) not null,
  starts_at    timestamptz not null,
  released_at  timestamptz,
  released_by  varchar(20),
  check ((released_at is null) = (released_by is null))
);
