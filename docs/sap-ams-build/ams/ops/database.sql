-- Once for every server, as the administrator of PostgreSQL:  psql -f ops/database.sql
-- Then give each user a password: \password ams_owner   \password ams_web   \password ams_reader
create role ams_owner  login;                         -- owns the tables, used only when a new version is installed
create role ams_web    login;                         -- AMS itself
create role ams_reader login;                         -- reports and the auditor: reads, never writes

-- UTF8, or varchar(20) counts bytes and a Thai word does not fit
create database ams owner ams_owner encoding 'UTF8' locale 'C.UTF-8' template template0;
revoke connect on database ams from public;
grant  connect on database ams to ams_web, ams_reader;
