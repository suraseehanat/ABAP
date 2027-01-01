-- The running numbers of the labels, one sequence for each group. A sequence never gives a number twice,
-- not even to two people at once. The import of January 2027 used up the numbers below these.
create sequence ams_tag_bd start 2   maxvalue 9999;
create sequence ams_tag_mc start 15  maxvalue 9999;
create sequence ams_tag_vh start 6   maxvalue 9999;
create sequence ams_tag_it start 18  maxvalue 9999;
create sequence ams_tag_fn start 151 maxvalue 9999;

-- How the person at the machine showed that a second copy belongs to it. Empty for the first copy.
alter table ams_tag_print add column proof varchar(60);
