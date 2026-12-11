-- Projects: the features, flags and segments of a product, whichever services (apps) use them; several services
-- may use the features of one project. They replace services as the owners of features and flags.

create table projects (
  name       text primary key,
  position   int not null,                -- the order in the UI
  created_at timestamptz not null default now()
);

-- Every service so far becomes a project of the same name; with none, a project "default"
insert into projects (name, position)
select service, row_number() over (order by service)
from (select service from features union select service from flags) services;

insert into projects (name, position)
select 'default', 1
where not exists (select 1 from projects);

alter table features rename column service to project;
alter table features add foreign key (project) references projects (name);

alter table flags rename column service to project;
alter table flags add foreign key (project) references projects (name);

-- Segments belong to a project too: every segment so far goes to every project
alter table segments add column project text references projects (name);
alter table segments drop constraint segments_pkey;
insert into segments (project, environment, name, segment, updated_at)
select p.name, s.environment, s.name, s.segment, s.updated_at
from segments s cross join projects p
where s.project is null;
delete from segments where project is null;
alter table segments alter column project set not null;
alter table segments add primary key (project, environment, name);
