-- Metrics are global (of the organization: table metrics) or local (of a project: project_metrics). A global metric
-- counts the events of an explicit list of source projects (global_metric_sources), its unit kind having global ids;
-- a local one only its project's. A name is either global, or local to any projects. Who published which metric
-- where is kept in metric_publications. Experiments no longer pick projects per metric (V14 undone).
-- From V13: a metric published by several projects, on a kind with global ids, becomes global with them as sources;
-- any other becomes local to each project that published it.

alter table metric_sources rename to metric_publications;
alter table metric_publications drop constraint if exists metric_sources_metric_fkey;
alter table metric_publications rename column metric to name;

create table project_metrics (
  project     text not null references projects (name),
  name        text not null,
  unit_kind   text not null,
  value_type  text not null,
  better      text not null default 'higher',
  created_at  timestamptz not null default now(),
  primary key (project, name)
);

create table global_metric_sources (
  metric   text not null references metrics (name) on delete cascade,
  project  text not null references projects (name),
  added_at timestamptz not null default now(),
  primary key (metric, project)
);

create temporary table published_by on commit drop as
select name, array_agg(distinct project) as projects from metric_publications group by name;

insert into global_metric_sources (metric, project)
select m.name, unnest(p.projects)
from metrics m
join context_kinds k on k.name = m.unit_kind and k.key_scope = 'global'
join published_by p on p.name = m.name
where cardinality(p.projects) > 1;

insert into project_metrics (project, name, unit_kind, value_type, better, created_at)
select distinct pub.project, m.name, m.unit_kind, m.value_type, m.better, m.created_at
from metrics m join metric_publications pub on pub.name = m.name
where not exists (select 1 from global_metric_sources s where s.metric = m.name);

delete from metrics m where not exists (select 1 from global_metric_sources s where s.metric = m.name);

alter table experiments drop column metric_sources;
