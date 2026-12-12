-- Metrics belong to the organization, like the kinds of context: one definition per name (its unit kind, value type,
-- which way it improves), whatever project or environment sends its events. Which projects publish it (and when last)
-- is kept apart. The definitions of the projects merge: the first published wins where they differ, except for which
-- way it improves: one set by hand (lower, not the default higher) wins.

alter table metrics rename to metrics_by_project;

create table metrics (
  name        text primary key,
  unit_kind   text not null,
  value_type  text not null,
  better      text not null default 'higher',
  created_at  timestamptz not null default now()
);

create table metric_sources (
  metric       text not null references metrics (name) on delete cascade,
  project      text not null references projects (name),
  environment  text not null references environments (name),
  published_at timestamptz not null default now(),
  primary key (metric, project, environment)
);

insert into metrics (name, unit_kind, value_type, better, created_at)
select distinct on (name) name, unit_kind, value_type, better, published_at
from metrics_by_project order by name, (better <> 'higher') desc, published_at;

insert into metric_sources (metric, project, environment, published_at)
select name, project, environment, published_at from metrics_by_project;

drop table metrics_by_project;

-- Settings of the organization: strict_metrics, whether publications may only name metrics defined already.
create table organization_settings (
  name  text primary key,
  value text not null
);
insert into organization_settings (name, value) values ('strict_metrics', 'false');
