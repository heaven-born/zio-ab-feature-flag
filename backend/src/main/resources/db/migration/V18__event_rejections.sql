-- Events the server refused (a metric not defined for the project, a unit kind other than the metric's, a feature
-- the project does not have...), counted by service and reason: shown on the Metrics page, so a misconfigured
-- service is seen instead of its events silently counting nowhere. And whether unit keys are hashed: one setting for
-- the organization, batches sent otherwise are refused (hashed and raw keys never join).

create table event_rejections (
  project     text not null references projects (name) on delete cascade,
  environment text not null,
  service     text not null,
  reason      text not null,
  events      bigint not null,
  first_at    timestamptz not null default now(),
  last_at     timestamptz not null default now(),
  primary key (project, environment, service, reason)
);

insert into organization_settings (name, value) values ('hash_unit_keys', 'true') on conflict do nothing;
