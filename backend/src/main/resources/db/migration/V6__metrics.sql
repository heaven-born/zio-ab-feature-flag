-- Metrics as SDKs publish them, per project and environment: what the experiments there can be judged by.
-- Their events are in ClickHouse (metric_events), next to the exposures of experiments.

create table metrics (
  project      text not null references projects (name),
  environment  text not null references environments (name),
  name         text not null,
  unit_kind    text not null,             -- the kind of context it is measured on (customer, account)
  value_type   text not null,             -- conversion, int or double
  published_at timestamptz not null default now(),
  primary key (project, environment, name)
);
