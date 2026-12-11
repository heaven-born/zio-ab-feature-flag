-- Experiments: a named test of the rollout of a flag's rule (or default rule), as in LaunchDarkly. Started and stopped
-- in the UI; every start (and restart, when the rollout changes) is an iteration with a snapshot of what was tested,
-- so the results stay readable after the rule changes or is deleted.

create table experiments (
  id           text primary key,
  project      text not null references projects (name),
  environment  text not null references environments (name),
  feature      text not null,
  rule         text not null,                 -- the rule's id, or 'fallthrough'
  name         text not null,
  hypothesis   text not null default '',
  metrics      text[] not null default '{}',  -- the primary metric first
  status       text not null,                 -- running or stopped
  winner       integer,                       -- the variation picked when it stopped
  created_at   timestamptz not null default now()
);

create index experiments_by_feature on experiments (project, environment, feature);

-- At most one running experiment per rule
create unique index experiments_one_running on experiments (project, environment, feature, rule) where status = 'running';

create table experiment_iterations (
  experiment   text not null references experiments (id) on delete cascade,
  number       integer not null,
  started_at   timestamptz not null,
  stopped_at   timestamptz,
  stop_reason  text,
  snapshot     jsonb not null,                -- ExperimentSnapshot: the rule and rollout as they were
  primary key (experiment, number)
);
