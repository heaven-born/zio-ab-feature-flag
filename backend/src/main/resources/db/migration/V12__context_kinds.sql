-- The kinds of context of the organization (customer, account...): defined on purpose, once, in the UI; features,
-- metrics and segments may only use kinds defined here. A kind's key scope says whose its keys are: "global", the
-- same ids in every project (one user everywhere), or "project", each project its own ids. Fixed once created.

create table context_kinds (
  name        text primary key,
  key_scope   text not null check (key_scope in ('global', 'project')),
  description text not null default '',
  created_at  timestamptz not null default now()
);
