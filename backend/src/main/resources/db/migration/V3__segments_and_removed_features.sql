-- Segments: named groups of contexts of one kind, by key, per environment; shared by the flags of every service.
create table segments (
  environment text not null references environments (name),
  name        text not null,
  segment     jsonb not null,             -- Segment
  updated_at  timestamptz not null default now(),
  primary key (environment, name)
);

-- When a service publishes its features without one it had, the feature is no longer in its code (in that
-- environment): it is kept, with its flag, but marked; publishing it again clears the mark.
alter table features add column removed_at timestamptz;
