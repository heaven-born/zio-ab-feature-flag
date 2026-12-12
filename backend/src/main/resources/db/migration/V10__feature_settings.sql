-- What people say of a feature, shared by its environments: a description, tags and links (FeatureSettings, as JSON).
create table feature_settings (
  project    text not null references projects (name),
  feature    text not null,
  settings   jsonb not null,
  updated_at timestamptz not null default now(),
  primary key (project, feature)
);
