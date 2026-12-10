-- Features as SDKs publish them, and their flags as the UI saves them.
-- Both belong to a service: two services may have features of the same name.

create table features (
  service      text not null,
  name         text not null,
  description  jsonb not null,           -- FeatureDescription
  published_at timestamptz not null default now(),
  primary key (service, name)
);

create table flags (
  service    text not null,
  feature    text not null,
  config     jsonb not null,             -- FlagConfig
  version    bigint not null,            -- 1, then +1 on every save
  updated_at timestamptz not null default now(),
  primary key (service, feature)
);
