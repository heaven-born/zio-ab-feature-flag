-- Environments (development, production...): every environment has its own features and flags.
-- Features are per environment too, because each environment runs its own version of the code: a flag is checked
-- against the features as the code of its environment publishes them.

create table environments (
  name       text primary key,
  position   int not null,                -- the order in the UI
  created_at timestamptz not null default now()
);

insert into environments (name, position) values ('development', 1), ('production', 2);

-- What existed before environments becomes development's
alter table features add column environment text not null default 'development' references environments (name);
alter table features alter column environment drop default;
alter table features drop constraint features_pkey;
alter table features add primary key (environment, service, name);

alter table flags add column environment text not null default 'development' references environments (name);
alter table flags alter column environment drop default;
alter table flags drop constraint flags_pkey;
alter table flags add primary key (environment, service, feature);
