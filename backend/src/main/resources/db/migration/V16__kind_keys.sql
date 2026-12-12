-- The key attribute a kind declares: its name and type (string or int). Features may only mark that attribute as the
-- key of the kind; segments and individual targets list values of it. A kind whose published features agree on one
-- key gets it; others are left to declare in Organization → Contexts (the page shows what features use).

alter table context_kinds add column key_name text;
alter table context_kinds add column key_type text check (key_type in ('string', 'int'));
alter table context_kinds add constraint context_kinds_key check ((key_name is null) = (key_type is null));

with keys as (
  select x ->> 'kind' as kind, x ->> 'name' as name, x ->> 'type' as type
  from features f, jsonb_array_elements(f.description -> 'fields') x
  where f.removed_at is null and (x ->> 'key')::boolean is true and x ->> 'type' in ('string', 'int')
  group by 1, 2, 3
),
agreed as (
  select kind, min(name) as name, min(type) as type from keys group by kind having count(*) = 1
)
update context_kinds k set key_name = a.name, key_type = a.type from agreed a where a.kind = k.name;
