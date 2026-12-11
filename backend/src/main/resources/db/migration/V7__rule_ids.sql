-- Rules get stable ids (FlagRule.id): experiments keep their analytics by rule id, whatever the rule's position.
update flags
set config = jsonb_set(config, '{rules}', (
  select jsonb_agg(r || jsonb_build_object('id', substr(md5(random()::text || ord::text), 1, 8)) order by ord)
  from jsonb_array_elements(config -> 'rules') with ordinality as t(r, ord)
))
where jsonb_array_length(config -> 'rules') > 0;
