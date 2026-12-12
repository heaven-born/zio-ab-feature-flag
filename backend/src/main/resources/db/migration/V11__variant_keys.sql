-- Variations get stable keys (Variation.key): rules, rollouts, targets, the off variation, experiments and their
-- analytics name a variation by its key instead of its index. The variations so far are keyed by their index ("0",
-- "1"...), so what named them by index names the same variation, exposures in ClickHouse included (their variant
-- defaults to their old index). Colors move from FlagConfig.colors (by index) into the variations. Runs once (Flyway):
-- a variation value may itself be an object, so nothing tells a converted flag from one to convert.

create function pg_temp.keyed(j jsonb) returns jsonb language sql immutable as $$
  select case when jsonb_typeof(j) = 'number' then to_jsonb(j::text) else j end
$$;

create function pg_temp.variations_keyed(vs jsonb, colors jsonb) returns jsonb language sql immutable as $$
  select coalesce(jsonb_agg(
           jsonb_build_object('key', (ord - 1)::text, 'value', v, 'color', coalesce(colors ->> (ord - 1)::int, ''))
           order by ord), '[]'::jsonb)
  from jsonb_array_elements(coalesce(vs, '[]'::jsonb)) with ordinality as t(v, ord)
$$;

create function pg_temp.weights_keyed(ws jsonb) returns jsonb language sql immutable as $$
  select coalesce(jsonb_agg(w || jsonb_build_object('variation', pg_temp.keyed(w -> 'variation')) order by ord), '[]'::jsonb)
  from jsonb_array_elements(coalesce(ws, '[]'::jsonb)) with ordinality as t(w, ord)
$$;

create function pg_temp.targets_keyed(ts jsonb) returns jsonb language sql immutable as $$
  select coalesce(jsonb_agg(t || jsonb_build_object('variation', pg_temp.keyed(t -> 'variation')) order by ord), '[]'::jsonb)
  from jsonb_array_elements(coalesce(ts, '[]'::jsonb)) with ordinality as x(t, ord)
$$;

-- A rule or the fallthrough: its variation, or its rollout's weights and control
create function pg_temp.serve_keyed(s jsonb) returns jsonb language sql immutable as $$
  select s
    || case when s ? 'variation' then jsonb_build_object('variation', pg_temp.keyed(s -> 'variation')) else '{}'::jsonb end
    || case when jsonb_typeof(s -> 'rollout') = 'object' then jsonb_build_object('rollout',
         (s -> 'rollout')
           || jsonb_build_object('weights', pg_temp.weights_keyed(s -> 'rollout' -> 'weights'))
           || case when (s -> 'rollout') ? 'control' then jsonb_build_object('control', pg_temp.keyed(s -> 'rollout' -> 'control')) else '{}'::jsonb end)
       else '{}'::jsonb end
$$;

update flags
set config = (config - 'colors') || jsonb_build_object(
  'variations', pg_temp.variations_keyed(config -> 'variations', config -> 'colors'),
  'offVariation', pg_temp.keyed(config -> 'offVariation'),
  'fallthrough', pg_temp.serve_keyed(config -> 'fallthrough'),
  'rules', (select coalesce(jsonb_agg(pg_temp.serve_keyed(r) order by ord), '[]'::jsonb)
            from jsonb_array_elements(coalesce(config -> 'rules', '[]'::jsonb)) with ordinality as t(r, ord)),
  'targets', pg_temp.targets_keyed(config -> 'targets')
);

-- What iterations tested: their variations, split, control and the targets above them
update experiment_iterations
set snapshot = snapshot || jsonb_build_object(
    'variations', pg_temp.variations_keyed(snapshot -> 'variations', null),
    'weights', pg_temp.weights_keyed(snapshot -> 'weights'),
    'control', pg_temp.keyed(snapshot -> 'control')
  ) || case when jsonb_typeof(snapshot -> 'above') = 'object'
         then jsonb_build_object('above', (snapshot -> 'above') || jsonb_build_object('targets', pg_temp.targets_keyed(snapshot -> 'above' -> 'targets')))
         else '{}'::jsonb end;

-- The winner picked at the stop: its key
alter table experiments alter column winner type text using winner::text;
