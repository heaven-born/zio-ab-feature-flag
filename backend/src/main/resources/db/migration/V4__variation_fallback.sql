-- The value the code serves when a flag cannot be evaluated is now "fallback" (it was "default") in the feature
-- descriptions the SDK publishes.
update features
set description = jsonb_set(description #- '{variation,default}', '{variation,fallback}', description -> 'variation' -> 'default')
where description -> 'variation' ? 'default';
