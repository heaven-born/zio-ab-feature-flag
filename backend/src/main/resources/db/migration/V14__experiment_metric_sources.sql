-- Per metric of an experiment, the other projects whose events of it count too (only for a metric whose unit kind
-- has global ids): picked on purpose, so a new service sending a metric never changes an experiment's results.
alter table experiments add column metric_sources jsonb not null default '{}';
