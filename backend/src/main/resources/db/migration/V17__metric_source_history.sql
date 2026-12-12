-- The sources of a global metric over time: a project counts for it only while it is a source (from added_at until
-- removed_at), so changing the sources leaves the results of past and running iterations as they were. A source
-- given when the metric is defined or made global counts from the beginning (as the local metric did); one added later,
-- from then. Removing one ends its row instead of deleting it.

alter table global_metric_sources drop constraint global_metric_sources_pkey;
alter table global_metric_sources add column removed_at timestamptz;
alter table global_metric_sources add primary key (metric, project, added_at);
create unique index global_metric_sources_current on global_metric_sources (metric, project) where removed_at is null;

update global_metric_sources set added_at = 'epoch';
