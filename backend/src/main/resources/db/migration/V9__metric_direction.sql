-- Which way a metric improves (higher or lower): guardrails warn when an experiment moves it the other way.
alter table metrics add column better text not null default 'higher';
