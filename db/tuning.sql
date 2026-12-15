-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
-- SSD/NVMe storage with a cached working set: favour index scans.
ALTER SYSTEM SET random_page_cost = 1.1;

-- Headroom for GIN bitmap scans and sorts; per operation per
-- connection.
ALTER SYSTEM SET work_mem = '32MB';

-- What the planner assumes the OS cache holds. Rule of thumb: ~3/4 of RAM.
ALTER SYSTEM SET effective_cache_size = '32GB';

-- Faster CREATE INDEX CONCURRENTLY, which the adaptive indexer runs
-- on a live table.
ALTER SYSTEM SET maintenance_work_mem = '512MB';

SELECT pg_reload_conf();

-- Left at the cluster default: shared_buffers (needs a restart),
-- gin_pending_list_limit, max_parallel_workers_per_gather.
