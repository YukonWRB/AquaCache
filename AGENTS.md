# AquaCache development instructions

## R namespaces and parallel import workers

- Keep package helpers private and call them by name from AquaCache code. All package entry points called as `AquaCache::...` must work without a preceding `library(AquaCache)` call. `@noRd` suppresses the help file for roxygen-documented helpers, and `@keywords internal` marks generated help as internal. These tags have no effect on function lookup.
- When a worker reports `could not find function`, check the worker’s installed package build and the parent of its evaluation environment. `doSNOW` can infer magrittr’s namespace from AquaCache’s `%>%` re-export. Fix the worker’s environment so private helpers resolve through AquaCache’s namespace.
- Reuse `bind_continuous_worker()` in `R/utils.R` for continuous import and synchronization. Keep the captured worker inputs small and create database connections in the worker. `R/getNewRasters.R` implements the same namespace pattern for raster imports.
- Use `tests/testthat/helper-dosnow.R` for regression tests that exercise `foreach` exports without inheriting AquaCache’s namespace from the test caller. Verify worker changes against a temporary installation in a fresh R session, using `AquaCache::...` without `library(AquaCache)`, real PSOCK workers, and mocked database calls. `pkgload::load_all()` is useful for local tests, while fresh workers use the installed package.

## Continuous import and synchronization

- Start in `R/getNewContinuous.R` for observation imports and `R/synchronize_continuous.R` for reconciliation. Continuous source assignments live in `continuous.timeseries_source_adapters`, and adapter behavior comes from `public.source_adapter_capabilities`. Forecast refreshes go through `R/getNewContinuousForecasts.R`, which batches assignments by the registry’s `forecast_update_fx` from Patch 76.
- Source adapters can return a `data.frame` or a `data.table`. For a character vector of column names, use `x[, cols, with = FALSE]` for `data.table` and `x[, cols, drop = FALSE]` for `data.frame`. `x[, ..cols]` can fail when `data.table` falls back to base subsetting outside a data.table-aware namespace. Keep source-supplied observation periods when filling missing periods.
- In sync, a nonempty source response can still produce zero remote rows after the mismatch cutoff. A trailing database-only mismatch should skip annotation updates for that empty slice and still reconcile the affected measurements. Preserve independent `no_source_update` handling for measurements and annotations. Sync uses `default_owner` when the owner column is absent. Explicit `NA` owners are passed through.
- Keep a series’ annotation and measurement writes atomic, including when a caller already has an open transaction. Reuse the per-series savepoint and run `validate_annotation_overlaps()` before committing or releasing it. Daily summaries and measurement bounds are maintained by database triggers.

## Local verification and database access

- On the Windows development machine, use the latest R executable with the PowerShell call operator. For ad hoc checks against the current checkout, start with `pkgload::load_all(".", quiet = TRUE)`.
- Start with the focused import tests below from the repository root. A clean environment with `--vanilla` runs the mocked cases without loading credentials from startup files. It still inherits any database variables already set in the shell.

Example (path to R executable may vary):
  ```powershell
  & 'C:\Program Files\R\R-4.6.0\bin\Rscript.exe' --vanilla -e "testthat::test_local('.', filter = '^(getNewContinuous|synchronize_continuous|getNewContinuousForecasts|getNewRasters)$')"
  ```

- Use a disposable PostgreSQL test database for integration checks. `tests/testthat/setup.R` defines `connect_test()` and skips integration tests when credentials are missing. It can update database sequences, so point it at a test database. `.github/workflows/R-CMD-check.yaml` shows how CI restores `tests/testthat/fixtures/test_db.sql.gz`. Connect to production only when explicitly requested, and write to dev only with explicit permission.

- Ensure that any changes to the database schema are done via 'patch' files so as to be applied identically to all instances of AquaCache.

- If any schema changes are done, verify that create_test_db() is up to date. Tables holding reference data should be copied to the test database in their entirety.