# StanFlowR 0.6.0

## New features

* The models directory can now be set, so a project can use `models/` (or
  any other name) instead of `Models/`. Every function that builds a path
  under it resolves the directory in this order:
  1. the `modelDir` argument;
  2. `options(stanflowr.modelDir = ...)`, which can go in a project's
     `.Rprofile`;
  3. `models/` or `Models/`, if exactly one exists in the working
     directory (an error if both exist);
  4. `Models/`.

  `modelDir` may be relative to the working directory or absolute. If the
  resolved directory doesn't exist, the error names the directory, where
  the value came from and the working directory.
* New `stanflowr_model_dir()`: `stanflowr_model_dir("models")` sets the
  option; `stanflowr_model_dir()` returns the directory in use.
* New `modelDir = NULL` argument on `write_data()`, `get_step_size()`,
  `write_metric_file()`, `edit_model()` and `generate_nextflow()`, added
  last so positional calls keep working. Every existing `modelDir = "Models"`
  default is now `modelDir = NULL`. `read_subject_map()`'s `dataDir` now
  defaults to `NULL`, meaning `<modelDir>/<mod>/data`.
* `generate_nextflow()` writes `modelDir = "<dir>"` into the generated
  `run_cmdstan()` call when the directory isn't `Models`. For a `Models`
  project the generated file is unchanged.

## Deprecated

* `compile_cmdstan(modeldir = )` is deprecated in favour of `modelDir`. It
  still works, with a warning once per session. Passing both with
  different values is an error. Positional calls are unaffected:
  `modelDir` takes `modeldir`'s old place.

## Bug fixes

* `run_cmdstan()` (and the deprecated `run_*cmdstan()` wrappers) ignored
  `modelDir` and always used `Models/`. They now use it.
* `compile_cmdstan()` documented `modeldir` as the path to the executable,
  but the code used it as the models directory. The new `modelDir` is
  documented as the models directory. An absolute path now works; before,
  it was appended to the working directory.

## Behaviour changes

* With the defaults, a project that has a `Models/` directory gets the same
  commands, paths and Nextflow files as before. A function that needs the
  models directory now stops early, with a clear error, when it can't find
  it. Before, it built a path to a directory that didn't exist.

# StanFlowR 0.5.0

## New features

* `run_cmdstan()` gained `save_warmup = FALSE`. When `TRUE` (only valid for
  `method = "sample"`; warns and is ignored otherwise), adds
  `save_warmup=1` so the output CSV also contains the warmup draws ahead
  of the post-warmup draws -- output file size grows by roughly a factor
  of `1 + warmup/iter`. Warmup draws (including generated quantities) are
  for monitoring the sampler only, never valid posterior draws.
* `generate_nextflow()` gained a matching `save_warmup = FALSE` that writes
  `save_warmup = TRUE` into the generated `run_cmdstan()` call when set.
  Default output is unchanged.
* `read_post()` gained `include_warmup = FALSE`. CmdStan CSVs never flag
  individual rows as warmup -- with `save_warmup=1`, the first
  `num_warmup` data rows are warmup draws, with no other marker. By
  default `read_post()` now parses `save_warmup`/`num_warmup` from each
  CSV's comment header and drops those rows, so warmup draws can never
  silently reach a posterior summary. Set `include_warmup = TRUE` to keep
  them -- the returned data.frame then has an `is_warmup` logical column.
  If the header can't be parsed, or chains disagree on `save_warmup`/
  `num_warmup`, or draw counts are inconsistent across chains after
  dropping warmup, `read_post()` now stops with a clear error instead of
  guessing. Files written with `save_warmup=0` (the CmdStan default, true
  of every existing CSV in this project) are completely unaffected --
  there are no warmup rows to drop, so `read_post()`'s behaviour and
  output are unchanged for them.
* Audited every other reader of CmdStan CSVs for the same risk:
  `colnames_cmdstan()` only reads the header line (no data rows),
  `select_vars_cmdstan()` is a low-level column-selection primitive with
  no notion of warmup (unchanged, still used by `read_post()`),
  `grep_step_size()`/`grep_metric_file()` read adaptation info from the
  comment header (unaffected by what's in the data rows), and
  `cmdstan_extract_log_lik()`/`check_complete_post()`/the diagnostics,
  PPC and VPC helpers all take an already-built `post` data.frame as
  input, so they inherit `read_post()`'s fix automatically. No other
  function reads CmdStan sampler-output CSVs directly.

* `generate_nextflow()` gained `mpi = FALSE` / `mpi_nprocs = 1` to generate
  MPI-enabled Torsten runs, matching `run_cmdstan(mpi, mpi_nprocs)`. With
  `mpi = TRUE`: `clusterOptions` requests `mpi_nprocs` ranks on one node
  (`--nodes=1 --ntasks=<mpi_nprocs> --cpus-per-task=1`) instead of
  `--ntasks=<ncores>`, the generated `run_cmdstan()` call gets
  `mpi = TRUE, mpi_nprocs = <N>`, and the file header gets a comment noting
  total cores (`n_chains * mpi_nprocs`). One Nextflow task per chain, as
  before. With `mpi = FALSE` (default), output is unchanged apart from the
  `ncores` no-op described below.

## Breaking changes (small, backward compatible)

* `generate_nextflow()` no longer writes `ncores = <N>` into the generated
  `run_cmdstan()` call -- it was always a no-op there (see 0.3.0) and is now
  a hard error under the new `run_cmdstan()`. `ncores` still sets
  `--ntasks` for `clusterOptions` when `mpi = FALSE` (unchanged); supplying
  it together with `mpi = TRUE` now warns that it's ignored (superseded by
  `mpi_nprocs`) rather than silently doing nothing.

# StanFlowR 0.3.0

## Breaking changes

* `run_cmdstan()` now raises an error on unknown `...` arguments instead of
  silently ignoring them. Found while forensically diagnosing mod10/mod11
  stalling at 48h: every `run10.nf`-`run9.nf` call site passed `ncores = N`
  expecting it to launch MPI ranks, but `run_cmdstan()` has no `ncores`
  parameter -- it was swallowed by `...` and had zero effect, so every chain
  ran fully serial on 1 of the N allocated SLURM tasks. Use
  `mpi = TRUE, mpi_nprocs = N` instead.

# StanFlowR 0.2.0

## New features

* Migrated the project's `Scripts/stanflowr_candidates.R` helpers into the
  package: `prior_posterior_contraction()`, `pct_change_from_baseline()`,
  `responder_rate_ppc()`, `paginate_ids_by_group()` (`R/ppc.R`),
  `pcvpc_bin_summary()` (`R/vpc.R`), `flag_correlated_pairs()`,
  `loo_by_group()`, `pit_summary_by_group()`, `emax_curve_summary()`
  (`R/diagnostics.R`), and `read_subject_map()` / `check_numeric_only()`
  (`R/subject_map.R`). `arrange_plots()`, `thin_draws()`,
  `summarise_indexed_draws()`, `pit_values()`, `vpc_bin_summary()`,
  `pcvpc_correction()`, `paginate_ids()`, `eta_shrinkage()`,
  `eta_vs_covariate_plot()`, `prior_posterior_overlay()`,
  `map_draw_to_params()`, and `ppc_coverage_table()` had already been
  migrated into `R/ppc.R` previously; all are now validated with
  testthat on R 3.6.3 and the candidates file keeps only a pointer to
  the package.

## Breaking changes

* `summary.mcmc.list()` was an S3 method that overwrote `coda`'s own
  `summary.mcmc.list`. Renamed to the plain function `sfr_summary()`
  (no behaviour change) so loading StanFlowR no longer shadows coda's
  method.

## Bug fixes

* Package code now explicitly passes `stringsAsFactors = FALSE` to every
  `data.frame()` call. R (< 4.0)'s default of `stringsAsFactors = TRUE`
  silently turned character columns (e.g. `eta`, `group`, `param_1`)
  into factors, breaking downstream `==`/`expect_equal()` comparisons
  under R 3.6.3 -- the package's declared minimum R version.

## Internal

* Added `yaml` to `Imports` (used by the metadata read/write helpers
  above only).
* Added `Depends: R (>= 3.6.0)` and added `loo`, `utils` to `Imports`
  (used by the newly migrated diagnostics/subject-map helpers).

* `copy_model_from()`: create a child Stan model from an existing parent
  model, the Stan/Torsten analogue of `bbr::copy_model_from()`. Copies the
  parent's `.stan` file into the standard `Models/<child>/model/<child>.stan`
  layout with a new header (`Parent:`, date, description) above the
  parent's original content (marked "Inherited from `<parent>`"), writes
  a `Models/<child>/model/<child>.meta.yml` metadata file (parent,
  `based_on`, description, tags, created date, user, parent `.stan`
  MD5), and optionally copies/renames the parent's data (`copy_data`,
  default `TRUE`) and init files plus `make_init.R` (`copy_inits`,
  default `FALSE`). Never copies fit output (CSV/`.rds`).
* `model_lineage()`: trace a model's `parent` chain back to its root.
* `model_tree()`: table of all models under `Models/` with their parent,
  description, and tags.
* `check_parent_changed()`: compare a parent's current `.stan` MD5
  against the one recorded when a child was copied from it.

## Internal

* Added `yaml` to `Imports` (used by the metadata read/write helpers
  above only).
