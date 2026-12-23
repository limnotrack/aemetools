# aemetools 0.3.1

## New features

* `plot_phyto_growth()` plots growth rate against water temperature for each AED
  phytoplankton group, from an Aeme object or an `aed_phyto_pars.csv` file.
* `aed_ft()` reproduces the solver behind AED's phytoplankton temperature
  function, to find parameter values that would stop GLM with "Cannot solve for
  fT" before running it. `aed_ft_curve()` evaluates the function.
* PEST++ calibration can now use any objective: `create_pest_control(obj_mode =
  "custom", obj_fun = , obj_names = )`. Each forward run hands the model output
  (the AEME object after the run) and the run's parameter table to `obj_fun`,
  which returns one value per `obj_names` term; each term becomes a PEST
  observation with target `0`, weight `obj_weights` and group `obj_groups`.
  This covers objectives that are not observed-vs-modelled pairs per
  variable: signatures of the whole simulated record (annual minima,
  accumulation rates, event statistics) or terms of the parameters alone.
  `noise_sd` is keyed by term name; the run log and results carry one column
  per term, and `fit` is the weighted sum of squares. A failure in `obj_fun`,
  or a missing or non-finite term, fails the run so PEST++ drops it.
* PEST++ now log-transforms a `log = TRUE` parameter whose whole range is
  negative (a sink written as a negative rate) by its magnitude, instead of
  falling back to a linear transform. PEST estimates `-value` on `[-max, -min]`
  and the new `sign` column of the parameter map restores the sign wherever a
  value goes to the model or comes back from a PEST file (forward runs, run
  log, ensembles, posterior, carried-forward priors).
* `create_pest_control(r_options = )` sets R options in every forward run, and
  `AEME.glm_exec` is now carried from the calling session automatically, so
  PEST++ agents run the same GLM-AED executable as the session that launched
  them (before, they silently used the default one).

* Sensitivity analysis ([sa_aeme()], built-in Sobol' and PEST++ Morris) can
  now use GLM-AED's sediment and diagnostic output as responses, e.g. sediment
  oxygen / phosphorus fluxes. Any AEME name in `AEME::glm_extra_vars` works as
  a `vars_sim` `var`: lake-wide series (`"SEDL_Fsed_oxy"`), a single sediment
  zone (`list(var = "SED_Fsed_oxy", zone = 2)`, plus `sed_layer` for
  `"SED_temp"`), or AEME's area-weighted lake-wide summary
  (`"SED_Fsed_oxy_lake"`). These have no depth axis, so `depth_range` is
  ignored. GLM-AED only, and needs AEME >= 0.4.1; a mis-specified region is
  rejected up front by `create_sa_control()` / `create_sen_control()` /
  `sa_aeme()`. Sediment variables are skipped when trimming model output
  (`trim_output`) since GLM always writes them to `output.nc`.
  The zone and layer of each such response are stored in a new optional
  `simulation_zone` table (`sim_id`, `variable`, `var`, `zone`, `sed_layer`),
  written only for runs that have one and returned by `read_simulation_output()`
  / `read_calib()` / `read_sa()` inputs when present. Existing results files
  need no migration.

* Three helpers for assembling a `param` dataframe ahead of a (staged)
  calibration, factored out of the `staged-calibration` script:
  * `set_param_log()` populates the logical `log` column that
    `pest_param_table()` and `pest_prior_cov()` read, flagging any strictly
    positive parameter whose `[min, max]` range spans at least `ratio`
    (default one order of magnitude).
  * `freeze_param()` sets `min == max == value` for named parameters (or
    all of them). Paired with the `partrans = "fixed"` support, this is how
    a parameter is held at a value while staying visible in the PEST
    parameter map, ensembles and sensitivity output. `carry_param()` is the
    common case: it takes a finished `read_calib()` run (or a
    `get_best_params()` frame), keeps/drops by name, and freezes the rest -
    ready to `rbind()` onto the next stage's adjustable set.
  * `check_param_targets()` compares each `param$name` against the fields
    present in `AEME::configuration(aeme)[[model]]` after a build and
    returns (or errors on) the rows that match nothing, catching a typo or
    an inactive module before it becomes a silent no-op or a forward-run
    error.
* `pest_posterior_params()` extracts the posterior parameter ensemble from a
  finished `pestpp-ies` run as a list of runnable `param` dataframes (one per
  realisation), with frozen parameters carried through unchanged.
  `iteration = 0` returns the prior instead.
* `sample_aeme_ensemble()` replaces `run_aeme_ensemble()`: it samples members
  from the parameter bounds (zone ratios expanded) and runs them with
  `AEME::run_aeme_ensemble()`, which now owns running, parallelisation and
  ensemble assembly. `run_aeme_ensemble()` is deprecated and forwards to the
  sampler, or - when given `param_sets` - to `AEME::run_aeme_ensemble()`; its
  `na_value` argument is no longer used.
* `ensemble_summary()`, `plot_ensemble()` and `score_ensemble()` now live in
  AEME, next to `AEME::run_aeme_ensemble()` and `AEME::write_aeme_parquet()`, and
  are re-exported here so existing code is unaffected. `score_ensemble()` is no
  longer a stub: it returns coverage, ensemble-mean bias and RMSE, spread,
  the spread-skill ratio and mean CRPS per model, variable and depth.
  The parameter helpers `zone_ratio_param()`, `zone_offset_param()`,
  `expand_zone_ratios()`, `encode_param()`, `decode_param()` and
  `decode_param_full()` have moved to AEME in the same way.
* A frozen parameter (`value == min == max`) in a PEST calibration is now
  written to the control file as `partrans = "fixed"` instead of being baked
  into the model configuration and dropped. It stays visible in the parameter
  map, the `pestpp-ies` ensembles, `pest_param_summary()` and
  `pest_posterior_params()`. Built-in calibration engines are unchanged.
* `create_pest_control(prior_par_ensemble = )` also accepts a finished
  `pestpp-ies` run (a `read_calib()` object, a control, or a run directory).
  The new run's prior ensemble is seeded from that run's posterior:
  parameters shared by name carry their posterior marginals and correlations,
  parameters new to this run are drawn from their prior. This is the intended
  way to chain the stages of a staged calibration - see
  `?vignette("staged-calibration")` and `inst/scripts/staged-calibration.R`.

## Deprecated

* ERA5 extraction, conversion and bias-correction have moved to the new
  [metscale](https://github.com/limnotrack/metscale) package. The
  `aemetools` originals are soft-deprecated - they still work exactly as
  before, but calling them directly (not from inside another `aemetools`
  function) now emits a one-time-per-session message naming the
  replacement:
  * `download_era5_grib()` -> `metscale::download_era5_cds()`
  * `get_era5_isimip_point()` -> `metscale::download_era5_isimip_point()`
  * `convert_era5_ncdf()` -> `metscale::convert_era5_netcdf()`
  * `read_grib_point()` -> `metscale::read_era5_grib_point()`

  `get_era5_land_point_nz()`, which calls the limnotrack LERNZmp API, is not
  deprecated and stays in `aemetools`.

## Breaking changes

* `nse()`, `kge()`, `kge_prime()` and `log_kge()` now return the
  **conventional** statistic, where `1` is a perfect fit and higher is
  better - previously they returned `-1 *` that value. Calibration
  (`calib_aeme()`, `run_and_fit()`) minimises `FUN_list` entries, so pass the
  new `nse_loss()`, `kge_loss()`, `kge_prime_loss()` or `log_kge_loss()`
  companions (each `-1 *` the corresponding statistic) as calibration
  objectives instead of the bare metric. `mae()`, `rmse()` and `pbias()` are
  unchanged - they are already `0`-is-best and minimise-oriented, so they
  have no `_loss` companion.

## Compatibility

* Track AEME (>= 0.4.0), which stores `AEME::time(aeme)$start` / `$stop` as
  UTC `POSIXct`, reads model output on a `POSIXct` axis for sub-daily runs,
  and is moving lake / level observations to a `POSIXct` `datetime` column.
  `run_and_fit()` (and the `validate_aeme()` / `calib_aeme()` paths through
  it), `get_calib_periods()`, `pest_obs_table()`, `ensemble_summary()` and
  `write_simulation_output()` now reduce every time value - simulation
  bounds, model output, and the observation timestamp - to a UTC calendar
  `Date` before comparing or joining, via the new internal
  `obs_calendar_date()` helper (which accepts a `datetime` or a `Date`
  column). This keeps the daily model comparison working whether the model
  output comes back as `Date` or `POSIXct` and whether observations are
  `Date` or `POSIXct`, and stops a non-UTC session timezone shifting a
  calibration window by a day. Daily runs are unchanged. A sub-daily
  observation is snapped to its UTC calendar day for now; a proper
  sub-daily observation-to-output alignment will follow once AEME exposes
  one, and `obs_calendar_date()` is the single seam it plugs into.
* `run_and_fit()` / `calib_preflight()` now separate "no observations for
  these variables" from "observations exist but none share a timestamp with
  a model output step" (tagged `obs_unaligned`), so a cadence mismatch
  aborts with a message that points at alignment instead of reading as an
  empty lake.
* Documented (not changed): `run_and_fit()`'s calibration score and
  `AEME::assess_aeme()` / `AEME::assess_model()`'s diagnostics are not
  expected to agree, even on the exact best-fit parameter set - see the new
  `@return` details on `run_and_fit()` and the "Reproducing the calibration
  fit value" section of `vignette("calibrate-aeme")` for why (different
  `AEME` extraction paths, no weighting or cross-variable summation in
  `assess_aeme()`) and for the supported way to verify a recorded
  `fit_value`. For a **sub-daily** run the two can also pick a different
  output timestep for the same observation day (`run_and_fit()` takes the
  day's first step, `AEME::get_var()` the one nearest midnight); daily-output
  runs (the common case) are unaffected.
* Track the AEME (>= 0.4.0) lake-observations schema, which replaces the
  `depth_from` / `depth_to` column pair with a single `depth` column. All
  consumers of `observations(aeme)$lake` (`pest_obs_table()`, `run_and_fit()`,
  `get_calib_periods()`, `ensemble_summary()`) now read `depth` directly and
  still accept the legacy `depth_from` / `depth_to` layout, collapsing it to
  the interval midpoint - the same value they computed before. A latent
  half-thickness calculation in `run_aeme_param()` (unused) was removed.

## Bug fixes

* PEST++ runs now bind a free TCP port for the PANTHER master instead of
  always using the configured `port` (default `4004`). Concurrent
  calibration or sensitivity runs - one per lake, one per stage - all
  targeted the same port, and agents orphaned by an aborted run kept
  retrying it; the next master would accept those stale agents, reject them
  all and stall out. `port` is now the preferred starting point of a
  search: the run takes it if free and otherwise steps to the next free
  port.
* `read_pest_ensemble()` now always returns `realisation` as a character
  column. PEST++ quotes the realisation labels in some ensemble files and
  not others, so the column was typed as character for one iteration and
  integer for another; binding the prior and posterior together
  (`plot_pest_ensemble()`, `pest_param_summary()`) then aborted with a type
  mismatch.
* The PSOCK clusters started by `calib_aeme()`, `sa_aeme()` and
  `run_aeme_ensemble()` now allow 600 s (was `parallel`'s default 120 s)
  for a worker to come up, since a worker that activates `renv` on start
  can spend minutes building the package sandbox before it connects -
  previously read as "worker failed to connect" and collapsed to a serial
  fallback. Override with `AEMETOOLS_CLUSTER_SETUP_TIMEOUT`.
* `read_sa(boot = FALSE)` no longer errors. Its default `R = 1000` was
  passed through to `sensobol::sobol_indices()` / `sobol_dummy()` even with
  `boot = FALSE`, which recent `sensobol` rejects ("Bootstrapping requires
  `boot = TRUE` and an integer in `R`"). `R` is now forced to `NULL`
  whenever `boot` is not `TRUE`.
* `carry_param()` now raises a real, catchable warning (`cli::cli_warn()`)
  when it drops rows with no best value, instead of a `cli` alert that
  `withCallingHandlers()` / `tryCatch()` could not see and that
  `options(AEME.inform = FALSE)` silenced.
* `set_param_log(overwrite = FALSE)` now preserves an existing hand-set
  `log == FALSE` as well as `log == TRUE`, only filling rows where `log`
  is `NA` (or the column is absent) from the range rule. It previously
  kept `TRUE` values but overwrote deliberate `FALSE` ones.

## Dependencies

* Dropped the `MASS` and `corpcor` dependencies. The two functions used from
  them are now small internal re-implementations: `mvrnorm()` (eigen
  decomposition sampler, as in `MASS::mvrnorm()`) and `cov_shrink()` (the
  Schafer-Strimmer shrinkage covariance estimator, matching
  `corpcor::cov.shrink()`). Used when sampling new generations in
  `calib_aeme()` and in `pest_prior_ensemble()`.

# aemetools 0.3.0

This is a large development release that overhauls the calibration and
sensitivity-analysis workflow, adds multi-objective (Pareto) calibration,
and moves model execution onto the AEME CLI. Version jumps from
`0.0.0.9000` to `0.3.0`.

## Breaking changes

* Model runs now require **AEME (>= 0.2.0)** and use the AEME command-line
  interface (`run_aeme()` from AEME) instead of calling the models directly.
  The `AEME` remote is tracked on the `@dev` branch.
* `create_control()` is **deprecated** and superseded by the dedicated
  constructors `create_calib_control()` (calibration) and
  `create_sa_control()` (sensitivity analysis).
* `get_param()` has been reworked. It now delegates to `get_best_params()`
  / `get_sim_params()` and gains `best`, `fit_col` and `quantile`
  arguments; the previous return shape has changed.
* Parameter names are now encoded/decoded consistently. Output tables and
  plots use the new `encode_param()` / `decode_param()` /
  `decode_param_full()` / `display_param_name()` helpers, which changes
  some column and label values.
* `calib_aeme()`, `sa_aeme()` and `run_and_fit()` have been substantially
  refactored; several arguments were renamed, reordered or removed.

## New features

### Calibration control and fitting

* `create_calib_control()` and `create_sa_control()` — separate, validated
  control-list constructors, with a `print.calib_sa_control()` method for
  clean console output.
* Exported goodness-of-fit functions: `bias()`, `pbias()`, `mae()`,
  `rmse()`, `nse()`, `kge()`, `kge_prime()` and `log_kge()`.
* `set_weights()` — set observation weights per variable / phytoplankton
  group for calibration and sensitivity analysis.
* `timeout` argument for calibration and sensitivity-analysis runs; the
  best parameter set found so far is returned if the timeout is hit.
* Global `ncore` option for controlling parallel workers.
* Calibration of stratification (`HYD_strat`) is now supported.

### Multi-objective / Pareto calibration

* New MOEDA calibration method for multi-objective optimisation.
* `get_pareto_front()` — extract the non-dominated parameter sets.
* `plot_pareto_generations()` — visualise Pareto fronts across generations.
* `create_param_var_matrix()` and `edit_param_var_matrix()` build and edit
  a parameter covariance matrix used when drawing the next generation of
  parameters; a default `param_var_matrix` dataset is shipped with the
  package.

### Parameter helpers and inspection

* `get_best_params()` — best parameter set from a calibration result.
* `get_sim_params()` — parameter sets below a fit quantile threshold.
* `encode_param()`, `decode_param()`, `decode_param_full()` — round-trip
  parameter-name encoding shared with AEME.
* `edit_parameters_shiny()` — interactive Shiny/`miniUI` gadget for editing
  parameter ranges in an `rhandsontable` grid.

### Plotting

* Plotting code split into focused files and functions:
  `plot_calib_convergence()`, `plot_calib_dotty()`,
  `plot_calib_histogram()` and `plot_calib_summary()`.
* `plot_calib()` reworked for clearer output.

### Spatial data

* `get_depth_contours()` — generate lake depth contours.
* DEM retrieval can now use New Zealand LiDAR data via LINZ basemap tiles.
* limnotrack API database query support (`api_request()` and helpers).

## Improvements

* User-facing messages migrated to the **cli** package (`cli_abort()`,
  `cli_inform()`, `cli_warn()`, etc.) for consistent, styled output.
* More robust error handling: model crashes, missing output files, and
  missing weights / `vars_sim` now return `NA` or a clear error instead of
  failing hard.
* Lifecycle badges added to the documentation for stable, experimental,
  superseded and deprecated functions.
* pkgdown site: added favicons and updated the package URL to
  <https://limnotrack.com/aemetools/>.
* Test suite reorganised — calibration tests are split per model
  (`glm`, `gotm`, `dyresm`, `simstrat`, multi-model and MOEDA) with shared
  AEME cache helpers.

## Dependencies

* Added: `cli`, `corpcor`, `glue`, `lifecycle`, `methods`, `miniUI`,
  `rhandsontable`.
* Removed: `forcats`, `plyr`, `reshape2`, `yaml`, `zip`.
* `AEME` bumped to `>= 0.2.0` (remote: `github::limnotrack/AEME@dev`).
* Documentation regenerated with roxygen2 8.0.0.
