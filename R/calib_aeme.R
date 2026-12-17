#' Calibrate AEME model parameters using observations
#'
#' @name calib_aeme
#' @description
#' `calib_aeme()` runs the model and compares it against observations provided.
#' It can run in parallel by using multiple cores available on your computer
#' to run quicker.
#'
#'
#' @inheritParams AEME::build_aeme
#' @param param dataframe; of parameters read in from a csv file. Requires the
#' columns c("model", "file", "group", "name", "index", "value", "min", "max", "log")
#' @param vars_sim vector; of variables names to be used in the calculation of
#' model fit. Alternatively, a fully-named list of sub-regions, in the same
#' format that \code{\link{create_sen_control}} accepts. Each element is a list
#' with the fields:
#'
#' * `var` (required): the AEME variable to score, e.g. `"HYD_temp"`.
#'   `"LKE_lvlwtr"` is not allowed because it has no depth axis.
#' * `month`: integers from 1 to 12 to include. Defaults to every month.
#' * `depth_range`: `c(top, bottom)`, in metres below the surface. Defaults to
#'   every depth.
#' * `weight`: multiplies the underlying variable's entry in `weights`.
#'   Defaults to `1`.
#'
#' Each region is calibrated as its own weighted target, e.g. `list(surf_temp =
#' list(var = "HYD_temp", month = c(12, 1, 2), depth_range = c(0, 2)),
#' bot_temp = list(var = "HYD_temp", depth_range = c(z - 4, z)))` calibrates
#' surface and bottom temperature independently instead of pooling every
#' depth into one `HYD_temp` objective. Region names must contain an underscore.
#' `FUN_list` and `weights` are named by the underlying variable, not by the
#' region, and the same function scores each region's own observations. A
#' region's `weight` and the variable's entry in `weights` compose:
#' `weights` sets HYD_temp's importance relative to other variables, the region
#' `weight` splits that between sub-regions.
#'
#' Regions on the same variable must not overlap in both `month` and
#' `depth_range`, and observations outside every region are not used. A region
#' with no observations in its window adds `ctrl$na_value` to every fit. The
#' list form cannot be mixed with plain variable names, so `LKE_lvlwtr` has to
#' be calibrated in its own run.
#' @param FUN_list list of functions; named according to the variables in the
#'  `vars_sim`. Funtions are of the form `function(df)` which will be used
#'  to calculate model fit. If nor provided, uses mean absolute error (MAE).
#' @param ctrl list; of controls for sensitivity analysis function created using
#'  the \code{\link{create_control}} function. See \link{create_control} for
#'  more details.
#' @param weights a named vector; of weights for each variable in vars_sim. If not
#' provided, defaults to 1 for each variable.
#' @param param_var_matrix a declaration of which parameters are associated
#' with which response variables. Either the dataframe
#' \code{\link{create_param_var_matrix}} returns - parameters as rows,
#' response variables as logical columns - or the shorthand list keyed by
#' variable, e.g. `list(HYD_temp = c("light/Kw", "mixing/coef_mix_conv"),
#' CHM_oxy = "sediment")`. Each selector matches a full parameter name, a
#' parameter group or a bare parameter name; see
#' \code{\link{as_param_var_matrix}} for every accepted form and for how
#' unmentioned variables and parameters are treated. When `vars_sim` is given
#' as sub-regions, its columns may be keyed by region name instead of (or as
#' well as) the underlying variable - e.g. `list(surf_temp = c("light/Kw",
#' "mixing/coef_wind_stir"), bot_temp = c("mixing/coef_mix_hyp",
#' "mixing/coef_mix_shear"))` links the surface-temperature region to
#' different parameters than the bottom-temperature region. A region not
#' mentioned falls back to being linked by its underlying variable's column,
#' if any, exactly as an unmentioned variable is unrestricted in the flat case.
#'
#' How it is used depends on the engine. With `ctrl$c_method = "MOEDA"` it
#' decides which parameters are resampled together in each generation, and
#' the two are mutually required. With `ctrl$engine = "pest"` and
#' `exe = "pestpp-ies"` it becomes the solver's localizer (see
#' \code{\link{pest_localizer}}); it is equivalent to, and takes the place
#' of, `localizer` in \code{\link{create_pest_control}}. Any parameter it
#' associates with no variable at all is dropped from the calibration, with
#' a warning.
#' @param param_df dataframe; of parameters to be used in the calibration.
#' Requires the columns c("model", "file", "name", "value", "min", "max"). This
#' is used to restart from a previous calibration.
#'
#' @details
#' With the built-in engines, each candidate's parameter values are rounded to
#' six significant digits before they are scored, and the results written to
#' `ctrl$file_dir` store those same values. Re-running the model from a saved
#' parameter set (for example one returned by \code{\link{get_best_params}})
#' therefore reproduces the fit that was recorded for it. The recorded fit is
#' itself saved to six significant digits.
#'
#' @importFrom parallel stopCluster clusterExport parLapply makeCluster
#' @importFrom parallel detectCores
#' @importFrom utils write.csv write.table
#' @importFrom stats runif
#' @importFrom dplyr mutate bind_rows
#' @importFrom AEME check_aeme check_model check_path get_lake_dir observations
#' @importFrom AEME set_vars_sim get_aeme_path configuration
#'
#' @return string of simulation id to be used to read the simulation output.
#' 
#' @examples
#' aeme_file <- system.file("extdata/aeme.rds", package = "AEME")
#' aeme <- readRDS(aeme_file)
#' model_controls <- AEME::get_model_controls()
#' model <- c("glm_aed", "gotm_wet")
#' path <- "aeme"
#' aeme <- AEME::build_aeme(aeme = aeme, model = model, path = path,
#'                          model_controls = model_controls, ext_elev = 5) |>
#'   AEME::run_aeme()
#' 
#' data("aeme_parameters", package = "AEME")
#' param <- aeme_parameters
#' 
#' # Function to calculate fitness (nse_loss = -1 * NSE, minimised by calib_aeme)
#' FUN_list <- list(HYD_temp = nse_loss, LKE_lvlwtr = nse_loss)
#' 
#' ctrl <- create_control(method = "calib", NP = 10, itermax = 20, ncore = 2,
#'                        parallel = TRUE, file_type = "db",
#'                        file_name = "results.db")
#' 
#' vars_sim <- c("HYD_temp", "LKE_lvlwtr")
#' weights <- c("HYD_temp" = 1, "LKE_lvlwtr" = 1)
#' 
#' # Calibrate AEME model
#' sim_id <- calib_aeme(aeme = aeme, model = model, path = path,
#'                      param = param, FUN_list = FUN_list, ctrl = ctrl,
#'                      vars_sim = vars_sim, weights = weights)
#'
#' \dontrun{
#' # Sub-regions: score surface and bottom temperature as separate targets.
#' # `FUN_list` and `weights` stay named by the variable, not by the region.
#' z <- AEME::input(aeme)$init_depth
#' regions <- list(
#'   surf_temp = list(var = "HYD_temp", depth_range = c(0, 2)),
#'   bot_temp  = list(var = "HYD_temp", depth_range = c(z - 4, z))
#' )
#' sim_id <- calib_aeme(aeme = aeme, model = "glm_aed", path = path,
#'                      param = param, FUN_list = list(HYD_temp = nse_loss),
#'                      ctrl = ctrl, vars_sim = regions,
#'                      weights = c("HYD_temp" = 1))
#'
#' # Seasonal windows. Regions on one variable may share depths as long as
#' # their months differ. Here the summer surface counts twice as much.
#' regions_season <- list(
#'   surf_summer = list(var = "HYD_temp", month = c(12, 1, 2),
#'                      depth_range = c(0, 2), weight = 2),
#'   surf_winter = list(var = "HYD_temp", month = c(6, 7, 8),
#'                      depth_range = c(0, 2))
#' )
#'
#' # Regions on different variables. This assumes the model was built with
#' # `use_bgc = TRUE` and that `param` includes the biogeochemical parameters.
#' regions_multi <- list(
#'   surf_temp = list(var = "HYD_temp", depth_range = c(0, 2)),
#'   bot_temp  = list(var = "HYD_temp", depth_range = c(z - 4, z)),
#'   bot_oxy   = list(var = "CHM_oxy",  depth_range = c(z - 4, z))
#' )
#' sim_id <- calib_aeme(aeme = aeme, model = "glm_aed", path = path,
#'                      param = param,
#'                      FUN_list = list(HYD_temp = nse_loss, CHM_oxy = nse_loss),
#'                      ctrl = ctrl, vars_sim = regions_multi,
#'                      weights = c("HYD_temp" = 1, "CHM_oxy" = 0.5))
#'
#' # Link each region to its own parameters. The "MOEDA" method needs a
#' # param_var_matrix, so link every parameter in `param` to a region.
#' param_sub <- param[param$name %in% c(
#'   "light/Kw", "mixing/coef_mix_conv", "mixing/coef_wind_stir",
#'   "mixing/coef_mix_hyp", "mixing/coef_mix_shear"), ]
#' ctrl_moeda <- create_calib_control(c_method = "MOEDA", NP = 20,
#'                                    itermax = 100, parallel = TRUE,
#'                                    ncore = 2)
#' sim_id <- calib_aeme(aeme = aeme, model = "glm_aed", path = path,
#'                      param = param_sub, FUN_list = list(HYD_temp = nse_loss),
#'                      ctrl = ctrl_moeda, vars_sim = regions,
#'                      weights = c("HYD_temp" = 1),
#'                      param_var_matrix = list(
#'                        surf_temp = c("light/Kw", "mixing/coef_mix_conv",
#'                                      "mixing/coef_wind_stir"),
#'                        bot_temp  = c("mixing/coef_mix_hyp",
#'                                      "mixing/coef_mix_shear")))
#' }
#'
#' @export

calib_aeme <- function(aeme, model, param, path, vars_sim = "HYD_temp", FUN_list, 
                       weights, model_controls = NULL, ctrl = NULL,
                       param_var_matrix = NULL, param_df = NULL) {
  
  aeme <- AEME::check_aeme(aeme)

  # obj_mode = "custom" (create_pest_control()): the objective is the
  # caller's obj_fun, evaluated on the whole model output, so vars_sim,
  # FUN_list and weights do not score anything and must not restrict which
  # variables the model writes.
  is_custom <- identical(ctrl$engine, "pest") &&
    identical(ctrl$obj_mode, "custom")
  if (is_custom && !is.null(param_var_matrix)) {
    cli::cli_abort(c(
      "{.arg param_var_matrix} is not supported with
       {.code obj_mode = \"custom\"}.",
      "i" = "Pass a localizer keyed by the {.arg obj_groups} of
             {.fn create_pest_control} through {.arg pestpp_options}
             instead."
    ))
  }

  # Accept the sa_aeme()-style named-list form of vars_sim (a set of
  # depth/month sub-regions, e.g. surf_temp/bot_temp splitting HYD_temp),
  # alongside the existing flat character vector. Everything below this
  # point sees the flat variable set exactly as before; `regions`, when
  # non-NULL, is threaded through separately to whichever branch scores it.
  vs <- .as_calib_regions(vars_sim)
  vars_sim <- vs$flat
  regions <- vs$regions
  if (!is.null(regions)) .check_region_overlap(regions)

  # The objective structure that param_var_matrix/the localizer must be
  # declared against: one entry per region plus one per remaining flat
  # variable, exactly like every other per-target result (eval_param_chunk()
  # columns, run_and_fit()'s return_list, calib_aeme_pest()'s run log) -
  # so a region can be linked to its own parameters instead of only its
  # whole underlying variable.
  region_vars <- if (!is.null(regions)) {
    unique(vapply(regions, function(r) r$var, character(1)))
  } else {
    character(0)
  }
  score_names <- if (!is.null(regions)) {
    c(names(regions), setdiff(vars_sim, region_vars))
  } else {
    vars_sim
  }

  if (missing(model)) {
    model <- AEME::list_models(aeme)
  } else {
    model <- AEME::check_model(model)
  }
  if (missing(path)) {
    path <- AEME::get_aeme_path(aeme = aeme)
  } else {
    path <- AEME::check_path(path = path)
  }

  if (missing(FUN_list)) {
    message(strwrap("No FUN_list supplied. Defaulting to mean absolute error for all
            variables."))
    # Default to mean absolute error
    fit_fun <- function(df) {
      mean(abs(df$obs - df$model), na.rm = TRUE)
    }
    FUN_list <- list()
    for (v in vars_sim) {
      FUN_list[[v]] <- fit_fun
    }
  }
  if (missing(weights)) {
    AEME::cli_inform_safe("No weights supplied. Defaulting to 1 for all variables.")
    weights <- set_weights(vars_sim = vars_sim)
  }
  # Check if vars_sim are in weights names
  if (!all(vars_sim %in% names(weights))){
    missing_weights <- setdiff(vars_sim, names(weights))
    cli::cli_abort("The following variables in vars_sim are not in weights: 
                   {.val {missing_weights}}")
  }

  if (!all(vars_sim %in% names(FUN_list))) {
    missing_FUN <- setdiff(vars_sim, names(FUN_list))
    cli::cli_abort("The following variables in vars_sim are not in FUN_list: 
                   {.val {missing_FUN}}")
  }

  if (is.null(model_controls)) {
    config <- AEME::configuration(aeme = aeme)
    model_controls <- config$model_controls
  }
  
  # Ensure all the target variables are switched on in model_controls
  # (a custom objective reads whatever the model is configured to write).
  if (!is_custom) {
    model_controls <- AEME::set_vars_sim(model_controls = model_controls,
                                         vars_sim = vars_sim, simulate = TRUE,
                                         exclusive = TRUE)
  } else if (!is.null(ctrl$obj_vars)) {
    # ...unless the objective declared what it reads (`obj_vars`): then only
    # those are simulated and loaded, instead of everything switched on.
    model_controls <- AEME::set_vars_sim(model_controls = model_controls,
                                         vars_sim = ctrl$obj_vars,
                                         simulate = TRUE, exclusive = TRUE)
  }

  if (is.null(ctrl)) {
    ctrl <- create_control(method = "calib", NP = NA, itermax = 200)
  }
  if (is.null(ctrl$na_value)) {
    ctrl$na_value <- 999
  }

  # param_var_matrix has two consumers, and which one applies depends on the
  # engine: MOEDA's Pareto-front resampling in next_gen_params(), and
  # pestpp-ies's localizer. Every other method has nowhere to put it.
  is_pest <- identical(ctrl$engine, "pest")
  if (!is.null(param_var_matrix) && is_pest &&
      !identical(ctrl$exe, "pestpp-ies")) {
    cli::cli_abort(c(
      "{.arg param_var_matrix} becomes a localizer, which only
       {.val pestpp-ies} uses - not {.val {ctrl$exe}}.",
      "i" = "Express the structure through observation groups and weights
             instead, or set {.code exe = \"pestpp-ies\"}."
    ))
  }

  # For the built-in engines, param_var_matrix and c_method = "MOEDA" are
  # mutually required: MOEDA's Pareto-front selection needs
  # param_var_matrix to know the objective structure, and
  # param_var_matrix's joint-covariance resampling in next_gen_params() is
  # only honoured when c_method is "MOEDA".
  if (!is.null(param_var_matrix) && !is_pest &&
      !identical(ctrl$c_method, "MOEDA")) {
    cli::cli_abort("{.arg param_var_matrix} requires {.code ctrl$c_method} to
                   be {.val MOEDA}, not {.val {ctrl$c_method}}.")
  }
  if (is.null(param_var_matrix) && identical(ctrl$c_method, "MOEDA")) {
    cli::cli_abort("{.code c_method = \"MOEDA\"} requires {.arg param_var_matrix}
                   to be supplied.")
  }

  # Add index to parameter name
  param <- param |> 
    dplyr::mutate(name_full = encode_param(group, name, index))
  
  # Check for parameters where value, min, max are equal.
  #
  # For the built-in engines these are written to the model config and then
  # dropped - the search has nowhere to record a held parameter. A PEST run
  # does: pest_param_table() emits them with `partrans = "fixed"`, so they
  # stay in the .pst, the parameter map, the pestpp-ies ensembles and the
  # sensitivity output. Keep them in `param` for that path.
  eq_pars <- param[param$value == param$min & param$value == param$max, ]
  # A zone-ratio/offset group (anchor + steps) is only expanded when all of its rows
  # are present, so it has to be held fixed as a whole
  if (any(is_zone_ratio(param))) {
    grp_name <- zone_base_name(param$name)
    zr_grp <- unique(grp_name[is_zone_ratio(param)])
    for (g in zr_grp) {
      in_grp <- grp_name == g & (is_zone_ratio(param) | param$index %in% 1L)
      n_fixed <- sum(param$name_full[in_grp] %in% eq_pars$name_full)
      if (n_fixed > 0 && n_fixed < sum(in_grp)) {
        cli::cli_abort("Zone-ratio parameter {.val {g}} is only partly held
                       fixed. Fix the anchor and all ratios together or none.")
      }
    }
  }
  if (nrow(eq_pars) > 0) {
    verb <- if (is_pest) {
      "held fixed (partrans = fixed) and reported in the calibration output"
    } else {
      "not be updated during calibration"
    }
    AEME::cli_safe(paste0("The following parameters have equal value, min and ",
                          "max and will ", verb, ": {.val ",
                          paste(eq_pars$name, collapse = ", "), "}"),
                   FUN = cli::cli_alert_warning)

    if (!is_pest) {
      param <- param |>
        dplyr::filter(!name_full %in% eq_pars$name_full)
    }
  }
  fixed_nf <- if (is_pest) eq_pars$name_full else character(0)
  
  # Accept the shorthand forms (a list keyed by variable, a logical matrix)
  # as well as the canonical dataframe; everything downstream sees the
  # dataframe.
  param_var_matrix <- as_param_var_matrix(param_var_matrix, param = param,
                                          vars_sim = score_names)

  if (!is.null(param_var_matrix)) {
    # Check all variables (or regions) have parameters
    for (v in score_names) {
      sel_param <- param_var_matrix[["name_full"]][param_var_matrix[[v]]]
      if (length(sel_param) == 0) {
        cli::cli_abort("No parameters associated with {.val {v}} in param_var_matrix.")
      }
    }

    # Select logical columnms
    mat <- param_var_matrix |>
      dplyr::select(dplyr::all_of(score_names))
    # A fixed parameter is deliberately linked to nothing; keep it so
    # pest_param_table() can still emit it as `partrans = fixed`.
    rem_pars <- setdiff(param$name_full,
                        param_var_matrix$name_full[apply(mat, 1, any)])
    rem_pars <- setdiff(rem_pars, fixed_nf)
    if (length(rem_pars) > 0) {
      AEME::cli_safe(paste0("The following parameters are not associated with ",
                            "any of the response variables and will not be ",
                            "updated during calibration: ",
                            "{.val ", paste(rem_pars, collapse = ", "), "}"),
                     FUN = cli::cli_alert_warning)
      param <- param |>
        dplyr::filter(!name_full %in% rem_pars)
    }
    # The built-in engines (MOEDA in particular) subset the survivors by every
    # name_full in the matrix, so it may only list parameters that are still
    # being calibrated. Drop those removed above, or earlier as fixed.
    if (!is_pest) {
      param_var_matrix <- param_var_matrix[
        param_var_matrix$name_full %in% param$name_full, , drop = FALSE]
    }
  }

  include_wlev <- ifelse("LKE_lvlwtr" %in% vars_sim, TRUE, FALSE)

  lake_dir <- AEME::get_lake_dir(aeme = aeme, path = path)

  # Restrict each model's output to the calibration targets before any run
  # (also picked up by the PEST staging below). Default on; see
  # `?create_calib_control`.
  if (isTRUE(ctrl$trim_output) && (!is_custom || !is.null(ctrl$obj_vars))) {
    aeme <- apply_trim_output(aeme = aeme, model = model,
                              vars_sim = if (is_custom) ctrl$obj_vars else vars_sim,
                              path = path)
  }

  # Write the held-fixed parameters now, after the trim: apply_trim_output()
  # rewrites each model's configuration files from the aeme object, which
  # would revert any fixed parameter written before it.
  if (nrow(eq_pars) > 0) {
    AEME::input_model_parameters(aeme = aeme, model = model,
                                 param = expand_zone_ratios(eq_pars),
                                 path = path)
  }

  names(model) <- model

  # PEST++ owns the search loop, the parallelism and the run history, so it
  # replaces the generation loop below rather than plugging into it.
  if (identical(ctrl$engine, "pest")) {
    # `param_var_matrix` and `create_pest_control(localizer = )` are the same
    # declaration reached two ways; a localizer set on the control wins,
    # because it was stated closer to the solver it configures.
    if (!is.null(param_var_matrix)) {
      if (is.null(ctrl$localizer)) {
        ctrl$localizer <- param_var_matrix
      } else {
        AEME::cli_safe(
          "Both {.arg param_var_matrix} and {.code ctrl$localizer} were
           supplied; using {.code ctrl$localizer}.",
          FUN = cli::cli_alert_warning)
      }
    }
    return(sapply(model, \(m) {
      calib_aeme_pest(aeme = aeme, param = param, m = m, path = path,
                      lake_dir = lake_dir, vars_sim = vars_sim,
                      FUN_list = FUN_list, weights = weights,
                      model_controls = model_controls, ctrl = ctrl,
                      include_wlev = include_wlev, regions = regions)
    }))
  }

  sapply(model, \(m) {
    var_indices <- list()
    t0 <- Sys.time() # Time check for calibration
    nsim <- 0 # Counter for number of simulations

    # One model run at the initial parameters, so a broken setup fails now
    # with an actionable message rather than after a whole calibration of
    # NA fits. Default on; see `?create_calib_control`.
    if (isTRUE(ctrl$preflight)) {
      calib_preflight(aeme = aeme, param = param, m = m, path = path,
                      vars_sim = vars_sim, FUN_list = FUN_list,
                      weights = weights, model_controls = model_controls,
                      ctrl = ctrl, include_wlev = include_wlev,
                      method = "calib", regions = regions)
    }

    if (!is.null(param_var_matrix)) {
      param_var_matrix <- param_var_matrix |> 
        dplyr::filter(model == m)
    }

    if (any(vars_sim != "LKE_lvlwtr")) {
      # Extract indices for modelled variables
      AEME::cli_inform_safe(c("i" = paste0("Extracting indices for {.val ", m,
                                           "} modelled variables [",
                                           format(Sys.time()), "]")))
      suppressMessages(
        var_indices <- run_and_fit(aeme = aeme, param = param,
                                   model = m, path = path,
                                   FUN_list = FUN_list,
                                   model_controls = model_controls,
                                   vars_sim = vars_sim, weights = weights,
                                   return_indices = TRUE,
                                   include_wlev = include_wlev, fit = FALSE,
                                   regions = regions)
      )
      AEME::cli_inform_safe(c("v" = paste0("Indices extracted for {.val ", m,
                                           "} modelled variables [",
                                           format(Sys.time()), "]")))
    }

    # Extract parameters for the model ----
    param <- param[param$model == m, ]
    # par_idx <- which(param$model %in% c(m))

    if (is.na(ctrl$NP)) {
      ctrl$NP <- 10 * nrow(param) # sum(par_idx)
    }
    ctrl$ngen <- round(ctrl$itermax / ctrl$NP)

    # Generate parameters for running calibration
    best_pars <- NULL
    if (is.null(param_df)) {
      if (ctrl$c_method == "LHC") {
        ctrl$NP <- ctrl$itermax
        ctrl$ngen <- 1
      }
      start_param <- latin_hypercube(param[, c("min", "max")], ctrl$NP)
      colnames(start_param) <- param$name_full
      start_param <- as.data.frame(start_param)
      
      gen_n <- 1
      tot_gen <- ctrl$ngen
    } else {
      # Add check for parameters to be the same
      p_chk <- param$name_full %in% names(param_df)
      if (any(!p_chk)) {
        AEME::cli_safe("Not all parameters are in supplied parameter dataframe",
                       FUN = cli::cli_alert_warning)
      }
      best_pars <- param_df[param_df$fit == min(param_df$fit), ]
      if (nrow(best_pars) > 1) {
        best_pars <- best_pars[which.max(best_pars$gen), ]
      }
      last_gen <- param_df[param_df$gen == max(param_df$gen), ]
      start_param <- next_gen_params(param_df = last_gen, param = param,
                                     ctrl = ctrl, best_pars = best_pars)
      gen_n <- max(param_df$gen) + 1
      tot_gen <- max(param_df$gen) + ctrl$ngen
    }

    # Starting cutoff/mutate values to anneal from, if ctrl$cutoff_final /
    # ctrl$mutate_final are set (see anneal_param()).
    cutoff_start <- ctrl$cutoff
    mutate_start <- ctrl$mutate

    if (is.null(ctrl$ncore)) {
      ctrl$ncore <- (parallel::detectCores() - 1)
    }
    # Bound ncore by the number of available cores, parameter sets and NP so
    # that the cluster size and every generation's split use the same value.
    ctrl$ncore <- min(ctrl$ncore, (parallel::detectCores() - 1),
                      nrow(start_param), ctrl$NP)
    if (ctrl$parallel) {
      # Workers never read `output(aeme)`, but would each receive a copy.
      aeme <- strip_aeme_output(aeme)
      ctrl$ncore <- cap_ncore_by_memory(ctrl$ncore, aeme,
                                        mem_per_worker = ctrl$mem_per_worker)
    }

    # Correct N of splits if ncore is greater than number of parameter sets
    splts <- ctrl$ncore

    start_param <- adj_index_params(start_param, param = param)
    start_param <- round_candidates(start_param, param)

    suppressWarnings({
      param_list <- split(start_param, 1:splts)
    })

    # Set up parallel cluster (or serial paths) ----
    if (ctrl$parallel) {
      temp_dirs <- make_temp_dir(m, lake_dir, n = ctrl$ncore)
      paths <- temp_dirs
      AEME::cli_inform_safe(c("i" = paste0("Using {.val ", ctrl$ncore,
                                           "} cores for parallel calibration ",
                                           "for {.val ", m, "}.")))
      unlink("parallel.log")
      cl <- aeme_make_cluster(ctrl$ncore)
      # try(): if a worker has already died, stopCluster() errors and would
      # mask the error that killed it.
      on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
      varlist <- list("param", "aeme", "paths", "m", "vars_sim", "FUN_list",
                      "model_controls", "var_indices", "ctrl", "weights",
                      "include_wlev", "regions")
      parallel::clusterExport(cl, varlist = varlist,
                              envir = environment())
    } else {
      AEME::cli_inform_safe(paste0("Using serial calibration for {.val ", m, "}."))
      paths <- rep(path, ctrl$ncore)
      cl <- NULL
    }

    # Evaluate every member of a generation's population, dispatching to the
    # cluster when running in parallel and in-process (lapply) otherwise ----
    evaluate_generation <- function(param_list) {
      worker_fun <- \(pars, i) {
        aemetools:::eval_param_chunk(pars_i = pars[[i]], path = paths[i],
                                     aeme = aeme, param = param, model = m,
                                     vars_sim = vars_sim, FUN_list = FUN_list,
                                     model_controls = model_controls,
                                     ctrl = ctrl, var_indices = var_indices,
                                     weights = weights,
                                     include_wlev = include_wlev,
                                     regions = regions,
                                     parallel = ctrl$parallel)
      }
      model_out <- if (is.null(cl)) {
        lapply(seq_along(param_list), worker_fun, pars = param_list)
      } else {
        parallel::parLapply(cl, seq_along(param_list), worker_fun,
                            pars = param_list)
      }
      dplyr::bind_rows(model_out)
    }

    # Generation 1 ----
    announce_generation(start_param, gen_n, tot_gen, ctrl)
    g1 <- evaluate_generation(param_list)

    best_pars_fmt <- signif(g1[which.min(g1$fit), param$name_full], 3)
    report_generation(g1, gen_n, tot_gen, m, ctrl, best_pars_fmt)

    g1$gen <- 1
    best_pars <- g1[which.min(g1$fit), ]
    out_df <- apply(g1, 2, signif, digits = 6)
    nsim <- nsim + nrow(out_df)
    ctrl$sim_id <- write_simulation_output(x = out_df, ctrl = ctrl,
                                           FUN_list = FUN_list,
                                           aeme = aeme, model = m,
                                           param = param,
                                           append_metadata = TRUE)

    if (ctrl$c_method == "LHC") {
      write_calib_metadata(ctrl = ctrl, nsim = nsim,  t0 = t0)
      AEME::cli_safe(paste0("LHC calibration complete for {.val ", m, "}. [",
                            format(Sys.time()), "]"), FUN = cli::cli_alert_success)
      return(ctrl$sim_id)
    }
    if (min(g1$fit) < ctrl$VTR) {
      write_calib_metadata(ctrl = ctrl, nsim = nsim,  t0 = t0)
      AEME::cli_safe(paste0("Model fitness is less than VTR. Stopping ",
                            "simulation for {.val ", m, "}. [",
                            format(Sys.time()), "]"), FUN = cli::cli_alert_success)
      return(ctrl$sim_id)
    }

    # Select survivors ----
    ctrl$cutoff <- anneal_param(cutoff_start, ctrl$cutoff_final, gen_n, tot_gen)
    ctrl$mutate <- anneal_param(mutate_start, ctrl$mutate_final, gen_n, tot_gen)
    g <- next_gen_params(param_df = g1, param = param, ctrl = ctrl,
                         best_pars = best_pars,
                         param_var_matrix = param_var_matrix,
                         weights = weights)

    # Generations 2..ngen ----
    for (gen in seq_len(ctrl$ngen)[-1]) {

      gen_n <- gen_n + 1
      announce_generation(g, gen_n, tot_gen, ctrl)

      suppressWarnings({
        param_list <- split(g, rep(1:ctrl$ncore, length.out = ctrl$NP))
      })
      g <- evaluate_generation(param_list)
      g$gen <- gen_n

      out_df <- apply(g, 2, signif, digits = 6)
      nsim <- nsim + nrow(out_df)
      write_simulation_output(x = out_df, ctrl = ctrl, aeme = aeme,
                              model = m, param = param,
                              FUN_list = FUN_list, sim_id = ctrl$sim_id,
                              append_metadata = FALSE)

      report_generation(g, gen_n, tot_gen, m, ctrl)

      if (min(g$fit) < best_pars$fit) {
        best_pars <- g[which.min(g$fit), ]
      }

      if (min(g$fit) < ctrl$VTR) {
        AEME::cli_safe(paste0("Model fitness is less than VTR. Stopping ",
                              "simulation for {.val ", m, "}. [",
                              format(Sys.time()), "]"), FUN = cli::cli_alert_success)
        return(ctrl$sim_id)
      }
      # `reltol` is a relative tolerance: population fitness spread as a
      # fraction of the mean fitness, not an absolute spread. The
      # denominator is floored to avoid dividing by (near) zero.
      rel_spread <- sd(g$fit) / max(abs(mean(g$fit)), sqrt(.Machine$double.eps))
      if (rel_spread < ctrl$reltol) {
        AEME::cli_safe(paste0("Model fitness has converged (sd < reltol). ",
                              "Stopping simulation for {.val ", m, "}. [",
                              format(Sys.time()), "]"), FUN = cli::cli_alert_success)
        return(ctrl$sim_id)
      }

      ctrl$cutoff <- anneal_param(cutoff_start, ctrl$cutoff_final, gen_n, tot_gen)
      ctrl$mutate <- anneal_param(mutate_start, ctrl$mutate_final, gen_n, tot_gen)
      g <- next_gen_params(param_df = g, param = param, ctrl = ctrl,
                           best_pars = best_pars,
                           param_var_matrix = param_var_matrix,
                           weights = weights)
    }
    write_calib_metadata(ctrl = ctrl, nsim = nsim,  t0 = t0)
    return(ctrl$sim_id)
  })
}
