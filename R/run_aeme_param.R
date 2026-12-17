#' Run AEME with parameter dataframe
#'
#' @inheritParams AEME::run_aeme
#' @inheritParams run_and_fit
#' @param na_value numeric; value to return if model run is unsuccessful
#' @param return_nc boolean; return netCDF file connection
#' @param return_aeme boolean; return AEME object
#' @param derive_totals boolean; re-derive the `aed_totals` block of the GLM-AED
#'   `aed.nml` from the phytoplankton parameters when `aed.nml` or
#'   `aed_phyto_pars.csv` parameters are applied. Set `FALSE` to keep a
#'   hand-edited `aed_totals` block. Passed to
#'   [AEME::input_model_parameters()].
#'
#' @importFrom AEME run_aeme lake input observations outflows
#' @importFrom AEME read_nml write_nml set_nml
#' @importFrom AEME write_yaml
#'
#' @return `na_value` if model run is unsuccessful
#' @export

run_aeme_param <- function(aeme, param, model, path = ".",
                           model_controls = NULL, na_value = 999, 
                           return_nc = FALSE, return_aeme = FALSE, 
                           parallel = FALSE, verbose = FALSE, timeout = Inf,
                           derive_totals = TRUE) {
  
  # Function checks ----
  if (!is.data.frame(param))
    cli::cli_abort("{.arg param} must be a data.frame.")
  if (missing(model)) {
    model <- AEME::list_models(aeme)
  } else {
    model <- AEME::check_model(model)
  }
  if (!is.character(model))
    cli::cli_abort("{.arg model} must be a character string.")
  if (return_nc & return_aeme)
    cli::cli_abort("Only one of 'return_nc' and 'return_aeme' can be TRUE.")
  if (return_nc & length(model) > 1)
    cli::cli_abort("Only one model can be run when 'return_nc' is TRUE.")
  
  if (is.null(model_controls)) {
    config <- AEME::configuration(aeme = aeme)
    model_controls <- config$model_controls
  }

  # As of AEME 0.4.0 `run_aeme()` resolves the model output location - the
  # previous-output deletion, the `load_output()` read-back and
  # `get_model_outfile()` - from the path stored on the aeme object
  # (`configuration(aeme)$path`), not from the `path` argument, which now
  # only positions the run directory. When the model has been copied
  # elsewhere to run (a PEST/PANTHER agent directory, the benchmark's staged
  # dir) the two disagree: GLM runs in `path` but AEME looks for its output
  # under the build directory, finds none, and the run is scored as a
  # failure. Point the object at `path` so both agree.
  cfg <- AEME::configuration(aeme = aeme)
  # normalizePath() with the platform default separator, matching what
  # AEME::check_path() stores, so the guard below actually compares equal.
  path_norm <- normalizePath(path, mustWork = FALSE)
  if (!identical(cfg$path, path_norm)) {
    cfg$path <- path_norm
    AEME::configuration(aeme) <- cfg
  }

  # Load AEME data
  lake_dir <- AEME::get_lake_dir(aeme = aeme, path = path)
  inp <- AEME::input(aeme)

  # Update parameter values ----
  # Zone ratios (see `zone_ratio_param()`) become real per-zone values here
  param <- expand_zone_ratios(param)
  AEME::input_model_parameters(aeme = aeme, model = model, param = param,
                               path = path, derive_totals = derive_totals)
  
  # Run model ----
  # Only read the model output back into the `aeme` object (`load_output()`,
  # every variable x every timestep x the full depth grid) when the caller
  # wants that object. Calibration / SA only need the open netCDF handle, and
  # `run_and_fit()` reads just the scored slices from it - loading everything
  # here first held a full copy of the output in memory, per worker, only to
  # throw it away.
  run_return <- if (return_aeme) "both" else "exec_result"
  mod_out <- tryCatch({
    AEME::run_aeme(aeme = aeme, model = model, path = path,
                   check_output = FALSE, parallel = parallel,
                   model_controls = model_controls, verbose = verbose,
                   return_type = run_return, timeout = timeout)
  }, error = function(e) {
    AEME::cli_safe(paste0("Error running AEME: ", e$message,
                          ". Probably due to a timeout."),
                   FUN = cli::cli_alert_danger)
    return(NULL)
  })
  if (is.null(mod_out)) {
    return(na_value)
  }
  if (return_aeme) {
    aeme <- mod_out$aeme
    exec_result <- mod_out$exec_result
  } else {
    exec_result <- mod_out
  }

  # Check for timeout ----
  for (m in names(model)) {
    if (exec_result[[m]]$timeout) {
      AEME::cli_safe(paste0("Model {.strong ", m, "} run timed out."),
                     FUN = cli::cli_alert_danger)
      return(na_value)
    }
  }
  
  
  # Check if model output is produced ----
  out_file <- AEME::get_model_outfile(path = lake_dir, model = model)
  
  out_file_chk <- sapply(out_file, \(x) !file.exists(x)) |> 
    unlist()
  if (any(out_file_chk) | length(out_file_chk) == 0) {
    out_file_unl <- unlist(out_file)
    AEME::cli_safe(paste0("No {.file ",
                          paste(out_file_unl[out_file_chk], collapse = ", "),
                          "} present."),
                   FUN = cli::cli_alert_danger)
    return(na_value)
  }
  
  if (return_nc) {
    if (model %in% c("gotm_wet", "glm_aed")) {
      file <- out_file[[model]][["output"]]
    } else {
      file <- out_file[[model]]
    }
    nc <- AEME::open_nc_safe(file = file, model = model)
    return(nc)
  }
  
  if (return_aeme) {
    return(aeme)
  }
}
