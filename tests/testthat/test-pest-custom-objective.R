# obj_mode = "custom" (a caller-supplied objective scored on the whole model
# output) and the log transform of negative-range parameters. None of these
# need a PEST++ binary or a model run: the model run is mocked.

cu_param <- function() {
  data.frame(
    model = "glm_aed", file = c("aed.nml", "aed.nml", "glm4.nml"),
    group = c("aed_oxygen", "aed_oxygen", "light"),
    name  = c("Fsed_oxy", "Ksed_oxy", "Kw"),
    index = c(NA_integer_, NA_integer_, NA_integer_),
    value = c(-40, 75, 0.5),
    min   = c(-1500, 10, 0.1),
    max   = c(-3, 300, 1.5),
    log   = c(TRUE, TRUE, FALSE),
    stringsAsFactors = FALSE
  )
}

cu_fun <- function(aeme, param) {
  # A stand-in objective: two terms from parameter values, so the test can
  # check the forward run passed the signed values through.
  v <- stats::setNames(param$value, param$name)
  c(sod_term = (v[["Fsed_oxy"]] + 40) / 10, kw_term = v[["Kw"]] - 0.5,
    unused = 99)
}

# --- negative-range log parameters -------------------------------------------

test_that("a negative-range log parameter is log-transformed by its magnitude", {
  pt <- pest_param_table(cu_param())
  map <- attr(pt, "map")

  expect_equal(pt$partrans, c("log", "log", "none"))
  expect_equal(map$sign, c(-1, 1, 1))
  # PEST space: magnitude, with the bounds swapped.
  expect_equal(pt$parval1[1], 40)
  expect_equal(c(pt$parlbnd[1], pt$parubnd[1]), c(3, 1500))
  expect_equal(pt$parchglim[1], "factor")
  # Unchanged for the others.
  expect_equal(pt$parval1[2:3], c(75, 0.5))
})

test_that("a log parameter whose range includes zero still falls back to linear", {
  p <- cu_param()
  p$max[1] <- 5
  pt <- pest_param_table(p)
  expect_equal(pt$partrans[1], "none")
  expect_equal(attr(pt, "map")$sign[1], 1)
  expect_equal(pt$parval1[1], -40)
})

test_that("values read back from PEST are signed again", {
  pt <- pest_param_table(cu_param())
  map <- attr(pt, "map")
  expect_equal(aemetools:::.pest_to_model(c(40, 75, 0.5), pt$parnme, map),
               c(-40, 75, 0.5))
  # A map written before the sign column existed is left alone.
  expect_equal(aemetools:::.pest_to_model(c(40, 75), c("p001", "p002"),
                                          map[, c("parnme", "name_full")]),
               c(40, 75))

  pars <- data.frame(parnme = pt$parnme, value = c(120, 30, 0.8))
  spliced <- aemetools:::.pest_apply_params(cu_param(), pars, map)
  expect_equal(spliced$value, c(-120, 30, 0.8))
})

test_that("ensembles read from PEST files come back in model space", {
  d <- withr::local_tempdir()
  param <- cu_param()
  param$name_full <- encode_param(param$group, param$name, param$index)
  pt <- pest_param_table(param)
  map <- attr(pt, "map")
  f <- file.path(d, "case.0.par.csv")
  utils::write.csv(data.frame(real_name = c("0", "1"), p001 = c(40, 200),
                              p002 = c(75, 20), p003 = c(0.5, 0.9)),
                   f, row.names = FALSE, quote = FALSE)
  ens <- aemetools:::.pest_read_ensemble(f, map, param)
  expect_equal(ens[[param$name_full[1]]], c(-40, -200))
  expect_equal(ens[[param$name_full[2]]], c(75, 20))
})

test_that("the prior ensemble is drawn in PEST space for a negative log parameter", {
  e <- pest_prior_ensemble(cu_param(), n = 50, seed = 3)
  expect_true(all(e$p001 >= 3 & e$p001 <= 1500))
  # Log-uniform on the magnitude: about half the draws below the geometric
  # mid-point sqrt(3 * 1500) ~ 67, not ~2% as a linear draw would give.
  expect_gt(mean(e$p001[-50] < sqrt(3 * 1500)), 0.25)
})

# --- create_pest_control(obj_mode = "custom") --------------------------------

test_that("obj_mode = 'custom' is validated", {
  expect_error(create_pest_control(obj_mode = "custom", obj_names = "a"),
               "obj_fun")
  expect_error(create_pest_control(obj_mode = "custom", obj_fun = cu_fun),
               "obj_names")
  expect_error(create_pest_control(obj_mode = "custom", obj_fun = cu_fun,
                                   obj_names = c("a", "a")), "obj_names")
  expect_error(create_pest_control(obj_mode = "custom", obj_fun = cu_fun,
                                   obj_names = c("a", "b"),
                                   obj_weights = c(1, 2, 3)), "obj_weights")
  expect_error(create_pest_control(obj_mode = "residual", obj_fun = cu_fun),
               "only used")
  expect_error(create_pest_control(exe = "pestpp-sen", obj_mode = "custom",
                                   obj_fun = cu_fun, obj_names = "a"),
               "calibration")

  ctrl <- create_pest_control(obj_mode = "custom", obj_fun = cu_fun,
                              obj_names = c("sod_term", "kw_term"),
                              obj_groups = c("sed", "light"))
  expect_equal(ctrl$obj_weights, c(1, 1))
  expect_equal(ctrl$obj_groups, c("sed", "light"))
  expect_true(is.function(ctrl$obj_fun))
})

test_that("the custom observation table has one zero-target obs per term", {
  ctrl <- create_pest_control(obj_mode = "custom", obj_fun = cu_fun,
                              obj_names = c("sod_term", "kw_term"),
                              obj_weights = c(1, 0.5))
  ot <- aemetools:::.pest_custom_obs_table(ctrl)
  expect_equal(ot$obsnme, c("o001", "o002"))
  expect_equal(ot$obsval, c(0, 0))
  expect_equal(ot$weight, c(1, 0.5))
  expect_equal(ot$obgnme, c("custom", "custom"))
  expect_equal(attr(ot, "map")$var_aeme, c("sod_term", "kw_term"))

  # noise_sd keyed by term name drives the observation ensemble.
  oe <- pest_obs_ensemble(ot, n = 20, noise_sd = c(sod_term = 1, kw_term = 1),
                          seed = 1, include_base = FALSE)
  expect_equal(names(oe)[-1], c("o001", "o002"))
  expect_equal(nrow(oe), 20)
})

# --- the custom forward run ---------------------------------------------------

cu_payload <- function(d, ctrl, param, pt, ot) {
  saveRDS(list(case = "aeme", obsnme = ot$obsnme, na_value = 999,
               par_map = attr(pt, "map"), obs_map = attr(ot, "map"),
               param = param, obj_mode = "custom", model = "glm_aed",
               vars_sim = "HYD_temp", fit_names = ctrl$obj_names,
               obj_fun = ctrl$obj_fun, obj_names = ctrl$obj_names,
               obj_weights = ctrl$obj_weights,
               log_dir = file.path(d, "runlog")),
          file.path(d, "aeme_fwd.rds"))
}

test_that("a custom forward run writes obj_fun's terms and logs signed values", {
  d <- withr::local_tempdir()
  ctrl <- create_pest_control(pest_dir = d, case = "aeme", ncore = 1,
                              obj_mode = "custom", obj_fun = cu_fun,
                              obj_names = c("sod_term", "kw_term"),
                              obj_weights = c(1, 2))
  param <- cu_param()
  pt <- pest_param_table(param)
  ot <- aemetools:::.pest_custom_obs_table(ctrl)
  tpl <- write_pest_tpl(pt, ctrl)
  cu_payload(d, ctrl, param, pt, ot)

  # PEST writes the magnitude for Fsed_oxy.
  fake_pest_write_pars(file.path(d, names(tpl)), file.path(d, unname(tpl)),
                       list(p001 = 60, p002 = 75, p003 = 0.7))
  local_mocked_bindings(
    run_aeme_param = function(...) structure(list(), class = "Aeme"))
  withr::with_dir(d, suppressMessages(pest_forward_run("aeme_fwd.rds")))

  out <- readLines(file.path(d, "aeme_sim.out"))
  expect_length(out, 2L)
  vals <- as.numeric(sub("^\\S+\\s+", "", out))
  # (-60 + 40) / 10 = -2: obj_fun saw the signed value.
  expect_equal(vals, c(-2, 0.2), tolerance = 1e-9)
  expect_equal(sub("\\s.*", "", out), c("o001", "o002"))

  logged <- read.csv(list.files(file.path(d, "runlog"), full.names = TRUE)[1],
                     check.names = FALSE)
  nf <- encode_param(param$group, param$name, param$index)
  expect_equal(logged[[nf[1]]], -60)
  expect_equal(logged$sod_term, -2)
  # fit = weighted sum of squares: (1 * -2)^2 + (2 * 0.2)^2.
  expect_equal(logged$fit, 4 + 0.16, tolerance = 1e-9)
})

test_that("a custom forward run fails cleanly when obj_fun misses a term", {
  d <- withr::local_tempdir()
  bad_fun <- function(aeme, param) c(sod_term = 1)
  ctrl <- create_pest_control(pest_dir = d, case = "aeme", ncore = 1,
                              obj_mode = "custom", obj_fun = bad_fun,
                              obj_names = c("sod_term", "kw_term"))
  param <- cu_param()
  pt <- pest_param_table(param)
  ot <- aemetools:::.pest_custom_obs_table(ctrl)
  tpl <- write_pest_tpl(pt, ctrl)
  cu_payload(d, ctrl, param, pt, ot)
  fake_pest_write_pars(file.path(d, names(tpl)), file.path(d, unname(tpl)),
                       list(p001 = 60, p002 = 75, p003 = 0.7))
  local_mocked_bindings(
    run_aeme_param = function(...) structure(list(), class = "Aeme"))
  withr::with_dir(d, suppressMessages(pest_forward_run("aeme_fwd.rds")))
  expect_false(file.exists(file.path(d, "aeme_sim.out")))
  logged <- read.csv(list.files(file.path(d, "runlog"), full.names = TRUE)[1],
                     check.names = FALSE)
  expect_equal(logged$fit, 999)
})

test_that("a failed model run fails a custom forward run", {
  d <- withr::local_tempdir()
  ctrl <- create_pest_control(pest_dir = d, case = "aeme", ncore = 1,
                              obj_mode = "custom", obj_fun = cu_fun,
                              obj_names = c("sod_term", "kw_term"))
  param <- cu_param()
  pt <- pest_param_table(param)
  ot <- aemetools:::.pest_custom_obs_table(ctrl)
  tpl <- write_pest_tpl(pt, ctrl)
  cu_payload(d, ctrl, param, pt, ot)
  fake_pest_write_pars(file.path(d, names(tpl)), file.path(d, unname(tpl)),
                       list(p001 = 60, p002 = 75, p003 = 0.7))
  local_mocked_bindings(run_aeme_param = function(...) 999)
  withr::with_dir(d, suppressMessages(pest_forward_run("aeme_fwd.rds")))
  expect_false(file.exists(file.path(d, "aeme_sim.out")))
})

test_that("obj_vars is validated and only allowed with a custom objective", {
  base <- list(obj_mode = "custom", obj_fun = cu_fun,
               obj_names = c("sod_term", "kw_term"))
  ok <- do.call(create_pest_control, c(base, list(obj_vars = c("HYD_temp"))))
  expect_equal(ok$obj_vars, "HYD_temp")
  expect_null(do.call(create_pest_control, base)$obj_vars)
  expect_error(do.call(create_pest_control, c(base, list(obj_vars = 1))),
               "obj_vars")
  expect_error(create_pest_control(obj_vars = "HYD_temp"), "obj_vars")
})

test_that("an obj_fun failure names the variables that were loaded", {
  d <- withr::local_tempdir()
  bad_fun <- function(aeme, param) stop("no CHM_oxy in the output")
  ctrl <- create_pest_control(pest_dir = d, case = "aeme", ncore = 1,
                              obj_mode = "custom", obj_fun = bad_fun,
                              obj_names = c("sod_term", "kw_term"),
                              obj_vars = "HYD_temp")
  param <- cu_param()
  pt <- pest_param_table(param)
  ot <- aemetools:::.pest_custom_obs_table(ctrl)
  tpl <- write_pest_tpl(pt, ctrl)
  cu_payload(d, ctrl, param, pt, ot)
  # cu_payload() predates obj_vars: add it to the stored payload.
  f <- file.path(d, "aeme_fwd.rds")
  pl <- readRDS(f); pl$obj_vars <- ctrl$obj_vars; saveRDS(pl, f)
  fake_pest_write_pars(file.path(d, names(tpl)), file.path(d, unname(tpl)),
                       list(p001 = 60, p002 = 75, p003 = 0.7))
  local_mocked_bindings(
    run_aeme_param = function(...) structure(list(), class = "Aeme"))
  msgs <- testthat::capture_messages(
    withr::with_dir(d, pest_forward_run("aeme_fwd.rds")))
  expect_match(paste(msgs, collapse = "\n"), "obj_vars")
  expect_match(paste(msgs, collapse = "\n"), "HYD_temp")
  expect_false(file.exists(file.path(d, "aeme_sim.out")))
})

# --- R options in the forward run ------------------------------------------------

test_that("the forward-run script sets AEME.glm_exec and r_options", {
  d <- withr::local_tempdir()
  ctrl <- create_pest_control(pest_dir = d, case = "aeme", ncore = 1,
                              obj_mode = "custom", obj_fun = cu_fun,
                              obj_names = c("sod_term", "kw_term"),
                              r_options = list(my.opt = 3))
  param <- cu_param()
  pt <- pest_param_table(param)
  ot <- aemetools:::.pest_custom_obs_table(ctrl)
  withr::local_options(AEME.glm_exec = "C:/glm/glm.exe")
  suppressMessages(write_pest_forward_run(
    aeme = NULL, param = param, par_tbl = pt, obs_tbl = ot, model = "glm_aed",
    vars_sim = "HYD_temp", FUN_list = list(), weights = c(HYD_temp = 1),
    ctrl = ctrl))
  stub <- readLines(file.path(d, "forward_run.R"))
  ol <- stub[startsWith(stub, "options(")]
  expect_length(ol, 1L)
  set <- eval(parse(text = sub("^options", "list", ol)))[[1]]
  expect_equal(set$AEME.glm_exec, "C:/glm/glm.exe")
  expect_equal(set$my.opt, 3)
  # The option line comes before the run.
  expect_lt(which(startsWith(stub, "options(")),
            which(startsWith(stub, "pest_forward_run(")))
  # The payload carries the objective.
  p <- readRDS(file.path(d, "aeme_fwd.rds"))
  expect_equal(p$obj_names, c("sod_term", "kw_term"))
  expect_true(is.function(p$obj_fun))
  expect_equal(p$fit_names, c("sod_term", "kw_term"))

  expect_error(create_pest_control(r_options = list(1)), "named list")
})

test_that("under load_all the forward run loads this aemetools, whatever the working directory", {
  skip_if_not(isTRUE(try(pkgload::is_dev_package("aemetools"), silent = TRUE)))
  d <- withr::local_tempdir()
  other <- withr::local_tempdir()
  writeLines(c("Package: otherproj", "Version: 0.0.1"), file.path(other, "DESCRIPTION"))
  ctrl <- create_pest_control(pest_dir = d, case = "aeme", ncore = 1,
                              obj_mode = "custom", obj_fun = cu_fun,
                              obj_names = c("sod_term", "kw_term"))
  param <- cu_param()
  pt <- pest_param_table(param)
  ot <- aemetools:::.pest_custom_obs_table(ctrl)
  withr::with_dir(other, suppressMessages(write_pest_forward_run(
    aeme = NULL, param = param, par_tbl = pt, obs_tbl = ot, model = "glm_aed",
    vars_sim = "HYD_temp", FUN_list = list(), weights = c(HYD_temp = 1),
    ctrl = ctrl)))
  stub <- readLines(file.path(d, "forward_run.R"))
  src <- normalizePath(getNamespaceInfo(asNamespace("aemetools"), "path"),
                       winslash = "/")
  expect_true(any(grepl(src, stub, fixed = TRUE)))
  expect_false(any(grepl(basename(other), stub, fixed = TRUE)))
})
