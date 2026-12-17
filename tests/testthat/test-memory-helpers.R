test_that("cap_ncore_by_memory only ever lowers the worker count", {
  skip_if_not_installed("ps")
  # A tiny estimate leaves the request alone...
  expect_equal(cap_ncore_by_memory(3L, aeme = NULL, mem_per_worker = 1e-6), 3L)
  # ...an impossible one is floored at a single worker, with a warning.
  expect_warning_or_message <- function(x) suppressMessages(suppressWarnings(x))
  out <- expect_warning_or_message(
    cap_ncore_by_memory(8L, aeme = NULL, mem_per_worker = 1e6))
  expect_equal(out, 1L)
})

test_that("cap_ncore_by_memory returns ncore when memory cannot be read", {
  testthat::local_mocked_bindings(
    ps_system_memory = function() stop("no"), .package = "ps")
  skip_if_not_installed("ps")
  expect_equal(cap_ncore_by_memory(4L, aeme = NULL, mem_per_worker = 1e6), 4L)
})

test_that("strip_aeme_output empties a populated output slot", {
  skip_if_not(file.exists(system.file("extdata/LID50270_Rototoa.rds",
                                      package = "aemetools")) ||
                file.exists(test_path("..", "..", "inst", "extdata",
                                      "LID50270_Rototoa.rds")))
  aeme <- rototoa_aeme()
  AEME::output(aeme) <- list(n_members = 1, ens_001 = list(glm_aed = list(x = 1)))
  expect_gt(length(AEME::output(aeme)), 0)
  stripped <- strip_aeme_output(aeme)
  expect_length(AEME::output(stripped), 0)
  expect_s4_class(stripped, "Aeme")
  # Observations / inputs are untouched
  expect_equal(AEME::observations(stripped), AEME::observations(aeme))
})

test_that("the PEST forward-run payload does not carry a loaded model output", {
  skip_if_not(file.exists(system.file("extdata/LID50270_Rototoa.rds",
                                      package = "aemetools")) ||
                file.exists(test_path("..", "..", "inst", "extdata",
                                      "LID50270_Rototoa.rds")))
  aeme <- rototoa_aeme()
  AEME::output(aeme) <- list(n_members = 1,
                             ens_001 = list(glm_aed = list(x = rnorm(1e5))))
  d <- withr::local_tempdir()
  ctrl <- create_pest_control(pest_dir = d, case = "aeme", ncore = 1)
  param <- pest_param()
  write_pest_forward_run(aeme = aeme, param = param,
                         par_tbl = pest_param_table(param),
                         obs_tbl = make_obs_tbl(), model = "glm_aed",
                         vars_sim = "HYD_temp",
                         FUN_list = list(HYD_temp = function(df) 0),
                         weights = c(HYD_temp = 1), ctrl = ctrl)
  p <- readRDS(file.path(d, "aeme_fwd.rds"))
  expect_length(AEME::output(p$aeme), 0)
})
