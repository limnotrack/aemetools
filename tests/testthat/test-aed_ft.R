phyto_file <- function() {
  system.file("extdata/aed/aed_phyto_pars.csv", package = "AEME")
}

test_that("aed_ft solves the curve and flags parameter sets that stop GLM", {
  sol <- aed_ft(theta = c(1.06, 1.02), T_std = c(20, 15), T_opt = c(28, 20),
                T_max = c(35, 25))
  expect_equal(nrow(sol), 2)
  expect_equal(sol$fail, c(FALSE, TRUE))
  expect_equal(sol$solved, c(TRUE, FALSE))
  expect_error(aed_ft(1.06, NA, 28, 35), "missing")
  expect_error(aed_ft(1.06, -5, -20, -3), "negative")
})

test_that("aed_ft_curve has the shape AED defines", {
  fT <- function(temp, ...) aed_ft_curve(temp, 1.06, 20, 28, 35, ...)
  expect_equal(fT(c(5, 10, 19)), 1.06^(c(5, 10, 19) - 20))
  expect_equal(fT(20), 1, tolerance = 1e-6)
  expect_equal(fT(c(35.1, 40)), c(0, 0))
  # The solver stops within a tolerance, so these are approximate
  expect_lt(abs(fT(35)), 0.05)
  temp <- seq(20, 35, 0.1)
  expect_lt(abs(temp[which.max(fT(temp))] - 28), 0.5)

  expect_equal(fT(c(5, 28, 40), fT_Method = 0), c(1, 1, 1))
  expect_true(all(is.na(aed_ft_curve(1:3, 1.02, 15, 20, 25))))
})

test_that("plot_phyto_growth plots a parameter file or data frame", {
  grps <- c("cyano", "green", "diatom")
  p <- plot_phyto_growth(phyto_file(), groups = grps)
  expect_s3_class(p, "ggplot")
  expect_equal(levels(p$data$group), grps)
  # green has fT_Method = 0: constant at R_growth, and said so
  expect_equal(unique(p$data$value[p$data$group == "green"]), 0.7)
  expect_match(p$labels$caption, "green, diatom")

  p2 <- plot_phyto_growth(phyto_file(), groups = grps, force_ft = TRUE,
                          type = "fT")
  expect_gt(length(unique(p2$data$value[p2$data$group == "green"])), 10)

  df <- AEME::read_aed_param_csv(phyto_file())
  # AEME's default values for the unused phy05 group cannot be solved
  expect_warning(p3 <- plot_phyto_growth(df), "phy05")
  expect_equal(levels(p3$data$group), setdiff(names(df)[-1], "phy05"))
  expect_no_error(ggplot2::ggplot_build(p3))

  expect_error(plot_phyto_growth(df, groups = "nope"), "not found")
  expect_error(plot_phyto_growth(df[df$p_name != "T_opt", ]), "T_opt")
  expect_error(plot_phyto_growth(1), "must be")
})

test_that("plot_phyto_growth warns about groups that cannot be solved", {
  df <- as.data.frame(AEME::read_aed_param_csv(phyto_file()))
  df$diatom[df$p_name == "theta_growth"] <- 1.02
  expect_warning(
    p <- plot_phyto_growth(df, groups = c("cyano", "diatom")), "diatom"
  )
  expect_equal(levels(p$data$group), "cyano")
  expect_match(p$labels$caption, "cannot solve for fT: diatom")
})

test_that("plot_phyto_growth uses simulated groups and applied parameters", {
  aeme <- get_cached_aeme_run("glm_aed", use_bgc = TRUE, run = FALSE)$aeme
  p <- plot_phyto_growth(aeme)
  expect_equal(levels(p$data$group), c("cyano", "green", "diatom"))

  AEME::parameters(aeme) <- data.frame(
    model = "glm_aed", file = "aed_phyto_pars.csv", name = "T_opt", value = 25,
    min = 20, max = 30, module = "phytoplankton", group = "cyano",
    index = NA
  )
  p2 <- plot_phyto_growth(aeme)
  peak <- function(p) {
    d <- p$data[p$data$group == "cyano", ]
    d$temp[which.max(d$value)]
  }
  expect_equal(peak(p), 28, tolerance = 0.02)
  expect_equal(peak(p2), 25, tolerance = 0.02)
})
