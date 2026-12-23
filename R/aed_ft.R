#' Solve AED's phytoplankton temperature function
#'
#' AED scales phytoplankton growth with a temperature function, `fT`, that
#' follows `theta^(T - 20)` up to `T_std`, peaks at `T_opt` and falls to zero at
#' `T_max`. Between `T_std` and `T_max` it is
#' `theta^(T - 20) - theta^(k * (T - a)) + b`, where the constants `k`, `a` and
#' `b` are solved numerically when the model starts. For some combinations of
#' parameters the solver fails and GLM stops with "Cannot solve for fT".
#' `aed_ft()` reproduces that solver, so parameter values and calibration bounds
#' can be checked without running the model.
#'
#' This is a port of `aed_bio_temp_function()` in libaed-water
#' (`aed_util.F90`, commit `6d5d297`). The solver is a Newton iteration on `k`,
#' starting from 6. It fails when it lands on the trivial root `k = 0`, which
#' tends to happen when `theta` is close to 1 or `T_opt` is close to `T_max`.
#'
#' AED solves the function for every simulated group, including groups with
#' `fT_Method = 0` that do not use it, so a failure in any simulated group stops
#' the model.
#'
#' AED also accepts the constants directly, given as negative `T_std`, `T_opt`
#' and `T_max`. That form is not supported here.
#'
#' @param theta numeric; temperature scaling coefficient for growth
#'   (`theta_growth`).
#' @param T_std,T_opt,T_max numeric; standard, optimum and maximum temperature
#'   (deg C).
#' @param tol numeric; starting tolerance of the solver. AED uses 0.05, and adds
#'   0.01 for every 100 iterations.
#'
#' @return `aed_ft()` returns a data frame with one row per parameter set.
#'   Arguments are recycled to a common length. The columns are:
#'   * `k`, `a`, `b`: the solved constants.
#'   * `tol`: the tolerance the solver finished with.
#'   * `fail`: `TRUE` if GLM would stop with "Cannot solve for fT".
#'   * `solved`: `TRUE` if the constants are usable. This can be `FALSE` when
#'     `fail` is also `FALSE`: the constants are then not finite, which AED does
#'     not check for.
#' @seealso [plot_phyto_growth()]
#' @export
#'
#' @examples
#' # A cyanobacteria-like group solves
#' aed_ft(theta = 1.06, T_std = 20, T_opt = 28, T_max = 35)
#'
#' # A low theta does not: GLM would stop with "Cannot solve for fT"
#' aed_ft(theta = 1.02, T_std = 15, T_opt = 20, T_max = 25)
#'
#' # Temperature response between 0 and 40 deg C
#' temp <- 0:40
#' plot(temp, aed_ft_curve(temp, theta = 1.06, T_std = 20, T_opt = 28,
#'                         T_max = 35), type = "l", ylab = "fT")
aed_ft <- function(theta, T_std, T_opt, T_max, tol = 0.05) {
  pars <- data.frame(theta = as.numeric(theta), T_std = as.numeric(T_std),
                     T_opt = as.numeric(T_opt), T_max = as.numeric(T_max),
                     tol = as.numeric(tol))
  if (anyNA(pars)) {
    cli::cli_abort("The temperature parameters must not be missing.")
  }
  if (any(pars$theta <= 0)) {
    cli::cli_abort("{.arg theta} must be greater than 0.")
  }
  if (any(pars$T_std < 0 & pars$T_opt < 0 & pars$T_max < 0)) {
    cli::cli_abort(c(
      "{.arg T_std}, {.arg T_opt} and {.arg T_max} must not all be negative.",
      "i" = "AED reads these as the constants of the function, which is not
             supported here."
    ))
  }
  out <- lapply(seq_len(nrow(pars)), \(i) {
    .solve_aed_ft(pars$theta[i], pars$T_std[i], pars$T_opt[i], pars$T_max[i],
                  pars$tol[i])
  })
  do.call(rbind, out)
}

# Variable names follow aed_bio_temp_function() so the two can be compared.
.solve_aed_ft <- function(v, Ts, To, Tm, tol) {
  a1 <- v^(To - 20)
  a2 <- v^(Tm - 20)
  lv <- log(v)
  k <- 6
  i <- 0
  n <- 0
  G <- tol + 1
  # As in Fortran, a NaN G ends the loop
  while (!is.nan(G) && (G <= -tol || G >= tol)) {
    n <- n + 1
    # AED has no iteration limit, so GLM would hang here
    if (n > 1e5) {
      k <- NaN
      break
    }
    i <- i + 1
    if (i == 100) {
      i <- 0
      tol <- tol + 0.01
    }
    G <- k * v^(k * To) * a2 - a1 * (v^(k * Tm) - v^(k * Ts))
    dG <- v^(k * To) * a2 * (1 + k * To * lv) -
      a1 * lv * (Tm * v^(k * Tm) - Ts * v^(k * Ts))
    k <- if (isTRUE(dG == 0)) k + 0.1 else k - G / dG
  }

  a <- b <- 0
  if (!isTRUE(k == 0)) {
    a <- suppressWarnings(-log(a1 / (k * v^(k * To))) / (k * lv))
    b <- v^(k * (Ts - a))
  }
  fail <- isTRUE(k < 0.1 && b > 100)
  data.frame(k = k, a = a, b = b, tol = tol, fail = fail,
             solved = !fail && all(is.finite(c(k, a, b))))
}

#' @rdname aed_ft
#' @param temp numeric; water temperatures (deg C) to evaluate the function at.
#' @param fT_Method numeric; AED's `fT_Method`. With any value other than 1, AED
#'   does not limit growth by temperature and `fT` is always 1.
#' @return `aed_ft_curve()` takes a single parameter set and returns `fT` at each
#'   `temp`, or `NA` if the function could not be solved.
#' @export
aed_ft_curve <- function(temp, theta, T_std, T_opt, T_max, fT_Method = 1) {
  sol <- aed_ft(theta, T_std, T_opt, T_max)
  if (nrow(sol) != 1) {
    cli::cli_abort("{.fn aed_ft_curve} takes one parameter set at a time.")
  }
  if (!sol$solved) return(rep(NA_real_, length(temp)))
  if (fT_Method != 1) return(rep(1, length(temp)))

  fT <- theta^(temp - 20)
  mid <- which(temp >= T_std & temp <= T_max)
  fT[mid] <- fT[mid] - theta^(sol$k * (temp[mid] - sol$a)) + sol$b
  fT[which(temp > T_max)] <- 0
  fT
}
