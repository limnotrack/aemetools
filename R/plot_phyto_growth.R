#' Plot phytoplankton growth against temperature
#'
#' Plots the temperature response of each AED phytoplankton group, using the
#' same temperature function as the model (see [aed_ft()]). A point marks `T_opt`.
#'
#' For an Aeme object, the parameters in `parameters(aeme)` are applied on top of
#' the model configuration first (see [AEME::effective_configuration()]), so
#' calibrated values are shown.
#'
#' Two cases are noted in the plot caption:
#' * Groups with `fT_Method` other than 1 have no temperature limitation in AED,
#'   so are drawn as a flat line. Use `force_ft = TRUE` to see the curve their
#'   temperature parameters describe.
#' * Groups whose temperature function cannot be solved are not drawn, and a
#'   warning is given. GLM stops with "Cannot solve for fT" for most of these.
#'
#' @param x An Aeme object built with `use_bgc = TRUE`, the path to an
#'   `aed_phyto_pars.csv` file, or a data frame read from one with
#'   [AEME::read_aed_param_csv()].
#' @param groups character; phytoplankton groups to plot. By default, the groups
#'   simulated by the model (`the_phytos`) for an Aeme object, and every group
#'   for a file or data frame.
#' @param type character; `"growth"` (default) for the maximum growth rate at
#'   each temperature, `R_growth * fT` (per day), or `"fT"` for the temperature
#'   function alone. Light and nutrient limitation are not included.
#' @param temp numeric; water temperatures (deg C) to plot.
#' @param force_ft logical; draw the temperature function for every group,
#'   whatever its `fT_Method`.
#' @param model character; model to take the parameters from when `x` is an Aeme
#'   object. By default, the first model with AED phytoplankton parameters.
#'
#' @return A ggplot object. With more than four groups, each has its own panel.
#' @seealso [aed_ft()]
#' @export
#'
#' @importFrom ggplot2 ggplot aes geom_line geom_point facet_wrap labs theme_bw
#' @importFrom ggplot2 scale_colour_manual
#'
#' @examples
#' file <- system.file("extdata/aed/aed_phyto_pars.csv", package = "AEME")
#' plot_phyto_growth(file, groups = c("cyano", "green", "diatom"),
#'                   force_ft = TRUE)
plot_phyto_growth <- function(x, groups = NULL, type = c("growth", "fT"),
                              temp = seq(0, 40, by = 0.1), force_ft = FALSE,
                              model = NULL) {
  type <- match.arg(type)
  pars <- .phyto_temp_pars(x, groups = groups, model = model)

  sol <- aed_ft(pars$theta_growth, pars$T_std, pars$T_opt, pars$T_max)
  unsolved <- pars$group[!sol$solved]
  if (length(unsolved) > 0) {
    cli::cli_warn(c(
      "The temperature function cannot be solved for {.val {unsolved}}, so
       {cli::qty(unsolved)}{?it is/they are} not drawn.",
      "i" = "GLM would stop with \"Cannot solve for fT\" for
             {sum(sol$fail)} of {length(unsolved)}. See {.fn aed_ft}."
    ))
  }
  if (all(!sol$solved)) {
    cli::cli_abort("There are no groups to plot.")
  }

  no_limit <- pars$fT_Method != 1
  flat <- pars$group[no_limit & sol$solved]
  if (force_ft) pars$fT_Method <- 1

  curve <- function(i, temp) {
    fT <- aed_ft_curve(temp, pars$theta_growth[i], pars$T_std[i],
                       pars$T_opt[i], pars$T_max[i], pars$fT_Method[i])
    data.frame(group = pars$group[i], temp = temp,
               value = if (type == "growth") fT * pars$R_growth[i] else fT)
  }
  idx <- which(sol$solved)
  lvls <- pars$group[idx]
  lines <- do.call(rbind, lapply(idx, curve, temp = temp))
  lines$group <- factor(lines$group, levels = lvls)

  p <- ggplot(lines, aes(.data$temp, .data$value))
  if (length(lvls) > 4) {
    p <- p +
      geom_line(colour = "#0072B2", linewidth = 0.8) +
      facet_wrap(~group)
  } else {
    # Line type as well as colour, so groups can be told apart without colour
    p <- p +
      geom_line(aes(colour = .data$group, linetype = .data$group),
                linewidth = 0.8) +
      scale_colour_manual(values = .phyto_cols(lvls)) +
      labs(colour = "Group", linetype = "Group")
  }

  peak <- idx[pars$fT_Method[idx] == 1]
  if (length(peak) > 0) {
    pts <- do.call(rbind, lapply(peak, \(i) curve(i, pars$T_opt[i])))
    pts$group <- factor(pts$group, levels = lvls)
    p <- p + if (length(lvls) > 4) {
      geom_point(data = pts, colour = "#0072B2", size = 2)
    } else {
      geom_point(data = pts, aes(colour = .data$group), size = 2)
    }
  }

  notes <- c(
    if (length(flat) > 0) {
      paste0(if (force_ft) "Not limited by temperature in the model" else
        "No temperature limitation", " (fT_Method is not 1): ",
        paste(flat, collapse = ", "))
    },
    if (length(unsolved) > 0) {
      paste0("Not drawn, cannot solve for fT: ",
             paste(unsolved, collapse = ", "))
    }
  )

  p +
    labs(x = "Water temperature (\u00b0C)",
         y = if (type == "growth") {
           "Maximum growth rate (per day)"
         } else {
           "Temperature function, fT"
         },
         caption = if (length(notes) > 0) paste(notes, collapse = "\n")) +
    theme_bw()
}

# Temperature parameters, one row per phytoplankton group
.phyto_temp_pars <- function(x, groups = NULL, model = NULL) {
  simulated <- NULL
  if (inherits(x, "Aeme")) {
    cfg <- if (is.null(model)) {
      AEME::effective_configuration(x)
    } else {
      AEME::effective_configuration(x, model = model)[model]
    }
    has_phyto <- vapply(cfg, \(m) {
      is.list(m) && is.data.frame(m[["bgc"]][["aed_phyto_pars"]])
    }, logical(1))
    if (!any(has_phyto)) {
      cli::cli_abort(c(
        "{.arg x} has no AED phytoplankton parameters.",
        "i" = "Build it with {.code build_aeme(use_bgc = TRUE)}."
      ))
    }
    bgc <- cfg[[which(has_phyto)[1]]][["bgc"]]
    x <- bgc[["aed_phyto_pars"]]
    simulated <- bgc[["aed"]][["aed_phytoplankton"]][["the_phytos"]]
  } else if (is.character(x) && length(x) == 1) {
    x <- AEME::read_aed_param_csv(x)
  } else if (!is.data.frame(x)) {
    cli::cli_abort("{.arg x} must be an Aeme object, a file path or a data
                   frame.")
  }

  x <- as.data.frame(x)
  par_names <- c("R_growth", "fT_Method", "theta_growth", "T_std", "T_opt",
                 "T_max")
  absent <- setdiff(par_names, x[[1]])
  if (length(absent) > 0) {
    cli::cli_abort(c(
      "Phytoplankton parameters not found: {.val {absent}}.",
      "i" = "The first column should hold parameter names, with one further
             column per group, as in {.file aed_phyto_pars.csv}."
    ))
  }

  all_groups <- names(x)[-1]
  if (is.null(groups)) {
    groups <- if (is.null(simulated)) all_groups else all_groups[simulated]
  }
  unknown <- setdiff(groups, all_groups)
  if (length(unknown) > 0) {
    cli::cli_abort(c(
      "Phytoplankton groups not found: {.val {unknown}}.",
      "i" = "Available groups: {.val {all_groups}}."
    ))
  }
  groups <- unique(groups)

  rows <- match(par_names, x[[1]])
  out <- lapply(rows, \(r) {
    vapply(groups, \(g) as.numeric(x[[g]][r]), numeric(1), USE.NAMES = FALSE)
  })
  names(out) <- par_names
  data.frame(group = groups, out)
}

# Same colours as AEME::plot_phytos() for the groups it plots
.phyto_cols <- function(groups) {
  cols <- c(cyano = "#56B4E9", green = "#009E73", crypto = "#CC79A7",
            diatom = "#E69F00")[groups]
  other <- is.na(cols)
  cols[other] <- c("#0072B2", "#D55E00", "#6A3D9A",
                   "#000000")[seq_len(sum(other))]
  stats::setNames(cols, groups)
}
