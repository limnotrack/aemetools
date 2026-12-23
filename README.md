
<!-- README.md is generated from README.Rmd. Please edit that file -->

# aemetools <a href="https://limnotrack.github.io/aemetools/"><img src="man/figures/logo.png" alt="aemetools website" align="right" height="120"/></a>

<!-- badges: start -->

[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-green.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![R-CMD-check](https://github.com/limnotrack/aemetools/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/limnotrack/aemetools/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/limnotrack/aemetools/branch/main/graph/badge.svg)](https://app.codecov.io/gh/limnotrack/aemetools?branch=main)

<!-- badges: end -->

aemetools is designed to work with
[AEME](https://github.com/limnotrack/AEME/). It contains a range of
functions to assist in setting up simulations for a lake site.

## Development

This package was developed by [LimnoTrack](http://limnotrack.com/) as
part of the [Lake Ecosystem Research New Zealand Modelling
Platform](https://limnotrack.shinyapps.io/LERNZmp/) (LERNZmp) project.
<a href="http://limnotrack.com/"><img src="man/figures/limnotrack_border.jpg" alt="LimnoTrack website" align="right" height="80"/></a>

## Overview

Currently, this package can be used to:

- Download ERA5-Land meteorological data for any point in New Zealand
  with `get_era5_land_point_nz()`, or prepare ERA5 data for AEME using
  the [`metscale`](https://github.com/limnotrack/metscale) package (the
  other ERA5 functions in aemetools are superseded).
- Set up and run hydrological simulations using the suite of models from
  the [`airGR`](https://hydrogr.github.io/airGR/) package using
  catchment, reach and lake data.
- Conduct a sensitivity analysis on the parameters for the AEME models.
- Calibrate the AEME models using lake observational data.

## Installation

You can install the development version of aemetools from
[GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("limnotrack/aemetools")
```

``` r
library(aemetools)
```

### Download meteorological data

For a point in New Zealand, `get_era5_land_point_nz()` downloads daily ERA5-Land
data from the LimnoTrack API. It requires an API key, set as the `LERNZMP_KEY`
environment variable.

``` r
met <- get_era5_land_point_nz(lat = -38.079, lon = 176.2717, years = 2020:2021,
                              vars = c("MET_tmpair", "MET_pprain"))
```

Downloading, extracting and converting ERA5 data from other sources has moved to
the [metscale](https://github.com/limnotrack/metscale) package, and the other ERA5
functions in aemetools are superseded. See the
[function mapping](https://limnotrack.github.io/aemetools/articles/download-era5.html)
for the metscale equivalents.

``` r
remotes::install_github("limnotrack/metscale")
```

### Calibrate AEME model

See the vignette
[here](https://limnotrack.github.io/aemetools/articles/calibrate-aeme.html).

### Sensitivity analysis for AEME models

See the vignette
[here](https://limnotrack.github.io/aemetools/articles/sensitivity-analysis.html).

### Run hydrological models

See the vignette
[here](https://limnotrack.github.io/aemetools/articles/run-gr4j.html).
