
# basr <a href="http://basille.github.io/basr/"><img src="man/figures/logo.png" align="right" height="139" alt="basr website" /></a>

The package `basr` is a collection of basic tools for daily R usage.
Functions relate to data management (cutting into classes of equal size,
extracting elements that appear multiple times, subsetting objects based
on value frequency, reclassifying the values of a vector), statistics
(computing standard errors or coefficient of variation, rounding while
preserving sum), graphics (dynamite plots, color picker, gray scale), a
simple session package system (saving attached packages and loading them
on startup) with an opinionated list of selected packages, and utilitary
functions (capitilizing, printing dates in any locale, checking memory
usage of saved objects, formating `sessionInfo()` for Markdown).

## Installation

Install `basr` from CRAN:

``` r
install.packages("basr")
```

To install the package from GitHub (which may be ahead of CRAN from time
to time), use the package
[`remotes`](https://cran.r-project.org/package=remotes) or better
[`pak`](https://cran.r-project.org/package=pak) to install `basr`:

``` r
remotes::install_github("basille/basr")
pak::pkg_install("basille/basr")
```

## Getting started

Check the function reference list.
