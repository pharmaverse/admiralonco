# admiralonco

[![pharmaverse admiralonco
badge](https://pharmaverse.org/shields/admiralonco.svg)](https://pharmaverse.org)
[![CRAN
status](https://www.r-pkg.org/badges/version/admiralonco)](https://CRAN.R-project.org/package=admiralonco)
![Test
Coverage](https://raw.githubusercontent.com/pharmaverse/admiralonco/badges/main/test-coverage.svg)[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/admiralonco?color=green)](https://cran.r-project.org/package=admiralonco)

Oncology extension package for ADaM in R Asset Library
[admiral](https://pharmaverse.github.io/admiral/)

*Explore all the other packages in the [{admiral}
ecosystem](https://pharmaverse.org/e2eclinical/adam/) to learn more
about ADaM programming in R.*

## Purpose

To provide a complementary (to
[admiral](https://pharmaverse.github.io/admiral/)) toolbox that enables
users to develop oncology disease area specifics.

## Installation

The package is available from CRAN and can be installed with:

``` r
install.packages("admiralonco")
```

To install the latest development version of the package directly from
GitHub use the following code:

``` r
if (!requireNamespace("pak", quietly = TRUE)) {
  install.packages("pak")
}

pak::pkg_install("pharmaverse/admiralonco", dependencies = TRUE)
```

### Dependencies

The latest version of the package works with the latest versions of the
packages stated in `DESCRIPTION`.

If a previous version of the package should be used, it is recommended
to use latest version of the dependencies at the point of time when the
previous version of
[admiralonco](https://pharmaverse.github.io/admiralonco/) was released.
For example, admiralonco 0.3.0 was released on 2023-03-14. I.e., it will
work with the latest version of packages available at that date, e.g.,
admiral 0.10.

## Scope

- Build a toolbox of re-usable functions and utilities to create
  oncology-specific ADaM datasets in R in a modular manner.
- All functions are created based upon the ADaM Implementation Guide and
  aim to facilitate the programming of ADaM dataset standards.
- Initially the package will focus on the most common efficacy endpoint
  needs for solid tumor (using RECIST v1.1 response criteria), but over
  time we will look to add extra areas such as: endpoints for targeted
  indications, baseline disease characteristics, common sensitivity
  analyses and questionnaires.

## Expectations

[admiralonco](https://pharmaverse.github.io/admiralonco/) is expected to
complement [admiral](https://pharmaverse.github.io/admiral/) and provide
functions to help with the creation of the efficacy endpoints required
for oncology ADaMs.

## References and Documentation

- Please refer to the [References and
  Documentation](https://pharmaverse.github.io/admiral/cran-release/index.html#references-and-documentation)

## R Versions

Here’s a summary of our strategy for this package related to R versions:

- R versions for developers and users will follow the same as
  [admiral](https://pharmaverse.github.io/admiral/) core package.
- For development the `main` branch of
  [admiral](https://pharmaverse.github.io/admiral/) core is used as a
  dependency. For releasing a new
  [admiralonco](https://pharmaverse.github.io/admiralonco/) version it
  must run using the latest released
  [admiral](https://pharmaverse.github.io/admiral/) core version.

## Contact

We use the following for support and communications between user and
developer community:

- [Slack](https://pharmaverse.slack.com/) - for informal discussions,
  Q&A and building our user community. If you don’t have access, use
  this
  [link](https://join.slack.com/t/pharmaverse/shared_invite/zt-yv5atkr4-Np2ytJ6W_QKz_4Olo7Jo9A)
  to join the pharmaverse Slack workspace
- [GitHub Issues](https://github.com/pharmaverse/admiralonco/issues) -
  for direct feedback, enhancement requests or raising bugs

## Acknowledgments

Along with the authors and contributors, thanks to the following people
and companies for their work on the package:

Teckla Akinyi, Uwe Bader, Stephen Gormley, Liming Jin, Samia Kabi, Zhang
Kangjie, Karl Kennedy, Konstantina Koukourikou, Pavan Kumar, Edoardo
Mancini, Matt Marino, Thomas Neitmann, Vinh Nguyen, Hinal Patel, Andrew
Smith, Olga Starostecka, Chen-Yang Su, Gopi Vegesna, Ashwini Weber,
Annie Yang, [![Amgen
Inc.](reference/figures/amgen_logo.png)](https://www.amgen.com/)
