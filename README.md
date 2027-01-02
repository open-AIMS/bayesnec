<!-- README.md is generated from README.Rmd. Please edit that file -->

bayesnec <img src="man/figures/logo.png" width = 180 alt="bayesnec Logo" align="right" />
=========================================================================================

<!-- badges: start -->

[![Lifecycle:
maturing](https://img.shields.io/badge/lifecycle-maturing-blue.svg)](https://lifecycle.r-lib.org/articles/stages.html)
[![R build
status](https://github.com/open-AIMS/bayesnec/actions/workflows/R-CMD-check.yaml/badge.svg?branch=dev)](https://github.com/open-AIMS/bayesnec/actions)
[![Codecov test
coverage](https://codecov.io/gh/open-aims/bayesnec/branch/master/graph/badge.svg)](https://app.codecov.io/gh/open-aims/bayesnec?branch=master)
![pkgdown](https://github.com/open-AIMS/bayesnec/workflows/pkgdown/badge.svg)
[![CRAN
Version](https://www.r-pkg.org/badges/version/bayesnec)](https://cran.r-project.org/package=bayesnec)
[![Downloads](https://cranlogs.r-pkg.org/badges/bayesnec?color=brightgreen)](https://CRAN.R-project.org/package=bayesnec)
[![license](https://img.shields.io/badge/license-GPL--2-lightgrey.svg)](https://choosealicense.com/)
[![Ask Us Anything
!](https://img.shields.io/badge/Ask%20us-anything-1abc9c.svg)](https://github.com/open-AIMS/bayesnec/issues/new)
![Open Source
Love](https://badges.frapsoft.com/os/v2/open-source.svg?v=103)
<!-- badges: end -->

Overview
--------

`bayesnec` fits concentration–response (dose–response) models by Bayesian
methods through [`brms`](https://github.com/paul-buerkner/brms), and estimates
effect concentrations (ECx), the no-effect concentration (NEC, see
[Fox 2010](https://doi.org/10.1016/j.ecoenv.2009.09.012)), the
no-significant-effect concentration (NSEC, see
[Fisher and Fox 2023](https://doi.org/10.1002/etc.5610)) and their
model-averaged combination (N(S)EC, see
[Fisher et al. 2023](https://doi.org/10.1002/ieam.4809)). Please see `?bnec`
for a more detailed help file.

Major updates
-------------

Version 3.0.0 is a major release with breaking changes. It adds grouped,
hurdle and joint fits: `bnec(..., factorise = TRUE)` fits each level of a
factor, or each block of a hurdle family, separately, and `refit_joint()` refits
those separate fits as one model. Without `factorise`, a factor named as `by`
in `crf()` gives one joint model with a curve for each level.
Where `crf()` transforms the concentration, as in `crf(log(x))`, estimates are
now returned on the scale the concentration was recorded on. A family object
written in the call, such as `Beta()` or `Gamma()`, is now fitted on the
identity link unless a link is given. Code written for 2.1.3.1 can therefore
give different estimates, or be refused. The article
[bayesnec v3: An R Package for Concentration-Response Modelling and Estimation of Toxicity Metrics](https://open-aims.github.io/bayesnec/articles/bayesnec-v3.html)
describes the changes with examples, and
[NEWS](https://open-aims.github.io/bayesnec/news/index.html) lists each one.

Installation
------------

To install the latest release version from CRAN use

    install.packages("bayesnec")

The current development version can be downloaded from GitHub via

    if (!requireNamespace("remotes")) {
      install.packages("remotes")
    }
    remotes::install_github("open-aims/bayesnec", ref = "dev")

Because `bayesnec` is based on `brms` and [Stan](https://mc-stan.org/),
a C++ compiler is required. The program
[Rtools](https://cran.r-project.org/bin/windows/Rtools/) comes with a
C++ compiler for Windows. On Mac, you should install Xcode. See the
prerequisites section on this
[link](https://github.com/stan-dev/rstan/wiki/RStan-Getting-Started) for
further instructions on how to get the compilers running.

The [Installation and
setup](https://open-aims.github.io/bayesnec/articles/example5.html)
article works through this in detail: the two `brms` back ends, the
`cmdstanr` installation the vignettes are built with, and the failures
most often met on Windows.

Usage
-----

Usage and further information about `bayesnec` can be seen on the
[project page](https://open-aims.github.io/bayesnec/) and the
[vignettes and articles](https://open-aims.github.io/bayesnec/articles/).
Help files for the individual functions can be found on the [reference
page](https://open-aims.github.io/bayesnec/reference/).

Use of generative AI
--------------------

During the preparation of version 3.0.0, the maintainer used the generative AI
coding assistants Claude Code (Anthropic; models Claude Opus 4.8, Claude Fable
5, Claude Opus 5, Claude Opus 5.5 and Claude Sonnet 5.5) and Codex (OpenAI;
models GPT-5.6 Sol, GPT-6 Astra, GPT-6 Sol and GPT-6.1 Sol) in order to write
and revise the R code, tests and help pages, to draft and revise the vignettes,
articles and NEWS, to prepare the example datasets, and to review proposed
changes. After using these tools, the maintainer reviewed and edited the content
as needed and takes full responsibility for the content of the package.

Further Information
-------------------

`bayesnec` is provided by the [Australian Institute of Marine
Science](https://www.aims.gov.au/) under the GPL-2 License
([GPL-2](https://opensource.org/license/gpl-2-0)). Its record in the AIMS
Data Repository is
[bayesnec: An R Package for Concentration-Response Modeling and Estimation of Toxicity Metrics](https://apps.aims.gov.au/metadata/view/769f824f-70ab-4530-a131-4b5e03c097cf).
