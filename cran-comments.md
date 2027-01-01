## Release

This is a major release, from 2.1.3.1 to 3.0.0. It includes breaking changes to the API and to the estimates returned by the same calls, which `NEWS.md` lists under "Breaking changes". In particular, `average_estimates()` and the `nsec()` methods for `brmsfit` and `drc` objects are removed; `hormesis_def` is removed from the ECx and NSEC interfaces; estimates for a predictor transformed inside `crf()` are returned on the recorded concentration scale by default; and a family written without an explicit link is fitted on the identity link. ECx and NSEC are measured from the control, draws outside the prediction range are censored, and the no-effect estimate of the six hormesis threshold equations is their NSEC. These changes can alter estimates and model averages, and `NEWS.md` gives the migration guidance.

The source tarball is 4.3 MB, against 4.5 MB for 2.1.3.1. The vignettes are precompiled, so that building them fits no model, and the longer worked examples are published as website articles and are not in the tarball. Of the 4.3 MB, 0.9 MB is eight small stored fits that the tests of the ECx asymptotes read without fitting.

## Test environments

- Local: Debian forky/sid under WSL2, R 4.6.1, `R CMD check --as-cran` with `_R_CHECK_CRAN_INCOMING_=true` on the source tarball built from commit a0dd62ce on 1 January 2027, with the PDF manual built by TinyTeX.
- GitHub Actions, on the push to the development branch of the merge that brings it to commit a0dd62ce: ubuntu-latest (R-devel and R release), windows-latest (R release) and macOS-latest (R release), each `R CMD check --as-cran --no-manual`. [Maintainer: state the date and the result once the run has finished.]
- win-builder, R-devel on Windows Server 2022, through `devtools::check_win_devel()`. [Maintainer: run it on the final sources and state the R version, date and result here.] The run on commit a6811c5b on 19 December 2026 gave 1 NOTE, the URL note described below.

## R CMD check results

0 errors | 0 warnings | 2 notes

- `checking CRAN incoming feasibility`: seven URLs of website articles returned HTTP 404. The help pages, vignettes, `README.md` and `NEWS.md` link to these articles, which are new in 3.0.0. The root of the package website shows the version on CRAN, so the articles were not yet published there; each was present on the development site. Merging 3.0.0 into the release branch publishes them at the root, and the submission follows that deployment. [Maintainer: check the URLs again after the deployment and state the result here.] On win-builder on 19 December 2026 the same note also listed `https://www.aims.gov.au/` in `README.md`, with an HTTP/2 stream error rather than an HTTP status. The same link is in the `README.md` of 2.1.3.1, and R's URL check returned no problem with it from the local machine on 1 January 2027.
- `checking HTML version of manual`: HTML Tidy was not installed on the local machine, so HTML validation was skipped. This is a property of the check machine, not of the package.

The installed size is 6.6 MB, reported as INFO.

The DOIs `https://doi.org/10.1002/etc.5610` and `https://doi.org/10.1002/ieam.4809` in `README.md` returned HTTP 403 to `urlchecker` on 13 November 2026, and R's own URL check found no problem with them on 1 January 2027. The DOIs resolve to the publisher pages; the response depends on the requesting client.

## Reverse dependencies

There are no reverse dependencies on CRAN: `tools::package_dependencies("bayesnec", reverse = TRUE, which = "all")` on the CRAN index of 1 January 2027 (26,217 packages) returned none.
