## Update from guess 0.7.0 to 0.9.0

This submission includes the changes in 0.8.0, released on GitHub.
NEWS.md lists breaking changes. The README maps the main functions
to their replacements. The default cross-sectional score retains the
0.7.0 clipping rule. Users can request the 0.8.0 empirical logit.

Adjustments now pair test columns by item name. With structural missingness,
each item's correction uses only respondents observed at both waves.
In a synthetic population with 23% learning, adding 200 unmatched responses
to 1,600 pairs previously changed the group estimate to 24.98% and the
latent class estimate to 19.12%. The corrected estimates stay at 23.00%
and 22.99%. The package also checks whether each item supports a
goodness-of-fit test.

## Check results

The following checks returned 0 errors, 0 warnings and 0 notes.

* Local macOS R 4.6.0, R CMD check with PDF manual and rebuilt vignettes.
* GitHub Actions, Ubuntu R oldrel-1, release and devel, Windows and
  macOS R release.
* R-hub, Linux and Windows R-devel.
* Ubuntu, devtools::check(remote = TRUE, manual = TRUE), including
  CRAN incoming feasibility.

The full statistical suite locally and on GitHub Actions passed all 4,249 expectations
with NOT_CRAN=true. The standard check skips 16 simulation tests to
limit runtime.

Win-builder R-devel (Windows Server 2022, r91109) reported 0 errors,
0 warnings and one NOTE on the prior build. The server could not connect
to two PDF links. We replaced them with the published DOI and verified
the links in the rebuilt documentation. We also raised the minimum withr
version to 3.0.3 for seed restoration and corrected how a vignette handles
failed simulations. The package functions and tests are unchanged since
that Windows check.

## Reverse dependencies

The CRAN package page lists no reverse dependencies.

On macOS R-devel r91109, R-hub could not install qpdf. A separate
runner passed the package tests, examples and vignette rebuild.
The PDF manual initially failed to build. With the TeX dependencies
installed, R CMD Rd2pdf succeeded on the same archive and R revision.
