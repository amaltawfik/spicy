# ==================================================
# 02_release_cran.R
# Full CRAN release workflow for the spicy package
#
# The day-J sequence. Decisions 49-52 (dev/decisions_amal_2026-08.md)
# froze the Title and the Description at 0.13.0. Cadence: one CRAN
# update a month at most (rule of 2026-11-18).
# ==================================================

library(devtools)
library(urlchecker)
library(tools)
library(usethis)
library(sessioninfo)

# 00 PREFLIGHT GUARDS -------
# - Local branch in sync:  git pull origin main
# - CI matrix green on the last push, read job by job. The R-devel job
#   is continue-on-error: the run shows green when that job fails (it
#   did on two pushes in a row on 2026-12-05).
#     gh run list --workflow=R-CMD-check.yaml --limit 1
#     gh run view <id> --json jobs --jq '.jobs[] | [.name, .conclusion] | @tsv'
# - Stan pair guard (register n.297): the machine runs the MATCHED
#   r-universe pair StanHeaders/rstan 2.39.0.9000. Do NOT let
#   update.packages() reinstall CRAN StanHeaders alone before CRAN
#   rstan reaches >= 2.39 (it would re-break every brms fixture).
#   Stan tests are local-only, so this gates nothing on CRAN itself.

# 01 DAY-J EDITS (one dedicated commit, BEFORE any check) -------
# a. Version: x.y.z.9000 -> the release number (kills the "large
#    components" NOTE). NEWS.md: the development heading takes the
#    number too.
usethis::use_version("minor")
# b. DESCRIPTION Title and Description are frozen (decisions 50 and
#    51): leave them, or sync R/spicy-package.R if one changes.
devtools::document()
# c. README.md prints the citation with the version:
devtools::build_readme()
# d. cran-comments.md: rewrite for the release (test environments,
#    check results, a short note on what changes). submit_cran() sends
#    the file as it is: no line that is not true yet.
# e. Spell check MUST run after the NEWS and DESCRIPTION edits -- new
#    words may need inst/WORDLIST additions:
devtools::spell_check()
# f. The codebook showcase of the site (pkgdown/assets/codebook/, not in
#    the tarball) is rebuilt when the output of code_book() changed
#    since the last release. Needs Quarto 1.7, pdftools and magick:
#      Rscript dev/make_codebook_showcase.R

# 02 LOCAL BARRIER (on the edited tree) -------
devtools::test() # expect FAIL 0 (run tools/run_suite.R for the CSV)
# Full check, three modes. (a) and (b) run the incoming checks (remote)
# and build the PDF manual; CLIPR_ALLOW = FALSE reproduces a machine
# without a clipboard. Expected verdict: 0 errors, 0 warnings, and at
# most the incoming NOTE.
#
# (a) Strict. devtools::check() sets NOT_CRAN = "true" by default, so
#     EVERY test runs, skip_on_cran() ones included. The Stan fixtures
#     have no cache under R CMD check and are sampled again: about two
#     hours in all. A fit that crashes R ends the tests with no summary
#     (2026-12-06, after an RcppEigen update), so run the Stan files
#     alone first, with a reporter that names each test:
#     devtools::test(filter = "_stan|stan_", reporter = "location")
withr::with_envvar(
  c(CLIPR_ALLOW = "FALSE"),
  devtools::check(remote = TRUE, manual = TRUE)
)
#
# (b) CRAN-faithful. skip_on_cran() tests are skipped, as on the CRAN
#     machines. NOT_CRAN must go through `env_vars`: check() overrides
#     any value set outside it (an outer NOT_CRAN = NA has no effect).
withr::with_envvar(
  c(CLIPR_ALLOW = "FALSE"),
  devtools::check(
    remote = TRUE, manual = TRUE,
    env_vars = c(NOT_CRAN = "false")
  )
)
#
# (c) Without the suggested packages, what CRAN's noSuggests flavor
#     sees. R hides every package outside Depends / Imports and their
#     own dependencies (testthat and the vignette builder stay). It
#     catches a suggested package used without a guard in an example or
#     a test, which (a) and (b) cannot see on a machine that has them
#     all. Expected verdict: 0 errors. R CMD check stops at the first
#     example that fails: read which step each error names, fix, and
#     run again until the examples of the last help page have run.
withr::with_envvar(
  c(CLIPR_ALLOW = "FALSE"),
  devtools::check(
    remote = FALSE, manual = FALSE,
    env_vars = c(NOT_CRAN = "false", "_R_CHECK_DEPENDS_ONLY_" = "true")
  )
)

# 03 QUALITY ASSURANCE -------
urlchecker::url_check() # Validate URLs
tools::package_dependencies(
  "spicy",
  reverse = TRUE
) # Check if other CRAN packages depend on spicy

# 04 WINDOWS CHECKS (WINBUILDER) -------
devtools::check_win_release() # Current stable R
devtools::check_win_devel() # Development version of R
# devtools::check_win_oldrelease() # Optional, backward compatibility

# R-hub was dropped on 2026-11-18 (the workflow rhub.yaml is gone). Its
# nosuggests container failed on its own setup (lme4 could not load) and
# that check runs here, as mode (c) above. Its atlas job passed two days
# before CRAN's MKL check failed on 0.14.0: an alternative BLAS is not
# checked before a submission, and CRAN's additional checks report it
# after. The r-hub container images run under Docker to reproduce one.

# 05 COMMIT + PUSH THE RELEASE STATE -------
# The day-J commit (bump + Title + Description + spicy-package.R +
# cran-comments) goes to main BEFORE submission, so the submitted
# tarball == the pushed tree, and CI re-validates the exact state.

# 06 CRAN SUBMISSION -------
devtools::release()
# or manually: https://cran.r-project.org/submit.html
# (confirm the incoming NOTE in the submission comment field).

# 07 AFTER ACCEPTANCE -------
# Immediately (standing rule):
#   git tag vX.Y.Z && git push origin vX.Y.Z
# then run dev/03_post_release.R
