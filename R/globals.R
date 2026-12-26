# Global variable bindings to avoid R CMD check NOTE
# (currently none needed)

#' @importFrom rlang `%||%`
NULL

# The version floors of DESCRIPTION, one entry per package that declares
# one, read by .spicy_require() (R/abort.R). R checks the floors of Imports
# at install time and never those of Suggests: this table is what enforces
# them when the package is used. test-abort.R fails when it and
# DESCRIPTION disagree. A floor that only one feature needs (glmmTMB's
# sandwich, .GLMMTMB_SANDWICH_MIN_VERSION) is passed at its call instead.
.SPICY_MIN_VERSIONS <- c(
  rlang = "1.1.0",
  sandwich = "3.1-2",
  AER = "1.2",
  betareg = "3.1",
  brms = "2.20",
  estimatr = "1.0.0",
  fixest = "0.12.0",
  flexsurv = "2.2",
  # ggplot2: the space argument of facet_wrap() and the nudge_y aesthetic
  # of position_nudge(), both of 4.0.0.
  ggplot2 = "4.0.0",
  # Every flextable and Word output: paginate() (0.9.1) and the
  # repeat_headers switch of opts_word (0.9.10).
  flextable = "0.9.10",
  geepack = "1.3.9",
  glmmTMB = "1.1.7",
  # insight: get_modelmatrix() of a brmsfit keeps the columns of an
  # interaction or a transformed term since 1.8.0 (measured 2026-12-17).
  insight = "1.8.0",
  lme4 = "1.1-35",
  lmerTest = "3.1-3",
  loo = "2.6",
  marginaleffects = "0.29.0",
  # mclogit: rebase() and the dispersion = methods of mblogit(), which the
  # table reads or refuses, came with 0.9 (its NEWS).
  mclogit = "0.9",
  merDeriv = "0.2.6",
  mgcv = "1.9",
  mlogit = "1.1",
  # vcov() returns the matrix of the fit (Kenward-Roger, Empirical) since
  # 0.3.16; before, always the asymptotic one, which spicy would have
  # labeled as the fit's choice.
  mmrm = "0.3.16",
  nlme = "3.1-160",
  ordinal = "2022.11",
  performance = "0.12.1",
  # plm: 2.6-6 fixed the model frame predict.plm() builds on a
  # pdata.frame (plm issue 67), which the AME of a panel model reaches.
  plm = "2.6-6",
  posterior = "1.5.0",
  pscl = "1.5",
  quantreg = "5.86",
  rms = "6.7",
  # lmrob() and glmrob(): the version run when their support was written
  # (2026-12-17). The NEWS of robustbase, which starts at 0.92-8, does not
  # date summary.lmrob()'s robust R-squared, the MT method of glmrob() or
  # the export of .Mpsi.tuning.default(), so no older floor is established.
  robustbase = "0.99-7",
  rstanarm = "2.21",
  sampleSelection = "1.2",
  survey = "4.5",
  survival = "3.5",
  testthat = "3.0.0",
  # Every spicy tinytable goes through .spicy_tt_bare() (R/tt_theme.R),
  # whose preparation and finalizing steps are tagged by output format,
  # the mechanism of style_tt(output = ) in 0.17.0.
  tinytable = "0.17.0",
  # The version run when its support was written (2026-12-26).
  VGAM = "1.1-15"
)
