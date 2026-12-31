# ---------------------------------------------------------------------------
# Supported-models registry for table_regression().
#
# ONE machine-readable source of truth (the registry data frame below) feeds:
#   * the exported accessor table_regression_models() (insight-style
#     supported_models() pattern -- the published list can never drift from
#     the code, unlike a hand-maintained Rd table);
#   * the capability table on its documentation page (rendered from the
#     registry at roxygen time via inline R);
#   * the pkgdown "Supported models" article.
#
# The documentation page is the overview of the supported classes; each
# model family has its own concept page (?table_regression_mixed, ...),
# with an Engines table rendered from the same registry and a Usage
# block rendered from the signature of table_regression().
# ---------------------------------------------------------------------------

# The AME cell of vglm() and vgam(), which one method reads.
.REG_AME_VGLM <- paste(
  "yes (no for a family without the table of its model;",
  "per category for an ordinal or multinomial one)"
)

# The registry. One row per supported engine call. Kept internal; exposed
# through table_regression_models().
.supported_models_registry <- function() {
  df <- rbind(
    c("Linear", "lm", "stats::lm()", "yes", "-", "-"),
    c(
      "Linear",
      "lm_robust",
      "estimatr::lm_robust()",
      "yes",
      "-",
      "-"
    ),
    c("Linear", "rlm", "MASS::rlm()", "yes", "-", "-"),
    c(
      "Linear",
      "lmrob",
      "robustbase::lmrob()",
      "yes",
      "-",
      "-"
    ),
    c("Linear", "ols", "rms::ols()", "yes", "-", "-"),
    c(
      "Generalized linear",
      "glm",
      "stats::glm()",
      "yes",
      "OR / IRR / RR / MR / HR (link)",
      "-"
    ),
    c(
      "Generalized linear",
      "negbin",
      "MASS::glm.nb()",
      "yes",
      "IRR",
      "-"
    ),
    c(
      "Generalized linear",
      "brglmFit",
      "stats::glm(method = brglm2::brglmFit)",
      "yes",
      "OR / IRR / RR / MR / HR (link)",
      "-"
    ),
    c(
      "Generalized linear",
      "logistf",
      "logistf::logistf()",
      "yes",
      "OR",
      "-"
    ),
    c(
      "Generalized linear",
      "flic",
      "logistf::flic()",
      "yes",
      "OR",
      "-"
    ),
    c(
      "Generalized linear",
      "flac",
      "logistf::flac()",
      "yes",
      "OR",
      "-"
    ),
    c(
      "Generalized linear",
      "glmrob",
      "robustbase::glmrob()",
      "yes (no for the BY and WBY methods)",
      "OR / IRR / MR (link)",
      "-"
    ),
    c("Generalized linear", "Glm", "rms::Glm()", "yes", "link-dependent", "-"),
    c(
      "Generalized linear",
      "lrm",
      "rms::lrm()",
      "yes (per category for an ordinal outcome)",
      "OR",
      paste0(.REG_BLOCK_THRESH, " (ordinal outcome)")
    ),
    c("Mixed effects", "lmerMod", "lme4::lmer()", "yes", "-", .REG_BLOCK_RE),
    c(
      "Mixed effects",
      "glmerMod",
      "lme4::glmer()",
      "yes",
      "OR / IRR (link)",
      .REG_BLOCK_RE
    ),
    c(
      "Mixed effects",
      "glmmTMB",
      "glmmTMB::glmmTMB()",
      "yes (no for the ordinal family or a REML fit)",
      "link-dependent (IRR for count families, OR for ordinal logit)",
      paste(
        c(
          .REG_BLOCK_RE,
          paste0(.REG_BLOCK_ZI, " (ziformula)"),
          paste0(
            .REG_BLOCK_HURDLE_ZERO,
            " for a zero-truncated family, ziGamma, lognormal or beta_family"
          ),
          paste0(.REG_BLOCK_DISP, " (dispformula)"),
          paste0(.REG_BLOCK_PREC, " (dispformula of beta_family)"),
          paste0(.REG_BLOCK_THRESH, " (ordinal family)"),
          paste0(
            .REG_BLOCKS_RE_PART,
            rep(
              c(
                " (random terms of ziformula)",
                " (random terms of dispformula)"
              ),
              each = 2L
            )
          )
        ),
        collapse = "; "
      )
    ),
    c("Mixed effects", "lme", "nlme::lme()", "yes", "-", .REG_BLOCK_RE),
    c("Mixed effects", "gls", "nlme::gls()", "yes", "-", "-"),
    c("Mixed effects", "mmrm", "mmrm::mmrm()", "yes", "-", "-"),
    c(
      "Population-averaged (GEE)",
      "geeglm",
      "geepack::geeglm()",
      "yes",
      "OR / IRR / RR / MR / HR (link)",
      "-"
    ),
    c(
      "Ordinal",
      "polr",
      "MASS::polr()",
      "per category",
      "OR (logit)",
      .REG_BLOCK_THRESH
    ),
    c(
      "Ordinal",
      "clm",
      "ordinal::clm()",
      "per category",
      "OR (logit)",
      paste(
        c(
          .REG_BLOCK_THRESH,
          paste0(.REG_BLOCK_NPO, " (nominal =)"),
          paste0(.REG_BLOCK_SCALE, " (scale =)")
        ),
        collapse = "; "
      )
    ),
    c(
      "Ordinal",
      "clmm",
      "ordinal::clmm()",
      "no",
      "OR (logit)",
      paste(c(.REG_BLOCK_THRESH, .REG_BLOCK_RE), collapse = "; ")
    ),
    c(
      "Multinomial",
      "multinom",
      "nnet::multinom()",
      "per outcome",
      "OR",
      "per-outcome blocks"
    ),
    c(
      "Multinomial",
      "mblogit",
      "mclogit::mblogit()",
      "per outcome",
      "OR",
      "per-outcome blocks"
    ),
    c(
      "Multinomial",
      "mlogit",
      "mlogit::mlogit()",
      "per alternative (no for a model other than the multinomial logit)",
      "OR (no for a nested, a heteroscedastic or a probit model)",
      paste0(
        "per-alternative rows; ",
        .REG_BLOCK_ERROR,
        " (nested, heteroscedastic or probit model); ",
        .REG_BLOCK_RCOEF,
        " (mixed logit)"
      )
    ),
    c(
      "Counts, two-part",
      "zeroinfl",
      "pscl::zeroinfl()",
      "yes (combined response)",
      "IRR (count) + OR (logit zero part)",
      .REG_BLOCK_ZI
    ),
    c(
      "Counts, two-part",
      "hurdle",
      "pscl::hurdle()",
      "yes (combined response)",
      "IRR (count) + OR (logit zero part)",
      .REG_BLOCK_HURDLE
    ),
    c("Survival", "coxph", "survival::coxph()", "RMST / risk diff", "HR", "-"),
    c(
      "Survival",
      "survreg",
      "survival::survreg()",
      "yes (median survival time) + RMST / risk diff",
      "TR (log-scale distributions)",
      "-"
    ),
    c("Survival", "cph", "rms::cph()", "RMST / risk diff", "HR", "-"),
    c(
      "Survival",
      "flexsurvreg",
      "flexsurv::flexsurvreg()",
      "RMST / risk diff",
      "TR / HR / OR (by distribution)",
      "-"
    ),
    c(
      "Instrumental variables",
      "ivreg",
      "ivreg::ivreg(), AER::ivreg()",
      "yes",
      "-",
      "-"
    ),
    c(
      "Instrumental variables",
      "rivreg",
      "ivreg::ivreg(method = \"M\"), ivreg::ivreg(method = \"MM\")",
      "yes",
      "-",
      "-"
    ),
    c(
      "Instrumental variables",
      "iv_robust",
      "estimatr::iv_robust()",
      "yes",
      "-",
      "-"
    ),
    c("Quantile", "rq", "quantreg::rq()", "yes", "-", "-"),
    c(
      "Panel, fixed effects",
      "fixest",
      "fixest::feols(), fixest::feglm(), fixest::fepois(), fixest::femlm(), fixest::fenegbin()",
      "yes (no for a GLM with fixed effects or an IV fit without exogenous regressor)",
      "OR / IRR (link)",
      "-"
    ),
    c(
      "Panel, fixed effects",
      "plm",
      "plm::plm()",
      "yes (no for an IV fit)",
      "-",
      paste0(.REG_BLOCK_RE, " (random-effects model)")
    ),
    c(
      "Tobit, selection",
      "tobit",
      "AER::tobit()",
      "yes (latent outcome)",
      "-",
      "-"
    ),
    c(
      "Tobit, selection",
      "selection",
      "sampleSelection::selection(), sampleSelection::heckit(), sampleSelection::treatReg()",
      "yes (no for a treatment-effects model or an outcome in intervals)",
      "-",
      .REG_BLOCK_ERROR
    ),
    c(
      "Additive",
      "gam",
      "mgcv::gam(), mgcv::bam()",
      "yes",
      "OR / IRR (link)",
      .REG_BLOCK_SMOOTH
    ),
    c(
      "Beta regression",
      "betareg",
      "betareg::betareg()",
      "yes",
      "OR (mean link); exp(B) for an extended support",
      paste0(.REG_BLOCK_PREC, " (y ~ x | z)")
    ),
    c(
      "Vector generalized linear",
      "vglm",
      "VGAM::vglm()",
      .REG_AME_VGLM,
      "OR / IRR / HR (named family); exp(B) for a log or logit predictor",
      paste(
        c(
          paste0(.REG_BLOCK_THRESH, " (ordinal family)"),
          paste0(.REG_BLOCK_NPO, " (effects not parallel)"),
          "one group of rows per linear predictor"
        ),
        collapse = "; "
      )
    ),
    c(
      "Vector generalized linear",
      "pvgam",
      "VGAM::vgam()",
      .REG_AME_VGLM,
      "as for vglm",
      .REG_BLOCK_SMOOTH
    ),
    c(
      "Nonlinear",
      "nls",
      "stats::nls()",
      "yes (no for the plinear algorithm)",
      "-",
      "-"
    ),
    c(
      "Survey-weighted",
      "svyglm",
      "survey::svyglm()",
      "yes (design-based)",
      "OR / IRR",
      "-"
    ),
    c(
      "Survey-weighted",
      "svyolr",
      "survey::svyolr()",
      "per category (design-based)",
      "OR (logit)",
      .REG_BLOCK_THRESH
    ),
    c(
      "Survey-weighted",
      "svycoxph",
      "survey::svycoxph()",
      "RMST / risk diff",
      "HR",
      "-"
    ),
    c(
      "Bayesian",
      "stanreg",
      "rstanarm::stan_glm(), rstanarm::stan_glmer()",
      "yes (draws)",
      "link-dependent",
      paste0(.REG_BLOCK_RE, " (if multilevel)")
    ),
    c(
      "Bayesian",
      "brmsfit",
      "brms::brm()",
      "yes (draws)",
      "link-dependent",
      paste0(.REG_BLOCK_RE, " (if multilevel)")
    )
  )
  out <- as.data.frame(df, stringsAsFactors = FALSE)
  names(out) <- c("family", "class", "engine", "ame", "exponentiate", "blocks")
  out$vcov <- unname(.REG_VCOV[out$class])
  out$df <- unname(.REG_DF[out$class])
  out$ame_re <- unname(.REG_AME_RE[out$class])
  out$vif <- unname(.REG_VIF[out$class]) == "yes"
  out$ci_method <- unname(.REG_CI_METHOD[out$class])
  out$standardized <- unname(.REG_STANDARDIZED[out$class])
  out$nested <- unname(.REG_NESTED[out$class])
  out$columns <- unname(.REG_COLUMNS[out$class])
  out$fit_stats_default <- unname(.REG_FIT_STATS_DEFAULT[out$class])
  out$fit_stats <- unname(.REG_FIT_STATS[out$class])
  stopifnot(
    !anyNA(out$vcov),
    !anyNA(out$df),
    !anyNA(out$ame_re),
    !anyNA(out$vif),
    !anyNA(out$ci_method),
    !anyNA(out$standardized),
    !anyNA(out$nested),
    !anyNA(out$columns),
    !anyNA(out$fit_stats_default),
    !anyNA(out$fit_stats)
  )
  out
}

# The tokens of a registry cell, in their order: the reader of the cells
# of fit statistics (`fit_stats_default`, `fit_stats`); the `vcov` cells
# are read by .reg_vcov_values(), which calls it. A cell is a
# comma-separated list; a parenthesis after an item gives the condition
# under which it holds, and its own commas do not split the cell.
# `conditional = FALSE` keeps the items without a condition. A range such
# as "HC0-HC5" gives every token of it.
.reg_cell_tokens <- function(cell, conditional = TRUE) {
  items <- trimws(strsplit(cell, ",(?![^()]*\\))", perl = TRUE)[[1L]])
  if (!conditional) {
    items <- items[!grepl("(", items, fixed = TRUE)]
  }
  items <- trimws(sub("\\s*\\(.*$", "", items))
  items <- items[nzchar(items)]
  unlist(lapply(items, function(s) {
    m <- regmatches(s, regexec("^([A-Z]+)([0-9])-([A-Z]+)([0-9])$", s))[[1L]]
    if (length(m) == 5L && identical(m[2L], m[4L])) {
      paste0(m[2L], seq(as.integer(m[3L]), as.integer(m[5L])))
    } else {
      s
    }
  }))
}

# The classes table_regression() pools over imputed data sets
# (R/regression_pool.R), by the leading class of the fit: those whose
# table is checked against mice::pool() in tests/testthat.
.REG_MI_CLASSES <- c(
  "lm",
  "glm",
  "negbin",
  "polr",
  "clm",
  "multinom",
  "mblogit",
  "coxph",
  "lmerMod",
  "lmerModLmerTest",
  "glmerMod"
)

# The `vcov` values each class accepts, one string per registry class:
# the column `vcov` of the registry, which the capability gate reads
# (.robust_vcov_support() in R/vcov.R, with the reasons of each cell).
# Each cell was checked on 2026-11-19 by
# fitting each class and calling table_regression() with every token of
# .VCOV_MODES.
#
# Convention of the parentheses: one that begins with "classical only"
# reduces the cell to `classical` for the fits on which the predicate of
# the class (.REG_VCOV_CLASSICAL_ONLY) is TRUE; one that begins with "no "
# names the values some fits of the class refuse (.REG_VCOV_FIT_REFUSED);
# any other parenthesis is a gloss of `classical`, saying what it stands
# for when the class carries its own variance. .reg_vcov_values() reads
# the cells.
.REG_VCOV <- c(
  lm = "classical, HC0-HC5, CR0-CR3, CR1S, bootstrap, jackknife",
  glm = "classical, HC0-HC5, CR0-CR3, bootstrap, jackknife",
  negbin = "classical, HC0-HC5, CR0-CR3, bootstrap, jackknife",
  brglmFit = "classical",
  logistf = "classical",
  flic = "classical",
  flac = "classical",
  rlm = "classical",
  lmrob = "classical",
  glmrob = "classical",
  nls = "classical",
  lm_robust = "classical (the fit's own)",
  iv_robust = "classical (the fit's own)",
  ivreg = "classical, HC0-HC5, CR0-CR3, CR1S (no HC2-HC5 for an AER::ivreg fit)",
  rivreg = "classical",
  tobit = "classical, CR0, CR1",
  rq = "classical (= nid), nid, iid, ker, rank, bootstrap",
  fixest = "classical (the fit's own)",
  plm = paste0(
    "classical, CR0-CR3, CR1S (classical only for a between model or a ",
    "model with random individual and time effects, no CR2 or CR3 for an ",
    "IV fit, no CR0, CR1, CR2 or CR3 for a weighted within fit)"
  ),
  lmerMod = paste0(
    "classical, CR0-CR3, kenward-roger (no kenward-roger for a fit by ML, ",
    "with weights or with a structured covariance)"
  ),
  glmerMod = "classical",
  glmmTMB = "classical, CR0, CR1 (classical only for REML or the ordinal family)",
  lme = "classical, CR0-CR3 (classical only with contrasts other than the session's)",
  gls = "classical",
  mmrm = "classical (the fit's own)",
  geeglm = "classical (the fit's own)",
  polr = "classical, HC0, CR0, CR1",
  clm = paste0(
    "classical, HC0, CR0, CR1 (classical only for the Aranda-Ordaz and ",
    "log-gamma links)"
  ),
  clmm = "classical",
  multinom = "classical, HC0, CR0, CR1",
  mblogit = "classical, HC0, CR0, CR1",
  mlogit = "classical, CR0, CR1",
  zeroinfl = "classical, CR0, CR1 (classical only for a negative-binomial part)",
  hurdle = "classical, CR0, CR1 (classical only for a negative-binomial part)",
  coxph = "classical, CR0",
  survreg = "classical, CR0, CR1",
  cph = "classical, CR0 (classical only without x = TRUE, y = TRUE)",
  flexsurvreg = "classical",
  svyglm = "classical (design-based)",
  svyolr = "classical (design-based)",
  svycoxph = "classical (design-based)",
  gam = paste0(
    "classical, CR0, CR1 (classical only for an mgcv extended family other ",
    "than nb)"
  ),
  betareg = "classical, CR0, CR1",
  selection = "classical",
  ols = "classical, CR0 (classical only without x = TRUE, y = TRUE)",
  lrm = "classical, CR0 (classical only without x = TRUE, y = TRUE)",
  Glm = "classical, CR0 (classical only without x = TRUE, y = TRUE)",
  stanreg = "classical (the posterior)",
  vglm = "classical, HC0, CR0, CR1",
  pvgam = "classical",
  brmsfit = "classical (the posterior)"
)

# The predicate of each "classical only" cell of .REG_VCOV: TRUE when the
# fit is in the state its parenthesis names. The computation of the
# variance calls the same functions.
.REG_VCOV_CLASSICAL_ONLY <- list(
  clm = function(fit) .clm_link_estimated(fit),
  glmmTMB = function(fit) .glmmTMB_no_sandwich(fit),
  lme = function(fit) .nlme_contrasts_differ(fit),
  zeroinfl = function(fit) .pscl_is_negbin(fit),
  hurdle = function(fit) .pscl_is_negbin(fit),
  cph = function(fit) .rms_lacks_xy(fit),
  ols = function(fit) .rms_lacks_xy(fit),
  lrm = function(fit) .rms_lacks_xy(fit),
  Glm = function(fit) .rms_lacks_xy(fit),
  gam = function(fit) .mgcv_no_sandwich(fit),
  plm = function(fit) !is.null(.plm_classical_only_reason(fit))
)

# The `vcov` values of a registry class: without `fit`, every value of its
# cell; with `fit`, the values that fit accepts (`classical` alone when
# the predicate of a "classical only" cell holds).
.reg_vcov_values <- function(class, fit = NULL) {
  only <- .REG_VCOV_CLASSICAL_ONLY[[class]]
  if (!is.null(fit) && !is.null(only) && isTRUE(only(fit))) {
    return("classical")
  }
  vals <- .reg_cell_tokens(.REG_VCOV[[class]])
  drop <- .REG_VCOV_FIT_REFUSED[[class]]
  if (!is.null(fit) && !is.null(drop)) {
    vals <- setdiff(vals, drop(fit))
  }
  vals
}

# The values of a class cell that some of its fits refuse while keeping
# the others, as a function of the fit: the parenthesis of the cell.
.REG_VCOV_FIT_REFUSED <- list(
  ivreg = function(fit) if (!.is_ivreg_pkg_fit(fit)) paste0("HC", 2:5),
  lmerMod = function(fit) {
    if (!is.null(.kr_refusal_reason(fit))) .KR_VCOV
  },
  plm = function(fit) {
    if (.plm_is_iv(fit)) {
      c("CR2", "CR3")
    } else if (
      !is.null(.plm_weights(fit)) && identical(.plm_model(fit), "within")
    ) {
      c("CR0", "CR1", "CR2", "CR3")
    }
  }
)

# The `df` values each class takes, one string per registry class: the
# column `df` of the registry, read by validate_df_arg() (R/regression_df.R).
# "none" is followed by the reason. A value holds under the condition of
# its parenthesis, a predicate of .REG_DF_CONDITIONS on the `vcov`, the
# resolved `cluster` of the call and the fit.
#
# "residual" is listed where the class or its software already tests on
# residual df, and for the classes mice::pool() gives them to (polr,
# multinom); for a mixed model it is n - rank(X), for a gam n - edf.
# "clusters" follows the `vcov` column: "vcov by clusters" for a class
# whose cell has a CR* value or a bootstrap or jackknife (by `cluster`),
# "fit by clusters" for a class whose fit carries its own clusters, never
# for a survey design. test-registry_df.R holds this equivalence for every
# class.
.REG_DF_OPEN <- "Inf, number, residual, clusters (vcov by clusters)"
.REG_DF_NO_RESIDUAL <- "Inf, number, clusters (vcov by clusters)"
.REG_DF_OWN <- "Inf, number, residual, clusters (fit by clusters)"
.REG_DF_NUMBER <- "Inf, number"
.REG_DF <- c(
  lm = .REG_DF_OPEN,
  glm = .REG_DF_OPEN,
  negbin = .REG_DF_OPEN,
  brglmFit = "Inf, number, residual",
  logistf = "none (the tests are those of the fit, profile tests without df)",
  flic = "none (the tests are those of the fit, profile tests without df)",
  flac = "none (the tests are those of the fit, profile tests without df)",
  rlm = .REG_DF_NUMBER,
  lmrob = "Inf, number, residual",
  glmrob = .REG_DF_NUMBER,
  nls = "Inf, number, residual",
  lm_robust = .REG_DF_OWN,
  iv_robust = .REG_DF_OWN,
  ivreg = .REG_DF_OPEN,
  rivreg = "Inf, number, residual",
  tobit = .REG_DF_NO_RESIDUAL,
  rq = paste(
    "Inf (vcov other than rank), number (vcov other than rank),",
    "residual (vcov other than rank), clusters (vcov by clusters)"
  ),
  fixest = .REG_DF_OWN,
  plm = .REG_DF_OPEN,
  lmerMod = .REG_DF_OPEN,
  glmerMod = "Inf, number, residual",
  glmmTMB = .REG_DF_OPEN,
  lme = .REG_DF_OPEN,
  gls = "Inf, number, residual",
  mmrm = .REG_DF_OWN,
  geeglm = "Inf, number, clusters (fit by clusters)",
  polr = .REG_DF_OPEN,
  clm = .REG_DF_OPEN,
  clmm = .REG_DF_NUMBER,
  multinom = .REG_DF_OPEN,
  mblogit = .REG_DF_NO_RESIDUAL,
  mlogit = .REG_DF_NO_RESIDUAL,
  zeroinfl = .REG_DF_NO_RESIDUAL,
  hurdle = .REG_DF_NO_RESIDUAL,
  coxph = .REG_DF_NO_RESIDUAL,
  survreg = .REG_DF_NO_RESIDUAL,
  cph = .REG_DF_NO_RESIDUAL,
  flexsurvreg = .REG_DF_NUMBER,
  svyglm = "Inf, number, residual",
  svyolr = .REG_DF_NUMBER,
  svycoxph = .REG_DF_NUMBER,
  gam = .REG_DF_OPEN,
  betareg = .REG_DF_NO_RESIDUAL,
  selection = "Inf, number, residual",
  ols = .REG_DF_OPEN,
  lrm = .REG_DF_NO_RESIDUAL,
  Glm = .REG_DF_OPEN,
  stanreg = "none (a posterior has no Wald test)",
  vglm = .REG_DF_NO_RESIDUAL,
  pvgam = .REG_DF_NUMBER,
  brmsfit = "none (a posterior has no Wald test)"
)

# Why a class does not list a value: one reason per value, and one for
# the survey designs, whose df are those of the design. Each says what to
# do. Read by the refusal of validate_df_arg().
.REG_DF_WHY <- list(
  residual = "This class has no residual df to test on: give the df as a number.",
  clusters = "This class has no variance computed by clusters, so G is unknown: give the df as a number.",
  survey = "The df of a survey design are those of the design, which the default already takes: give them as a number to set others.",
  none = "This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df."
)
.reg_df_why <- function(class, token) {
  if (!length(.reg_df_values(class))) {
    return(.REG_DF_WHY$none)
  }
  .REG_DF_WHY[[if (startsWith(class, "svy")) "survey" else token]]
}

# The predicate of each parenthesis of the cells, on the `vcov` and the
# resolved `cluster` of the call and on the fit; and what a refusal says
# when it does not hold ("vcov by clusters" has a message of its own).
.REG_DF_CONDITIONS <- list(
  "vcov by clusters" = function(vcov, cluster, fit = NULL) {
    # A panel model clusters on its individuals without `cluster`, a
    # glmmTMB fit with one grouping factor on its groups (2026-12-18).
    (!is.null(cluster) ||
      inherits(fit, "plm") ||
      (inherits(fit, "glmmTMB") &&
        length(.glmmTMB_df_cluster_groups(fit)) == 1L)) &&
      is.character(vcov) &&
      (startsWith(vcov, "CR") || vcov %in% c("bootstrap", "jackknife"))
  },
  "fit by clusters" = function(vcov, cluster, fit) {
    inherits(fit, "geeglm") ||
      isTRUE(fit$clustered) ||
      (inherits(fit, "mmrm") && .mmrm_is_empirical(fit)) ||
      (inherits(fit, "fixest") &&
        startsWith(
          attr(fixest::coeftable(fit), "vcov_type") %||% "",
          "Clustered"
        ))
  },
  "vcov other than rank" = function(vcov, cluster, fit) {
    !identical(vcov, "rank")
  }
)
.REG_DF_CONDITION_WHY <- list(
  # One reason per class whose fit may not be computed by clusters (a GEE
  # always is): each names the argument of its own fitting function.
  "fit by clusters" = list(
    lm_robust = c(
      "G, the number of clusters, is known when the fit computed its variance by clusters, with its `clusters` argument.",
      "Refit with `clusters = <variable>`, or give the df as a number."
    ),
    iv_robust = c(
      "G, the number of clusters, is known when the fit computed its variance by clusters, with its `clusters` argument.",
      "Refit with `clusters = <variable>`, or give the df as a number."
    ),
    fixest = c(
      "G, the number of clusters, is known when the fit computed its variance by clusters, with its `cluster` or `vcov` argument.",
      "Refit with `cluster = ~<variable>`, or give the df as a number."
    ),
    mmrm = c(
      "G, the number of subjects, is known when the fit computed an empirical variance by subject, with its `vcov` argument.",
      "Refit with `vcov = \"Empirical\"` (or one of its variants), or give the df as a number."
    )
  ),
  "vcov other than rank" = c(
    "`vcov = \"rank\"` gives rank-inversion intervals, without a standard error to test.",
    "Choose another `vcov` for this `rq` fit, or leave `df` at NULL for it."
  )
)

# The condition of a value in the cell of a class, NULL when it has none.
.reg_df_condition <- function(class, token) {
  items <- trimws(strsplit(.REG_DF[[class]], ",(?![^()]*\\))", perl = TRUE)[[
    1L
  ]])
  hit <- items[trimws(sub("\\s*\\(.*$", "", items)) == token]
  if (length(hit) && grepl("(", hit[1L], fixed = TRUE)) {
    sub("^[^(]*\\((.*)\\)$", "\\1", hit[1L])
  }
}

# The `df` values of a registry class, and the classes that take any.
.reg_df_values <- function(class) {
  setdiff(.reg_cell_tokens(.REG_DF[[class]]), "none")
}
.reg_df_classes <- function() {
  names(.REG_DF)[vapply(
    names(.REG_DF),
    function(cl) length(.reg_df_values(cl)) > 0L,
    logical(1)
  )]
}

# The `ame_re` values each class takes for a fit with random effects, its
# default first: the column `ame_re` of the registry, read by
# .ame_re_resolve() (R/regression_ame_marginal.R). "-" for a class
# without random effects, whose three quantities coincide. A value holds
# under the condition of its parenthesis, a predicate of
# .REG_AME_RE_CONDITIONS on the fit. A class without AME has "-" too.
.REG_AME_RE_MIXED <- "marginal, conditional, zero"
.REG_AME_RE <- c(
  lm = "-",
  glm = "-",
  negbin = "-",
  brglmFit = "-",
  logistf = "-",
  flic = "-",
  flac = "-",
  rlm = "-",
  lmrob = "-",
  glmrob = "-",
  nls = "-",
  lm_robust = "-",
  iv_robust = "-",
  ivreg = "-",
  rivreg = "-",
  tobit = "-",
  rq = "-",
  fixest = "-",
  plm = "-",
  lmerMod = .REG_AME_RE_MIXED,
  glmerMod = .REG_AME_RE_MIXED,
  glmmTMB = paste(
    "marginal (no zero-inflation, hurdle, truncated or ordered family and no",
    "smooth), conditional, zero (no smooth)"
  ),
  lme = .REG_AME_RE_MIXED,
  gls = "-",
  mmrm = "-",
  geeglm = "-",
  polr = "-",
  clm = "-",
  clmm = "-",
  multinom = "-",
  mblogit = "-",
  mlogit = "-",
  zeroinfl = "-",
  hurdle = "-",
  coxph = "-",
  survreg = "-",
  cph = "-",
  flexsurvreg = "-",
  svyglm = "-",
  svyolr = "-",
  svycoxph = "-",
  gam = "-",
  betareg = "-",
  selection = "-",
  ols = "-",
  lrm = "-",
  Glm = "-",
  stanreg = "conditional",
  vglm = "-",
  pvgam = "-",
  brmsfit = "conditional"
)

.REG_AME_RE_CONDITIONS <- list(
  "no zero-inflation, hurdle, truncated or ordered family and no smooth" = function(
    fit
  ) {
    fam <- stats::family(fit)$family
    !.glmmTMB_has_zi(fit) &&
      !startsWith(fam, "truncated_") &&
      !fam %in% c("ordbeta", "cumulative") &&
      !.glmmTMB_is_ordinal(fit) &&
      !any(.glmmTMB_smooths(fit))
  },
  # The predictions at zero leave out the curve with the random effects.
  "no smooth" = function(fit) !any(.glmmTMB_smooths(fit))
)

# The `ame_re` values of a registry class, and those `fit` takes.
.reg_ame_re_values <- function(class, fit = NULL) {
  cell <- .REG_AME_RE[[class]]
  items <- trimws(strsplit(cell, ",(?![^()]*\\))", perl = TRUE)[[1L]])
  vals <- trimws(sub("\\s*\\(.*$", "", items))
  if (!is.null(fit)) {
    cond <- ifelse(
      grepl("(", items, fixed = TRUE),
      sub("^[^(]*\\((.*)\\)$", "\\1", items),
      NA_character_
    )
    ok <- vapply(
      cond,
      function(k) is.na(k) || isTRUE(.REG_AME_RE_CONDITIONS[[k]](fit)),
      logical(1)
    )
    vals <- vals[ok]
  }
  setdiff(vals, "-")
}

# Whether each class has a variance inflation factor (`show_columns =
# "vif"`, R/regression_vif.R): "yes", or the reason it has none, which the
# refusal quotes. The column `vif` of the registry.
.REG_VIF_SURVEY <- "it is not computed for a survey design"
.REG_VIF_POSTERIOR <- "it is not computed from a posterior"
.REG_VIF_CATEGORY <- paste0(
  "a term has one set of coefficients per category, and no single value ",
  "is defined for it here"
)
.REG_VIF_PREDICTOR <- paste0(
  "a term can have one coefficient per linear predictor, and no single ",
  "value is defined for it here"
)
.REG_VIF <- c(
  lm = "yes",
  glm = "yes",
  negbin = "yes",
  brglmFit = "yes",
  logistf = "yes",
  flic = "yes",
  flac = "yes",
  rlm = "yes",
  lmrob = "yes",
  glmrob = "yes",
  nls = "its parameters are not the coefficients of predictors",
  lm_robust = "yes",
  iv_robust = "yes",
  ivreg = "yes",
  rivreg = "yes",
  tobit = "yes",
  rq = "yes",
  fixest = "yes",
  plm = "yes",
  lmerMod = "yes",
  glmerMod = "yes",
  glmmTMB = "yes",
  lme = "yes",
  gls = "yes",
  mmrm = "yes",
  geeglm = "yes",
  polr = "yes",
  clm = "yes",
  clmm = "yes",
  multinom = .REG_VIF_CATEGORY,
  mblogit = .REG_VIF_CATEGORY,
  mlogit = "a term can have one coefficient per alternative, and no single value is defined for it here",
  zeroinfl = "yes",
  hurdle = "yes",
  coxph = "yes",
  survreg = "yes",
  cph = "yes",
  flexsurvreg = "yes",
  svyglm = .REG_VIF_SURVEY,
  svyolr = .REG_VIF_SURVEY,
  svycoxph = .REG_VIF_SURVEY,
  gam = "the collinearity of smooth terms is their concurvity, which `mgcv::concurvity()` measures",
  betareg = "yes",
  selection = "yes",
  ols = "yes",
  lrm = "yes",
  Glm = "yes",
  stanreg = .REG_VIF_POSTERIOR,
  vglm = .REG_VIF_PREDICTOR,
  pvgam = .REG_VIF_PREDICTOR,
  brmsfit = .REG_VIF_POSTERIOR
)

# The classes with a VIF, as the first class of a fit, so that a subclass
# is not taken for its parent; an lmerTest fit is an lmerMod.
.vif_classes <- function() {
  c(names(.REG_VIF)[.REG_VIF == "yes"], "lmerModLmerTest")
}

# The `ci_method` values each class takes: the column `ci_method` of the
# registry. Read from the behavior on 2026-12-25, like the three columns
# below: every value on every fixture of helper-class-fixtures.R, held by
# test-registry_columns.R.
.REG_CI_METHOD_BOOT <- "wald, boot_percentile (vcov bootstrap)"
.REG_CI_METHOD <- c(
  lm = .REG_CI_METHOD_BOOT,
  glm = "wald, profile, boot_percentile (vcov bootstrap)",
  negbin = .REG_CI_METHOD_BOOT,
  brglmFit = "wald",
  logistf = "wald",
  flic = "wald",
  flac = "wald",
  rlm = "wald",
  lmrob = "wald",
  glmrob = "wald",
  nls = "wald",
  lm_robust = "wald",
  iv_robust = "wald",
  ivreg = "wald",
  rivreg = "wald",
  tobit = "wald",
  rq = .REG_CI_METHOD_BOOT,
  fixest = "wald",
  plm = "wald",
  lmerMod = "wald",
  glmerMod = "wald",
  glmmTMB = "wald",
  lme = "wald",
  gls = "wald",
  mmrm = "wald",
  geeglm = "wald",
  polr = "wald, profile",
  clm = "wald, profile",
  clmm = "wald",
  multinom = "wald",
  mblogit = "wald",
  mlogit = "wald",
  zeroinfl = "wald",
  hurdle = "wald",
  coxph = "wald",
  survreg = "wald",
  cph = "wald",
  flexsurvreg = "wald",
  svyglm = "wald",
  svyolr = "wald",
  svycoxph = "wald",
  gam = "wald",
  betareg = "wald",
  selection = "wald",
  ols = "wald",
  lrm = "wald",
  Glm = "wald",
  stanreg = "wald, hdi",
  vglm = "wald, profile",
  pvgam = "wald",
  brmsfit = "wald, hdi"
)

# The methods of `standardized` each class takes, `"none"` apart: the
# column `standardized` of the registry, "-" for a class that refuses
# them all. A mixed model takes every method and answers with the refit,
# with a warning.
.REG_STD_GLM <- "refit, posthoc, basic, smart, pseudo (binomial)"
.REG_STD_MIXED <- paste0(
  "refit, posthoc (replaced by refit), basic (replaced by refit), smart (replaced by refit), ",
  "pseudo (replaced by refit)"
)
.REG_STD_BAYES <- paste(
  "posthoc (fixed-effects fit), basic (fixed-effects fit),",
  "smart (fixed-effects fit)"
)
.REG_STANDARDIZED <- c(
  lm = "refit, posthoc, basic, smart",
  glm = .REG_STD_GLM,
  negbin = "refit, posthoc, basic, smart",
  brglmFit = .REG_STD_GLM,
  logistf = "-",
  flic = "-",
  flac = "-",
  rlm = "-",
  lmrob = "-",
  glmrob = "-",
  nls = "-",
  lm_robust = "-",
  iv_robust = "-",
  ivreg = "-",
  rivreg = "-",
  tobit = "-",
  rq = "-",
  fixest = "-",
  plm = "-",
  lmerMod = .REG_STD_MIXED,
  glmerMod = .REG_STD_MIXED,
  glmmTMB = paste0(
    "refit (not the ordinal family), ",
    "posthoc (replaced by refit, not the ordinal family), ",
    "basic (replaced by refit, not the ordinal family), ",
    "smart (replaced by refit, not the ordinal family), ",
    "pseudo (replaced by refit, not the ordinal family)"
  ),
  lme = .REG_STD_MIXED,
  gls = "-",
  mmrm = "-",
  geeglm = "-",
  polr = "-",
  clm = "-",
  clmm = "-",
  multinom = "-",
  mblogit = "-",
  mlogit = "-",
  zeroinfl = "-",
  hurdle = "-",
  coxph = "-",
  survreg = "-",
  cph = "-",
  flexsurvreg = "-",
  svyglm = "-",
  svyolr = "-",
  svycoxph = "-",
  gam = "-",
  betareg = "-",
  selection = "-",
  ols = "-",
  lrm = "-",
  Glm = "-",
  stanreg = .REG_STD_BAYES,
  vglm = "-",
  pvgam = "-",
  brmsfit = .REG_STD_BAYES
)

# Whether `nested = TRUE` compares two fits of the class: the column
# `nested` of the registry, "yes" or "-". The parenthesis gives the fits a
# "yes" is limited to.
.REG_NESTED_ML <- "yes (maximum likelihood)"
.REG_NESTED_REML <- "yes (maximum likelihood, or the same fixed effects)"
.REG_NESTED <- c(
  lm = "yes",
  glm = "yes",
  negbin = "yes",
  brglmFit = .REG_NESTED_ML,
  logistf = "-",
  flic = "-",
  flac = "-",
  rlm = "-",
  lmrob = "-",
  glmrob = "-",
  nls = "yes",
  lm_robust = "-",
  iv_robust = "-",
  ivreg = "-",
  rivreg = "-",
  tobit = "yes",
  rq = "yes",
  fixest = "yes (change rows empty for an IV fit without a robust variance)",
  plm = "-",
  lmerMod = "yes",
  glmerMod = "yes",
  glmmTMB = .REG_NESTED_REML,
  lme = .REG_NESTED_REML,
  gls = .REG_NESTED_REML,
  mmrm = paste0(
    "yes (model-based variance, by maximum likelihood or with the same ",
    "fixed effects)"
  ),
  geeglm = "-",
  polr = "yes",
  clm = "yes",
  clmm = "-",
  multinom = "yes",
  mblogit = "yes",
  mlogit = "yes",
  zeroinfl = "yes",
  hurdle = "yes",
  coxph = "yes",
  survreg = "yes",
  cph = "yes",
  flexsurvreg = "yes",
  svyglm = "-",
  svyolr = "-",
  svycoxph = "-",
  gam = "yes (change rows empty when the effective df grow by less than 1)",
  betareg = "yes",
  selection = .REG_NESTED_ML,
  ols = "yes",
  lrm = "yes",
  Glm = "yes",
  stanreg = "-",
  vglm = "yes (family with a log-likelihood)",
  pvgam = "-",
  brmsfit = "-"
)

# The tokens of `show_columns` every class accepts, in the order of the
# vocabulary: the column `columns` of the registry lists what a class
# accepts beyond them. The Wald tests ("t", "p", "p_adj") are in the cell
# of every class but the Bayesian ones.
.REG_COLUMNS_BASE <- c("b", "se", "ci")

# The tokens left out of the column because the table decides them, not
# the class: the imputed data, a screen of table_regression_uv().
.REG_COLUMNS_INPUT <- c("fmi", "n", "r2", "adj_r2")

# The tokens of the column by theme, in the order of the entry
# `show_columns` of ?table_regression: the lines of a family page
# (.render_family_arg()).
.REG_COLUMN_THEMES <- list(
  "Coefficient" = c("beta", "t", "p", "p_adj", "df"),
  "Marginal effects" = c("ame", "ame_se", "ame_ci", "ame_p", "ame_df"),
  "Test of each term" = c("partial_f", "partial_chi2", "partial_p"),
  "Effect size of each term" = c(
    "partial_f2",
    "partial_f2_ci",
    "partial_eta2",
    "partial_eta2_ci",
    "partial_omega2",
    "partial_omega2_ci"
  ),
  "Collinearity" = "vif",
  "Sample" = "n_events",
  "Survival estimands" = c(
    "rmst",
    "rmst_se",
    "rmst_ci",
    "rmst_p",
    "risk_diff",
    "risk_diff_se",
    "risk_diff_ci",
    "risk_diff_p"
  ),
  "Bayesian" = c("pd", "rhat", "ess_bulk", "ess_tail", "mcse")
)

# One cell of the column: tokens and theme names as character strings, a
# named one holding under the condition of its value: `c(df = "feols")`.
.reg_columns_cell <- function(...) {
  x <- c(...)
  nm <- names(x) %||% rep("", length(x))
  item <- ifelse(nzchar(nm), nm, x)
  cond <- ifelse(nzchar(nm), paste0(" (", x, ")"), "")
  paste0(
    unlist(Map(
      function(i, k) paste0(.REG_COLUMN_THEMES[[i]] %||% i, k),
      item,
      cond
    )),
    collapse = ", "
  )
}
.REG_COL_WALD <- c("t", "p", "p_adj")
.REG_COL_CLUSTERS <- "estimated dispersion, or vcov CR0 to CR3"
.REG_COL_LMER <- "lmerTest fit, or vcov CR0 to CR3 or kenward-roger"

# The tokens of `show_columns` each class accepts beyond .REG_COLUMNS_BASE,
# one string per registry class: the column `columns` of the registry. A
# token is listed when its column gets a value for some fit of the class,
# with the argument it goes with (`standardized` for "beta", `p_adjust`,
# `tau`, `at_time`) and the default `df`. A parenthesis gives the fits, or
# the `vcov`, it is limited to; it says why a fixture of the class refuses
# the token or leaves its cells empty (test-registry_columns.R). "df" and
# "ame_df" are those of the class's own tests: a `df` given in the call
# fills them for every class whose `df` cell has a number.
.REG_COLUMNS <- local({
  cell <- .reg_columns_cell
  wald <- .REG_COL_WALD
  ame <- c("ame", "ame_se", "ame_ci", "ame_p")
  if_ame <- function(cond) stats::setNames(rep(cond, 4L), ame)
  # Tests on t with their df, whatever the fit.
  t_class <- cell(wald, "df", ame, "ame_df", "vif")
  z_class <- cell(wald, ame, "vif")
  term_chi2 <- c("partial_chi2", "partial_p")
  binomial <- c(n_events = "binomial")
  c(
    lm = cell(
      "beta",
      wald,
      "df",
      "Marginal effects",
      "partial_f",
      "partial_p",
      "Effect size of each term",
      "vif"
    ),
    glm = cell(
      "beta",
      wald,
      c(df = .REG_COL_CLUSTERS),
      ame,
      c(
        ame_df = .REG_COL_CLUSTERS,
        partial_f = "estimated dispersion",
        partial_chi2 = "fixed dispersion"
      ),
      "partial_p",
      "vif",
      binomial
    ),
    negbin = cell(
      "beta",
      wald,
      c(df = "vcov CR0 to CR3"),
      ame,
      c(ame_df = "vcov CR0 to CR3"),
      term_chi2,
      "vif"
    ),
    brglmFit = cell(
      "beta",
      wald,
      ame,
      c(partial_f = "estimated dispersion, maximum likelihood"),
      term_chi2,
      "vif",
      binomial
    ),
    logistf = cell(
      wald,
      c(df = "profile tests"),
      ame,
      term_chi2,
      "vif"
    ),
    flic = cell(wald, "df", ame, "vif"),
    flac = cell(wald, "df", ame, "vif"),
    rlm = z_class,
    lmrob = t_class,
    glmrob = cell(wald, if_ame("not the BY and WBY methods"), "vif"),
    nls = cell(
      wald,
      "df",
      if_ame("not the plinear algorithm"),
      c(ame_df = "not the plinear algorithm")
    ),
    lm_robust = t_class,
    iv_robust = t_class,
    ivreg = t_class,
    rivreg = t_class,
    tobit = cell(wald, ame, term_chi2, "vif"),
    rq = cell(
      wald,
      c(df = "vcov other than bootstrap or rank"),
      if_ame("vcov other than rank"),
      c(ame_df = "vcov other than bootstrap or rank"),
      "vif"
    ),
    fixest = cell(
      wald,
      c(df = "feols"),
      if_ame(paste0(
        "not a GLM with fixed effects, nor an IV fit without exogenous ",
        "regressor"
      )),
      c(ame_df = "feols, not IV without exogenous regressor"),
      "vif"
    ),
    plm = cell(
      wald,
      c(df = "not random, not IV"),
      if_ame("not IV"),
      c(ame_df = "not random, not IV"),
      "vif"
    ),
    lmerMod = cell(
      "beta",
      wald,
      c(df = .REG_COL_LMER),
      ame,
      c(ame_df = .REG_COL_LMER, partial_f = "vcov kenward-roger"),
      term_chi2,
      "vif"
    ),
    glmerMod = cell("beta", wald, ame, term_chi2, "vif", binomial),
    glmmTMB = cell(
      c(beta = "not the ordinal family"),
      wald,
      if_ame("not the ordinal family or a REML fit"),
      term_chi2,
      "vif",
      binomial
    ),
    lme = cell("beta", wald, "df", "Marginal effects", term_chi2, "vif"),
    gls = t_class,
    mmrm = cell(wald, "df", "Marginal effects", term_chi2, "vif"),
    geeglm = cell(wald, ame, "vif", binomial),
    polr = cell(wald, ame, term_chi2, "vif"),
    clm = z_class,
    clmm = cell(wald, "vif"),
    multinom = cell(wald, ame),
    mblogit = cell(wald, ame),
    mlogit = cell(wald, if_ame("multinomial logit alone")),
    zeroinfl = z_class,
    hurdle = z_class,
    coxph = cell(
      wald,
      term_chi2,
      "vif",
      c(
        n_events = "right-censored without entry time",
        "Survival estimands" = "right-censored without entry time"
      )
    ),
    survreg = cell(
      wald,
      ame,
      term_chi2,
      "vif",
      c("Survival estimands" = "no strata")
    ),
    cph = cell(
      wald,
      "vif",
      c("Survival estimands" = "right-censored without entry time")
    ),
    flexsurvreg = cell(
      wald,
      "vif",
      c("Survival estimands" = "right-censored without entry time")
    ),
    svyglm = cell(wald, "df", "Marginal effects"),
    svyolr = cell(wald, "df", "Marginal effects"),
    svycoxph = cell(
      wald,
      "df",
      "n_events",
      c("Survival estimands" = "right-censored without entry time")
    ),
    gam = cell(
      wald,
      c(df = "estimated dispersion"),
      ame,
      c(ame_df = "estimated dispersion")
    ),
    betareg = z_class,
    selection = cell(
      wald,
      "df",
      if_ame("not a treatment-effects model or an outcome in intervals"),
      c(
        ame_df = "not a treatment-effects model or an outcome in intervals",
        vif = "maximum likelihood"
      )
    ),
    ols = t_class,
    lrm = z_class,
    Glm = z_class,
    vglm = cell(wald, if_ame("family with the table of its model")),
    pvgam = cell(wald, if_ame("family with the table of its model")),
    stanreg = cell(
      c(beta = "fixed-effects fit"),
      "ame",
      "ame_se",
      "ame_ci",
      "Bayesian"
    ),
    brmsfit = cell(
      c(beta = "fixed-effects fit"),
      "ame",
      "ame_se",
      "ame_ci",
      "Bayesian"
    )
  )
})

# The fit statistics of a one-model table, one string per registry class:
# the columns `fit_stats_default` (the rows the default
# `show_fit_stats = NULL` shows, in their order) and `fit_stats` (the
# tokens that give a row when named in `show_fit_stats`, in the order of
# the vocabulary; the change tokens, which need `nested = TRUE`, are left
# out). Read from the behavior on 2026-11-19: one light fit per class and
# the variants of tests/testthat/helper-class-fixtures.R, every token of
# the vocabulary. A parenthesis gives the fits a token is limited to; its
# text is the key of a predicate of .REG_FIT_STATS_CONDITIONS, and
# tests/testthat/test-fit_stats_requested_rows.R holds each predicate to
# the rows of the fixtures.
.REG_FIT_STATS_DEFAULT <- c(
  lm = "nobs, r2, adj_r2",
  glm = paste(
    "nobs, pseudo_r2_tjur (binomial logit, binary outcome),",
    "pseudo_r2_mcfadden (binomial, Poisson), r2_deviance (Gaussian, Gamma),",
    "aic (not quasi)"
  ),
  negbin = "nobs, theta, pseudo_r2_mcfadden, aic",
  brglmFit = paste(
    "nobs,",
    "pseudo_r2_tjur (binomial logit, binary outcome, maximum likelihood),",
    "pseudo_r2_mcfadden (binomial or Poisson, maximum likelihood),",
    "r2_deviance (Gaussian, Gamma, maximum likelihood),",
    "aic (maximum likelihood)"
  ),
  logistf = "nobs",
  flic = "nobs",
  flac = "nobs",
  rlm = "nobs",
  lmrob = "nobs, r2_robust, adj_r2_robust",
  glmrob = "nobs",
  nls = "nobs, aic",
  lm_robust = "fixed_effects (with fixed_effects =), nobs, r2, adj_r2",
  iv_robust = "fixed_effects (with fixed_effects =), nobs",
  ivreg = "nobs",
  rivreg = "nobs",
  tobit = "nobs, sigma (Gaussian), aic",
  rq = "nobs, aic",
  fixest = paste(
    "fixed_effects (with fixed effects), nobs, theta (negative binomial),",
    "r2 (feols, not IV),",
    "within_r2 (feols with fixed effects, not IV),",
    "pseudo_r2_mcfadden (binomial, Poisson, negative binomial),",
    "r2_deviance (Gaussian, Gamma), aic (not IV)"
  ),
  plm = paste(
    "fixed_effects (within), nobs, n_groups,",
    "r2 (pooling, fd or between, not IV),",
    "adj_r2 (pooling, fd or between, not IV),",
    "within_r2 (within, not IV), overall_r2 (random, not IV),",
    "icc (random, one-way, not IV)"
  ),
  lmerMod = "nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic",
  glmerMod = paste(
    "nobs, n_groups, theta (negative binomial),",
    "icc (binomial or Poisson family), r2_marginal, r2_conditional, aic, bic"
  ),
  glmmTMB = paste(
    "nobs, n_groups (with a random effect),",
    "theta (NB2 family, no dispersion formula),",
    "delta (NB1 family, no dispersion formula),",
    "phi (beta family, no dispersion formula),",
    "icc (with a random effect in the conditional part, Gaussian, binomial",
    "or Poisson family, no zero-inflation or dispersion formula),",
    "r2_marginal (with a random effect in the conditional part, no ordinal",
    "or beta family, no variable in the dispersion formula, zero-inflation",
    "with a log link only),",
    "r2_conditional (with a random effect in the conditional part, no",
    "ordinal or beta family, no dispersion formula, zero-inflation with a",
    "log link only), aic, bic"
  ),
  lme = "nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic",
  gls = "nobs, aic",
  mmrm = "nobs, n_groups, aic, bic",
  polr = "nobs, pseudo_r2_mcfadden, aic",
  clm = "nobs, pseudo_r2_mcfadden, aic",
  clmm = "nobs, n_groups, aic, bic",
  multinom = "nobs, pseudo_r2_mcfadden, aic",
  mblogit = "nobs, pseudo_r2_mcfadden, aic",
  mlogit = "nobs, aic",
  zeroinfl = "nobs, theta (negative binomial), aic",
  hurdle = "nobs, theta (negative binomial), aic",
  coxph = "nobs, n_events, aic",
  survreg = "nobs, aic",
  cph = "nobs, n_events, aic",
  flexsurvreg = "nobs, aic",
  svyglm = "nobs, weighted_nobs, aic",
  svyolr = "nobs, weighted_nobs",
  svycoxph = "nobs, weighted_nobs, n_events",
  geeglm = "nobs, n_groups, max_cluster_size",
  gam = paste(
    "nobs, theta (nb()), phi (betar()),",
    "pseudo_r2_tjur (binomial logit, binary outcome),",
    "pseudo_r2_mcfadden (binomial, Poisson, negative binomial),",
    "r2_deviance (Gaussian, Gamma, Tweedie), aic (not quasi)"
  ),
  betareg = paste(
    "nobs, phi (constant precision), nu (extended support, estimated), aic"
  ),
  selection = "nobs, aic",
  ols = "nobs, r2",
  lrm = paste(
    "nobs, pseudo_r2_tjur (binary outcome), pseudo_r2_mcfadden, aic"
  ),
  Glm = paste(
    "nobs, pseudo_r2_tjur (binomial logit, binary outcome),",
    "pseudo_r2_mcfadden (binomial, Poisson), r2_deviance (Gaussian, Gamma),",
    "aic"
  ),
  stanreg = "nobs, r2_bayes",
  vglm = paste(
    "nobs, theta (negative binomial), phi (beta-binomial), sigma (tobit),",
    "pseudo_r2_mcfadden (named family, not tobit), aic"
  ),
  pvgam = paste(
    "nobs, theta (negative binomial), phi (beta-binomial), sigma (tobit)"
  ),
  brmsfit = "nobs, r2_bayes"
)

.REG_FIT_STATS <- c(
  lm = paste(
    "nobs, weighted_nobs (weighted fit), r2, adj_r2, omega2, sigma, rmse,",
    "f2, aic, aicc, bic, deviance, log_lik"
  ),
  glm = paste(
    "nobs, pseudo_r2_mcfadden (binomial, Poisson),",
    "pseudo_r2_nagelkerke (binomial, Poisson), pseudo_r2_tjur (binomial),",
    "r2_deviance (not binomial), sigma, rmse, aic (not quasi),",
    "aicc (not quasi), bic (not quasi), deviance, log_lik (not quasi)"
  ),
  negbin = paste(
    "nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, r2_deviance, theta,",
    "alpha, rmse, aic, aicc, bic, deviance, log_lik"
  ),
  brglmFit = paste(
    "nobs, pseudo_r2_mcfadden (binomial or Poisson, maximum likelihood),",
    "pseudo_r2_nagelkerke (binomial or Poisson, maximum likelihood),",
    "pseudo_r2_tjur (binomial),",
    "r2_deviance (not binomial, maximum likelihood), sigma, rmse,",
    "aic (maximum likelihood), aicc (maximum likelihood),",
    "bic (maximum likelihood), deviance (maximum likelihood),",
    "log_lik (maximum likelihood)"
  ),
  logistf = "nobs, pseudo_r2_tjur",
  flic = "nobs, pseudo_r2_tjur",
  flac = "nobs, pseudo_r2_tjur",
  rlm = "nobs, sigma",
  lmrob = "nobs, r2_robust, adj_r2_robust, sigma, n_outliers",
  glmrob = "nobs",
  nls = "nobs, sigma, aic, aicc, bic, deviance, log_lik",
  lm_robust = paste(
    "nobs, r2, adj_r2, fixed_effects (with fixed_effects =),",
    "within_r2 (with fixed_effects =), n_groups (with fixed_effects =),",
    "sigma"
  ),
  iv_robust = paste(
    "nobs, r2, adj_r2, fixed_effects (with fixed_effects =),",
    "within_r2 (with fixed_effects =), n_groups (with fixed_effects =),",
    "sigma"
  ),
  ivreg = "nobs, r2, adj_r2, sigma",
  rivreg = "nobs, r2, adj_r2, sigma",
  tobit = "nobs, sigma, aic, aicc, bic, log_lik",
  rq = "nobs, aic, aicc, log_lik",
  fixest = paste(
    "nobs, r2 (feols), adj_r2 (feols),",
    "pseudo_r2_mcfadden (binomial, Poisson, negative binomial),",
    "r2_deviance (Gaussian, Gamma),",
    "theta (negative binomial), alpha (negative binomial),",
    "fixed_effects (with fixed effects),",
    "within_r2 (feols with fixed effects), n_groups (with fixed effects),",
    "sigma (not negative binomial), aic (not IV), aicc (not IV),",
    "bic (not IV), deviance, log_lik (not IV)"
  ),
  plm = paste(
    "nobs, r2 (not random, not IV), adj_r2 (pooling, fd or between, not IV),",
    "fixed_effects (within), within_r2 (within or random or between, not IV),",
    "between_r2 (within or random or between, unweighted),",
    "overall_r2 (within or random or between, unweighted), n_groups,",
    "icc (random, one-way), sigma"
  ),
  lmerMod = paste(
    "nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc,",
    "bic, deviance, log_lik"
  ),
  glmerMod = paste(
    "nobs, theta (negative binomial), alpha (negative binomial),",
    "r2_marginal, r2_conditional, n_groups, icc (binomial or Poisson family),",
    "sigma (not negative binomial), aic, aicc, bic, deviance, log_lik"
  ),
  glmmTMB = paste(
    "nobs, theta (NB2 family, no dispersion formula),",
    "alpha (NB2 family, no dispersion formula),",
    "delta (NB1 family, no dispersion formula),",
    "phi (beta family, no dispersion formula),",
    "r2_marginal (with a random effect in the conditional part, no ordinal",
    "or beta family, no variable in the dispersion formula, zero-inflation",
    "with a log link only),",
    "r2_conditional (with a random effect in the conditional part, no",
    "ordinal or beta family, no dispersion formula, zero-inflation with a",
    "log link only),",
    "n_groups (with a random effect),",
    "icc (with a random effect in the conditional part, Gaussian, binomial",
    "or Poisson family, no zero-inflation or dispersion formula),",
    "sigma (Gaussian, Gamma, Poisson, binomial or Tweedie family, no",
    "dispersion formula), aic, aicc, bic,",
    "deviance (no ordinal, truncated or beta family), log_lik"
  ),
  lme = paste(
    "nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc,",
    "bic, log_lik"
  ),
  gls = "nobs, sigma, aic, aicc, bic, log_lik",
  mmrm = "nobs, n_groups, aic, aicc, bic, deviance, log_lik",
  polr = paste(
    "nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic,",
    "deviance, log_lik"
  ),
  clm = paste(
    "nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic,",
    "log_lik"
  ),
  clmm = "nobs, n_groups, aic, aicc, bic, deviance, log_lik",
  multinom = paste(
    "nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic,",
    "deviance, log_lik"
  ),
  mblogit = paste(
    "nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic,",
    "deviance, log_lik"
  ),
  mlogit = "nobs, aic, aicc, bic, log_lik",
  zeroinfl = paste(
    "nobs, theta (negative binomial), alpha (negative binomial), aic, aicc,",
    "bic, log_lik"
  ),
  hurdle = paste(
    "nobs, theta (negative binomial), alpha (negative binomial), aic, aicc,",
    "bic, log_lik"
  ),
  coxph = "nobs, n_events, aic, aicc, bic, log_lik, concordance",
  survreg = "nobs, sigma (no strata), aic, aicc, bic, log_lik",
  cph = "nobs, n_events, aic, aicc, bic, log_lik",
  flexsurvreg = "nobs, aic, aicc, bic, log_lik",
  svyglm = "nobs, weighted_nobs, aic, eff_p",
  svyolr = "nobs, weighted_nobs",
  svycoxph = "nobs, weighted_nobs, n_events, concordance",
  geeglm = "nobs, qic, qicu, scale, max_cluster_size, n_groups",
  gam = paste(
    "nobs, adj_r2,",
    "pseudo_r2_mcfadden (binomial, Poisson, negative binomial),",
    "pseudo_r2_nagelkerke (binomial, Poisson, negative binomial),",
    "pseudo_r2_tjur (binomial),",
    "r2_deviance (nb() or tw() or a glm family other than binomial),",
    "theta (nb()),",
    "alpha (nb()), phi (betar()), sigma (glm family or tw()), aic, aicc,",
    "bic, deviance, log_lik"
  ),
  betareg = paste(
    "nobs, pseudo_r2_ferrari (no extended support), phi,",
    "nu (extended support, estimated), aic, aicc, bic, log_lik"
  ),
  selection = "nobs, aic, aicc, bic, log_lik",
  ols = "nobs, r2, sigma, aic, aicc, bic, deviance, log_lik",
  lrm = paste(
    "nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke,",
    "pseudo_r2_tjur (binary outcome), aic, aicc, bic, deviance, log_lik"
  ),
  Glm = paste(
    "nobs, pseudo_r2_mcfadden (binomial, Poisson),",
    "pseudo_r2_nagelkerke (binomial, Poisson), pseudo_r2_tjur (binomial),",
    "r2_deviance (not binomial), aic, aicc, bic, deviance, log_lik"
  ),
  stanreg = "nobs, r2_bayes, elpd_loo, looic, waic",
  vglm = paste(
    "nobs, weighted_nobs (weighted fit),",
    "pseudo_r2_mcfadden (named family, not tobit),",
    "pseudo_r2_nagelkerke (named family, not tobit),",
    "sigma (tobit), theta (negative binomial),",
    "alpha (negative binomial), phi (beta-binomial),",
    "aic, aicc, bic, deviance (family with a deviance), log_lik"
  ),
  pvgam = paste(
    "nobs, weighted_nobs (weighted fit), sigma (tobit),",
    "theta (negative binomial), alpha (negative binomial),",
    "phi (beta-binomial), deviance (family with a deviance), log_lik"
  ),
  brmsfit = "nobs, r2_bayes, elpd_loo, looic, waic"
)

# The predicate of each condition of the cells of fit statistics: the text
# of a parenthesis of .REG_FIT_STATS_DEFAULT or .REG_FIT_STATS, and a
# function of the fit, TRUE when the fit meets it. A predicate calls the
# function the frame or the validation reads the property with; the same
# text holds for every class whose cell writes it. .reg_offers() reads
# them.
.REG_FIT_STATS_CONDITIONS <- list(
  "named family, not tobit" = function(fit) .vglm_has_pseudo_r2(fit),
  "tobit" = function(fit) .vglm_family_in(fit, "tobit"),
  "beta-binomial" = function(fit) .vglm_family_in(fit, "betabinomial"),
  "family with a deviance" = function(fit) {
    !is.null(stats::deviance(fit))
  },
  "weighted fit" = function(fit) .has_real_weights(stats::weights(fit)),
  "not quasi" = function(fit) has_usable_loglik(fit),
  "binomial" = function(fit) {
    identical(.glm_r2_kind(.reg_glm_twin(fit)), "binomial")
  },
  "binary outcome" = function(fit) length(.lrm_levels(fit)) == 2L,
  "binomial, Poisson" = function(fit) {
    .glm_r2_kind(.reg_glm_twin(fit)) %in% c("binomial", "count")
  },
  "binomial, Poisson, negative binomial" = function(fit) {
    .glm_r2_kind(.reg_glm_twin(fit)) %in% c("binomial", "count")
  },
  "binomial logit, binary outcome" = function(fit) {
    "pseudo_r2_tjur" %in% .glm_default_r2_kind(fit)
  },
  "Gaussian, Gamma" = function(fit) {
    "r2_deviance" %in% .glm_default_r2_kind(fit)
  },
  "Gaussian, Gamma, Tweedie" = function(fit) {
    "r2_deviance" %in% .glm_default_r2_kind(fit)
  },
  "not binomial" = function(fit) .glm_carries_r2_deviance(fit),
  # brglmFit: the statistics of a likelihood, for `type = "ML"` alone
  # (R/regression_frame_brglm2.R).
  "maximum likelihood" = function(fit) !.is_bias_reduced(fit),
  "binomial or Poisson, maximum likelihood" = function(fit) {
    !.is_bias_reduced(fit) &&
      .glm_r2_kind(fit) %in% c("binomial", "count")
  },
  "not binomial, maximum likelihood" = function(fit) {
    !.is_bias_reduced(fit) && .glm_carries_r2_deviance(fit)
  },
  "binomial logit, binary outcome, maximum likelihood" = function(fit) {
    !.is_bias_reduced(fit) && "pseudo_r2_tjur" %in% .glm_default_r2_kind(fit)
  },
  "Gaussian, Gamma, maximum likelihood" = function(fit) {
    !.is_bias_reduced(fit) && "r2_deviance" %in% .glm_default_r2_kind(fit)
  },
  "nb() or tw() or a glm family other than binomial" = function(fit) {
    .glm_carries_r2_deviance(fit)
  },
  "with fixed_effects =" = function(fit) absorbs_fixed_effects(fit),
  "with fixed effects" = function(fit) .fixest_has_fe(fit),
  "feols" = function(fit) is.null(fit$family),
  "feols, not IV" = function(fit) {
    is.null(fit$family) && !.fixest_is_iv_second_stage(fit)
  },
  "feols with fixed effects" = function(fit) {
    is.null(fit$family) && .fixest_has_fe(fit)
  },
  "feols with fixed effects, not IV" = function(fit) {
    is.null(fit$family) &&
      .fixest_has_fe(fit) &&
      !.fixest_is_iv_second_stage(fit)
  },
  "not IV" = function(fit) !.fixest_is_iv_second_stage(fit),
  # plm: the estimator (`model`), its effects and its instruments
  # (R/regression_frame_plm.R).
  "within" = function(fit) identical(.plm_model(fit), "within"),
  "pooling, fd or between, not IV" = function(fit) {
    .plm_model(fit) %in% c("pooling", "fd", "between") && !.plm_is_iv(fit)
  },
  "within, not IV" = function(fit) {
    identical(.plm_model(fit), "within") && !.plm_is_iv(fit)
  },
  "random, not IV" = function(fit) {
    identical(.plm_model(fit), "random") && !.plm_is_iv(fit)
  },
  "random, one-way" = function(fit) {
    identical(.plm_model(fit), "random") &&
      !identical(.plm_effect(fit), "twoways")
  },
  "random, one-way, not IV" = function(fit) {
    identical(.plm_model(fit), "random") &&
      !identical(.plm_effect(fit), "twoways") &&
      !.plm_is_iv(fit)
  },
  "not random, not IV" = function(fit) {
    !identical(.plm_model(fit), "random") && !.plm_is_iv(fit)
  },
  "within or random or between, not IV" = function(fit) {
    .plm_model(fit) %in% c("within", "random", "between") && !.plm_is_iv(fit)
  },
  # Stata's between and overall R-squared have no reference under weights
  # (.plm_fit_stats()).
  "within or random or between, unweighted" = function(fit) {
    .plm_model(fit) %in%
      c("within", "random", "between") &&
      is.null(.plm_weights(fit))
  },
  "negative binomial" = function(fit) .is_nb2_fit(fit),
  "not negative binomial" = function(fit) !.is_nb2_fit(fit),
  "nb()" = function(fit) .is_nb2_fit(fit),
  "betar()" = function(fit) .is_beta_fit(fit),
  "glm family or tw()" = function(fit) .gam_has_sigma(fit),
  "binomial or Poisson family" = function(fit) {
    is.finite(.merMod_link_distribution_variance(fit))
  },
  "no strata" = function(fit) .survreg_single_scale(fit),
  "Gaussian" = function(fit) identical(fit$dist, "gaussian"),
  "constant precision" = function(fit) {
    .betareg_constant_precision(fit)
  },
  "extended support, estimated" = function(fit) {
    !is.null(.betareg_part(fit, "coefficients", "nu"))
  },
  "no extended support" = function(fit) !.betareg_is_extended(fit),
  # glmmTMB: the dispersion parameters and the scale, as
  # .glmmTMB_dispersion_stats() gives them, and the rows the frame takes
  # from the fit.
  "NB2 family, no dispersion formula" = function(fit) {
    is.finite(.glmmTMB_dispersion_stats(fit, stats::family(fit))$theta)
  },
  "NB1 family, no dispersion formula" = function(fit) {
    is.finite(.glmmTMB_dispersion_stats(fit, stats::family(fit))$delta)
  },
  "beta family, no dispersion formula" = function(fit) {
    is.finite(.glmmTMB_dispersion_stats(fit, stats::family(fit))$phi)
  },
  "Gaussian, Gamma, Poisson, binomial or Tweedie family, no dispersion formula" = function(
    fit
  ) {
    is.finite(.glmmTMB_dispersion_stats(fit, stats::family(fit))$sigma)
  },
  "with a random effect" = function(fit) .glmmTMB_has_re(fit),
  "with a random effect in the conditional part, Gaussian, binomial or Poisson family, no zero-inflation or dispersion formula" = function(
    fit
  ) {
    fam <- stats::family(fit)
    !.no_random_effect(fit) &&
      !.has_zero_inflation(fit) &&
      (is.finite(.merMod_link_distribution_variance(fit)) ||
        (identical(fam$family, "gaussian") &&
          identical(fam$link, "identity") &&
          .glmmTMB_constant_dispersion(fit)))
  },
  "with a random effect in the conditional part, no ordinal or beta family, no variable in the dispersion formula, zero-inflation with a log link only" = function(
    fit
  ) {
    !.glmmTMB_is_ordinal(fit) && is.finite(.nakagawa_r2(fit)$marginal)
  },
  "with a random effect in the conditional part, no ordinal or beta family, no dispersion formula, zero-inflation with a log link only" = function(
    fit
  ) {
    !.glmmTMB_is_ordinal(fit) && is.finite(.nakagawa_r2(fit)$conditional)
  },
  "no ordinal, truncated or beta family" = function(fit) {
    is.finite(tryCatch(
      suppressWarnings(stats::deviance(fit)),
      error = function(e) NA_real_
    ))
  }
)

# An rms::Glm read through its glm twin, as the R-squared rules read it.
.reg_glm_twin <- function(fit) {
  if (inherits(fit, "Glm")) .rms_as_glm(fit) else fit
}

# The items of a cell of fit statistics, each with its condition: the
# tokens as names, the text of their parenthesis as values (NA for an
# item without one).
.reg_cell_conditions <- function(cell) {
  items <- trimws(strsplit(cell, ",(?![^()]*\\))", perl = TRUE)[[1L]])
  items <- items[nzchar(items)]
  has <- grepl("(", items, fixed = TRUE)
  stats::setNames(
    ifelse(has, sub("^[^(]*\\((.*)\\)$", "\\1", items), NA_character_),
    trimws(sub("\\s*\\(.*$", "", items))
  )
}

# TRUE when the registry offers `token` for `fit`: the cell of its class
# in `column` lists the token without a condition, or with a condition
# the fit meets (.REG_FIT_STATS_CONDITIONS).
.reg_offers <- function(fit, token, column = "fit_stats") {
  cl <- .reg_registry_class(fit)
  if (is.na(cl)) {
    return(FALSE)
  }
  cells <- if (column == "fit_stats") .REG_FIT_STATS else .REG_FIT_STATS_DEFAULT
  cond <- .reg_cell_conditions(cells[[cl]])
  if (!token %in% names(cond)) {
    return(FALSE)
  }
  cond <- cond[[token]]
  is.na(cond) || isTRUE(.REG_FIT_STATS_CONDITIONS[[cond]](fit))
}

# The dispersion and precision tokens of the default `show_fit_stats`:
# those the column `fit_stats_default` offers for one model of the table
# at least (an estimated theta, delta, phi or nu; the sigma of a Gaussian
# tobit). A token the validation refuses for this table, because a model
# of its family has dispersion covariates, stays out: a default table
# does not error.
.default_dispersion_tokens <- function(models, show_columns) {
  Filter(
    function(tk) {
      offered <- any(vapply(
        models,
        .reg_offers,
        logical(1),
        token = tk,
        column = "fit_stats_default"
      ))
      offered &&
        !inherits(
          tryCatch(
            validate_class_appropriate_tokens(models, show_columns, tk),
            spicy_invalid_input = function(e) e
          ),
          "spicy_invalid_input"
        )
    },
    c("theta", "delta", "phi", "nu", "sigma")
  )
}

# The arguments of table_regression() that belong to some families only,
# each with the families whose page documents it. Every other argument is
# common to all classes (.REG_COMMON_ARGS). The Usage block of a family
# page lists these arguments first (.render_family_usage()).
.REG_FAMILY_ARGS <- list(
  tau = "Survival",
  at_time = "Survival",
  show_thresholds = "Ordinal",
  show_components = c(
    "Ordinal",
    "Counts, two-part",
    "Tobit, selection",
    "Beta regression"
  ),
  ame_re = "Mixed effects",
  show_re = "Mixed effects",
  re_scale = "Mixed effects",
  re_columns = "Mixed effects",
  re_test = "Mixed effects",
  re_ci = "Mixed effects"
)

.REG_COMMON_ARGS <- c(
  "models",
  "vcov",
  "cluster",
  "ci_level",
  "ci_method",
  "df",
  "boot_n",
  "standardized",
  "exponentiate",
  "ame_type",
  "partial_type",
  "p_adjust",
  "show_columns",
  "column_labels",
  "keep",
  "drop",
  "order",
  "show_intercept",
  "intercept_position",
  "factor_layout",
  "reference_style",
  "reference_label",
  "show_fit_stats",
  "fit_stats_layout",
  "ci_layout",
  "se_layout",
  "add_rows",
  "layout",
  "model_labels",
  "outcome_labels",
  "stars",
  "nested",
  "digits",
  "p_digits",
  "effect_size_digits",
  "fit_digits",
  "ic_digits",
  "decimal_mark",
  "align",
  "padding",
  "labels",
  "note_labels",
  "title",
  "note",
  "note_add",
  "note_source",
  "output",
  "excel_path",
  "excel_sheet",
  "excel_append",
  "clipboard_delim",
  "word_path",
  "word_template",
  "word_append",
  "file",
  "style",
  "fallback"
)

# The help page of each family: every family of the registry has one.
.REG_FAMILY_PAGE <- c(
  "Linear" = "table_regression_lm",
  "Generalized linear" = "table_regression_glm",
  "Mixed effects" = "table_regression_mixed",
  "Population-averaged (GEE)" = "table_regression_gee",
  "Ordinal" = "table_regression_ordinal",
  "Multinomial" = "table_regression_multinomial",
  "Counts, two-part" = "table_regression_counts",
  "Survival" = "table_regression_survival",
  "Instrumental variables" = "table_regression_iv",
  "Quantile" = "table_regression_quantile",
  "Panel, fixed effects" = "table_regression_panel",
  "Tobit, selection" = "table_regression_tobit",
  "Additive" = "table_regression_gam",
  "Beta regression" = "table_regression_betareg",
  "Vector generalized linear" = "table_regression_vglm",
  "Nonlinear" = "table_regression_nls",
  "Survey-weighted" = "table_regression_survey",
  "Bayesian" = "table_regression_bayesian"
)

# What a family page covers beside the classes of the registry, for the
# list of the pages (.render_family_pages_md()).
.REG_FAMILY_PAGE_ALSO <- c(
  "Survival" = "the RMST and risk-difference columns",
  "Counts, two-part" = "the zero-inflation, hurdle and dispersion blocks of `glmmTMB`"
)

# The registry class of a fit: the first class of the fit that has a row
# in the registry (a `bam` reads `gam`), NA for a class without one. An
# S4 fit reads its superclasses too (.class2()): an lmerTest fit, of
# class `lmerModLmerTest`, is an `lmerMod`.
.reg_registry_class <- function(fit) {
  cls <- intersect(.class2(fit), .supported_models_registry()$class)
  if (length(cls) == 0L) NA_character_ else cls[1L]
}

# The help page a message sends a fit to: the page of its family
# (?table_regression_tobit for a tobit), ?table_regression for a class
# that is not in the registry.
.reg_help_page <- function(fit) {
  if (inherits(fit, "spicy_screen")) {
    return(paste0("?", .screen_function(fit)))
  }
  reg <- .supported_models_registry()
  fam <- reg$family[match(.reg_registry_class(fit), reg$class)]
  page <- if (is.na(fam)) NA_character_ else unname(.REG_FAMILY_PAGE[fam])
  paste0("?", if (is.na(page)) "table_regression" else page)
}

# The other families a class also serves, with what it brings to each:
# glmmTMB is a mixed engine (its row of the registry) that also fits
# ordinal models and zero-inflated, hurdle and dispersion models. One
# entry per class, a named vector family = what the class covers there.
.REG_ALSO <- list(
  glmmTMB = c(
    "Ordinal" = "ordinal family",
    "Counts, two-part" = "zero-inflation, hurdle and dispersion components"
  ),
  vglm = c(
    "Generalized linear" = "binomialff, betabinomial, poissonff and negbinomial families",
    "Ordinal" = "cumulative, propodds, acat, cratio and sratio families",
    "Multinomial" = "multinomial family",
    "Counts, two-part" = "zero-truncated, zero-inflated and hurdle families",
    "Tobit, selection" = "tobit family"
  )
)

# What a family has in common across its engines, for the summary table
# of the README (one line per family).
.REG_FAMILY_NOTE <- c(
  "Survey-weighted" = "design-based SEs",
  "Population-averaged (GEE)" = "native sandwich SEs, working correlation disclosed",
  "Bayesian" = "posterior median, MAD SD, credible intervals, probability of direction on request"
)

# What a run of engines is known by, when the names of their functions do
# not say it. The note is written after the engines of the class that
# closes the run: logistf, flic and flac fit Firth logistic regression.
.REG_ENGINE_NOTE <- c(
  flac = "Firth logistic regression"
)

# One row per family, in the order of the registry: its engines, each
# function backticked, an engine whose class has a
# partial-proportional-odds block marked so, the note that closes a run
# of engines (.REG_ENGINE_NOTE), the engines another family lends it
# (.REG_ALSO), then the note of the family (.REG_FAMILY_NOTE).
# A markdown pipe table, for the README.
.render_family_engines_md <- function() {
  reg <- .supported_models_registry()
  stopifnot(
    all(names(.REG_ENGINE_NOTE) %in% reg$class),
    all(names(.REG_ALSO) %in% reg$class),
    all(unlist(lapply(.REG_ALSO, names)) %in% reg$family),
    all(names(.REG_FAMILY_NOTE) %in% reg$family)
  )
  fams <- unique(reg$family)
  cells <- vapply(
    fams,
    function(f) {
      rows <- reg[reg$family == f, , drop = FALSE]
      own <- unlist(lapply(seq_len(nrow(rows)), function(i) {
        fns <- paste0(
          "`",
          strsplit(rows$engine[i], ", ", fixed = TRUE)[[1]],
          "`"
        )
        if (grepl(.REG_BLOCK_NPO, rows$blocks[i], fixed = TRUE)) {
          fns[length(fns)] <- paste(
            fns[length(fns)],
            "(incl. partial proportional odds)"
          )
        }
        known <- .REG_ENGINE_NOTE[rows$class[i]]
        if (!is.na(known)) {
          fns[length(fns)] <- paste0(fns[length(fns)], " (", known, ")")
        }
        fns
      }))
      lent <- unlist(lapply(names(.REG_ALSO), function(cl) {
        what <- .REG_ALSO[[cl]][f]
        if (is.na(what)) {
          return(NULL)
        }
        fns <- strsplit(reg$engine[reg$class == cl], ", ", fixed = TRUE)[[1]]
        paste0(paste0("`", fns, "`", collapse = ", "), " (", what, ")")
      }))
      out <- paste(unique(c(own, lent)), collapse = ", ")
      if (!is.na(.REG_FAMILY_NOTE[f])) {
        out <- paste0(out, " (", .REG_FAMILY_NOTE[[f]], ")")
      }
      out
    },
    character(1)
  )
  paste(
    c(
      "| Family | Engines |",
      "|---|---|",
      paste0("| ", fams, " | ", cells, " |")
    ),
    collapse = "\n"
  )
}


# Render the registry as a markdown pipe table for the roxygen page below
# (evaluated at document() time -- the published table can never drift from
# the registry).
# `family` keeps the rows of one family and drops the Family column, for
# the page of that family (?table_regression_mixed); a name that is not a
# family of the registry stops document(). `columns` keeps those columns
# only, for the table of the variance estimators on ?table_regression; by
# default every column but the two of the fit statistics, too long for a
# table.
.render_supported_models_md <- function(
  family = NULL,
  columns = c(
    "family",
    "class",
    "engine",
    "ame",
    "exponentiate",
    "blocks",
    "vcov"
  )
) {
  reg <- .supported_models_registry()
  if (!is.null(family)) {
    if (!family %in% reg$family) {
      stop("Not a family of the registry: ", family, call. = FALSE)
    }
    reg <- reg[reg$family == family, setdiff(names(reg), "family")]
  }
  if (!is.null(columns)) {
    reg <- reg[, intersect(columns, names(reg)), drop = FALSE]
  }
  # Class and engine are code: backtick them (correct typography, and the
  # spell checker skips code spans). Engines are backticked ONE FUNCTION PER
  # SPAN: downlit auto-links an inline code span only when the whole span is
  # a single `pkg::fun()` call, so each function becomes clickable on the
  # pkgdown site.
  if ("class" %in% names(reg)) {
    reg$class <- paste0("`", reg$class, "`")
  }
  if ("engine" %in% names(reg)) {
    reg$engine <- vapply(
      strsplit(reg$engine, ", ", fixed = TRUE),
      function(fns) {
        paste0("`", fns, "`", collapse = ", ")
      },
      character(1)
    )
  }
  labels <- c(
    family = "Family",
    class = "Class",
    engine = "Engine",
    ame = "AME",
    exponentiate = "Exponentiate",
    blocks = "Blocks",
    vcov = "vcov",
    vif = "VIF",
    fit_stats_default = "Default fit statistics",
    fit_stats = "Fit statistics"
  )[names(reg)]
  header <- paste0("| ", paste(labels, collapse = " | "), " |")
  sep <- paste0("|", strrep("---|", length(labels)))
  rows <- vapply(
    seq_len(nrow(reg)),
    function(i) {
      # A pipe inside a cell (`y ~ x | z`) is escaped, or it would split
      # the cell.
      cells <- gsub("|", "\\|", unlist(reg[i, ]), fixed = TRUE)
      paste0("| ", paste(cells, collapse = " | "), " |")
    },
    character(1)
  )
  paste(c(header, sep, rows), collapse = "\n")
}

# The fit statistics of every class, for ?table_regression_tokens: one
# bold line per family of the registry, in its order, then one entry per
# class with its default rows (column `fit_stats_default`, in their
# order) and the tokens that give a row when named (column `fit_stats`).
# Each token is a code span, its condition kept in parentheses after it.
# A list rather than a table: a cell runs to a dozen tokens with their
# conditions, too wide for the text and PDF help.
.render_fit_stats_by_class_md <- function() {
  reg <- .supported_models_registry()
  cell <- function(x) {
    items <- trimws(strsplit(x, ",(?![^()]*\\))", perl = TRUE)[[1L]])
    tok <- sub("\\s*\\(.*$", "", items)
    cond <- ifelse(
      grepl("(", items, fixed = TRUE),
      sub("^[^(]*\\(", " (", items),
      ""
    )
    paste0("`\"", tok, "\"`", cond, collapse = ", ")
  }
  out <- unlist(lapply(unique(reg$family), function(f) {
    rows <- reg[reg$family == f, , drop = FALSE]
    c(
      paste0("**", f, "**"),
      "",
      paste0(
        "- `",
        rows$class,
        "`. Default: ",
        vapply(rows$fit_stats_default, cell, character(1)),
        ". Available: ",
        vapply(rows$fit_stats, cell, character(1)),
        "."
      ),
      ""
    )
  }))
  # Ragged right in the PDF manual: a justified line cannot break inside
  # a long token and would run into the margin.
  out[1L] <- paste0("\\if{latex}{\\out{\\raggedright{}}}", out[1L])
  paste(out[-length(out)], collapse = "\n")
}


# The Usage block of a family page (?table_regression_mixed, ...),
# rendered at document() time: the call with `models`, the arguments that
# matter for the family with their defaults as formals() gives them, then
# `...`. A family page carries no real \usage: codoc() compares a \usage
# with the whole signature and reports every argument left out, and
# checkDocFiles() asks for an alias of table_regression(), which belongs
# to the page of the function. The arguments of the family come from
# .REG_FAMILY_ARGS, in the order of the signature, then come those of
# .REG_PAGE_ARGS, the same on every page. Every name is checked against
# formals(), so an argument renamed or removed stops document() here and
# the block cannot drift from the signature.
.render_family_usage <- function(family) {
  f <- formals(table_regression)
  if (!family %in% names(.REG_FAMILY_PAGE)) {
    stop("Not a family with a page: ", family, call. = FALSE)
  }
  own <- names(.REG_FAMILY_ARGS)[vapply(
    .REG_FAMILY_ARGS,
    function(fams) family %in% fams,
    logical(1)
  )]
  unknown <- setdiff(c(own, .REG_PAGE_ARGS), names(f))
  if (length(unknown) > 0L) {
    stop(
      "Not an argument of table_regression(): ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  args <- c(intersect(names(f), own), .REG_PAGE_ARGS)
  arg_line <- function(a) {
    paste0(
      "  ",
      a,
      " = ",
      paste(deparse(f[[a]], width.cutoff = 500L), collapse = " "),
      ","
    )
  }
  paste(
    c(
      "```r",
      "table_regression(",
      "  models,",
      vapply(args, arg_line, character(1), USE.NAMES = FALSE),
      "  ...  # the arguments of every class: see ?table_regression",
      ")",
      "```"
    ),
    collapse = "\n"
  )
}

# The nine arguments every family page lists after those of the family, in
# the order of the signature: their values depend on the class, and the
# registry has them. The Usage block shows them (.render_family_usage()),
# and the section Arguments gives their values (.render_family_arg()).
.REG_PAGE_ARGS <- c(
  "vcov",
  "cluster",
  "ci_method",
  "df",
  "standardized",
  "exponentiate",
  "show_columns",
  "show_fit_stats",
  "nested"
)

# The registry column that gives the values of each of these arguments.
# `cluster` shares the entry of `vcov`.
.REG_ARG_COLUMN <- c(
  vcov = "vcov",
  ci_method = "ci_method",
  df = "df",
  standardized = "standardized",
  exponentiate = "exponentiate",
  show_columns = "columns",
  show_fit_stats = "fit_stats_default",
  nested = "nested"
)

# The values of one argument for the classes of a family, for its entry
# under Arguments on the family page: one line per group of classes with
# the same cell, or a sentence when the whole family shares one.
# `show_columns` first recalls the tokens every class of the page takes,
# then lists the themes of a class one per line.
# An unknown family or argument stops document().
.render_family_arg <- function(family, arg) {
  reg <- .supported_models_registry()
  if (!family %in% reg$family) {
    stop("Not a family of the registry: ", family, call. = FALSE)
  }
  if (!arg %in% names(.REG_ARG_COLUMN)) {
    stop("Not an argument with a registry column: ", arg, call. = FALSE)
  }
  rows <- reg[reg$family == family, , drop = FALSE]
  cells <- rows[[.REG_ARG_COLUMN[[arg]]]]
  common <- character()
  if (arg == "show_columns") {
    wald <- vapply(
      cells,
      function(x) all(.REG_COL_WALD %in% .reg_cell_tokens(x)),
      logical(1)
    )
    common <- c(.REG_COLUMNS_BASE, if (all(wald)) .REG_COL_WALD)
  }
  text <- vapply(
    cells,
    function(cell) {
      switch(
        arg,
        standardized = ,
        nested = if (cell == "-") {
          "refused"
        } else if (arg == "nested") {
          sub("^yes", "`TRUE` accepted", cell)
        } else {
          .md_cell(cell)
        },
        exponentiate = if (cell == "-") {
          "no effect, with a warning"
        } else {
          paste(
            "`TRUE` gives",
            sub("^link-dependent", "the ratio of the link", cell)
          )
        },
        show_columns = .md_columns_cell(cell, common),
        vcov = ,
        ci_method = .md_cell(cell, only = TRUE),
        .md_cell(cell)
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
  groups <- unique(text)
  body <- if (length(groups) == 1L) {
    paste0(toupper(substr(groups, 1L, 1L)), substring(groups, 2L), ".")
  } else {
    lines <- vapply(
      groups,
      function(g) {
        cls <- paste0("`", rows$class[text == g], "`", collapse = ", ")
        paste0("  \\item ", cls, .md_after_colon(g))
      },
      character(1)
    )
    paste(c("\\itemize{", lines, "}"), collapse = "\n")
  }
  if (arg == "show_columns") {
    body <- paste0(
      if (nrow(rows) == 1L) "" else "Every class of the page takes ",
      .md_and(common),
      if (nrow(rows) == 1L) ", and beyond them" else ". Beyond them",
      if (length(groups) == 1L) {
        .md_after_colon(groups)
      } else {
        paste0(":\n", body)
      },
      # The cells give the df of the tests of the class; a number in the
      # call gives df to the classes that test on z.
      if (
        any(
          vapply(
            rows$df,
            function(x) "number" %in% .reg_cell_tokens(x),
            logical(1)
          ) &
            vapply(
              cells,
              function(x) {
                !"df" %in% .reg_cell_tokens(x, conditional = FALSE)
              },
              logical(1)
            )
        )
      ) {
        "\nA `df` given as a number fills `\"df\"` where the tests are z tests."
      }
    )
  } else if (arg == "show_fit_stats") {
    body <- paste0(
      "The rows shown by default",
      if (length(groups) == 1L) {
        paste0(": ", groups, ".")
      } else {
        paste0(":\n", body)
      },
      "\nThe other tokens are on [table_regression_tokens]."
    )
  }
  body
}

# The items of a cell as code spans, each run of items under one condition
# followed by it: `"ame"`, `"ame_se"` (these 2: not IV). A df that is no
# string is written as in a call, a range by its two ends.
# `only` closes a cell of one value with "only", and takes the parenthesis
# of a `vcov` cell that limits the whole cell ("classical only for ...",
# "no CR2 for ...") out of its last item.
.md_cell <- function(cell, only = FALSE) {
  if (startsWith(cell, "none")) {
    return(sub("^none", "refused", cell))
  }
  cond <- .reg_cell_conditions(cell)
  if (!only) {
    return(.md_items(cond))
  }
  n <- length(cond)
  limit <- NULL
  if (grepl("^(classical only|no) ", cond[[n]])) {
    limit <- paste0(
      "; ",
      gsub(
        "\\b(classical|CR[0-9]S?|kenward-roger)\\b",
        "`\"\\1\"`",
        cond[[n]]
      )
    )
    cond[[n]] <- NA_character_
  }
  out <- .md_items(cond)
  if (n == 1L && !grepl("^[A-Z]", names(cond))) {
    out <- sub("^(`[^`]*`)", "\\1 only", out)
  }
  paste0(out, limit)
}

.md_items <- function(cond) {
  tok <- names(cond)
  span <- ifelse(
    tok == "Inf",
    "`Inf`",
    ifelse(
      tok == "number",
      "a number",
      paste0(
        "`\"",
        sub("^([A-Z]+[0-9])-([A-Z]+[0-9])$", "\\1\"` to `\"\\2", tok),
        "\"`"
      )
    )
  )
  run <- rle(ifelse(is.na(cond), "", cond))
  end <- cumsum(run$lengths)
  parts <- vapply(
    seq_along(end),
    function(i) {
      n <- run$lengths[i]
      items <- paste(span[(end[i] - n + 1L):end[i]], collapse = ", ")
      if (!nzchar(run$values[i])) {
        items
      } else if (n == 1L) {
        paste0(items, " (", run$values[i], ")")
      } else {
        paste0(items, " (these ", n, ": ", run$values[i], ")")
      }
    },
    character(1)
  )
  paste(parts, collapse = ", ")
}

# A cell of the column `columns`, without the tokens `drop` holds: the
# tokens of each theme (.REG_COLUMN_THEMES) after its name, as a list from
# two themes on.
.md_columns_cell <- function(cell, drop = character()) {
  cond <- .reg_cell_conditions(cell)
  cond <- cond[!names(cond) %in% drop]
  if (length(cond) == 0L) {
    return("no other token")
  }
  themes <- Filter(
    function(th) any(.REG_COLUMN_THEMES[[th]] %in% names(cond)),
    names(.REG_COLUMN_THEMES)
  )
  out <- vapply(
    themes,
    function(th) {
      paste0(
        "*",
        th,
        "*: ",
        .md_items(cond[names(cond) %in% .REG_COLUMN_THEMES[[th]]])
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
  if (length(out) == 1L) {
    return(out)
  }
  paste(c("\\itemize{", paste0("  \\item ", out, "."), "}"), collapse = "\n")
}

# What follows a colon: a list opens on its own line, a text stays on the
# line and takes the period.
.md_after_colon <- function(x) {
  if (startsWith(x, "\\itemize{")) paste0(":\n", x) else paste0(": ", x, ".")
}

.md_and <- function(tokens) {
  x <- paste0("`\"", tokens, "\"`")
  n <- length(x)
  paste(paste(x[-n], collapse = ", "), "and", x[n])
}

# The family pages (.REG_FAMILY_PAGE, in its order) as a markdown list, for
# the section "Pages by model family" of ?table_regression and of
# ?table_regression_models: the link to each page, the classes the registry
# gives the family, then what else the page covers (.REG_FAMILY_PAGE_ALSO).
.render_family_pages_md <- function() {
  reg <- .supported_models_registry()
  stopifnot(
    all(names(.REG_FAMILY_PAGE) %in% reg$family),
    all(names(.REG_FAMILY_PAGE_ALSO) %in% names(.REG_FAMILY_PAGE))
  )
  items <- vapply(
    names(.REG_FAMILY_PAGE),
    function(fam) {
      cls <- paste0("`", reg$class[reg$family == fam], "`")
      n <- length(cls)
      if (n > 1L) {
        cls <- paste(paste(cls[-n], collapse = ", "), "and", cls[n])
      }
      also <- .REG_FAMILY_PAGE_ALSO[fam]
      paste0(
        "- [",
        .REG_FAMILY_PAGE[[fam]],
        "]: ",
        cls,
        " fits",
        if (!is.na(also)) paste0(", and ", also),
        "."
      )
    },
    character(1)
  )
  paste(items, collapse = "\n")
}

# The default fit statistics of a class as a code span for a family page,
# from the registry column `fit_stats_default`: the tokens that hold for
# every fit of the class (an item with a condition is left out), as
# `c("nobs", "aic")`, or `"nobs"` alone.
.render_fit_stats_default <- function(class) {
  reg <- .supported_models_registry()
  if (!class %in% reg$class) {
    stop("Not a class of the registry: ", class, call. = FALSE)
  }
  toks <- .reg_cell_tokens(
    reg$fit_stats_default[reg$class == class],
    conditional = FALSE
  )
  q <- paste0("\"", toks, "\"")
  if (length(q) == 1L) {
    paste0("`", q, "`")
  } else {
    paste0("`c(", paste(q, collapse = ", "), ")`")
  }
}


#' Supported models of table_regression()
#'
#' @description
#' `table_regression_models()` returns the registry of model classes
#' supported by [table_regression()], one row per engine, with each class's
#' family, average-marginal-effects estimand, `exponentiate` semantics,
#' labeled table blocks, fit statistics, and the values its models take for
#' `vcov`, `ci_method`, `df`, `standardized`, `show_columns` and `nested`.
#' The same registry drives the table of this page and, on the family pages
#' (see `r spicy:::.sec_link("Pages by model family")`), the tables and the
#' values under *Arguments*, so the published list cannot
#' drift from the code.
#'
#' This page is the overview: the table of every supported class, the
#' rules all classes share, and the page of each family (see
#' `r spicy:::.sec_link("Pages by model family")`), which gives its
#' arguments, the values the shared arguments take for it, and what it
#' refuses.
#'
#' If a class is not listed: fit the model and call `table_regression(fit)`
#' anyway. Unsupported classes error with a clear message naming the
#' supported set. Feature requests are welcome on the issue tracker.
#'
#' A class listed here does not cover the objects that inherit from it
#' without being that model. These are refused by name: `clogit`,
#' multi-state `coxph`, `coxph` with a `pspline()` or a non-sparse
#' `frailty()` term, `svysurvreg`, `mlm` (an `lm()` with a matrix
#' response), `aov`, `nlme`, `gnls`, `glmmPQL`, `nlrob`, `gee::gee()`,
#' `mclogit::mclogit()` and the random-effect fits of `mclogit::mblogit()`
#' and `mclogit::mclogit()`, `brglm2::brmultinom()` and `brglm2::bracl()`,
#' `brglm2::brnb()` with a bias-reducing `type`, the tobit-5 (switching
#' regression) `selection` fit, the two-step `selection` fit with
#' instruments, whose standard errors do not take them into account, the
#' `lme` and `gam` parts of a `mgcv::gamm()` fit, and the `rms::Rq()`, `rms::Gls()` and `rms::psm()`
#' wrappers. The low-level `mmrm::fit_mmrm()` fit and the other
#' estimators of plm (`pgmm`, `pvcm`, `pggls`, `pcce`, `pmg`) are
#' refused by name too. For some of them `fallback` builds the table from
#' the output of broom or parameters: see
#' `r spicy:::.sec_link("Classes without a table of their own", "table_regression")`
#' in [table_regression()].
#'
#' A model fitted on multiply imputed data (`with()` of mice or mitml) is
#' pooled when its fits are of one of these classes:
#' `r toString(sprintf("\x60%s\x60", spicy:::.REG_MI_CLASSES))`. See
#' `r spicy:::.sec_link("Models fitted on imputed data", "table_regression")`
#' in [table_regression()].
#'
#' @section Supported classes:
#'
#' `r spicy:::.render_supported_models_md()`
#'
#' AME: whether the average-marginal-effects columns are available, and
#' what they estimate (`per category` for ordinal models, `per outcome`
#' for multinomial models, `per alternative` for discrete-choice models,
#' `yes (draws)` for Bayesian fits). Exponentiate: what
#' `exponentiate = TRUE` gives. Blocks: the labeled blocks of rows the
#' class adds below its coefficients. vcov: the values of `vcov` the class
#' accepts; see
#' `r spicy:::.sec_link("Robust SE availability by model class", "table_regression")`
#' in [table_regression()].
#'
#' @section Pages by model family:
#' `r spicy:::.sec_anchor("Pages by model family")`
#'
#' `r spicy:::.render_family_pages_md()`
#'
#' The tokens of `show_columns` and `show_fit_stats`, and the fit statistics
#' of each class, are on [table_regression_tokens].
#'
#' @section Shared semantics (all classes):
#' \itemize{
#'   \item A robust `vcov` request is honored through the class's
#'     backend, or refused with an error that names the supported set; the
#'     footer names the estimator applied.
#'   \item `exponentiate = TRUE` is link-gated: it produces a labeled ratio
#'     (OR / IRR / HR / RR / MR / TR) only where the link warrants
#'     one. Identity-link fits warn and are left untouched; non-ratio
#'     links (probit, cauchit, inverse, ...) are refused with an error.
#'   \item Class-specific structure renders as labeled subordinate blocks
#'     of rows in the same table, each explained by a footer line.
#'   \item Fit statistics default to the family's field standard
#'     (`show_fit_stats` overrides; class-inappropriate tokens are rejected
#'     with a pointer to the right ones).
#'   \item Everything is available programmatically: `broom::tidy()`,
#'     `glance()`, [as_structured()], `as.data.frame()`.
#' }
#'
#' @return A data frame with one row per supported engine and columns
#'   `family`, `class`, `engine`, `ame`, `exponentiate`, `blocks`, `vcov`
#'   (the values of `vcov` the class accepts), `df` (the values of `df` the
#'   class accepts, `none` with the reason otherwise), `ame_re` (the values
#'   of `ame_re` the class takes for a fit with random effects, its default
#'   first; `-` for a class without random effects), `vif` (whether
#'   `show_columns = "vif"` gives the class a variance inflation factor),
#'   `ci_method` (the values of `ci_method` the class accepts),
#'   `standardized` (the methods of `standardized` it accepts, `"none"`
#'   apart; `-` for a class that refuses them all), `nested` (`yes` when
#'   `nested = TRUE` compares two fits of the class, `-` when it is refused),
#'   `columns` (the tokens of `show_columns` it accepts beyond `"b"`, `"se"`
#'   and `"ci"`, which every class has), `fit_stats_default` (the
#'   fit-statistic rows of a one-model table under the default
#'   `show_fit_stats`, in their order) and `fit_stats` (the tokens of
#'   `show_fit_stats` that give a row for one model; the change tokens,
#'   which need `nested = TRUE`, are not listed). A parenthesis in a cell
#'   gives the fits an item is limited to.
#'
#'   Four tokens of `show_columns` are not in `columns`, because the table
#'   decides them and not the class: `"fmi"` (models fitted on imputed data),
#'   and `"n"`, `"r2"` and `"adj_r2"` (screens of [table_regression_uv()]).
#'   `"df"` and `"ame_df"` are listed where the class tests on t by default,
#'   or under the `vcov` of the parenthesis: a `df` given as a number fills
#'   them for every class that takes one.
#'
#' @seealso [table_regression()]; the family pages listed under
#'   `r spicy:::.sec_link("Pages by model family")`;
#'   [table_regression_tokens] for the tokens of
#'   `show_columns` and `show_fit_stats`; the
#'   [Supported models](https://amaltawfik.github.io/spicy/articles/table-regression-supported-models.html)
#'   and
#'   [Publication-ready regression tables](https://amaltawfik.github.io/spicy/articles/table-regression.html)
#'   articles.
#'
#' @examples
#' table_regression_models()
#'
#' # All engines of one family:
#' subset(table_regression_models(), family == "Mixed effects")
#' @export
table_regression_models <- function() {
  .supported_models_registry()
}
