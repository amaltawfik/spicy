# Hierarchical / nested model comparison (Q6) for table_regression().
#
# Since 0.12: nested comparison stats (DeltaR^2, F-change, p-change, DeltaLRT,
# DeltaAIC/AICc/BIC, Deltadeviance, Deltaf^2) are exposed as IN-TABLE fit-stat
# rows -- not as a "-- Model comparison --" footer block. Each
# adjacent pair (M2 vs M1, M3 vs M2, ...) contributes one column
# of change stats; the FIRST model column gets en-dashes (no
# previous model to compare to). APA Table 7.15 (p. 219) / Stata `esttab` /
# SPSS Model Summary convention.
#
# Tokens (all *_change suffix for consistency):
#
#   r2_change        (lm)        -- DeltaR^2 (signed)
#   adj_r2_change    (lm)        -- DeltaAdj. R^2 (signed)
#   f_change         (lm, glm)   -- partial F (anova(m_i, m_{i+1})); for a
#                                   glm whose dispersion is estimated,
#                                   the F of anova(test = "F")
#   f2_change        (lm)        -- Deltaf^2, Cohen's f^2 for added
#                                   predictors (signed)
#   lrt_change       (lm/glm/me) -- likelihood-ratio chi^2
#   wald_f_change,
#   wald_chi2_change (robust)    -- Wald test of the added coefficients
#   p_change         (all)       -- p-value of the chosen test
#   aic_change       (all)       -- DeltaAIC (signed)
#   aicc_change      (all)       -- DeltaAICc (signed)
#   bic_change       (all)       -- DeltaBIC (signed)
#   deviance_change  (all)       -- Deltadeviance, the DROP in residual
#                                   deviance (previous - current, the
#                                   reverse of the other Delta rows;
#                                   the LR chi^2 for an ML fit): unsigned
#
# "Signed" is a display rule, read from .NESTED_SIGNED_TOKENS below by
# every output: a difference (current - previous) carries its sign
# ("+0.07", "-9.4", an exact zero unsigned). Test statistics, the
# deviance drop and p_change are never signed.
#
# Class-aware default token sets (injected by table_regression() when
# `nested = TRUE` and the user did not supply `show_fit_stats`):
#   * least squares : c("r2_change", "f_change", "p_change") -- APA
#                     Table 7.15
#   * likelihood    : c("lrt_change", "p_change")  -- Hosmer, Lemeshow
#                     & Sturdivant 2013 Section 2.4 / Long & Freese 2014
#                     Section 3.2.4
#   * estimated dispersion (glm, feglm): c("f_change", "p_change")
# Mixed-class hierarchies route through the least-squares path; the
# likelihood side en-dashes the variance-explained tokens.
#
# The split is least squares vs likelihood, not a list of blessed
# classes: see LEAST_SQUARES_CLASSES / is_likelihood_pair() below.

# ---- Pair routing predicates ---------------------------------------------

# Least-squares families own the R^2 / partial-F path. "lm" covers lm,
# aov, MASS::rlm and rms::ols by inheritance; "nls" is least squares
# WITHOUT the lm class, and its nested test is the extra-sum-of-squares
# F that anova.nls reports (Bates & Watts 1988, Section 4.2), not an
# LRT. glm inherits "lm" but is intercepted by its own branch before
# this predicate is consulted.
LEAST_SQUARES_CLASSES <- c("lm", "nls")

# Every token that describes a CHANGE between two adjacent models, and
# so exists only inside a hierarchy. Read by the class gates that refuse
# a hierarchy outright (a class with no nested test of any kind); the
# gates that refuse a SUBSET name their subset themselves.
.NESTED_CHANGE_TOKENS <- c(
  "r2_change",
  "adj_r2_change",
  "f_change",
  "f2_change",
  "lrt_change",
  "aic_change",
  "aicc_change",
  "bic_change",
  "deviance_change",
  "p_change"
)

# The change statistics of the Wald test a pair takes under a
# non-classical vcov (`nested_wald_change()`): rows of their own, added
# only when some pair filled them (`insert_wald_change_tokens()`).
.NESTED_WALD_CHANGE_TOKENS <- c("wald_f_change", "wald_chi2_change")

# The change tests and the fit-stat keys of their degrees of freedom: df1
# and df2 for an F, the df for a chi-square. Every output that prints the
# cell prints them after the statistic, "7.29 (1, 28)", "9.12 (2)", as
# the partial F cell does. `change_df1` / `change_df2` are those of the
# classical test of the pair; on the least-squares route the likelihood
# ratio shares the q of the F.
.NESTED_TEST_DF <- list(
  f_change = c("change_df1", "change_df2"),
  lrt_change = "change_df1",
  wald_f_change = c("wald_df1", "wald_df2"),
  wald_chi2_change = "wald_df1"
)

# The df of the change test `tk` on one row of the fit-stat frame, NULL
# when `tk` is not a change test or when one of its df is unknown.
.nested_test_df <- function(tk, fs_row) {
  keys <- .NESTED_TEST_DF[[tk]]
  if (is.null(keys)) {
    return(NULL)
  }
  df <- vapply(keys, function(k) scalar_or_na(fs_row[[k]]), numeric(1))
  if (!all(is.finite(df))) {
    return(NULL)
  }
  unname(df)
}

# The change tokens that are DIFFERENCES between adjacent models, current
# minus previous (R^2, adj. R^2, f^2, AIC, AICc and BIC changes): they
# print with an explicit sign in every output -- the console
# (format_fit_stat_value()), the string engines (.cell_to_string()) and
# the Excel number format. One set, so the outputs cannot sign different
# rows. Not here although labelled with a Delta: the LR chi-square (a
# test statistic) and deviance_change, the drop previous - current, whose
# sign would read the wrong way beside Delta AIC.
.NESTED_SIGNED_TOKENS <- c(
  "r2_change",
  "adj_r2_change",
  "f2_change",
  "aic_change",
  "aicc_change",
  "bic_change"
)

# TRUE when logLik() yields a finite scalar, i.e. the fit carries a
# likelihood an LRT can be built from. Two-stage least squares is not a
# likelihood fit, plm defines no likelihood for its panel estimators, and
# the partial likelihood of svycoxph() is weighted by the design: the
# logLik() methods of ivreg, iv_robust, plm and svycoxph come from
# performance, so without this guard the answer depended on whether
# performance was loaded.
has_usable_loglik <- function(fit) {
  # A Bayesian fit has no nested comparison here, and logLik.brmsfit()
  # builds the draws x observations matrix.
  none <- c("ivreg", "iv_robust", "plm", "svycoxph", "stanreg", "brmsfit")
  if (inherits(fit, none)) {
    return(FALSE)
  }
  ll <- tryCatch(
    suppressWarnings(stats::logLik(fit)),
    error = function(e) NULL
  )
  length(ll) >= 1L && is.finite(as.numeric(ll)[1L])
}

# A feglm of a quasi family has no likelihood, but a deviance that
# anova.glm() tests over the dispersion, as a quasi glm's is tested. The
# glm rides the likelihood-ratio path by its class; the feglm by its
# family.
is_fixest_quasi <- function(fit) {
  inherits(fit, "fixest") &&
    is.list(fit$family) &&
    isTRUE(fit$family$family %in% .FIXEST_QUASI_FAMS)
}

# A fit rides the likelihood-ratio path when it is not a least-squares
# fit and carries a likelihood, or a quasi-likelihood deviance.
rides_lrt_path <- function(fit) {
  # An mblogit fit inherits "lm" and is a multinomial logit, fitted by ML.
  (!inherits(fit, LEAST_SQUARES_CLASSES) || inherits(fit, "mblogit")) &&
    (has_usable_loglik(fit) || is_fixest_quasi(fit))
}

# A pair rides the likelihood-ratio path when BOTH fits do. Requiring
# both sides keeps a mismatched pair (lm + survreg, say) on the
# least-squares path, where a failed anova() en-dashes the whole column
# instead of inventing a cross-family LRT.
is_likelihood_pair <- function(fit_prev, fit_curr) {
  rides_lrt_path(fit_prev) && rides_lrt_path(fit_curr)
}

# A glm or feglm whose dispersion is estimated: summary() tests its
# coefficients on t (gaussian, Gamma, inverse.gaussian, Tweedie, quasi
# families). Its nested test is the F test anova() reports for it
# (`dispersion_f_test()`). The glm subclasses with a comparison of their
# own (gam, svyglm, geeglm, negbin) keep it: the class must be glm itself.
has_estimated_dispersion <- function(fit) {
  if (inherits(fit, "fixest")) {
    return(
      is.list(fit$family) &&
        isTRUE(fit$family$family %in% c(.FIXEST_DISP_FAMS, .FIXEST_QUASI_FAMS))
    )
  }
  # A brglmFit fit by maximum likelihood is that glm, though its summary()
  # tests on z.
  if (identical(class(fit)[1L], "brglmFit")) {
    return(
      !.is_bias_reduced(fit) &&
        !stats::family(fit)$family %in% c("binomial", "poisson")
    )
  }
  identical(class(fit)[1L], "glm") && identical(.glm_wald_test(fit), "t")
}

is_dispersion_pair <- function(fit_prev, fit_curr) {
  has_estimated_dispersion(fit_prev) && has_estimated_dispersion(fit_curr)
}

# A gaussian glm estimates its dispersion, but its likelihood is the exact
# normal one of its lm twin: its hierarchy also has the likelihood-ratio
# chi-square of that lm (lrt_change), computed the same way.
is_gaussian_glm <- function(fit) {
  class(fit)[1L] %in%
    c("glm", "brglmFit") &&
    identical(stats::family(fit)$family, "gaussian")
}

# A pair BOTH of whose members are rms fits (ols, lrm, cph, Glm, psm,
# orm -- every class in the family carries "rms"). Such a pair has its
# own two-model comparison function and rides neither generic path; see
# compute_one_pair_rms(). Two ols fits are not such a pair: least squares
# like their lm twin, they ride its route (compute_one_pair_lm()).
is_rms_pair <- function(fit_prev, fit_curr) {
  inherits(fit_prev, "rms") &&
    inherits(fit_curr, "rms") &&
    !is_ols_pair(fit_prev, fit_curr)
}

is_ols_pair <- function(fit_prev, fit_curr) {
  inherits(fit_prev, "ols") && inherits(fit_curr, "ols")
}

# `nested` once the hierarchy is checked for penalized fits: an ols or
# lrm fitted with `penalty =` (.rms_penalty()) has biased coefficients
# and a penalized likelihood, so neither the partial F nor the
# likelihood-ratio test has its reference distribution. Measured on
# 2026-11-19: an ols pair gave a chi-square on fractional df (main) or
# a base error (the lm route, a penalized ols has no QR); an lrm pair
# whose larger model is penalized fits "worse" and its change rows
# vanished without a word. The models are rendered without change
# statistics, with a warning in the form of the single-fit one
# (validate_nested_alignment()). Called by table_regression() and by the
# driver of its stacked layout (.regression_stacked()). Returns `nested`
# and `show_fit_stats`, from which the change tokens leave with the
# comparison.
nested_without_penalized <- function(models, nested, show_fit_stats) {
  out <- list(nested = nested, show_fit_stats = show_fit_stats)
  if (!isTRUE(nested) || length(models) < 2L) {
    return(out)
  }
  pen <- vapply(
    models,
    function(fit) inherits(fit, "rms") && !is.null(.rms_penalty(fit)),
    logical(1)
  )
  if (!any(pen)) {
    return(out)
  }
  spicy_warn(
    c(
      paste0(
        "`nested = TRUE` cannot compare penalized fits; the models were ",
        "rendered without change statistics."
      ),
      "x" = sprintf(
        "Fitted with a penalty: %s.",
        paste0("Model ", which(pen), collapse = ", ")
      ),
      "i" = paste0(
        "Penalized estimation biases the coefficients and the likelihood, ",
        "so neither the partial F nor the likelihood-ratio test has its ",
        "reference distribution."
      ),
      "i" = "Compare the fits estimated without a penalty."
    ),
    class = "spicy_ignored_arg"
  )
  kept <- if (!is.null(show_fit_stats)) {
    setdiff(
      show_fit_stats,
      c(.NESTED_CHANGE_TOKENS, .NESTED_WALD_CHANGE_TOKENS)
    )
  }
  list(nested = FALSE, show_fit_stats = kept)
}

# TRUE when EVERY fit in a list rides the likelihood-ratio path, and so
# has no variance-explained change to report at all. One definition,
# read by two callers that must not disagree: the class-aware default
# tokens (which give such a list lrt_change + p_change) and the token
# validator (which refuses the least-squares change tokens for it) --
# otherwise a default could name a token the validator rejects.
#
# rq is decided FIRST and excluded: logLik.rq exists but is a
# pseudo-likelihood on the check-loss objective, while anova.rq does
# give a Wald-type F, so `f_change` is real there. glm is excluded by
# inheritance from "lm" and keeps its own, older arm.
#
# rms is decided SECOND and included, class vector notwithstanding: the
# family compares through rms::lrtest(). An ols hierarchy is the
# exception, decided with rq: least squares, it reports what its lm twin
# reports, the partial F and the change in R-squared.
all_likelihood_path <- function(models) {
  if (all(vapply(models, inherits, logical(1), "rq"))) {
    return(FALSE)
  }
  if (all(vapply(models, inherits, logical(1), "ols"))) {
    return(FALSE)
  }
  if (length(models) > 0L && all(vapply(models, inherits, logical(1), "rms"))) {
    return(TRUE)
  }
  length(models) > 0L &&
    all(vapply(models, rides_lrt_path, logical(1)))
}


# ---- REML guard (nlme, glmmTMB) ------------------------------------------

# TRUE for an nlme fit (gls / lme, and nlme by inheritance) estimated by
# restricted maximum likelihood.
is_reml_nlme_fit <- function(fit) {
  inherits(fit, c("gls", "lme")) &&
    identical(as.character(fit$method %||% ""), "REML")
}

# TRUE for a glmmTMB fit estimated by restricted maximum likelihood
# (REML = TRUE, opt-in: glmmTMB estimates by ML by default). The flag is
# read where the frame builder reads it (`fit$modelInfo$REML`).
is_reml_glmmTMB_fit <- function(fit) {
  inherits(fit, "glmmTMB") &&
    isTRUE(tryCatch(fit$modelInfo$REML, error = function(e) FALSE))
}

# TRUE for any fit in the mixed / correlated-error router whose criterion
# is a RESTRICTED likelihood, and whose engine therefore cannot compare a
# pair across fixed-effects structures. lme4 is deliberately absent: it
# refits by ML rather than refusing, and that refit is disclosed instead
# (build_nested_ml_refit_footer_block_from_frames()).
is_reml_pair_fit <- function(fit) {
  is_reml_nlme_fit(fit) ||
    is_reml_glmmTMB_fit(fit) ||
    (inherits(fit, "mmrm") && isTRUE(fit$reml))
}

# The FIXED-effects formula of a fit. gls / lme carry no random-effects
# bars in formula(); a glmmTMB conditional formula does, and nobars() is
# what strips them -- the same helper the null-LRT refits already use, so
# the two readings of "the fixed part" cannot drift apart.
nested_fixed_formula <- function(fit) {
  # The formula of an mmrm fit holds its covariance term; its terms do
  # not.
  if (inherits(fit, "mmrm")) {
    return(stats::formula(stats::terms(fit)))
  }
  if (inherits(fit, "glmmTMB")) {
    return(suppressWarnings(.re_nobars(
      stats::formula(fit, fixed.only = TRUE, component = "cond")
    )))
  }
  stats::formula(fit)
}

# Signature of the FIXED-effects specification, built exactly the way
# nlme:::anova.lme builds it: sorted term labels joined by "&", plus an
# "(Intercept)" marker. Mirroring nlme's own test means spicy refuses on
# precisely the pairs nlme itself flags -- and does it structurally,
# never by matching nlme's warning text (which is translated).
fixed_terms_key <- function(fit) {
  tt <- tryCatch(
    stats::terms(nested_fixed_formula(fit)),
    error = function(e) NULL
  )
  if (is.null(tt)) {
    return(NA_character_) # nocov -- formula() succeeds for gls / lme
  }
  key <- paste(sort(attr(tt, "term.labels")), collapse = "&")
  if (isTRUE(attr(tt, "intercept") == 1)) {
    paste(key, "(Intercept)", sep = "&")
  } else {
    key
  }
}

# Refuse a likelihood-ratio comparison of two REML fits whose fixed
# effects differ. The restricted likelihood is built on contrasts of the
# response that annihilate the fixed-effects design, so it carries a
# term that changes with X and the two criteria are not on a common
# scale:
#
#   "LME models with different fixed-effects structures fit using REML
#    cannot be compared on the basis of their restricted likelihoods. In
#    particular, likelihood ratio tests are not valid under these
#    circumstances."
#      -- Pinheiro & Bates (2000), Section 2.2.5, p. 76
#
#   "When two nested models differ in the specification of their
#    fixed-effects terms, a likelihood ratio test can be defined for
#    maximum likelihood fits only."
#      -- Pinheiro & Bates (2000), Section 2.4.2, p. 87
#
#   "the construction of likelihood ratio tests comparing nested models
#    for the mean should always be based on the ML, not the REML,
#    log-likelihood."
#      -- Fitzmaurice, Laird & Ware (2011), Section 4.5, p. 104
#
# nlme's own anova() warns and prints the invalid statistic anyway; a
# number printed in a table is read as a result, so spicy refuses. We do
# NOT silently refit with ML (lme4's choice for merMod, which is why the
# merMod pair path needs no guard): a spicy-side update() would re-run
# the optimizer on data that may no longer be in scope, and the ML
# DeltaAIC would then contradict the REML AIC rows shown for the same
# models. Comparisons that differ only in the RANDOM structure are
# untouched -- those ARE valid under REML (Pinheiro & Bates, Section
# 2.4.1, p. 83: the test "can also be used with models fit by REML, but
# only if both models have been fit by REML and if the fixed-effects
# specification is the same for both models").
#
# glmmTMB(REML = TRUE) reaches the same conclusion in its own words --
# anova.glmmTMB stops with "Can't compare REML fits with different
# fixed-effect components" -- but the mixed pair path wrapped that abort
# in tryCatch and en-dashed the whole change column, an answer-shaped
# absence in place of an engine that had said no. The structural test
# above answers for both engines, so which engine holds the fit cannot
# change whether the user is told.
check_nested_reml_pair <- function(fit_prev, fit_curr) {
  if (!(is_reml_pair_fit(fit_prev) && is_reml_pair_fit(fit_curr))) {
    return(invisible(NULL))
  }
  if (identical(fixed_terms_key(fit_prev), fixed_terms_key(fit_curr))) {
    return(invisible(NULL))
  }
  # The remedy is the engine's own switch, and the two engines spell it
  # differently: `method = "ML"` for nlme, `REML = FALSE` for glmmTMB.
  refit_hint <- if (is_reml_glmmTMB_fit(fit_prev)) {
    "`update(m1, REML = FALSE)`"
  } else if (inherits(fit_prev, "mmrm")) {
    "`update(m1, reml = FALSE)`"
  } else {
    "`update(m1, method = \"ML\")`"
  }
  spicy_abort(
    c(
      paste0(
        "`nested = TRUE` cannot compare REML fits whose fixed effects ",
        "differ."
      ),
      "i" = paste0(
        "The restricted likelihood depends on the fixed-effects design ",
        "matrix, so the two criteria are not on a common scale and the ",
        "likelihood-ratio test is not valid (Pinheiro & Bates 2000, ",
        "Section 2.4.2)."
      ),
      "i" = sprintf(
        "Refit both models by maximum likelihood, e.g. %s, then compare.",
        refit_hint
      ),
      "i" = paste0(
        "REML comparisons stay valid when only the ",
        if (inherits(fit_prev, "mmrm")) "covariance" else "random",
        " structure differs."
      )
    ),
    class = "spicy_invalid_input"
  )
}


# ---- Cross-engine guard (mixed-effects router) ---------------------------

# Which engine fitted a mixed-effects model, or NA for a fit the mixed
# router does not claim. The three engines of the router are lme4
# (lmerMod / glmerMod, lmerTest decorations included), glmmTMB and nlme.
nested_mixed_engine <- function(fit) {
  if (inherits(fit, c("merMod", "lmerModLmerTest"))) {
    return("lme4")
  }
  if (inherits(fit, "glmmTMB")) {
    return("glmmTMB")
  }
  if (inherits(fit, "lme")) {
    return("nlme")
  }
  NA_character_
}

# Refuse a hierarchy whose two mixed-effects fits come from DIFFERENT
# engines.
#
# Change statistics on this route come from the engine's own two-model
# anova(), and no engine's method accepts a fit from another:
# anova.merMod handed a glmmTMB object aborts, and so does the reverse.
# The abort was caught by the tryCatch in compute_one_pair_mixed() and
# turned into an all-NA row, so the table rendered with no change rows
# and not a word about why -- the answer-shaped absence that the REML
# refusal exists to end. Measured on sleepstudy, BOTH ways: a
# lmer-REML + glmmTMB-REML pair and a lmer-ML + glmmTMB-ML pair both
# came back all-NA and both rendered silently, so this is not a REML
# question and widening the REML predicate would not have closed it.
#
# Decided BEFORE check_nested_reml_pair(): its remedy is to refit by
# maximum likelihood, which does not make two engines comparable.
check_nested_mixed_engine_pair <- function(fit_prev, fit_curr) {
  engine_prev <- nested_mixed_engine(fit_prev)
  engine_curr <- nested_mixed_engine(fit_curr)
  if (
    is.na(engine_prev) ||
      is.na(engine_curr) ||
      identical(engine_prev, engine_curr)
  ) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      paste0(
        "`nested = TRUE` cannot compare mixed-effects fits from ",
        "different engines."
      ),
      "x" = sprintf("Fitted by %s, then %s.", engine_prev, engine_curr),
      "i" = paste0(
        "Change statistics come from the engine's own model-comparison ",
        "method, and no engine's `anova()` accepts a fit produced by ",
        "another."
      ),
      "i" = paste0(
        "Refit one of the two with the other's engine, or render the ",
        "models side by side with `nested = FALSE`."
      )
    ),
    class = "spicy_invalid_input"
  )
}


# ---- Absorbed fixed-effects guard (fixest) -------------------------------

# Signature of a fixest fit's ABSORBED fixed-effects structure: the
# absorbed TERMS, sorted, joined by "&".
#
# `fixef_terms` is the field that distinguishes `| id` from `| id[t]`
# ("id" against "id", "id[[t]]"): the varying-slope form absorbs one
# coefficient per unit on top of the unit intercepts -- 30 extra
# parameters on a 30-unit panel, logLik df 32 against 62 -- for the same
# covariate set. Read through `fixef_vars`, both fits carried the key
# "id", the guard stayed silent, and the chi-square published measured
# the change in the absorbed structure and nothing else. fixest sets
# `fixef_terms` only when a slope is involved, so a plain `| id + g` fit
# has none and falls back to `fixef_vars`, the documented dimension-name
# field ("The names of each fixed-effect dimension", ?feols Value), NULL
# for a fit with no `| fe` part -- which is a structure like any other
# and gets the empty key.
#
# The key is SORTED, so the order the dimensions were written in is not
# a structure: `| Origin + Year` and `| Year + Origin` absorb the same
# set of dummies and compare.
fixest_fe_key <- function(fit) {
  fe_terms <- fit$fixef_terms %||% fit$fixef_vars %||% character(0)
  paste(sort(as.character(fe_terms)), collapse = "&")
}

# Refuse a likelihood-ratio comparison of two fixest fits that absorbed
# DIFFERENT fixed-effects structures.
#
# fixest counts every absorbed level as an estimated parameter: on the
# `trade` data, logLik() reports df 17 for one FE dimension and 32 for
# two. The LRT built from those likelihoods then measures the change in
# the FE structure alongside the change in the coefficients, and the two
# are not separable -- measured on that pair, DeltaChi2 10656.65 with
# p = 0, a number that says nothing about the covariate the user added.
# Within a SHARED structure the absorbed levels contribute the same
# constant to both sides and the test is exactly the one the user meant,
# so that pair is untouched.
#
# The check is structural (which dimensions were absorbed), not
# numerical (how many levels): two fits absorbing the same factor on
# different subsamples are caught earlier, by the sample-size gate.
check_nested_fixest_fe_pair <- function(fit_prev, fit_curr) {
  if (!(inherits(fit_prev, "fixest") && inherits(fit_curr, "fixest"))) {
    return(invisible(NULL))
  }
  if (identical(fixest_fe_key(fit_prev), fixest_fe_key(fit_curr))) {
    return(invisible(NULL))
  }
  # Named from the same field the key reads, so the sentence names what
  # actually differed: `| id` against `| id[t]` reads "id" against
  # "id + id[[t]]", not "id" against "id".
  describe <- function(fit) {
    fe <- as.character(fit$fixef_terms %||% fit$fixef_vars %||% character(0))
    if (length(fe) == 0L) "none" else paste(fe, collapse = " + ")
  }
  spicy_abort(
    c(
      paste0(
        "`nested = TRUE` cannot compare fixest fits that absorbed ",
        "different fixed effects."
      ),
      "x" = sprintf(
        "Absorbed: %s, then %s.",
        describe(fit_prev),
        describe(fit_curr)
      ),
      "i" = paste0(
        "fixest counts every absorbed level as an estimated parameter, ",
        "so a likelihood-ratio test across two structures measures the ",
        "change in the fixed effects together with the change in the ",
        "coefficients, and the two cannot be separated."
      ),
      "i" = paste0(
        "Hold the `| fe` part fixed across the hierarchy, or render the ",
        "models side by side with `nested = FALSE`."
      )
    ),
    class = "spicy_invalid_input"
  )
}


# ---- Public-internal entry point -----------------------------------------

# Compute pairwise nested-comparison statistics for all adjacent pairs
# in `fits`. Returns a wide-by-row data.frame with one row per pair
# (M2 vs M1, M3 vs M2, ...) and one column per change token. Used by
# attach_nested_stats_to_frames() to fold the change stats into each
# model's fit_stats so the renderer emits them as table rows.
#
# `frames`, `vcov_list` and `cluster_list` (one entry per fit) carry the
# variance the coefficients were computed with. Under a non-classical
# vcov the change test of a pair becomes the Wald test of the block the
# current model adds, on the current model's matrix (see
# nested_wald_change()); without them every pair keeps its classical
# test.
#
# `k_offset` numbers the pairs from a later model: a panel of a stacked
# table compares model k with model k - 1 alone, as a pair of two fits
# whose messages still name models k - 1 and k.
#
# `mi` holds, for each model fitted on imputed data, its fits and the
# `cluster` of the call (NULL for another model): such a pair has the
# change statistics of .mi_change_row() (R/regression_pool.R).
compute_nested_comparisons <- function(
  fits,
  frames = NULL,
  vcov_list = NULL,
  cluster_list = NULL,
  k_offset = 0L,
  mi = NULL
) {
  if (length(fits) < 2L) {
    return(empty_nested_comparisons())
  }
  fits <- lapply(fits, .multinom_on_held_rows)
  result <- vector("list", length(fits) - 1L)
  mixed_classes <- c("merMod", "lmerModLmerTest", "glmmTMB", "lme")
  is_mixed <- function(fit) inherits(fit, mixed_classes)
  for (k in seq_len(length(fits) - 1L)) {
    if (length(c(mi[[k]], mi[[k + 1L]]))) {
      result[[k]] <- .mi_change_row(
        mi[[k]],
        mi[[k + 1L]],
        frames[[k + 1L]],
        vcov_list[[k + 1L]],
        k + k_offset
      )
      next
    }
    fit_prev <- fits[[k]]
    fit_curr <- fits[[k + 1L]]
    check_nested_mixed_engine_pair(fit_prev, fit_curr)
    check_nested_reml_pair(fit_prev, fit_curr)
    check_nested_fixest_fe_pair(fit_prev, fit_curr)
    pair_mixed <- is_mixed(fit_prev) && is_mixed(fit_curr)
    pair_glm <- inherits(fit_prev, "glm") && inherits(fit_curr, "glm")
    # Every class that carries a likelihood has a nested likelihood-ratio
    # test and none of them has a classical R^2. Until 0.13 only coxph and
    # multinom were routed here by name; survreg / polr / clm / gls /
    # betareg / zeroinfl / ... fell through to the lm path, which reads
    # summary()$r.squared and died with a bare, locale-translated base
    # error. The predicate replaces that whitelist: a likelihood is the
    # thing that makes an LRT possible, so ask for a likelihood.
    pair_lrt <- is_likelihood_pair(fit_prev, fit_curr)
    pair_rq <- inherits(fit_prev, "rq") && inherits(fit_curr, "rq")
    # rms is decided before the generic paths because it fits BOTH of
    # them wrongly: lrm / Glm layer "glm" and ols layers "lm" into their
    # class vectors, so the pair would ride a route whose anova() call
    # lands on the single-fit Wald test anova.rms. See
    # compute_one_pair_rms().
    pair_rms <- is_rms_pair(fit_prev, fit_curr)
    # Two models fitted on different data have no change statistic: the
    # pair keeps empty change rows and a warning that says what differs.
    mismatch <- nested_data_mismatch(fit_prev, fit_curr)
    if (!is.null(mismatch)) {
      warn_nested_pair_skipped(NULL, k + k_offset, reason = mismatch)
      result[[k]] <- nested_empty_pair_row(k + k_offset)
      next
    }
    # The Wald test is settled BEFORE the classical route runs, so a pair
    # it refuses (a previous model that is not a subset of the current
    # one) is refused for that reason and not for one the route finds.
    wald <- nested_wald_change(
      fit_prev,
      fit_curr,
      frame = frames[[k + 1L]],
      vcov = vcov_list[[k + 1L]],
      cluster = cluster_list[[k + 1L]],
      k = k + k_offset
    )
    stats <- if (pair_rms) {
      compute_one_pair_rms(fit_prev, fit_curr)
    } else if (pair_mixed) {
      compute_one_pair_mixed(fit_prev, fit_curr, k = k + k_offset)
    } else if (pair_rq) {
      compute_one_pair_rq(fit_prev, fit_curr, k = k + k_offset)
    } else if (pair_glm || pair_lrt) {
      compute_one_pair_lrt(fit_prev, fit_curr)
    } else {
      compute_one_pair_lm(fit_prev, fit_curr, k = k + k_offset)
    }
    if (!is.null(wald)) {
      # The Wald test replaces the pair's classical test and its p: the
      # partial F on the least-squares and quantile routes and for a glm
      # whose dispersion is estimated, the likelihood-ratio chi-square
      # everywhere else. Delta R^2, the
      # information criteria and the deviance do not depend on the vcov.
      f_route <- !pair_rms &&
        !pair_mixed &&
        (pair_rq ||
          is_dispersion_pair(fit_prev, fit_curr) ||
          !(pair_glm || pair_lrt))
      stats[[if (f_route) "f_change" else "lrt_change"]] <- NA_real_
      stats$p_change <- wald$p
    }
    if (
      is.null(wald) &&
        is.na(stats$f_change) &&
        is.na(stats$lrt_change) &&
        !isTRUE(stats$warned)
    ) {
      warn_nested_no_test(fit_prev, fit_curr, k + k_offset, stats$signed_lr)
    }
    result[[k]] <- data.frame(
      comparison = sprintf(
        "Model %d vs Model %d",
        k + 1L + k_offset,
        k + k_offset
      ),
      r2_change = stats$r2_change,
      adj_r2_change = stats$adj_r2_change,
      f_change = stats$f_change,
      f2_change = stats$f2_change,
      lrt_change = stats$lrt_change,
      aic_change = stats$aic_change,
      aicc_change = stats$aicc_change,
      bic_change = stats$bic_change,
      deviance_change = stats$deviance_change,
      p_change = stats$p_change,
      change_df1 = stats$change_df1,
      change_df2 = stats$change_df2,
      wald_f_change = wald$f %||% NA_real_,
      wald_chi2_change = wald$chi2 %||% NA_real_,
      wald_df1 = wald$df1 %||% NA_real_,
      wald_df2 = wald$df2 %||% NA_real_,
      stringsAsFactors = FALSE
    )
  }
  out <- do.call(rbind, result)
  rownames(out) <- NULL
  out
}

# The row of a pair that has no change statistic: every column NA.
nested_empty_pair_row <- function(k) {
  data.frame(
    comparison = sprintf("Model %d vs Model %d", k + 1L, k),
    r2_change = NA_real_,
    adj_r2_change = NA_real_,
    f_change = NA_real_,
    f2_change = NA_real_,
    lrt_change = NA_real_,
    aic_change = NA_real_,
    aicc_change = NA_real_,
    bic_change = NA_real_,
    deviance_change = NA_real_,
    p_change = NA_real_,
    change_df1 = NA_real_,
    change_df2 = NA_real_,
    wald_f_change = NA_real_,
    wald_chi2_change = NA_real_,
    wald_df1 = NA_real_,
    wald_df2 = NA_real_,
    stringsAsFactors = FALSE
  )
}


# ---- Wald change test under a non-classical vcov -------------------------

# The change test of a pair follows the variance of the coefficients.
# Under the classical vcov a pair keeps its classical test (partial F,
# likelihood ratio, anova.rq). Under any other -- HC*, CR*, bootstrap,
# jackknife, a quantile estimator other than nid, or a robust variance
# the fit carries itself (fixest, survreg(robust = TRUE), rms::robcov())
# -- the change test is the Wald test of the block the current model
# adds, on the current model's matrix, the one its coefficient rows were
# computed from:
#
#   W = b' V^-1 b,  b the added coefficients, V their block of the matrix.
#
# Its reference distribution is the one of the current model's
# coefficient rows (their test_type), so the block test and the rows
# beside it never disagree on the regime:
#   * t rows: F = W / q on (q, df), df the rows' residual df -- the
#     convention of lmtest::waldtest(test = "F") and
#     car::linearHypothesis(); fixest uses its own t df, as
#     fixest::wald() does.
#   * t rows under clubSandwich CR0-CR3 (Satterthwaite per coefficient):
#     the HTZ test of clubSandwich::Wald_test(), the small-sample
#     correction of the coefficient tests (Pustejovsky & Tipton 2018).
#   * t rows under "kenward-roger": the scaled F of pbkrtest::KRmodcomp()
#     (.kr_f_test()), on its own denominator df.
#   * z rows: W on q degrees of freedom, chi-square -- the convention of
#     lmtest::waldtest(test = "Chisq").
#
# Returns NULL when the pair keeps its classical test, otherwise
# list(f, chi2, df1, df2, p) with the statistic of the other regime NA.
nested_wald_change <- function(fit_prev, fit_curr, frame, vcov, cluster, k) {
  if (is.null(frame)) {
    return(NULL)
  }
  spec <- if (is.null(vcov)) "classical" else vcov
  # A quantile pair keeps anova.rq()'s Wald test under "nid", which is
  # the matrix that test is built on, and under "rank", whose inversion
  # yields intervals and no matrix at all.
  if (inherits(fit_curr, "rq") && spec %in% c("nid", "rank")) {
    return(NULL)
  }
  classical <- .is_model_vcov(spec)
  if (classical && !nested_own_robust_vcov(fit_curr)) {
    return(NULL)
  }
  V <- frame$info$vcov_matrix %||%
    nested_wald_vcov(fit_curr, spec, classical, cluster)

  cf_prev <- nested_wald_coefs(fit_prev)
  cf_curr <- nested_wald_coefs(fit_curr)
  missing <- setdiff(names(cf_prev), names(cf_curr))
  # A regressor that one model instruments ("fit_e") and the other does
  # not: the pair is not nested and has no change test under any variance.
  if (length(missing) > 0L && .fixest_instrumented_apart(fit_prev, fit_curr)) {
    return(NULL)
  }
  if (length(missing) > 0L) {
    spicy_abort(
      c(
        sprintf(
          "`nested = TRUE` cannot test Model %d against Model %d.",
          k + 1L,
          k
        ),
        "x" = sprintf(
          "Coefficient(s) of Model %d absent from Model %d: %s.",
          k,
          k + 1L,
          paste0("`", missing, "`", collapse = ", ")
        ),
        "i" = paste0(
          "Under a non-classical `vcov`, the change test is the Wald ",
          "test of the coefficients the larger model adds, so every ",
          "coefficient of the smaller model must appear, under the same ",
          "name, in the larger one."
        ),
        "i" = paste0(
          "Code the predictors the same way in both models (contrasts, ",
          "transformations), or compare them under the classical `vcov`."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  block <- setdiff(names(cf_curr)[!is.na(cf_curr)], names(cf_prev))

  smooth <- nested_smooth_coef_names(fit_curr)
  if (any(block %in% smooth)) {
    spicy_abort(
      c(
        sprintf(
          paste0(
            "`nested = TRUE` with `vcov = \"%s\"` cannot test the smooth ",
            "term(s) that Model %d adds."
          ),
          spec,
          k + 1L
        ),
        "i" = paste0(
          "The robust change test is a Wald test of the added ",
          "coefficients, and a Wald test on penalized spline coefficients ",
          "is not a test of the smooth term."
        ),
        "i" = paste0(
          "Add parametric terms only, or compare the models under the ",
          "classical `vcov`."
        )
      ),
      class = "spicy_invalid_input"
    )
  }

  q <- length(block)
  nm <- rownames(V)
  if (is.null(nm)) {
    # Unnamed matrix (a survreg): its leading rows are
    # the coefficients, the extra rows the scale parameters -- the
    # position fallback compute_coef_inference() applies.
    nm <- c(names(cf_curr), rep("", nrow(V)))[seq_len(nrow(V))]
  }
  if (inherits(fit_curr, "rms")) {
    nm <- .rms_normalise_names(nm)
  }
  if (inherits(fit_curr, "clm")) {
    # The same order, under the names of nested_wald_coefs().
    nm <- names(cf_curr)[!is.na(cf_curr)]
  }
  idx <- match(block, nm)
  b <- cf_curr[block]
  W <- if (q > 0L && !anyNA(idx)) {
    Vb <- as.matrix(V)[idx, idx, drop = FALSE]
    # A block of the variance that cannot be inverted: a cluster-robust
    # matrix has rank at most the number of clusters, and an added
    # coefficient may be collinear with the others. The rank is read
    # first. solve() stops only when the reciprocal condition number
    # falls under the machine precision, which a block of deficient rank
    # may or may not do from one platform to the next (7e-17 for a rank
    # of 2 on four coefficients, where the precision is 2e-16). A block
    # that is not finite has no rank (NA): qr() stops on it and solve()
    # returns NaN without a word. The HC3 matrix of an lm with a leverage
    # of 1 is such a block (sandwich 3.1-3, measured 2026-12-18).
    rk <- if (all(is.finite(Vb))) qr(Vb)$rank else NA_integer_
    if (is.na(rk) || rk < q) {
      warn_nested_wald_singular(k, q, rk)
      NA_real_
    } else {
      tryCatch(
        as.numeric(crossprod(b, solve(Vb, b))),
        # nocov start
        # qr() reads a deficient rank wherever solve() would stop.
        error = function(e) {
          warn_nested_wald_singular(k, q, rk)
          NA_real_
        }
        # nocov end
      )
    }
  } else {
    NA_real_
  }

  b_rows <- frame$coefs[
    frame$coefs$estimate_type %in% "B" & !(frame$coefs$is_ref %in% TRUE),
    ,
    drop = FALSE
  ]
  t_rows <- identical(unique(stats::na.omit(b_rows$test_type)), "t")

  if (t_rows && inherits(V, "vcovCR") && !identical(spec, "CR1S") && q > 0L) {
    wt <- .htz_wald_test(fit_curr, clubSandwich::constrain_zero(block), V)
    if (!is.null(wt)) {
      return(wt)
    }
  }

  # The Kenward-Roger F of the block, on its own denominator df.
  if (identical(spec, .KR_VCOV) && q > 0L) {
    return(.kr_f_test(fit_curr, diag(length(cf_curr))[idx, , drop = FALSE], V))
  }

  df2 <- if (!t_rows) {
    Inf
  } else if (inherits(fit_curr, "fixest")) {
    as.numeric(attr(V, "df.t") %||% Inf)
  } else {
    d <- unique(b_rows$df[is.finite(b_rows$df)])
    if (length(d) == 1L) d else scalar_or_na(stats::df.residual(fit_curr))
  }
  if (is.finite(df2)) {
    f <- W / q
    return(list(
      f = f,
      chi2 = NA_real_,
      df1 = q,
      df2 = df2,
      p = stats::pf(f, q, df2, lower.tail = FALSE)
    ))
  }
  list(
    f = NA_real_,
    chi2 = W,
    df1 = q,
    df2 = Inf,
    p = stats::pchisq(W, q, lower.tail = FALSE)
  )
}

# TRUE when the fit carries a robust variance of its own, which its
# coefficient rows report under the classical `vcov` token: a fixest
# fit estimated with a non-iid vcov, a coxph or survreg fit with
# `robust = TRUE` or clusters, an rms fit passed through robcov() or
# bootcov() or a cph fit with a cluster() term.
nested_own_robust_vcov <- function(fit) {
  if (inherits(fit, "fixest")) {
    vt <- attr(fit$cov.scaled, "vcov_type")
    return(!is.null(vt) && !identical(toupper(vt), "IID"))
  }
  if (inherits(fit, "rms")) {
    return(.rms_has_own_vcov(fit))
  }
  inherits(fit, c("survreg", "coxph")) && !is.null(fit$naive.var)
}

# The matrix of the current model when its frame did not keep one: the
# requested estimator, or the fit's own variance under the classical
# token. Deterministic, so it equals the matrix the coefficient rows
# were computed from (the resamplers, the only random estimators, store
# theirs on the frame).
nested_wald_vcov <- function(fit, spec, classical, cluster) {
  if (inherits(fit, "fixest")) {
    return(fit$cov.scaled)
  }
  if (classical) {
    return(.fit_vcov(fit))
  }
  compute_model_vcov(fit, type = spec, cluster = cluster)
}

# The coefficient vector of a fit, named as its vcov matrix is: the
# fixed effects of a mixed model, the "<outcome>:<term>" names of a
# multinom, the "(Intercept)" spelling for rms.
nested_wald_coefs <- function(fit) {
  if (inherits(fit, "merMod")) {
    return(lme4::fixef(fit))
  }
  if (inherits(fit, "lme")) {
    return(nlme::fixef(fit))
  }
  if (inherits(fit, "glmmTMB")) {
    return(glmmTMB::fixef(fit)$cond)
  }
  if (inherits(fit, "rms")) {
    return(.rms_coef_named(fit))
  }
  cf <- stats::coef(fit)
  if (is.matrix(cf)) {
    nm <- outer(rownames(cf), colnames(cf), paste, sep = ":")
    cf <- stats::setNames(as.vector(t(cf)), as.vector(t(nm)))
  }
  if (inherits(fit, "multinom")) {
    # The same columns for each outcome.
    cf[!.multinom_estimated(fit)] <- NA_real_
  }
  if (inherits(fit, "clm")) {
    # The cut-points under one name with or without nominal effects, and the
    # scale effects apart from the location ones, whose names they repeat.
    names(cf) <- c(
      sub("\\.\\(Intercept\\)$", "", names(fit$alpha)),
      names(fit$beta),
      sprintf("%s (scale)", names(fit$zeta))
    )
  }
  cf
}

# Names of the penalized smooth coefficients of an mgcv fit, empty for
# every other class.
nested_smooth_coef_names <- function(fit) {
  if (!inherits(fit, "gam") || length(fit$smooth) == 0L) {
    return(character(0))
  }
  nm <- names(stats::coef(fit))
  unlist(lapply(fit$smooth, function(s) nm[s$first.para:s$last.para]))
}

# Places the Wald change rows in `show_fit_stats` right after the first
# classical test row the table shows (f_change or lrt_change), so the test
# that p_change belongs to is always on the table. Only the rows some
# pair filled are added; a hierarchy under the classical vcov gets none.
insert_wald_change_tokens <- function(show_fit_stats, frames) {
  filled <- function(key) {
    any(vapply(
      frames,
      function(fr) is.finite(scalar_or_na(fr$info$fit_stats[[key]])),
      logical(1)
    ))
  }
  wald <- .NESTED_WALD_CHANGE_TOKENS
  wald <- wald[vapply(wald, filled, logical(1))]
  anchor <- match(c("f_change", "lrt_change"), show_fit_stats)
  anchor <- anchor[!is.na(anchor)]
  if (length(wald) == 0L || length(anchor) == 0L) {
    return(show_fit_stats)
  }
  append(show_fit_stats, wald, after = min(anchor))
}


# ---- Per-pair lm computation ---------------------------------------------

# All ten tokens are computed in a single pass; the renderer subsets
# to what's in `show_fit_stats`. Returning the full set keeps the
# function easy to test (no token-selection branching here). The df of
# the test, `change_df1` and `change_df2`, travel with them: the five
# per-pair functions return the same names.
compute_one_pair_lm <- function(fit_prev, fit_curr, k = NULL) {
  na <- list(
    r2_change = NA_real_,
    adj_r2_change = NA_real_,
    f_change = NA_real_,
    f2_change = NA_real_,
    lrt_change = NA_real_,
    aic_change = NA_real_,
    aicc_change = NA_real_,
    bic_change = NA_real_,
    deviance_change = NA_real_,
    p_change = NA_real_,
    change_df1 = NA_real_,
    change_df2 = NA_real_
  )
  # An ols is the lm it also is: rms's anova() and summary() describe a
  # single fit, and lm's methods give the partial F, the R-squared and
  # the likelihood of its lm twin.
  if (is_ols_pair(fit_prev, fit_curr)) {
    fit_prev <- structure(fit_prev, class = "lm")
    fit_curr <- structure(fit_curr, class = "lm")
  }

  av <- nested_pair_anova(fit_prev, fit_curr)
  if (!usable_anova_table(av$value)) {
    warn_nested_pair_skipped(av$cnd, k)
    return(c(na, warned = TRUE))
  }
  av <- av$value

  # Every quantity below goes through scalar_or_na(): a least-squares
  # family that is not `lm` need not define all of them. MASS::rlm has
  # summary()$r.squared but NOT adj.r.squared (length 0); nls has
  # neither; rms::ols raises on deviance(). Reading them raw produced a
  # zero-length column and a bare "arguments imply differing number of
  # rows" abort in the data.frame() below.
  sm_prev <- summary(fit_prev)
  sm_curr <- summary(fit_curr)
  r2_p <- scalar_or_na(sm_prev$r.squared)
  r2_c <- scalar_or_na(sm_curr$r.squared)
  adj_r2_p <- scalar_or_na(sm_prev$adj.r.squared)
  adj_r2_c <- scalar_or_na(sm_curr$adj.r.squared)

  F_col <- if ("F" %in% names(av)) "F" else "F value"
  F_stat <- scalar_or_na(av[[F_col]][2])
  p_val <- scalar_or_na(av[["Pr(>F)"]][2])
  # The df of that F, as anova.lm and anova.nls print them.
  df1 <- scalar_or_na(av[["Df"]][2])
  df2 <- scalar_or_na(av[["Res.Df"]][2])

  f2_change <- if (is.finite(r2_c) && r2_c < 1) {
    (r2_c - r2_p) / (1 - r2_c)
  } else {
    NA_real_
  }

  # LRT -- asymptotic chi^2 via -2 (l_prev - l_curr). For lm with
  # constant sigma^2 assumption this matches anova(... test = "LRT") output.
  ll_prev <- tryCatch(as.numeric(stats::logLik(fit_prev)), error = function(e) {
    NA_real_
  })
  ll_curr <- tryCatch(as.numeric(stats::logLik(fit_curr)), error = function(e) {
    NA_real_
  })
  lrt_stat <- -2 * (ll_prev - ll_curr)

  aic_p <- ic_or_na(stats::AIC, fit_prev)
  aic_c <- ic_or_na(stats::AIC, fit_curr)
  bic_p <- ic_or_na(stats::BIC, fit_prev)
  bic_c <- ic_or_na(stats::BIC, fit_curr)

  aicc_p <- aicc_of(fit_prev, aic_p)
  aicc_c <- aicc_of(fit_curr, aic_c)

  dev_p <- deviance_or_na(fit_prev)
  dev_c <- deviance_or_na(fit_curr)

  list(
    r2_change = r2_c - r2_p,
    adj_r2_change = adj_r2_c - adj_r2_p,
    f_change = F_stat,
    f2_change = f2_change,
    lrt_change = lrt_stat,
    aic_change = aic_c - aic_p,
    aicc_change = aicc_c - aicc_p,
    bic_change = bic_c - bic_p,
    deviance_change = dev_p - dev_c, # positive when m_curr fits better
    p_change = p_val,
    change_df1 = df1,
    change_df2 = df2
  )
}


# ---- Per-pair likelihood computation (Phase 3 Step 6) --------------------

# Per-pair statistics for ANY nested pair of likelihood fits: glm, which
# it was written for, and since 0.13 every other class with a
# likelihood -- coxph, multinom, survreg, polr, clm, gls, betareg,
# zeroinfl, hurdle, mlogit, flexsurvreg, fixest, rms::lrm / cph. It was
# called `compute_one_pair_glm` until it stopped being about glm; the
# name now says what routes a pair here, which is the test it computes.
#
# The statistic is the LRT chi-square (Hosmer, Lemeshow & Sturdivant
# 2013 Section 2.4; Long & Freese 2014 Section 3.2.4) -- the canonical hierarchical test,
# mirroring the role of partial F in lm. It is read off the class's own
# anova() table where one exists, and recomputed from the likelihoods
# otherwise. Variance-explained tokens (r2_change, adj_r2_change,
# f_change, f2_change) are NA here: the residual-sum-of-squares
# partition does not apply outside the least-squares framework. AIC /
# AICc / BIC / Deltadeviance / Deltachi^2 / p_change are all meaningful
# and computed.
compute_one_pair_lrt <- function(fit_prev, fit_curr) {
  na <- list(
    r2_change = NA_real_,
    adj_r2_change = NA_real_,
    f_change = NA_real_,
    f2_change = NA_real_,
    lrt_change = NA_real_,
    aic_change = NA_real_,
    aicc_change = NA_real_,
    bic_change = NA_real_,
    deviance_change = NA_real_,
    p_change = NA_real_,
    change_df1 = NA_real_,
    change_df2 = NA_real_
  )

  # Likelihoods -- and so AIC, BIC, deviance and any LRT built from them
  # -- fitted on different samples are not comparable at all. Settle that
  # BEFORE asking anova(), because anova() will fail for a reason that is
  # about the samples and not about the comparison, and the refusal below
  # would then relay a misleading sentence. The public path never gets
  # here with mismatched n (validate_nested_alignment() refuses first); a
  # direct internal call can, and gets the all-NA contract rather than a
  # plausible-looking number.
  if (nobs_conflict(fit_prev, fit_curr)) {
    return(na)
  }

  av <- nested_lrt_anova(fit_prev, fit_curr)

  if (is.null(av) && !comparable_nobs(fit_prev, fit_curr)) {
    return(na)
  }

  # Column names vary across R versions and model classes: "Deviance" +
  # "Pr(>Chi)" is standard for binomial / poisson; "Pr(>F)" appears for quasi-
  # families when test = "F" is the natural test; anova.coxph reports the LRT as
  # "Chisq" + "Pr(>|Chi|)"; anova.multinom and anova.polr as "LR stat." +
  # "Pr(Chi)"; anova.clm as "LR.stat" + "Pr(>Chisq)"; anova.gls as "L.Ratio" +
  # "p-value". Look up defensively, new names appended LAST so glm/coxph
  # priority is untouched.
  lrt_col <- intersect(
    c(
      "Deviance",
      "scaled dev.",
      "LRT",
      "Chisq",
      "LR stat.",
      "LR.stat",
      "L.Ratio"
    ),
    names(av)
  )
  p_col <- intersect(
    c("Pr(>Chi)", "Pr(>Chisq)", "Pr(>|Chi|)", "Pr(>F)", "Pr(Chi)", "p-value"),
    names(av)
  )
  lrt_stat <- if (length(lrt_col) > 0L) {
    scalar_or_na(av[[lrt_col[1L]]][2L])
  } else {
    NA_real_
  }
  p_val <- if (length(p_col) > 0L) {
    scalar_or_na(av[[p_col[1L]]][2L])
  } else {
    NA_real_
  }
  lrt_df <- anova_test_df(av)
  # anova.gls() and anova.coxph() print the absolute value of the ratio: a
  # negative one gets its sign back, for the rule below to refuse it.
  signed_lr <- signed_lr_of_anova(av)
  if (isTRUE(signed_lr <= 0)) {
    lrt_stat <- signed_lr
  }

  # anova.glm() prints the raw deviance difference but computes its p on
  # that difference divided by the dispersion of the larger model. The
  # two agree for binomial and poisson (dispersion 1). For a family that
  # estimates it (gaussian, Gamma, inverse.gaussian, quasi*), and for a
  # gam, which reaches anova.glm() through anova.gam(), divide by the
  # same dispersion so the statistic is the one behind the p (#6).
  # MASS::glm.nb reports its own "LR stat." column and is not touched.
  if (
    identical(lrt_col[1L], "Deviance") &&
      inherits(fit_prev, "glm") &&
      inherits(fit_curr, "glm")
  ) {
    lrt_stat <- scalar_or_na(lrt_stat / .glm_dispersion_quiet(fit_curr))
  }

  lrt_stat <- .lr_within_tol(lrt_stat)
  if (isTRUE(lrt_stat == 0)) {
    p_val <- 1
  }

  # The table is read, not trusted. Hand the models the other way round
  # and anova.survreg answers Deviance -12.37 on Df -1 with Pr(>Chi)
  # .0004 -- a negative chi-square carrying a significant p, printed
  # straight into the table. anova.glm does the same (-9.12, .0025).
  # loglik_lrt() has always refused that pair; the two routes now apply
  # ONE rule, so which route served the number cannot change the answer.
  if (!lrt_admissible(lrt_stat, loglik_df_increase(fit_prev, fit_curr))) {
    lrt_stat <- NA_real_
    p_val <- NA_real_
  }

  # Several supported classes ship no two-model anova() method at all
  # (betareg, mlogit, pscl, flexsurv, fixest). For those -- and ONLY for
  # those; see nested_lrt_anova() -- the LRT is recomputed from the
  # likelihoods themselves: the same quantity anova.polr and anova.gls
  # report, and the one lmtest::lrtest() computes. Both members of the
  # pair are replaced at once so the statistic and its p-value always
  # come from the same computation.
  # A fixest pair is tested as its lm() or glm() twins are
  # (`fixest_twin_lrt()`), not from fixest's own log-likelihoods.
  fixest_pair <- inherits(fit_prev, "fixest") && inherits(fit_curr, "fixest")
  if (fixest_pair) {
    twin <- fixest_twin_lrt(fit_prev, fit_curr)
    lrt_stat <- twin$stat
    p_val <- twin$p
    lrt_df <- twin$df
  } else if (!is.finite(lrt_stat) || !is.finite(p_val)) {
    fallback <- loglik_lrt(fit_prev, fit_curr)
    if (!is.null(fallback)) {
      lrt_stat <- fallback$stat
      p_val <- fallback$p
      lrt_df <- fallback$df
    }
  }

  # A pair whose dispersion is estimated reports the F test of anova(),
  # not the scaled chi-square: one test per pair, in f_change.
  f_stat <- NA_real_
  df2 <- NA_real_
  if (is_dispersion_pair(fit_prev, fit_curr)) {
    ft <- dispersion_f_test(lrt_stat, fit_prev, fit_curr)
    f_stat <- ft$f
    p_val <- ft$p
    # A gaussian pair keeps the chi-square of its lm twin
    # (compute_one_pair_lm()), beside the F test that carries p_change.
    lrt_stat <- if (is_gaussian_glm(fit_prev) && is_gaussian_glm(fit_curr)) {
      -2 *
        (as.numeric(stats::logLik(fit_prev)) -
          as.numeric(stats::logLik(fit_curr)))
    } else {
      NA_real_
    }
    lrt_df <- ft$df1
    df2 <- ft$df2
  }

  aic_p <- ic_or_na(stats::AIC, fit_prev)
  aic_c <- ic_or_na(stats::AIC, fit_curr)
  bic_p <- ic_or_na(stats::BIC, fit_prev)
  bic_c <- ic_or_na(stats::BIC, fit_curr)

  aicc_p <- aicc_of(fit_prev, aic_p)
  aicc_c <- aicc_of(fit_curr, aic_c)

  dev_p <- deviance_or_na(fit_prev)
  dev_c <- deviance_or_na(fit_curr)

  list(
    r2_change = NA_real_,
    adj_r2_change = NA_real_,
    f_change = f_stat,
    f2_change = NA_real_,
    lrt_change = lrt_stat,
    aic_change = aic_c - aic_p,
    aicc_change = aicc_c - aicc_p,
    bic_change = bic_c - bic_p,
    deviance_change = dev_p - dev_c,
    p_change = p_val,
    change_df1 = lrt_df,
    change_df2 = df2
  )
}


# ---- anova() of a pair, and its failure ---------------------------------

# The two-model anova() of a pair: list(value, cnd), the table or NULL,
# and the condition anova() raised or NULL.
nested_pair_anova <- function(fit_prev, fit_curr) {
  if (inherits(fit_prev, "vglm") || inherits(fit_curr, "vglm")) {
    msg <- "a `vglm` fit is compared with another `vglm` fit, not with a `glm`"
    return(list(value = NULL, cnd = simpleCondition(msg)))
  }
  tryCatch(
    list(
      value = suppressWarnings(suppressMessages(
        stats::anova(fit_prev, fit_curr)
      )),
      cnd = NULL
    ),
    error = function(e) list(value = NULL, cnd = e)
  )
}

# The anova() of a pair of mixed models, or NULL with a warning.
#
# anova.merMod and anova.glmmTMB refuse two fits whose calls name
# different `data` or `subset` expressions ("all models must use the same
# subset", "all models must be fit to the same data object"): the text of
# the call stands for "the same data". Two lmer fits on the same 77 rows,
# the smaller with `subset = age > 8 & !is.na(Sex)` to align its sample
# on the larger one's `subset = age > 8`, were refused, and the change
# rows of the pair vanished without a word (2026-12-17). The condition
# itself is checked instead (nested_same_data()); when it holds, the
# comparison is asked again of a local copy of the second fit whose call
# names the `data` and `subset` of the first. The statistics remain
# anova()'s, its ML refit of REML fits included: refitML() works on the
# structures of the fit and evaluates no data. Any other failure, or a
# second refusal, leaves the change rows of the pair empty with a warning
# that relays the reason anova() gave.
nested_mixed_anova <- function(fit_prev, fit_curr, k = NULL) {
  av <- nested_pair_anova(fit_prev, fit_curr)
  if (!is.null(av$cnd) && nested_same_data(fit_prev, fit_curr)) {
    av <- nested_pair_anova(
      fit_prev,
      nested_with_call_data(fit_curr, fit_prev)
    )
  }
  if (usable_anova_table(av$value)) {
    return(av$value)
  }
  warn_nested_pair_skipped(av$cnd, k)
  NULL
}

# ---- Same data for the two models of a pair ------------------------------

# Two nested models compare only when they were fitted on the same data:
# the same number of rows, and the same values of every column their two
# model frames share, the response, the weights and the offset included.
# Row names are not compared: a copy of the data as a tibble drops them,
# and the rows stay the same. A character column and the factor made of
# it hold the same values. The test reads what each fit kept from the day
# it was fitted (nested_fit_frame()), so data changed since cannot make
# it pass; a class that keeps no frame has it rebuilt from the data of
# its call as they are now. Until 2026-12-17 only n was compared
# (nobs_conflict()): two lm, or two lme, fitted on different rows of the
# same size were compared without a word, and two mixed fits on data that
# differed in a shared predictor were compared once their calls were
# aligned.
#
# Without a frame for both fits, the response and the weights the fits
# kept are compared (nested_fit_response(), nested_fit_weights()): a
# fixest fit keeps no frame. NULL when the data are the same or cannot be
# read (n alone has been checked by validate_nested_alignment(), and no
# pair is refused for want of a frame), else the sentence that names what
# differs. A model with rows of zero weight and the same model fitted
# without them hold different rows: the sentence says that these rows
# alone differ (nested_mismatch_zero_weights()), where "189 rows, then
# 177" named two sets of data.
nested_data_mismatch <- function(fit_prev, fit_curr) {
  same <- function(a, b) {
    if (is.factor(a) != is.factor(b)) {
      a <- as.character(a)
      b <- as.character(b)
    }
    isTRUE(all.equal(a, b, check.attributes = FALSE))
  }
  a <- nested_fit_frame(fit_prev)
  b <- nested_fit_frame(fit_curr)
  if (is.null(a) || is.null(b)) {
    ya <- nested_fit_response(fit_prev)
    yb <- nested_fit_response(fit_curr)
    if (is.null(ya) || is.null(yb)) {
      return(NULL)
    }
    wa <- nested_fit_weights(fit_prev, NROW(ya))
    wb <- nested_fit_weights(fit_curr, NROW(yb))
    if (NROW(ya) != NROW(yb)) {
      return(
        nested_mismatch_zero_weights(
          list(unclass(ya)),
          list(unclass(yb)),
          wa,
          wb,
          same
        ) %||%
          nested_mismatch_rows(NROW(ya), NROW(yb))
      )
    }
    if (!same(unclass(ya), unclass(yb))) {
      return(nested_mismatch_response())
    }
    if (!is.null(wa) && !is.null(wb) && !same(wa, wb)) {
      return(nested_mismatch_sentence("the weights differ"))
    }
    return(NULL)
  }
  shared <- intersect(nested_frame_columns(a), nested_frame_columns(b))
  w <- function(mf) as.numeric(mf[["(weights)"]] %||% rep(1, nrow(mf)))
  if (nrow(a) != nrow(b)) {
    cols <- setdiff(shared, "(weights)")
    return(
      nested_mismatch_zero_weights(
        as.list(a)[cols],
        as.list(b)[cols],
        w(a),
        w(b),
        same
      ) %||%
        nested_mismatch_rows(nrow(a), nrow(b))
    )
  }
  resp <- tryCatch(
    deparse1(stats::formula(fit_curr)[[2L]]),
    error = function(e) NA_character_
  )
  if (resp %in% shared && !same(a[[resp]], b[[resp]])) {
    return(nested_mismatch_response())
  }
  if (!same(w(a), w(b))) {
    return(nested_mismatch_sentence("the weights differ"))
  }
  for (v in setdiff(shared, c(resp, "(weights)"))) {
    if (!same(a[[v]], b[[v]])) {
      return(
        nested_mismatch_sentence(
          if (identical(v, "(offset)")) {
            "the offsets differ"
          } else {
            sprintf("the values of `%s` differ", v)
          }
        )
      )
    }
  }
  NULL
}

# The columns of a model frame that hold data: the variables of its terms
# and the `(weights)`, `(offset)` columns. An mlogit frame also stores
# what the fit computed (`probabilities`, `linpred`), which differs from
# one model to the next on the same data. A frame without terms (the one
# nested_nlme_frame() builds) holds data only.
nested_frame_columns <- function(mf) {
  tt <- attr(mf, "terms")
  if (is.null(tt)) {
    return(names(mf))
  }
  vars <- vapply(as.list(attr(tt, "variables"))[-1L], deparse1, "")
  names(mf)[names(mf) %in% vars | startsWith(names(mf), "(")]
}

# TRUE when both frames could be read and hold the same data.
nested_same_data <- function(fit_prev, fit_curr) {
  !is.null(nested_fit_frame(fit_prev)) &&
    !is.null(nested_fit_frame(fit_curr)) &&
    is.null(nested_data_mismatch(fit_prev, fit_curr))
}

nested_mismatch_sentence <- function(what) {
  sprintf("The two models were fitted on different data: %s.", what)
}

nested_mismatch_rows <- function(n_prev, n_curr) {
  nested_mismatch_sentence(sprintf(
    "%d rows, then %d",
    as.integer(n_prev),
    as.integer(n_curr)
  ))
}

nested_mismatch_response <- function() {
  nested_mismatch_sentence(
    paste0(
      "the values of the response differ (other rows, rows in another ",
      "order, or other values)"
    )
  )
}

# Two fits whose data differ by rows of zero weight alone: one holds such
# rows and the other was fitted without them, and their rows of positive
# weight carry the same values and the same weights. The pair stays
# without change rows (anova() of two lm or glm fits compares the lengths
# of their residuals, which count these rows, and stops), and the
# sentence names the cause, with the remedy as its `hint`. `xa`, `xb`:
# the columns the two fits share, in the same order; `wa`, `wb`: one
# weight per row, NULL when unknown. NULL when the rows of positive
# weight are not the same.
nested_mismatch_zero_weights <- function(xa, xb, wa, wb, same) {
  if (is.null(wa) || is.null(wb)) {
    return(NULL)
  }
  keep_a <- !(wa %in% 0)
  keep_b <- !(wb %in% 0)
  if (all(keep_a, keep_b) || sum(keep_a) != sum(keep_b)) {
    return(NULL)
  }
  rows <- function(x, keep) {
    if (is.matrix(x)) x[keep, , drop = FALSE] else x[keep]
  }
  if (!same(wa[keep_a], wb[keep_b])) {
    return(NULL)
  }
  for (j in seq_along(xa)) {
    if (!same(rows(xa[[j]], keep_a), rows(xb[[j]], keep_b))) {
      return(NULL)
    }
  }
  structure(
    sprintf(
      paste0(
        "One model holds rows of zero weight that the other was fitted ",
        "without: %d such row(s), then %d."
      ),
      sum(!keep_a),
      sum(!keep_b)
    ),
    hint = paste0(
      "Drop the rows of zero weight from the data and refit, so that ",
      "the two models hold the same rows."
    )
  )
}

# The model frame a fit kept from the day it was fitted: `fit$model` (lm,
# glm, rq, and any fit made with `model = TRUE`), `fit@frame` (lme4),
# `fit$frame` (glmmTMB); for lme and gls the data nlme keeps
# (nested_nlme_frame()). Otherwise the frame rebuilt from the call, kept
# only when it has as many rows as the fit used (survreg's keeps the rows
# of a missing cluster). NULL when no frame is found.
nested_fit_frame <- function(fit) {
  if (inherits(fit, c("lme", "gls"))) {
    return(nested_nlme_frame(fit))
  }
  mf <- if (isS4(fit)) {
    tryCatch(fit@frame, error = function(e) NULL)
  } else if (is.list(fit)) {
    fit[["model"]] %||% fit[["frame"]]
  }
  if (is.data.frame(mf)) {
    return(mf)
  }
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  n <- if (inherits(fit, "multinom")) {
    # The frame has the rows of weight 0, which are not observations.
    nrow(fit$fitted.values)
  } else {
    scalar_or_na(tryCatch(.spicy_nobs(fit), error = function(e) NA_real_))
  }
  if (!is.data.frame(mf) || !isTRUE(nrow(mf) == n)) {
    return(NULL)
  }
  mf
}

# The frame of an lme or gls fit: the variables of its formulas, read in
# the rows the fit used (.nlme_get_data()). NULL when they are not found.
nested_nlme_frame <- function(fit) {
  d <- .nlme_get_data(fit)
  if (!is.data.frame(d)) {
    return(NULL)
  }
  vars <- c(
    all.vars(stats::formula(fit)),
    all.vars(nlme::getGroupsFormula(fit))
  )
  d[intersect(unique(vars), names(d))]
}

# The response a fit kept (`fit$y`: coxph, survreg, glm, an rms fit made
# with `y = TRUE`), NULL when it kept none. A fixest fit keeps neither a
# frame nor its response: its fitted values plus its residuals give the
# response back, the residuals of the second stage for an IV fit (checked
# by execution on feols, fepois, feglm, fenegbin and femlm fits,
# 2026-12-18). A lean fit keeps neither.
nested_fit_response <- function(fit) {
  if (isS4(fit) || !is.list(fit)) {
    return(NULL)
  }
  if (inherits(fit, "fixest")) {
    fv <- fit[["fitted.values"]]
    res <- if (.fixest_is_iv_second_stage(fit)) {
      fit[["iv_residuals"]]
    } else {
      fit[["residuals"]]
    }
    if (!is.numeric(fv) || !is.numeric(res) || length(fv) != length(res)) {
      return(NULL)
    }
    return(as.numeric(fv + res))
  }
  fit[["y"]]
}

# The prior weights a fit kept, one per row it used: all 1 when it kept
# none, NULL when they do not count `n` values (weights() pads those of
# an na.exclude fit). weights() of a fixest fit holds the rows the fit
# dropped as well: its own element is read.
nested_fit_weights <- function(fit, n) {
  w <- if (inherits(fit, "fixest")) {
    fit[["weights"]]
  } else {
    tryCatch(stats::weights(fit), error = function(e) NULL)
  }
  if (is.null(w)) {
    return(rep(1, n))
  }
  if (is.numeric(w) && length(w) == n) as.numeric(w)
}

# A copy of `fit` whose call names the `data` and `subset` of the call of
# `from`. Nothing else of the fit changes.
nested_with_call_data <- function(fit, from) {
  cl <- stats::getCall(fit)
  src <- stats::getCall(from)
  cl$data <- src$data
  cl$subset <- src$subset
  if (isS4(fit)) {
    fit@call <- cl
  } else {
    fit$call <- cl
  }
  fit
}

# The warning of a pair whose Wald change test has no value: the variance
# of the `q` coefficients the second model adds has rank `rk` < q, or is
# not finite (`rk` NA).
warn_nested_wald_singular <- function(k, q, rk) {
  finite <- !is.na(rk)
  spicy_warn(
    c(
      sprintf(
        paste0(
          "`nested = TRUE` could not compute the Wald change test of ",
          "Model %d against Model %d; its statistic and p are left empty."
        ),
        k + 1L,
        k
      ),
      "x" = sprintf(
        paste0(
          "The variance of the %d coefficient(s) Model %d adds is %s, so ",
          "the Wald test cannot be computed."
        ),
        q,
        k + 1L,
        if (finite) sprintf("singular (rank %d)", rk) else "not finite"
      ),
      "i" = if (finite) {
        paste0(
          "A cluster-robust variance has rank at most the number of ",
          "clusters. Use more clusters or another `vcov`, or add fewer ",
          "coefficients from one model to the next."
        )
      } else {
        "Use another `vcov`."
      }
    ),
    class = "spicy_fallback"
  )
}

# The warning of a pair left without change rows. `reason` names what
# differs between the data of the two models (nested_data_mismatch());
# without it, the reason is anova()'s own sentence. `k` numbers the pair
# (Model k + 1 against Model k); NULL names no model. `spicy_pair`
# holds the reason for .reg_check_requested_rows(), whose error repeats
# it when the table is left without any change row.
warn_nested_pair_skipped <- function(cnd, k = NULL, reason = NULL) {
  pair <- if (is.null(k)) {
    "the two models"
  } else {
    sprintf("Model %d with Model %d", k + 1L, k)
  }
  hint <- if (!is.null(reason)) {
    attr(reason, "hint") %||%
      "Fit the models on the same rows of the same data."
  }
  if (is.null(reason)) {
    reason <- sprintf(
      "`anova()` failed: %s",
      if (is.null(cnd)) {
        "it returned no model-comparison table"
      } else {
        scrub_internal_fit_names(conditionMessage(cnd))
      }
    )
  }
  spicy_warn(
    c(
      sprintf(
        paste0(
          "`nested = TRUE` could not compare %s; the change rows of the ",
          "pair are left empty."
        ),
        pair
      ),
      "x" = reason,
      "i" = hint
    ),
    class = "spicy_fallback",
    spicy_pair = c(reason, hint)
  )
}


# ---- Per-pair mixed-effects computation ---------------------------------

# Phase 7c11: nested-comparison stats for a pair of mixed-effects fits
# (lmer / glmer / glmmTMB / lme). Uses `anova(fit_prev, fit_curr)` which
# returns one row per model with AIC / BIC / logLik / Chisq / Df / p.
#
# Variance-explained tokens (r2_change, adj_r2_change, f_change,
# f2_change) are NA -- classical R^2 is undefined for mixed-effects;
# the Nakagawa marginal/conditional R^2 difference is meaningful but
# the F-test framework that f_change / f2_change describe does not
# apply. lrt_change / aic_change / bic_change / deviance_change /
# p_change are all populated from anova().
#
# Methodological note. lme4::anova() automatically refits REML fits
# with ML before the LRT (a one-line message that we suppress). The
# LRT is therefore a fixed-effect-only test; testing additional
# random terms with naive chi^2 is conservative -- a chi-bar-squared
# (Self & Liang 1987) correction is the formally correct test but
# is not exposed here. AICc is set to NA (lme4 does not ship an
# AICc method; computing it from k + n is ambiguous because the
# "effective" parameter count for a mixed-effects model is itself
# debated -- see Vaida & Blanchard 2005).
compute_one_pair_mixed <- function(fit_prev, fit_curr, k = NULL) {
  na <- list(
    r2_change = NA_real_,
    adj_r2_change = NA_real_,
    f_change = NA_real_,
    f2_change = NA_real_,
    lrt_change = NA_real_,
    aic_change = NA_real_,
    aicc_change = NA_real_,
    bic_change = NA_real_,
    deviance_change = NA_real_,
    p_change = NA_real_,
    change_df1 = NA_real_,
    change_df2 = NA_real_
  )

  # Direction is settled BEFORE anova is asked, on the order the CALLER
  # gave. anova.merMod and anova.glmmTMB sort the models by parameter
  # count before they compare, and every read below is POSITIONAL, so a
  # hierarchy handed over the wrong way round came back with the row for
  # row SAME block as the right way round: removing a predictor was
  # published as a highly significant improvement carrying a NEGATIVE
  # DeltaAIC, beside per-model AIC rows that rise. Measured on
  # sleepstudy, Reaction ~ Days + (1|Subject) given first and the
  # intercept-only model second: DeltaChi2 +116.46, p 3.8e-27,
  # DeltaAIC -114.46, where the AIC rows displayed differ by +115.86.
  # The rule is lrt_admissible()'s, applied to the parameter count: a
  # nested pair adds at least one parameter, and an UNKNOWN count is not
  # evidence against the pair. It vetoes the WHOLE row, not just the
  # chi-square: AIC, BIC and deviance are read off the same reordered
  # table.
  df_increase <- loglik_df_increase(fit_prev, fit_curr)
  if (isTRUE(df_increase < 1)) {
    return(na)
  }

  av <- nested_mixed_anova(fit_prev, fit_curr, k)
  if (is.null(av)) {
    return(c(na, warned = TRUE))
  }

  # Column names depend on engine + version. lme4 + glmmTMB return
  # ("npar", "AIC", "BIC", "logLik", "deviance"/"-2*log(L)", "Chisq",
  # "Df"/"Chi Df", "Pr(>Chisq)"). nlme returns ("Model", "df", "AIC",
  # "BIC", "logLik", "Test", "L.Ratio", "p-value"). We look up
  # defensively so the same function handles all engines.
  cols <- names(av)
  chi_col <- intersect(c("Chisq", "L.Ratio"), cols)
  p_col <- intersect(c("Pr(>Chisq)", "p-value", "Pr(>Chi)"), cols)
  aic_col <- intersect(c("AIC"), cols)
  bic_col <- intersect(c("BIC"), cols)
  dev_col <- intersect(c("-2*log(L)", "deviance", "Deviance"), cols)

  chi_stat <- if (length(chi_col)) av[[chi_col[1L]]][2L] else NA_real_
  p_val <- if (length(p_col)) av[[p_col[1L]]][2L] else NA_real_
  # A larger model with the lower log-likelihood has no test: anova.lme()
  # prints the absolute value of the ratio, and lme4 and glmmTMB a zero
  # with p = 1.
  signed_lr <- signed_lr_of_anova(av)
  if (isTRUE(signed_lr < 0)) {
    chi_stat <- NA_real_
    p_val <- NA_real_
  }

  aic_p <- if (length(aic_col)) av[[aic_col[1L]]][1L] else stats::AIC(fit_prev)
  aic_c <- if (length(aic_col)) av[[aic_col[1L]]][2L] else stats::AIC(fit_curr)
  bic_p <- if (length(bic_col)) av[[bic_col[1L]]][1L] else stats::BIC(fit_prev)
  bic_c <- if (length(bic_col)) av[[bic_col[1L]]][2L] else stats::BIC(fit_curr)

  # Deviance change: prefer the explicit column when present; otherwise
  # derive from logLik so we stay engine-agnostic.
  dev_change <- if (length(dev_col)) {
    av[[dev_col[1L]]][1L] - av[[dev_col[1L]]][2L]
  } else {
    ll_p <- as.numeric(stats::logLik(fit_prev))
    ll_c <- as.numeric(stats::logLik(fit_curr))
    -2 * (ll_p - ll_c)
  }

  list(
    r2_change = NA_real_,
    adj_r2_change = NA_real_,
    f_change = NA_real_,
    f2_change = NA_real_,
    lrt_change = as.numeric(chi_stat),
    aic_change = aic_c - aic_p,
    aicc_change = NA_real_,
    bic_change = bic_c - bic_p,
    deviance_change = as.numeric(dev_change),
    p_change = as.numeric(p_val),
    change_df1 = anova_test_df(av),
    change_df2 = NA_real_,
    signed_lr = signed_lr
  )
}


# Injects the change tokens (r2_change, adj_r2_change, f_change, ...,
# p_change) into each `frames[[i]]$info$fit_stats` list. It replaced an
# attach_nested_stats_to_extracts() that wrote the same tokens into the
# legacy extract shape; that function is gone. After this call, the
# augmented list is consumed by:
#   * .compact_fit_stats_for_legacy(), called by align_frames(), which
#     carries the keys through to the legacy-shaped fit-stats
#     data.frame the body builder consumes;
#   * the frame's other downstream consumers, which read info$fit_stats
#     directly.
#
# Phase 0c sub-step C3.
attach_nested_stats_to_frames <- function(
  frames,
  fits,
  vcov_list = NULL,
  cluster_list = NULL,
  k_offset = 0L,
  mi = NULL
) {
  if (!isTRUE(length(fits) >= 2L)) {
    return(frames)
  }
  comp <- compute_nested_comparisons(
    fits,
    frames = frames,
    vcov_list = vcov_list,
    cluster_list = cluster_list,
    k_offset = k_offset,
    mi = mi
  )
  if (nrow(comp) == 0L) {
    return(frames) # nocov -- >= 2 fits always yield >= 1 comparison row
  }
  na_row <- comp[1L, , drop = FALSE]
  na_row[1L, ] <- NA
  # The Wald columns travel only when some pair used the Wald test, so a
  # hierarchy under the classical vcov keeps its fit-stat schema.
  wald_cols <- c("wald_f_change", "wald_chi2_change", "wald_df1", "wald_df2")
  if (all(is.na(comp$wald_df1))) {
    comp <- comp[setdiff(names(comp), wald_cols)]
    na_row <- na_row[setdiff(names(na_row), wald_cols)]
  }
  change_cols <- setdiff(names(comp), "comparison")
  for (i in seq_along(frames)) {
    fs <- frames[[i]]$info$fit_stats
    if (is.null(fs)) {
      next # nocov
    }
    pair_row <- if (i == 1L) na_row else comp[i - 1L, , drop = FALSE]
    for (col in change_cols) {
      fs[[col]] <- pair_row[[col]][1L]
    }
    frames[[i]]$info$fit_stats <- fs
  }
  frames
}


# ---- Per-pair rq computation ---------------------------------------------

# Nested quantile regressions compare through anova.rq()'s Wald-type
# test (Koenker's default): Tn is a genuine F statistic on
# (ndf, ddf) -- quantreg's own print labels it "F value" -- so it
# rides the f_change / p_change tokens. The rank-score variant stays
# available via anova(..., test = "rank") outside the table. The
# likelihood family (lrt / deviance) and the R-squared family are
# undefined for the check-loss objective and stay NA; AIC / BIC come
# from quantreg's own logLik.rq pseudo-likelihood methods.
compute_one_pair_rq <- function(fit_prev, fit_curr, k = NULL) {
  na <- list(
    r2_change = NA_real_,
    adj_r2_change = NA_real_,
    f_change = NA_real_,
    f2_change = NA_real_,
    lrt_change = NA_real_,
    aic_change = NA_real_,
    aicc_change = NA_real_,
    bic_change = NA_real_,
    deviance_change = NA_real_,
    p_change = NA_real_,
    change_df1 = NA_real_,
    change_df2 = NA_real_
  )
  av <- nested_pair_anova(fit_prev, fit_curr)
  tb <- av$value$table
  if (is.null(tb) || !all(c("Tn", "pvalue") %in% names(tb))) {
    # nocov start -- anova.rq compares any two rq fits the validator lets
    # through (same tau, same rows).
    warn_nested_pair_skipped(av$cnd, k)
    return(c(na, warned = TRUE))
    # nocov end
  }
  aic_p <- tryCatch(stats::AIC(fit_prev), error = function(e) NA_real_)
  aic_c <- tryCatch(stats::AIC(fit_curr), error = function(e) NA_real_)
  bic_p <- tryCatch(stats::BIC(fit_prev), error = function(e) NA_real_)
  bic_c <- tryCatch(stats::BIC(fit_curr), error = function(e) NA_real_)
  utils::modifyList(
    na,
    list(
      f_change = as.numeric(tb$Tn[1L]),
      p_change = as.numeric(tb$pvalue[1L]),
      change_df1 = scalar_or_na(tb$ndf[1L]),
      change_df2 = scalar_or_na(tb$ddf[1L]),
      aic_change = aic_c - aic_p,
      bic_change = bic_c - bic_p
    )
  )
}


# ---- Per-pair rms computation --------------------------------------------

# rms fits compare through rms::lrtest(), the package's own two-model
# likelihood-ratio test, for every class in the family: lrm, cph, Glm,
# psm, orm. A pair of ols fits, which this route once served too, is
# compared as its lm twin since 2026-11-19: the partial F of anova(),
# which rms's own anova() reports for an ols fit.
#
# They had to be routed away from BOTH generic paths, because they fit
# both of them wrongly. anova.rms is a single-fit Wald test, not a model
# comparison: handed two fits it aborts ("factor names not in design:
# ..."). Since an anova method DOES exist for class "rms",
# nested_lrt_anova() read that -- correctly, by its own rule -- as an
# engine refusing to compare, so an lrm or cph hierarchy hard-errored
# and the relayed sentence quoted a spicy internal name (register
# n. 246(d), n. 246(f)). ols went the other way: it carries "lm", rode
# the least-squares path, and the same abort was caught there and turned
# into an all-NA row -- a table with no change rows at all.
#
# rms::lrtest() reads each fit's own "Model L.R." and "d.f." off
# fit$stats, the likelihood-ratio machinery every rms class already
# carries. On lrm and cph it returns exactly what the generic logLik
# fallback computes (pinned as an oracle in the tests, to the last
# digit); ols is the class that gains a comparison it never had.
#
# Two corrections are applied to its answer.
#
# DIRECTION. lrtest() takes abs() of BOTH the statistic and the degrees
# of freedom, so a pair handed over the wrong way round comes back as a
# positive chi-square carrying a significant p -- a direction that did
# not happen. Reading the parameter count alone does not catch it: a
# pair that ADDS parameters while fitting WORSE (a REPLACED predictor
# rather than an added one) increases the df and so passes that test,
# and abs() then publishes the degradation as a highly significant
# improvement. Measured on lrm(yb ~ x1) against lrm(yb ~ x2 + x3):
# DeltaChi2 +46.65 with p 8.5e-12, beside a DeltaAIC of +48.65. The
# SIGNED likelihood difference is rebuilt from the two fits' own
# logLik() methods -- every class in the family has one -- and it, not
# rms's absolute value, is what the shared admissibility rule reads.
# Zero passes: two identical fits are a chi-square of 0, not a
# direction.
#
# P-VALUE. lrtest() ends with `1 - pchisq(chisq, dof)`, which cancels to
# exactly 0 once p drops below ~1e-16 -- the ordinary case for a nested
# hierarchy with a real effect. The statistic and the degrees of freedom
# are rms's, exact to the last digit; the p-value is recomputed from
# them on the upper tail, because a p of 0 is not a p and it travels
# into as_structured() and every numeric extraction.
#
# rms's own warnings (psm scale parameters) are left to reach the user:
# an engine's caveat about the comparison it is performing is part of
# the answer. (With rms 8.1.1 that particular branch is not reachable --
# fit$parms is length 0 for weibull and for exponential alike -- so it
# is a policy about relaying warnings, not a described behavior.)
#
# Variance-explained tokens stay NA for the whole family: the comparison
# reported IS the likelihood-ratio chi-square, and all_likelihood_path()
# says so, so the class-aware default and the token validator cannot
# disagree about it. A pair of ols fits does not come here: it is
# compared as its lm twin (is_rms_pair()).
compute_one_pair_rms <- function(fit_prev, fit_curr) {
  na <- list(
    r2_change = NA_real_,
    adj_r2_change = NA_real_,
    f_change = NA_real_,
    f2_change = NA_real_,
    lrt_change = NA_real_,
    aic_change = NA_real_,
    aicc_change = NA_real_,
    bic_change = NA_real_,
    deviance_change = NA_real_,
    p_change = NA_real_,
    change_df1 = NA_real_,
    change_df2 = NA_real_
  )
  # Likelihoods fitted on different samples are not comparable at all;
  # settle that before asking rms, exactly as compute_one_pair_lrt()
  # does. The public path never gets here with mismatched n.
  if (nobs_conflict(fit_prev, fit_curr)) {
    return(na)
  }

  st <- rms_lrtest_stats(fit_prev, fit_curr)
  lrt_stat <- st$stat
  p_val <- st$p
  # The admissibility rule reads the SIGNED difference, never rms's
  # absolute one: on this route `stat < 0` would be dead code otherwise,
  # and the parameter count alone lets a worse-fitting larger model
  # through. An UNKNOWN signed difference is not evidence against the
  # pair and does not veto (the rule the other two routes apply to an
  # unknown df increase), so the df test still stands behind it.
  signed_stat <- .lr_within_tol(rms_signed_lr_change(fit_prev, fit_curr))
  if (isTRUE(signed_stat == 0)) {
    lrt_stat <- 0
    p_val <- 1
  }
  df_increase <- loglik_df_increase(fit_prev, fit_curr)
  if (
    !lrt_admissible(lrt_stat, df_increase) ||
      isTRUE(signed_stat < 0)
  ) {
    lrt_stat <- NA_real_
    p_val <- NA_real_
  }

  aic_p <- ic_or_na(stats::AIC, fit_prev)
  aic_c <- ic_or_na(stats::AIC, fit_curr)
  bic_p <- ic_or_na(stats::BIC, fit_prev)
  bic_c <- ic_or_na(stats::BIC, fit_curr)

  utils::modifyList(
    na,
    list(
      lrt_change = lrt_stat,
      aic_change = aic_c - aic_p,
      aicc_change = aicc_of(fit_curr, aic_c) - aicc_of(fit_prev, aic_p),
      bic_change = bic_c - bic_p,
      deviance_change = deviance_or_na(fit_prev) - deviance_or_na(fit_curr),
      p_change = p_val,
      change_df1 = st$df
    )
  )
}

# The rms::lrtest() reading of a pair. Whether the function EXISTS is
# asked of the namespace, never inferred from a failure: lrtest()
# aborting is the ENGINE's verdict on the pair ("models are not nested"),
# and that is relayed, not worked around. Only a missing rms falls back
# to the class-generic likelihood route.
rms_lrtest_stats <- function(fit_prev, fit_curr) {
  fun <- if (spicy_pkg_available("rms")) {
    get0("lrtest", envir = asNamespace("rms"), mode = "function")
  } else {
    NULL
  }
  if (is.null(fun)) {
    fb <- loglik_lrt(fit_prev, fit_curr)
    return(list(
      stat = fb$stat %||% NA_real_,
      p = fb$p %||% NA_real_,
      df = fb$df %||% NA_real_
    ))
  }
  out <- tryCatch(fun(fit_prev, fit_curr), error = function(e) e)
  if (inherits(out, "error")) {
    abort_rms_lrtest_refused(out)
  }
  s <- out$stats
  stat <- scalar_or_na(s[["L.R. Chisq"]])
  df <- scalar_or_na(s[["d.f."]])
  # rms reports P as `1 - pchisq(chisq, dof)`, which underflows to
  # exactly 0 below p ~ 1.1e-16. Its chi-square and degrees of freedom
  # are kept as they are; the tail probability is recomputed from them.
  p <- if (is.finite(stat) && is.finite(df) && df > 0) {
    stats::pchisq(stat, df = df, lower.tail = FALSE)
  } else {
    scalar_or_na(s[["P"]]) # nocov -- lrtest() aborts when dof is 0
  }
  list(stat = stat, p = p, df = df)
}

# The SIGNED likelihood-ratio change of a pair, 2 (l_curr - l_prev),
# from the fits' own logLik() methods. NA when either likelihood is
# unavailable. This is the quantity rms::lrtest() discards with abs();
# rebuilding it is what tells an added predictor from a replaced one, and
# it names the reason of a pair without a test (warn_nested_no_test()).
rms_signed_lr_change <- function(fit_prev, fit_curr) {
  ll_of <- function(fit) {
    ll <- tryCatch(
      suppressWarnings(stats::logLik(fit)),
      error = function(e) NULL
    )
    if (!inherits(ll, "logLik")) NA_real_ else scalar_or_na(as.numeric(ll))
  }
  2 * (ll_of(fit_curr) - ll_of(fit_prev))
}

# Relay rms's refusal rather than working around it. The relayed sentence
# is rms's own; it is quoted, never parsed, and names nothing internal to
# spicy.
abort_rms_lrtest_refused <- function(cnd) {
  spicy_abort(
    c(
      paste0(
        "`nested = TRUE` cannot compare these models: `rms::lrtest()` ",
        "refused."
      ),
      "x" = sprintf("rms::lrtest() failed: %s", conditionMessage(cnd)),
      "i" = paste0(
        "spicy does not substitute a likelihood-ratio test that the ",
        "model's own comparison function declined to perform."
      ),
      "i" = paste0(
        "Two rms fits compare on their model likelihood-ratio ",
        "statistics: the second must add parameters to the first, on ",
        "the same data."
      )
    ),
    class = "spicy_invalid_input"
  )
}


# ---- Default tokens injected when nested = TRUE -------------------------

# Class-aware default change-token vector. Plugged into `show_fit_stats`
# AFTER `r2` / `adj_r2` when the user did not supply `show_fit_stats`.
default_nested_tokens <- function(models) {
  mixed_classes <- c("merMod", "lmerModLmerTest", "glmmTMB", "lme")
  all_mixed <- all(vapply(models, inherits, logical(1), mixed_classes))
  all_glm <- all(vapply(models, inherits, logical(1), "glm"))
  # Same predicate the pair router uses: a hierarchy of likelihood fits
  # gets the LRT tokens, whatever the class. It used to name coxph and
  # multinom explicitly, which left survreg / polr / clm / gls / betareg
  # / ... defaulting to the lm tokens -- an all-dash DeltaR-squared row
  # above an all-dash F row. Shared with the token validator, which
  # refuses the least-squares change tokens for exactly this set.
  all_lrt <- all_likelihood_path(models)
  if (all_mixed) {
    # Mixed-effects: AIC + BIC + chi^2 LRT + p. Variance-explained
    # change is reported via the absolute Nakagawa R^2 rows; the
    # delta-R^2 token is not enabled by default because there is no
    # consensus formula across families (the "marginal vs conditional"
    # split makes a single Delta column ambiguous).
    c("aic_change", "bic_change", "lrt_change", "p_change")
  } else if (all(vapply(models, inherits, logical(1), "rq"))) {
    # Quantile regression: anova.rq's Wald-type F + p. No R-squared,
    # and the check-loss objective's logLik.rq is a pseudo-likelihood
    # -- so this branch stays AHEAD of the likelihood branch, which
    # would otherwise claim rq on the strength of that method.
    c("f_change", "p_change")
  } else if (all(vapply(models, has_estimated_dispersion, logical(1)))) {
    # A glm or feglm whose dispersion is estimated: the F test anova()
    # reports for these families.
    c("f_change", "p_change")
  } else if (all_glm || all_lrt) {
    # Likelihood-based hierarchies (glm; coxph / rms::cph partial
    # likelihood; nnet::multinom; survreg; polr / clm; gls; betareg;
    # zeroinfl / hurdle; mlogit; flexsurvreg; fixest): the change test is
    # the LRT. The lm tokens (r2_change / f_change) have no definition
    # here and previously rendered as all-dash rows in a Cox comparison
    # table.
    c("lrt_change", "p_change")
  } else {
    c("r2_change", "f_change", "p_change")
  }
}


# ---- Shared numeric guards for the per-pair computations -----------------

# Coerce to a finite numeric scalar or NA_real_. The per-pair functions
# assemble a one-row data.frame, so a NULL or zero-length quantity is not
# a missing value there -- it is an abort ("arguments imply differing
# number of rows"). Everything read off a summary(), an anova() column or
# a deviance() goes through here.
scalar_or_na <- function(x) {
  if (length(x) == 1L && is.numeric(x) && is.finite(x)) {
    as.numeric(x)
  } else {
    NA_real_
  }
}

# TRUE for an anova() result that carries two model rows.
usable_anova_table <- function(av) {
  is.data.frame(av) && nrow(av) >= 2L
}

# The degrees of freedom of the test a two-model anova() table reports,
# the df its p-value is computed on. Most methods print the difference
# on the second row ("Df", anova.polr's "   Df", glmmTMB's "Chi Df",
# anova.clm's "df"); anova.gls and anova.lme print each model's parameter
# count ("df"), whose difference is the df of the test, as glmmTMB's "Df"
# is. NA when the table carries none of them.
anova_test_df <- function(av) {
  if (!usable_anova_table(av)) {
    return(NA_real_)
  }
  nm <- trimws(names(av))
  col <- intersect(c("Chi Df", "Df", "df"), nm)
  if (length(col) == 0L) {
    return(NA_real_)
  }
  d <- suppressWarnings(as.numeric(av[[which(nm == col[1L])[1L]]]))
  scalar_or_na(if (is.finite(d[1L])) d[2L] - d[1L] else d[2L])
}

# The signed likelihood ratio of a two-model anova() table, from its own
# log-likelihoods (the ML refits of anova.merMod() included; anova.coxph()
# names the column "loglik"). NA without that column.
signed_lr_of_anova <- function(av) {
  ll <- if (usable_anova_table(av)) {
    as.numeric(av[["logLik"]] %||% av[["loglik"]])
  }
  .lr_within_tol(scalar_or_na(2 * (ll[2L] - ll[1L])))
}

# A negative likelihood ratio within `.NESTED_LR_TOL` is the precision of
# the optimizer, not a worse fit (a variance or a correlation added at
# zero), and counts as zero.
.lr_within_tol <- function(lr) {
  if (isTRUE(lr < 0 && lr > -.NESTED_LR_TOL)) 0 else lr
}
.NESTED_LR_TOL <- 0.01

# Two-model anova() for the likelihood path. The anova methods disagree
# about `test`: anova.glm and anova.coxph take test = "LRT", while
# anova.multinom / anova.polr / anova.survreg match.arg it against
# c("Chisq", "none") and abort, and anova.gls expects a LOGICAL. Their
# DEFAULT two-model test already IS the likelihood-ratio chi-square, so
# try the explicit form first -- glm and coxph keep the exact call they
# have always made -- then fall back to the bare form.
#
# Returns NULL only when the class registers NO anova method at all, so
# the caller may recompute from the likelihoods. When a method exists and
# raised, this ABORTS instead: see below.
nested_lrt_anova <- function(fit_prev, fit_curr) {
  # anova.coxph refuses a robust fit (it reads fit$rscore), though its
  # LRT uses the likelihoods only. Such a pair gets the Wald change test
  # (nested_own_robust_vcov()), and the LRT is asked of the fits without
  # their robust score, for the deviance and information-criterion rows.
  if (inherits(fit_prev, "coxph") && !inherits(fit_prev, "rms")) {
    fit_prev$rscore <- NULL
    fit_curr$rscore <- NULL
  }
  # suppressMessages as well as suppressWarnings: ordinal::anova.clm
  # prints "'test' argument ignored in anova.clm" as a message when the
  # explicit form is tried.
  attempt <- function(...) {
    tryCatch(
      list(
        value = suppressMessages(suppressWarnings(
          stats::anova(fit_prev, fit_curr, ...)
        )),
        cnd = NULL
      ),
      error = function(e) list(value = NULL, cnd = e)
    )
  }
  # anova.vglm() reads the S4 fit, and needs VGAM attached.
  if (inherits(fit_prev, "spicy_vglm") || inherits(fit_curr, "spicy_vglm")) {
    return(NULL)
  }
  a1 <- attempt(test = "LRT")
  if (usable_anova_table(a1$value)) {
    return(a1$value)
  }
  a2 <- attempt()
  if (usable_anova_table(a2$value)) {
    return(a2$value)
  }

  # Neither form produced a table, and the two reasons are NOT the same
  # thing. A class that ships no anova() method never engaged with the
  # question, and recomputing the LRT from the likelihoods is a service.
  # A class that HAS an anova() method and raised is a model-comparison
  # method saying no -- and falling back there computes a number the
  # engine has just declared meaningless. That is how a REML fit paired
  # with an ML fit came to print DeltaChi2 +6.85, p .009, where the
  # honest ML-ML answer is 5.893 on the same data: nlme refuses ("all
  # fitted objects must be fit with the same estimation method") and the
  # fallback quietly formed 2 (l_ML - l_REML) across two different
  # criteria. Whether a method exists is asked of the METHOD TABLE, not
  # inferred from the failure: an error is not evidence of absence.
  if (
    nested_anova_method_exists(fit_prev) ||
      nested_anova_method_exists(fit_curr)
  ) {
    abort_nested_anova_refused(fit_prev, fit_curr, a2$cnd %||% a1$cnd)
  }
  NULL
}

# TRUE when any class in the fit's class vector registers an S3 anova
# method -- i.e. stats::anova() dispatches somewhere real for this fit.
nested_anova_method_exists <- function(fit) {
  for (cls in class(fit)) {
    m <- tryCatch(
      utils::getS3method("anova", cls, optional = TRUE),
      error = function(e) NULL
    )
    if (!is.null(m)) {
      return(TRUE)
    }
  }
  FALSE
}

# Names local to this file, scrubbed out of a relayed engine message.
#
# Some engines build their message by deparsing the arguments they were
# handed: anova.rms reads its `...` as the names of factors to test and
# answers "factor names not in design:  fit_curr", quoting a spicy
# local at a user who has never seen it (register n. 246(f)). The
# all-rms route no longer reaches that method, but a MIXED hierarchy --
# one rms fit, one not -- still does, through the public entry point.
# The names are replaced by what they stand for; nothing else in the
# engine's sentence is touched.
scrub_internal_fit_names <- function(x) {
  if (!is.character(x) || length(x) != 1L) {
    return(x) # nocov -- conditionMessage() is always a length-1 string
  }
  x <- gsub("fit_prev[[:space:],]+fit_curr", "the models", x)
  gsub("fit_prev|fit_curr", "the models", x)
}

# Relay the engine's refusal rather than working around it. The relayed
# sentence is the model package's own and is locale-translated, so it is
# quoted, never parsed.
abort_nested_anova_refused <- function(fit_prev, fit_curr, cnd) {
  detail <- if (is.null(cnd)) {
    "the method returned no model-comparison table"
  } else {
    scrub_internal_fit_names(conditionMessage(cnd))
  }
  hint <- if (
    inherits(fit_prev, c("gls", "lme")) &&
      inherits(fit_curr, c("gls", "lme")) &&
      !identical(fit_prev$method, fit_curr$method)
  ) {
    sprintf(
      paste0(
        "These fits were estimated by different methods (%s and %s). ",
        "Refit both the same way -- `method = \"ML\"` for a ",
        "fixed-effects comparison."
      ),
      as.character(fit_prev$method %||% "?"),
      as.character(fit_curr$method %||% "?")
    )
  } else {
    paste0(
      "If this class ships its own comparison function, use it outside ",
      "the table."
    )
  }
  # formula.tools, which logistf imports, registers an as.character()
  # method for formulas that returns one string where survival's
  # anova.survreglist() indexes the three parts: the comparison of two
  # survreg (or tobit) fits then fails, whatever the fits. Named as the
  # cause only where that method is the one in force: a formula gives one
  # string, not three.
  cause <- if (
    inherits(fit_prev, "survreg") &&
      inherits(fit_curr, "survreg") &&
      isNamespaceLoaded("formula.tools") &&
      length(as.character(stats::formula(fit_curr))) != 3L
  ) {
    c(
      "i" = paste0(
        "The cause is the formula.tools package, which logistf loads: it ",
        "replaces `as.character()` of a formula, and the `anova()` of ",
        "survival then fails."
      ),
      "i" = "Make this table in an R session where logistf is not loaded."
    )
  }
  spicy_abort(
    c(
      if (is.null(cause)) {
        paste0(
          "`nested = TRUE` cannot compare these models: their own ",
          "`anova()` method refused."
        )
      } else {
        "`nested = TRUE` cannot compare these models: `anova()` failed."
      },
      "x" = sprintf("anova() failed: %s", detail),
      cause %||%
        c(
          "i" = paste0(
            "spicy does not substitute a likelihood-ratio test that the ",
            "model's own comparison method declined to perform."
          ),
          "i" = hint
        )
    ),
    class = "spicy_invalid_input"
  )
}

# Likelihood-ratio test computed from the two likelihoods directly:
# 2 (l_curr - l_prev) on (df_curr - df_prev) degrees of freedom, where
# the parameter counts are logLik()'s own "df" attribute. This is the
# quantity anova.polr and anova.gls report and the one lmtest::lrtest()
# computes; it exists for every class whose logLik() method is complete,
# including the ones that ship no anova() method. Returns NULL -- not a
# number -- unless both likelihoods are finite, both parameter counts are
# known, the second model is strictly larger, and the statistic is
# non-negative; anything else is a sign the pair is not nested the way
# the caller believes, and an en-dash is the honest answer.
loglik_lrt <- function(fit_prev, fit_curr) {
  ll_prev <- tryCatch(
    suppressWarnings(stats::logLik(fit_prev)),
    error = function(e) NULL
  )
  ll_curr <- tryCatch(
    suppressWarnings(stats::logLik(fit_curr)),
    error = function(e) NULL
  )
  if (!inherits(ll_prev, "logLik") || !inherits(ll_curr, "logLik")) {
    return(NULL)
  }
  stat <- .lr_within_tol(
    2 *
      (scalar_or_na(as.numeric(ll_curr)) - scalar_or_na(as.numeric(ll_prev)))
  )
  df_diff <- loglik_df_increase(fit_prev, fit_curr)
  # Stricter than lrt_admissible() on one point: this route needs the
  # degrees of freedom to compute a p-value at all, so an unknown count
  # is fatal here where the anova route can still trust its own table.
  if (!is.finite(df_diff) || !lrt_admissible(stat, df_diff)) {
    return(NULL)
  }
  list(
    stat = stat,
    p = stats::pchisq(stat, df = df_diff, lower.tail = FALSE),
    df = df_diff
  )
}

# The likelihood-ratio test of two nested fixest fits, as their lm() or
# glm() twins are tested. A feglm whose dispersion is estimated
# (Gaussian, Gamma, inverse Gaussian, and the quasi families, which have
# no likelihood at all) is tested as anova.glm() tests the twins: the
# change of deviance over the Pearson dispersion of the larger model.
# The others take the change of their twin log-likelihoods
# (`.fixest_twin_loglik()`), which is fixest's own for Poisson and
# binomial. NA when the pair is not admissible, and for an IV feols:
# two-stage least squares maximizes no likelihood, and the one fixest gives
# it is that of the structural residuals.
fixest_twin_lrt <- function(fit_prev, fit_curr) {
  na <- list(stat = NA_real_, p = NA_real_, df = NA_real_)
  if (
    .fixest_is_iv_second_stage(fit_prev) || .fixest_is_iv_second_stage(fit_curr)
  ) {
    return(na)
  }
  fam <- fit_curr$family
  disp_fams <- c(.FIXEST_DISP_FAMS, .FIXEST_QUASI_FAMS)
  stat <- tryCatch(
    if (is.list(fam) && isTRUE(fam$family %in% disp_fams)) {
      mu <- fit_curr$fitted.values
      r <- stats::residuals(fit_curr, type = "response")
      w <- fit_curr$weights %||% 1
      phi <- sum(w * r^2 / fam$variance(mu)) /
        (stats::nobs(fit_curr) - fit_curr$nparams)
      (stats::deviance(fit_prev) - stats::deviance(fit_curr)) / phi
    } else {
      2 *
        (as.numeric(.fixest_twin_loglik(fit_curr)) -
          as.numeric(.fixest_twin_loglik(fit_prev)))
    },
    error = function(e) NA_real_
  )
  stat <- .lr_within_tol(stat)
  df_diff <- fit_curr$nparams - fit_prev$nparams
  if (!is.finite(stat) || !lrt_admissible(stat, df_diff)) {
    return(na)
  }
  list(
    stat = stat,
    p = stats::pchisq(stat, df = df_diff, lower.tail = FALSE),
    df = df_diff
  )
}

# The nested F test of a pair whose dispersion is estimated, from `stat`,
# the deviance change over the dispersion of the larger model:
# F = stat / q on (q, the residual df of the larger model), as
# anova.glm(test = "F") computes it. A feglm counts its residual df as
# fixest does, nobs minus the parameters, fixed effects included.
dispersion_f_test <- function(stat, fit_prev, fit_curr) {
  res_df <- function(fit) {
    if (inherits(fit, "fixest")) {
      stats::nobs(fit) - fit$nparams
    } else {
      stats::df.residual(fit)
    }
  }
  q <- res_df(fit_prev) - res_df(fit_curr)
  df2 <- res_df(fit_curr)
  if (!is.finite(stat) || !isTRUE(q >= 1) || !isTRUE(df2 > 0)) {
    return(list(f = NA_real_, p = NA_real_, df1 = NA_real_, df2 = NA_real_))
  }
  list(
    f = stat / q,
    p = stats::pf(stat / q, q, df2, lower.tail = FALSE),
    df1 = q,
    df2 = df2
  )
}

# Parameter-count increase from prev to curr, from logLik()'s own "df"
# attribute. NA when either count is unknown.
loglik_df_increase <- function(fit_prev, fit_curr) {
  df_of <- function(fit) {
    ll <- tryCatch(
      suppressWarnings(stats::logLik(fit)),
      error = function(e) NULL
    )
    if (!inherits(ll, "logLik")) NA_real_ else scalar_or_na(attr(ll, "df"))
  }
  df_of(fit_curr) - df_of(fit_prev)
}

# Is this a statistic a likelihood-ratio test could have produced?
#
# A likelihood-ratio chi-square is non-negative by construction: the
# larger model cannot fit worse. A negative one means the pair was handed
# over the wrong way round -- the "added" terms were removed -- and the
# p-value beside it is then computed from a direction that did not
# happen. Degrees of freedom follow the same logic: a nested pair adds at
# least one parameter, so a non-positive increase is not a nested
# comparison. An UNKNOWN increase is not evidence against the pair and
# does not veto a statistic the class's own anova() vouched for.
lrt_admissible <- function(stat, df_increase) {
  if (!is.finite(stat) || stat < 0) {
    return(FALSE)
  }
  # The tolerance absorbs the smoothing-parameter search, not a fractional
  # increase: logLik.gam's df is a sum of edf, and one added parametric
  # term beside a smooth that stays the same comes out a little under 1,
  # by 1e-15 to 1e-4 under GCV and up to 1e-2 under REML (600 simulated
  # pairs, 2026-12-25). A chi-square on 0.99 df has the p-value of 1 df to
  # the second digit.
  !(is.finite(df_increase) && df_increase < 1 - .NESTED_DF_TOL)
}
.NESTED_DF_TOL <- 0.01

# The warning of a pair whose change test has no value: neither a partial
# F nor a likelihood ratio, and no Wald test. The reason, in this order: a
# fit without a likelihood, a parameter count that grows by less than one,
# a log-likelihood that goes down. `change` is the signed ratio of the
# pair's own anova(), when the route read one: an lmer pair fitted by REML
# is compared on its ML refits.
warn_nested_no_test <- function(fit_prev, fit_curr, k, change = NULL) {
  is_iv <- function(fit) {
    inherits(fit, "fixest") && .fixest_is_iv_second_stage(fit)
  }
  up <- loglik_df_increase(fit_prev, fit_curr)
  if (is.null(change) || is.na(change)) {
    change <- rms_signed_lr_change(fit_prev, fit_curr)
  }
  hint <- NULL
  reason <- if (is_iv(fit_prev) || is_iv(fit_curr)) {
    if (
      is_iv(fit_prev) &&
        is_iv(fit_curr) &&
        !.fixest_instrumented_apart(fit_prev, fit_curr)
    ) {
      hint <- paste0(
        "Fitted with a robust variance (`feols(..., vcov = \"hetero\")`), ",
        "the pair gets the Wald test of the added coefficients."
      )
    }
    paste0(
      "An instrumental-variable fit (two-stage least squares) has no ",
      "likelihood, hence no likelihood-ratio test."
    )
  } else if (isTRUE(up < 1 - .NESTED_DF_TOL)) {
    if (inherits(fit_curr, "gam")) {
      hint <- paste0(
        "The smoothness of a GAM is estimated anew in each model. The rows of Model ",
        k + 1L,
        " test each of its terms."
      )
    }
    kind <- if (inherits(fit_curr, "gam")) "effective " else ""
    if (up > 0) {
      sprintf(
        paste0(
          "The %sdegrees of freedom grow by %s, less than the one of an ",
          "added parameter."
        ),
        kind,
        format(round(up, 2L))
      )
    } else {
      sprintf(
        "Model %d has no more %sdegrees of freedom than Model %d (change of %s).",
        k + 1L,
        kind,
        k,
        format(round(up, 2L))
      )
    }
  } else if (isTRUE(change < 0)) {
    hint <- paste0(
      "A larger model fits at least as well at its maximum: check that both ",
      "fits reached theirs, and that the models are nested."
    )
    sprintf(
      paste0(
        "The log-likelihood of Model %d is lower than that of Model %d, so ",
        "the likelihood ratio is negative (%s)."
      ),
      k + 1L,
      k,
      format(change, digits = 3L)
    )
  } else {
    "The two fits give no finite test statistic."
  }
  spicy_warn(
    c(
      sprintf(
        paste0(
          "`nested = TRUE` has no change test of Model %d against Model %d; ",
          "its statistic and p are left empty."
        ),
        k + 1L,
        k
      ),
      "x" = reason,
      "i" = hint
    ),
    class = "spicy_undefined_stat",
    spicy_pair = c(reason, hint)
  )
}

# AIC / BIC that survive a class without the method.
ic_or_na <- function(fun, fit) {
  # A fixest fit counts its parameters as its lm() or glm() twin does, as
  # its AIC and BIC rows do (`.fixest_twin_loglik()`).
  if (inherits(fit, "fixest")) {
    ll <- tryCatch(.fixest_twin_loglik(fit), error = function(e) NULL)
    if (is.null(ll)) {
      return(NA_real_)
    }
    pen <- if (identical(fun, stats::BIC)) log(stats::nobs(fit)) else 2
    return(scalar_or_na(-2 * as.numeric(ll) + pen * attr(ll, "df")))
  }
  scalar_or_na(tryCatch(fun(fit), error = function(e) NULL))
}

# AICc -- Hurvich & Tsai (1989), with the parameters and n the AIC and
# BIC count (`.aicc_from_ic()`), so that the change is the change of the
# AICc rows: a fixest fit counts its twin's. k = length(coef) + 1 counted
# a sigma a glm has not.
aicc_of <- function(fit, aic_v) {
  ll <- tryCatch(
    if (inherits(fit, "fixest")) {
      .fixest_twin_loglik(fit)
    } else {
      suppressWarnings(stats::logLik(fit))
    },
    error = function(e) NULL
  )
  # The fallback n of a coxph is its events, the n of its BIC
  # (nobs.coxph()), not the observations .spicy_nobs() counts.
  n <- if (inherits(fit, "coxph") && !inherits(fit, "cph")) {
    .spicy_nevent(fit)
  } else {
    tryCatch(.spicy_nobs(fit), error = function(e) NA_real_)
  }
  .aicc_from_ic(
    aic_v,
    ic_or_na(stats::BIC, fit),
    scalar_or_na(as.numeric(ll)),
    n
  )
}

# deviance() is a finite scalar for glm but NULL for coxph and gls (no
# residual deviance defined) and an abort for rms::ols (its method reads
# an argument spicy does not pass). Guard to NA so the change is
# en-dashed, not a zero-length value that would break the comparison
# data.frame.
deviance_or_na <- function(fit) {
  scalar_or_na(tryCatch(
    suppressWarnings(stats::deviance(fit)),
    error = function(e) NULL
  ))
}

# TRUE only when both counts are KNOWN and differ. An unknown count is
# not a conflict: it is no evidence either way, and the pair keeps its
# chance at a comparison. The mirror of comparable_nobs(), which demands
# positive evidence of comparability before a likelihood is used.
nobs_conflict <- function(fit_prev, fit_curr) {
  n_prev <- scalar_or_na(tryCatch(.spicy_nobs(fit_prev), error = function(e) {
    NA_real_
  }))
  n_curr <- scalar_or_na(tryCatch(.spicy_nobs(fit_curr), error = function(e) {
    NA_real_
  }))
  is.finite(n_prev) && is.finite(n_curr) && !isTRUE(n_prev == n_curr)
}

# TRUE when both fits report the same, known number of observations.
comparable_nobs <- function(fit_prev, fit_curr) {
  n_prev <- scalar_or_na(tryCatch(.spicy_nobs(fit_prev), error = function(e) {
    NA_real_
  }))
  n_curr <- scalar_or_na(tryCatch(.spicy_nobs(fit_curr), error = function(e) {
    NA_real_
  }))
  is.finite(n_prev) && is.finite(n_curr) && isTRUE(n_prev == n_curr)
}


# ---- nobs with class-specific fallbacks ----------------------------------

# stats::nobs() has no method for every supported class: nnet registers
# no nobs.multinom, so stats::nobs() stops with "no 'nobs' method is
# available" (locale-translated), and summary(fit)$n is the sizes of the
# layers of the network. The sample count lives on fit$fitted.values, one row
# per observation, less the rows of prior weight 0, as nobs() of a glm:
# as_regression_frame.multinom() reports it as n_obs. Shared by the
# nested-alignment validator (validate_nested_alignment) and the
# per-pair AICc computation so `nested = TRUE` works for every class
# with a pairwise anova() method. Returns numeric(1), NOT integer(1):
# nobs() returns a double for some classes (e.g. coxph).
.spicy_nobs <- function(fit) {
  if (inherits(fit, "multinom")) {
    pos <- .positive_weight_rows(fit$weights)
    return(as.numeric(if (is.null(pos)) nrow(fit$fitted.values) else sum(pos)))
  }
  # quantreg registers no nobs.rq either; the residual vector has one
  # entry per observation actually used.
  if (inherits(fit, "rq")) {
    return(as.numeric(length(fit$residuals)))
  }
  # pscl registers neither nobs.zeroinfl nor nobs.hurdle; both fits carry
  # the count on `$n`. Without this, `nested = TRUE` on a zero-inflated
  # pair died inside validate_nested_alignment()'s vapply with the bare
  # "no 'nobs' method is available" -- before compute_nested_comparisons()
  # was ever reached.
  if (inherits(fit, c("zeroinfl", "hurdle"))) {
    return(as.numeric(fit$n))
  }
  # mmrm registers no nobs() method; its rows used are its own count.
  if (inherits(fit, "mmrm")) {
    return(as.numeric(.mmrm_n_obs(fit)))
  }
  # survival's nobs.coxph() counts the events: the observations of a Cox
  # fit are its rows, fit$n, which the table's n row shows (rms::cph
  # already counts them, and its fit$n is c(censored, events)).
  if (inherits(fit, "coxph") && !inherits(fit, "cph") && !is.null(fit$n)) {
    return(as.numeric(fit$n[[1L]]))
  }
  as.numeric(stats::nobs(fit))
}

# The number of events of a Cox fit, NA for any other class: two Cox
# models with as many observations can still differ by their events.
.spicy_nevent <- function(fit) {
  if (inherits(fit, "cph")) {
    return(unname(as.numeric(fit$stats["Events"])))
  }
  if (inherits(fit, "coxph")) {
    return(as.numeric(fit$nevent %||% NA_real_))
  }
  NA_real_
}


# ---- Signed formatter (the .NESTED_SIGNED_TOKENS rows) -----------------

# Signed numeric format with explicit "+" prefix for positive values
# (helps readability of delta tables). Called for the difference tokens
# of .NESTED_SIGNED_TOKENS by both the console and `.cell_to_string()`.
#
# `decimal_mark` is threaded like `format_number()`'s, and for the same
# reason: this is the sibling branch of the very same fit-stat cell (see
# `.format_fit_stat_value()`), so a nested table asked for commas used to
# print "+0.07" one row above "0,001". The `formatC()` mark stays pinned
# at the point and the substitution happens after the sign, so the
# session's `options(OutDec)` reaches neither.
format_signed <- function(x, digits, decimal_mark = ".") {
  s <- .unsign_zero(
    formatC(x, format = "f", digits = digits, decimal.mark = ".")
  )
  if (!identical(decimal_mark, ".")) {
    s <- chartr(".", decimal_mark, s)
  }
  s <- .group_digits(s)
  # A difference that shows as zero takes no sign, "+" no more than "-".
  if (is.finite(x) && x > 0 && !startsWith(s, "+") && grepl("[1-9]", s)) {
    s <- paste0("+", s)
  }
  s
}


# ---- Empty-frame helper --------------------------------------------------

empty_nested_comparisons <- function() {
  data.frame(
    comparison = character(0),
    r2_change = numeric(0),
    adj_r2_change = numeric(0),
    f_change = numeric(0),
    f2_change = numeric(0),
    lrt_change = numeric(0),
    aic_change = numeric(0),
    aicc_change = numeric(0),
    bic_change = numeric(0),
    deviance_change = numeric(0),
    p_change = numeric(0),
    change_df1 = numeric(0),
    change_df2 = numeric(0),
    stringsAsFactors = FALSE
  )
}
