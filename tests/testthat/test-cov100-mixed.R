# ---------------------------------------------------------------------------
# Coverage: mixed-effects frame branches not hit by the functional tests.
# Targets the merMod profile-CI fallback paths (singular fit, profile
# failure, unmatched / non-finite profile parameters, groups without a
# correlation matrix) and the glmmTMB reference-row, title-prefix, and
# variance-component guard branches.
# ---------------------------------------------------------------------------

# Small, well-separated random-intercept data: profiling is fast (~2 s)
# and the fit is comfortably non-singular.
.cov100_lmer_fit <- function() {
  skip_if_not_installed("lme4")
  set.seed(42)
  d <- data.frame(g = factor(rep(1:10, each = 6)), x = rep(seq(0, 5), 10))
  d$y <- 2 + 0.8 * d$x + rep(rnorm(10, sd = 1.5), each = 6) + rnorm(60, sd = 1)
  lme4::lmer(y ~ x + (1 | g), data = d)
}


# ---- 1. merMod: singular fit short-circuits the profile-CI path ----------

test_that("re_ci = 'profile' on a singular fit yields NA SE/CI vc rows", {
  skip_if_not_installed("lme4")
  set.seed(11)
  d <- data.frame(g = factor(rep(1:8, each = 5)), x = rnorm(40))
  d$y <- 1 + 2 * d$x + rnorm(40) # no group effect -> singular
  fit <- suppressWarnings(lme4::lmer(y ~ x + (1 | g), data = d))
  expect_true(lme4::isSingular(fit))

  expect_warning(
    tr <- table_regression(fit, re_ci = "profile"),
    regexp = "Singular fit",
    class = "spicy_caveat"
  )
  tt <- broom::tidy(tr)
  vc <- tt[tt$estimate_type == "vc", ]
  expect_true(nrow(vc) >= 2L)
  # The boundary variance is exactly zero; no interval is produced.
  expect_equal(vc$estimate[vc$term == "re::g::(Intercept)"], 0)
  expect_true(all(is.na(vc$std.error)))
  expect_true(all(is.na(vc$conf.low)))
  expect_true(all(is.na(vc$conf.high)))
})


# ---- 2. merMod: profile rows that cannot be matched are skipped ----------

test_that("unmatched profile parameters keep NA bounds, matched rows fill", {
  fit <- .cov100_lmer_fit()
  expect_false(lme4::isSingular(fit))
  orc <- suppressWarnings(suppressMessages(
    confint(
      fit,
      parm = "theta_",
      method = "profile",
      oldNames = FALSE,
      quiet = TRUE
    )
  ))

  # A frame with (a) a variance term unknown to the fit and (b) a
  # correlation row whose pair has no >= 2x2 correlation matrix in
  # VarCorr (random-intercept-only group): both must stay NA while the
  # genuine rows carry the squared profile bounds.
  vc_df <- data.frame(
    group = c("g", "g", "g", "Residual"),
    term = c("(Intercept)", "phantom", "(Intercept), x", ""),
    variance = c(1, 1, NA, 1),
    sd = c(1, 1, NA, 1),
    corr = c(NA, NA, 0.5, NA),
    is_correlation = c(FALSE, FALSE, TRUE, FALSE),
    stringsAsFactors = FALSE
  )
  res <- .merMod_attach_profile_ci(vc_df, fit)

  expect_identical(res$ci_method, c("profile", NA, NA, "profile"))
  expect_true(all(is.na(res$std_error))) # profile path: never an SE
  # Variance-scale contract: squared SD-scale profile bounds, exactly.
  expect_equal(
    res$ci_lower[1],
    unname(orc["sd_(Intercept)|g", 1])^2,
    tolerance = 1e-8
  )
  expect_equal(
    res$ci_upper[1],
    unname(orc["sd_(Intercept)|g", 2])^2,
    tolerance = 1e-8
  )
  expect_equal(res$ci_lower[4], unname(orc["sigma", 1])^2, tolerance = 1e-8)
  expect_equal(res$ci_upper[4], unname(orc["sigma", 2])^2, tolerance = 1e-8)
  expect_true(all(is.na(res$ci_lower[2:3])))
  expect_true(all(is.na(res$ci_upper[2:3])))
})


# ---- 3. merMod: non-finite profile bounds are skipped ---------------------

test_that("non-finite profile bounds leave the vc CI cells NA", {
  fit <- .cov100_lmer_fit()
  vc_df <- data.frame(
    group = c("g", "Residual"),
    term = c("(Intercept)", ""),
    variance = c(1, 1),
    sd = c(1, 1),
    corr = NA_real_,
    is_correlation = FALSE,
    stringsAsFactors = FALSE
  )
  # A CI level far beyond the profiled range: confint() succeeds but
  # returns NA bounds, which must be skipped silently (no spicy warning;
  # the cells render as en-dashes).
  expect_no_warning(
    res <- .merMod_attach_profile_ci(vc_df, fit, ci_level = 0.9999999)
  )
  expect_identical(res$ci_method, rep(NA_character_, 2L))
  expect_true(all(is.na(res$ci_lower)))
  expect_true(all(is.na(res$ci_upper)))
  expect_true(all(is.na(res$std_error)))
})


# ---- 4. merMod: profile failure warns (spicy_caveat) and returns NAs ------

test_that("a profile-CI failure warns with class spicy_caveat and NA block", {
  fit <- .cov100_lmer_fit()
  # Deterministic profiling failure on a non-singular object: an
  # inconsistent cnms slot makes lme4's profiling input checks error for
  # both confint() argument spellings, while isSingular() still works.
  bad <- fit
  bad@cnms <- list()
  expect_false(isTRUE(lme4::isSingular(bad)))

  vc_df <- data.frame(
    group = c("g", "Residual"),
    term = c("(Intercept)", ""),
    variance = c(1, 1),
    sd = c(1, 1),
    corr = NA_real_,
    is_correlation = FALSE,
    stringsAsFactors = FALSE
  )
  expect_warning(
    res <- .merMod_attach_profile_ci(vc_df, bad),
    regexp = "Profile-likelihood CIs",
    class = "spicy_caveat"
  )
  expect_true(all(is.na(res$std_error)))
  expect_true(all(is.na(res$ci_lower)))
  expect_true(all(is.na(res$ci_upper)))
  expect_identical(res$ci_method, rep(NA_character_, 2L))
})


# ---- 5. glmmTMB: no-intercept factor -> no reference row ------------------

test_that("glmmTMB with 0 + factor keeps all levels and adds no ref row", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4") # sleepstudy data
  d <- lme4::sleepstudy
  d$grp <- factor(rep(c("a", "b", "c"), length.out = nrow(d)))
  fit <- glmmTMB::glmmTMB(Reaction ~ 0 + grp + Days + (1 | Subject), data = d)
  fr <- as_regression_frame(fit, model_id = "M1")

  # No level was dropped, so no synthetic reference row may appear.
  expect_false(any(fr$coefs$is_ref %in% TRUE))
  # All three levels are real coefficients matching the fixef oracle.
  fe <- glmmTMB::fixef(fit)$cond
  expect_true(all(paste0("grp", c("a", "b", "c")) %in% fr$coefs$term))
  est <- setNames(fr$coefs$estimate, fr$coefs$term)
  expect_equal(unname(est[names(fe)]), unname(fe), tolerance = 1e-10)
})


# ---- 6. glmmTMB: title prefixes by family and link -------------------------

test_that("glmmTMB title prefix covers binomial links and family arms", {
  tp <- function(family, link = "log", zi = FALSE) {
    .glmmTMB_title_prefix(list(family = family, link = link), zi)
  }
  # Binomial titles are link-aware.
  expect_identical(
    tp("binomial", "probit"),
    "Probit mixed-effects regression"
  )
  expect_identical(
    tp("binomial", "cloglog"),
    "Complementary log-log mixed-effects regression"
  )
  expect_identical(
    tp("binomial", "log"),
    "Log-binomial mixed-effects regression"
  )
  expect_identical(
    tp("binomial", "cauchit"), # fallback link label
    "Binomial mixed-effects regression"
  )
  # Family arms.
  expect_identical(tp("Gamma"), "Gamma mixed-effects regression")
  expect_identical(
    tp("inverse.gaussian"),
    "Inverse-Gaussian mixed-effects regression"
  )
  expect_identical(
    tp("nbinom1"),
    "Negative-binomial (NB1) mixed-effects regression"
  )
  expect_identical(
    tp("nbinom2"),
    "Negative-binomial mixed-effects regression"
  )
  expect_identical(tp("tweedie"), "Tweedie mixed-effects regression")
  expect_identical(tp("beta"), "Beta mixed-effects regression")
  expect_identical(
    tp("compois"),
    "Conway-Maxwell-Poisson mixed-effects regression"
  )
  expect_identical(
    tp("truncated_nbinom2"),
    "Zero-truncated negative-binomial mixed-effects regression"
  )
  # Unknown family: sentence-cased verbatim.
  expect_identical(tp("newfam"), "Newfam mixed-effects regression")
  # Spelled as the survreg and flexsurv titles spell them.
  expect_identical(tp("lognormal"), "Log-normal mixed-effects regression")
  expect_identical(tp("t", "identity"), "Student-t mixed-effects regression")
  # Ordinal: the link in words, and the assumption it implies.
  expect_identical(
    tp("ordinal", "logit"),
    "Cumulative logit mixed-effects regression (proportional odds)"
  )
  expect_identical(
    tp("ordinal", "probit"),
    "Cumulative probit mixed-effects regression (parallel slopes)"
  )
  expect_identical(
    tp("ordinal", "cloglog"),
    paste(
      "Cumulative complementary log-log mixed-effects regression",
      "(proportional hazards)"
    )
  )
  expect_identical(
    tp("ordinal", "loglog"),
    "Cumulative log-log mixed-effects regression (parallel slopes)"
  )
  expect_identical(
    tp("ordinal", "cauchit"),
    "Cumulative cauchit mixed-effects regression (parallel slopes)"
  )
  # Zero-inflation, in pscl's word order.
  expect_identical(
    tp("poisson", zi = TRUE),
    "Zero-inflated Poisson mixed-effects regression"
  )
  # A zero-truncated family with a zi formula is a hurdle model, named
  # after its count family.
  expect_identical(
    tp("truncated_poisson", zi = TRUE),
    "Poisson hurdle mixed-effects regression"
  )
  expect_identical(
    tp("truncated_nbinom1", zi = TRUE),
    "Negative-binomial (NB1) hurdle mixed-effects regression"
  )
  # Every family glmmTMB can return has a label, and every label has a
  # French title (plain, and hurdle for the truncated count families).
  fams <- c(
    "nbinom12",
    "compois",
    "truncated_compois",
    "genpois",
    "truncated_genpois",
    "truncated_poisson",
    "truncated_nbinom1",
    "truncated_nbinom2",
    "betabinomial",
    "combinomial",
    "ordbeta",
    "lognormal",
    "t",
    "skewnormal",
    "bell"
  )
  expect_true(all(fams %in% names(.GLMMTMB_FAMILY_LABELS)))
  titles <- c(
    vapply(fams, tp, character(1)),
    vapply(
      fams,
      tp,
      character(1),
      zi = TRUE
    )
  )
  expect_true(all(titles %in% names(.FR_TITLE_PREFIXES)))
  # No title stacks two pairs of parentheses, in either language.
  expect_false(any(grepl("\\).*\\(", titles)))
  expect_false(any(grepl("\\).*\\(", .FR_TITLE_PREFIXES[titles])))
  # A title names the method, never the engine that fitted it.
  engine <- "\\((glmmTMB|nlme|rms|mlogit|stanreg|brmsfit)\\)"
  for (fam in c("gaussian", "binomial", "poisson", "nbinom2", "ordinal")) {
    link <- if (identical(fam, "gaussian")) "identity" else "logit"
    expect_no_match(tp(fam, link), engine)
    expect_no_match(tp(fam, link, zi = TRUE), engine)
  }
})


# Phase 3 matrix – vignettes-news:titles-polish (lme4 probit half) (lot T4)

test_that("a probit glmer is titled Probit, not Logistic", {
  skip_if_not_installed("lme4")
  fit <- suppressWarnings(lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = lme4::cbpp,
    family = binomial("probit")
  ))
  tbl <- suppressWarnings(table_regression(fit))
  expect_match(attr(tbl, "title"), "^Probit mixed-effects regression")
  expect_false(grepl("Logistic", attr(tbl, "title"), fixed = TRUE))
})


# ---- 7. glmmTMB: a residual without a random effect -----------------------

test_that("glmmTMB vc helpers keep the residual without theta rows", {
  skip_if_not_installed("glmmTMB")
  fit <- glmmTMB::glmmTMB(mpg ~ wt, data = mtcars) # no random effects
  # Precondition: no theta parameters -> confint has zero rows.
  ci <- tryCatch(
    confint(fit, method = "Wald", parm = "theta_"),
    error = function(e) NULL
  )
  expect_true(is.null(ci) || nrow(ci) == 0L)

  vc_df <- data.frame(
    group = "Residual",
    term = "",
    variance = 1.44,
    sd = 1.2,
    corr = NA_real_,
    stringsAsFactors = FALSE
  )

  # Correlation appender: returns the frame unchanged (plus the
  # is_correlation flag it guarantees).
  res_corr <- .glmmTMB_append_correlation_rows(vc_df, fit)
  expect_identical(nrow(res_corr), 1L)
  expect_identical(res_corr$term, vc_df$term)
  expect_identical(res_corr$variance, vc_df$variance)
  expect_false(any(res_corr$is_correlation))

  # Wald SE/CI attacher: the residual has its own interval, which needs no
  # random effect. The original columns stay intact.
  res_wald <- .glmmTMB_attach_wald_se_ci(vc_df, fit)
  expect_identical(res_wald$variance, vc_df$variance)
  expect_identical(res_wald$sd, vc_df$sd)
  own <- confint(fit, method = "Wald", parm = "sigma")
  expect_equal(res_wald$ci_lower, own[1L, 1L]^2)
  expect_equal(res_wald$ci_upper, own[1L, 2L]^2)
  se_log <- log(own[1L, 2L] / own[1L, 1L]) / (2 * stats::qnorm(0.975))
  expect_equal(res_wald$std_error, 2 * own[1L, 3L]^2 * se_log)
  expect_identical(res_wald$ci_method, "wald")
})
