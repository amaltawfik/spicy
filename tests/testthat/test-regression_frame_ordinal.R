# ---------------------------------------------------------------------------
# Phase 5b tests: as_regression_frame() methods for ordinal regression.
#
# Coverage:
#   * polr (MASS) -- predictor coefs only (no intercept; thresholds in
#     extras), Wald z derived from t-value (polr does not compute p).
#   * clm (ordinal) -- predictor coefs only (no intercept; thresholds
#     in extras), Wald z + p from summary natively.
#   * Factor predictor -- reference-row synthesis per factor (NOT per
#     cumulative threshold; PO assumption).
#   * Schema validity in all paths.
#   * Oracle cross-validation against parameters::model_parameters().
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_polr_basic <- function() {
  skip_if_not_installed("MASS")
  MASS::polr(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE
  )
}

.fit_clm_basic <- function() {
  skip_if_not_installed("ordinal")
  ordinal::clm(rating ~ temp + contact, data = ordinal::wine)
}


# ---- 1. polr: schema validity + core fields ------------------------------

test_that("as_regression_frame.polr produces a schema-valid frame", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("polr: required attributes are attached", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(attr(fr, "spicy_frame_version"), spicy_frame_version())
  expect_identical(attr(fr, "fit"), fit)
})

test_that("polr: info$class is 'polr'", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "polr")
})

test_that("polr (logit): info$family is cumulative/logit", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "cumulative")
  expect_identical(fr$info$family$link, "logit")
})

test_that("polr: info$dv is the response variable", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$dv, "Sat")
})

test_that("polr: response levels surfaced in extras", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$extras$response_levels, c("Low", "Medium", "High"))
})


# ---- 2. polr: no intercept in coefs --------------------------------------

test_that("polr: coefs table has no (Intercept) row", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_false("(Intercept)" %in% fr$coefs$term)
})


# ---- 3. polr: coef extraction --------------------------------------------

test_that("polr: coefs estimates match stats::coef(fit)", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  legacy <- stats::coef(fit)
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in names(legacy)) {
    expect_equal(
      b_rows$estimate[b_rows$term == nm],
      unname(legacy[nm]),
      tolerance = 1e-10,
      info = paste("term:", nm)
    )
  }
})

test_that("polr: SE matches sqrt(diag(vcov[pred, pred]))", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  preds <- names(stats::coef(fit))
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  se <- b_rows$std_error[match(preds, b_rows$term)]
  expect_length(se, length(preds))
  # The frame reads the exact information (.polr_vcov()). vcov() of MASS
  # inverts a numerical Hessian, and agrees to the precision of that one.
  own <- sqrt(diag(.fit_vcov(fit)[preds, preds]))
  mass <- sqrt(diag(as.matrix(stats::vcov(fit))[preds, preds]))
  expect_equal(se, unname(own), tolerance = 1e-10)
  expect_equal(se, unname(mass), tolerance = 1e-3)
})


# ---- 4. polr: thresholds in extras ---------------------------------------

test_that("polr: thresholds tibble has (k - 1) rows with finite p-values", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  th <- fr$info$extras$thresholds
  expect_s3_class(th, "data.frame")
  expect_identical(nrow(th), length(fit$lev) - 1L)
  expect_setequal(
    colnames(th),
    c(
      "term",
      "estimate",
      "std_error",
      "statistic",
      "p_value",
      "df",
      "test_type"
    )
  )
  expect_true(all(is.finite(th$p_value)))
  # The block carries its own reference distribution: asymptotic normal
  # for a maximum-likelihood cumulative-link fit.
  expect_true(all(is.infinite(th$df)))
  expect_true(all(th$test_type == "z"))
})

test_that("polr: threshold estimates match fit$zeta", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  th <- fr$info$extras$thresholds
  expect_equal(th$estimate, unname(fit$zeta), tolerance = 1e-10)
})


# ---- 5. polr: factor predictor reference rows ----------------------------

test_that("polr: factor predictor synthesizes one ref row (PO -- shared)", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  # 3 factor predictors in the fixture -> 3 ref rows.
  expect_identical(sum(fr$coefs$is_ref), 3L)
  # Each factor's rows = (k-1) non-ref + 1 ref
  type_rows <- fr$coefs[fr$coefs$parent_var == "Type", ]
  expect_identical(nrow(type_rows), 4L)
  expect_identical(sum(type_rows$is_ref), 1L)
})


# ---- 6. polr: inference + supports ---------------------------------------

test_that("polr: Wald z asymptotic (test_type='z', df=Inf)", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$ci_method, "wald")
  expect_true(all(fr$coefs$test_type == "z" | fr$coefs$is_ref))
  expect_true(all(is.infinite(fr$coefs$df) | fr$coefs$is_ref))
})

test_that("polr: supports$exponentiate = TRUE (odds ratios)", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(fr$info$supports$exponentiate)
})


# ---- 7. polr: title ------------------------------------------------------

test_that("polr (logit): title_prefix names the cumulative logit family", {
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_match(fr$info$extras$title_prefix, "Cumulative logit", fixed = TRUE)
  expect_match(fr$info$extras$title_prefix, "proportional odds", fixed = TRUE)
})

test_that(".ordinal_title_prefix spells the link and names its assumption", {
  title <- spicy:::.ordinal_title_prefix
  # polr calls the logit "logistic": same words as clm's "logit".
  expect_identical(
    title("logistic"),
    "Cumulative logit regression (proportional odds)"
  )
  expect_identical(title("logit"), title("logistic"))
  expect_identical(
    title("probit"),
    "Cumulative probit regression (parallel slopes)"
  )
  expect_identical(
    title("cloglog"),
    "Cumulative complementary log-log regression (proportional hazards)"
  )
  expect_identical(
    title("loglog"),
    "Cumulative log-log regression (parallel slopes)"
  )
  expect_identical(
    title("cauchit"),
    "Cumulative cauchit regression (parallel slopes)"
  )
  # clm's `nominal =`: the restriction is partial, or absent when every
  # effect is freed.
  some <- c(TRUE, FALSE)
  expect_identical(
    title("logit", common = some),
    "Cumulative logit regression (partial proportional odds)"
  )
  expect_identical(
    title("cloglog", common = some),
    "Cumulative complementary log-log regression (partial proportional hazards)"
  )
  expect_identical(
    title("probit", common = some),
    "Cumulative probit regression (partial parallel slopes)"
  )
  expect_identical(
    title("logit", common = FALSE),
    "Cumulative logit regression (non-proportional odds)"
  )
  expect_identical(
    title("cloglog", common = c(FALSE, FALSE)),
    "Cumulative complementary log-log regression (non-proportional hazards)"
  )
  expect_identical(
    title("probit", common = FALSE),
    "Cumulative probit regression (non-parallel slopes)"
  )
  # A model with random effects.
  expect_identical(
    title("cloglog", mixed = TRUE),
    paste0(
      "Cumulative complementary log-log mixed-effects regression ",
      "(proportional hazards)"
    )
  )
})

test_that("svyolr and clmm titles come from the ordinal source", {
  # The survey title is the same words in running text.
  expect_identical(
    paste0(
      "Survey-weighted ",
      spicy:::lowercase_first(spicy:::.ordinal_title_prefix("loglog"))
    ),
    "Survey-weighted cumulative log-log regression (parallel slopes)"
  )
  # A cloglog clmm with a single random intercept names its link but not
  # proportional hazards: there clmm's cloglog and loglog links are
  # swapped against clm's and glmmTMB's (runehaubo/ordinal#76), so its
  # coefficients are not log hazard ratios.
  skip_if_not_installed("ordinal")
  fit <- ordinal::clmm(
    rating ~ temp + contact + (1 | judge),
    data = ordinal::wine,
    link = "cloglog"
  )
  expect_identical(
    as_regression_frame(fit)$info$extras$title_prefix,
    "Cumulative complementary log-log mixed-effects regression"
  )
  fit_logit <- stats::update(fit, link = "logit")
  expect_identical(
    as_regression_frame(fit_logit)$info$extras$title_prefix,
    "Cumulative logit mixed-effects regression (proportional odds)"
  )
  # Two random terms take the general path, which fits the cloglog link:
  # the title claims proportional hazards, as glmmTMB's for the same model.
  skip_if_not_installed("glmmTMB")
  f2 <- rating ~ temp + contact + (1 | judge) + (1 | bottle)
  fit2 <- ordinal::clmm(f2, data = ordinal::wine, link = "cloglog")
  tmb2 <- glmmTMB::glmmTMB(
    f2,
    data = ordinal::wine,
    family = glmmTMB::ordinal("cloglog")
  )
  ph <- paste(
    "Cumulative complementary log-log mixed-effects regression",
    "(proportional hazards)"
  )
  expect_identical(as_regression_frame(fit2)$info$extras$title_prefix, ph)
  expect_identical(as_regression_frame(tmb2)$info$extras$title_prefix, ph)
})


# ---- 8. clm: schema validity + core fields -------------------------------

test_that("as_regression_frame.clm produces a schema-valid frame", {
  fit <- .fit_clm_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("clm: info$class is 'clm'", {
  fit <- .fit_clm_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "clm")
})

test_that("clm: info$family is cumulative/logit", {
  fit <- .fit_clm_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "cumulative")
  expect_identical(fr$info$family$link, "logit")
})


# ---- 9. clm: coef extraction matches summary natively --------------------

test_that("clm: coefs estimates match fit$beta", {
  fit <- .fit_clm_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in names(fit$beta)) {
    expect_equal(
      b_rows$estimate[b_rows$term == nm],
      unname(fit$beta[nm]),
      tolerance = 1e-10,
      info = paste("term:", nm)
    )
  }
})

test_that("clm: p-values match summary(fit)$coefficients byte-for-byte", {
  fit <- .fit_clm_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  sm <- summary(fit)$coefficients
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in names(fit$beta)) {
    expect_equal(
      b_rows$p_value[b_rows$term == nm],
      unname(sm[nm, "Pr(>|z|)"]),
      tolerance = 1e-10,
      info = paste("term:", nm)
    )
  }
})


# ---- 10. clm: thresholds in extras ---------------------------------------

test_that("clm: thresholds tibble has (k - 1) rows with finite p-values", {
  fit <- .fit_clm_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  th <- fr$info$extras$thresholds
  expect_s3_class(th, "data.frame")
  expect_identical(nrow(th), length(fit$y.levels) - 1L)
  expect_true(all(is.finite(th$p_value)))
})

test_that("clm: threshold estimates match fit$alpha", {
  fit <- .fit_clm_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  th <- fr$info$extras$thresholds
  expect_equal(th$estimate, unname(fit$alpha), tolerance = 1e-10)
})


# ---- 11. clm: factor predictor reference rows ----------------------------

test_that("clm: factor predictor synthesizes one ref row (PO)", {
  fit <- .fit_clm_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(sum(fr$coefs$is_ref), 2L) # temp + contact each have ref
})


# ---- 12. Oracle: parameters::model_parameters() --------------------------

test_that("polr coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fit_polr_basic()
  fr <- as_regression_frame(fit, model_id = "M1")

  oracle <- parameters::model_parameters(fit, ci = 0.95, exponentiate = FALSE)

  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  n_checked <- 0L
  for (nm in b_rows$term) {
    oracle_row <- oracle[oracle$Parameter == nm, ]
    if (nrow(oracle_row) == 0L) {
      next
    }
    spicy_row <- b_rows[b_rows$term == nm, ]
    expect_equal(
      spicy_row$estimate,
      oracle_row$Coefficient,
      tolerance = 1e-6,
      info = paste("oracle B mismatch on term:", nm)
    )
    # The numerical Hessian of MASS again.
    expect_equal(
      spicy_row$std_error,
      oracle_row$SE,
      tolerance = 1e-3,
      info = paste("oracle SE mismatch on term:", nm)
    )
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, nrow(b_rows))
})

test_that("clm coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fit_clm_basic()
  fr <- as_regression_frame(fit, model_id = "M1")

  oracle <- parameters::model_parameters(fit, ci = 0.95, exponentiate = FALSE)

  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  n_checked <- 0L
  for (nm in b_rows$term) {
    oracle_row <- oracle[oracle$Parameter == nm, ]
    if (nrow(oracle_row) == 0L) {
      next
    }
    spicy_row <- b_rows[b_rows$term == nm, ]
    expect_equal(
      spicy_row$estimate,
      oracle_row$Coefficient,
      tolerance = 1e-6,
      info = paste("oracle B mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$std_error,
      oracle_row$SE,
      tolerance = 1e-6,
      info = paste("oracle SE mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$p_value,
      oracle_row$p,
      tolerance = 1e-6,
      info = paste("oracle p mismatch on term:", nm)
    )
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, nrow(b_rows))
})

test_that("clm with constrained cut-points: the null model keeps them", {
  skip_if_not_installed("ordinal")
  d <- ordinal::wine
  set.seed(3)
  d$w <- sample(1:3, nrow(d), TRUE)
  # The marginal frequencies are the null of flexible cut-points only:
  # an equidistant or symmetric null is refitted under that structure, as
  # update(fit, . ~ 1) does (the McFadden R2 was 0.153, not 0.163, for the
  # unweighted equidistant fit).
  for (th in c("equidistant", "symmetric", "symmetric2")) {
    for (wt in c(FALSE, TRUE)) {
      fit <- if (wt) {
        ordinal::clm(
          rating ~ temp + contact,
          data = d,
          threshold = th,
          weights = w
        )
      } else {
        ordinal::clm(rating ~ temp + contact, data = d, threshold = th)
      }
      ll0 <- as.numeric(stats::logLik(stats::update(fit, . ~ 1)))
      ll1 <- as.numeric(stats::logLik(fit))
      n <- sum(if (wt) d$w else rep(1, nrow(d)))
      fs <- as_regression_frame(fit)$info$fit_stats
      info <- paste(th, if (wt) "weighted")
      expect_equal(
        fs$pseudo_r2_mcfadden,
        1 - ll1 / ll0,
        tolerance = 1e-6,
        info = info
      )
      expect_equal(
        fs$pseudo_r2_nagelkerke,
        (1 - exp(2 * (ll0 - ll1) / n)) / (1 - exp(2 * ll0 / n)),
        tolerance = 1e-6,
        info = info
      )
    }
  }
})


test_that("clm cut-points declare the asymptotic normal they are computed under", {
  skip_if_not_installed("ordinal")
  fit <- .fit_clm_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  th <- fr$info$extras$thresholds
  expect_true(all(is.infinite(th$df)))
  expect_true(all(th$test_type == "z"))
  # The declared law and the numbers agree: statistic and p are ordinal's
  # own Wald z, and the promoted rows take their interval from the same
  # distribution.
  expect_equal(
    th$p_value,
    2 * stats::pnorm(-abs(th$statistic)),
    tolerance = 1e-12
  )
  rows <- spicy:::.append_threshold_rows(fr$coefs, th, 0.95)
  thr_rows <- rows[rows$parent_var %in% spicy:::.REG_BLOCK_THRESH, ]
  expect_true(all(thr_rows$test_type == "z"))
  expect_true(all(is.infinite(thr_rows$df)))
  expect_equal(
    thr_rows$ci_upper,
    th$estimate + stats::qnorm(0.975) * th$std_error,
    tolerance = 1e-15
  )
})


# ---- clmm (ordinal::clmm): cumulative-link mixed model ---------------------

.fit_clmm_wine <- function(...) {
  skip_if_not_installed("ordinal")
  ordinal::clmm(
    rating ~ temp + contact + (1 | judge),
    data = ordinal::wine,
    ...
  )
}

.snap_text <- function(out) {
  txt <- capture.output(print(out))
  paste(sub("[ \t]+$", "", txt), collapse = "\n")
}

test_that("as_regression_frame.clmm builds a schema-valid mixed ordinal frame", {
  fit <- .fit_clmm_wine()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  expect_identical(fr$info$class, "clmm")
  expect_identical(fr$info$family, list(family = "cumulative", link = "logit"))
  expect_identical(fr$info$n_groups, c(judge = 9L))
  expect_false("(Intercept)" %in% fr$coefs$term)
  expect_false(fr$info$supports$ame)
  expect_false(fr$info$supports$nested_lrt)
  expect_true(fr$info$supports$exponentiate)
  expect_false(fr$info$extras$has_singular)
  expect_identical(fr$info$extras$response_levels, as.character(1:5))
  expect_identical(fr$info$random_effects$method, "ML")
  expect_true(is.na(fr$info$fit_stats$r2_marginal))
  expect_equal(fr$info$fit_stats$aic, stats::AIC(fit), tolerance = 1e-12)
  expect_equal(
    fr$info$fit_stats$log_lik,
    as.numeric(stats::logLik(fit)),
    tolerance = 1e-12
  )
})

test_that("clmm: B, SE, p and thresholds are the engine's, pinned (oracle)", {
  fit <- .fit_clmm_wine()
  fr <- as_regression_frame(fit, model_id = "M1")
  sm <- coef(summary(fit))
  b <- fr$coefs[!fr$coefs$is_ref, ]
  th <- fr$info$extras$thresholds
  rows <- rbind(
    data.frame(
      term = b$term,
      est = b$estimate,
      se = b$std_error,
      p = b$p_value
    ),
    data.frame(
      term = th$term,
      est = th$estimate,
      se = th$std_error,
      p = th$p_value
    )
  )
  # ordinal 2026.7.26 on wine (the model of Christensen's clmm tutorial).
  pinned <- data.frame(
    term = c("tempwarm", "contactyes", "1|2", "2|3", "3|4", "4|5"),
    est = c(
      3.062996593,
      1.834884905,
      -1.623666899,
      1.513365161,
      4.228526656,
      6.088772522
    ),
    se = c(
      0.5953802916,
      0.5125316230,
      0.6824434363,
      0.6037582928,
      0.8089748098,
      0.9724633241
    ),
    p = c(
      2.680838763e-07,
      3.435385536e-04,
      1.735043360e-02,
      1.219073530e-02,
      1.722648561e-07,
      3.820635839e-10
    )
  )
  # The engine agreement above is the oracle; the pinned SE and p come
  # from a numerical Hessian and drift at the sixth digit across platforms
  # (Linux CI vs Windows: 3e-6 on an SE), hence the looser tolerances.
  n_checked <- 0L
  for (i in seq_len(nrow(pinned))) {
    tm <- pinned$term[i]
    r <- rows[rows$term == tm, ]
    expect_identical(nrow(r), 1L, info = tm)
    expect_equal(r$est, unname(sm[tm, "Estimate"]), tolerance = 1e-10)
    expect_equal(r$se, unname(sm[tm, "Std. Error"]), tolerance = 1e-10)
    expect_equal(r$p, unname(sm[tm, "Pr(>|z|)"]), tolerance = 1e-10)
    expect_equal(r$est, pinned$est[i], tolerance = 1e-6)
    expect_equal(r$se, pinned$se[i], tolerance = 1e-4)
    expect_equal(r$p, pinned$p[i], tolerance = 1e-3)
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, nrow(rows))
})

test_that("clmm: the random SD is VarCorr()'s, with glmmTMB's Wald interval", {
  fit <- .fit_clmm_wine()
  vc <- as_regression_frame(fit)$info$random_effects$variance_components
  sd_vc <- attr(ordinal::VarCorr(fit)$judge, "stddev")
  expect_equal(vc$sd, unname(sd_vc), tolerance = 1e-12)
  expect_equal(vc$sd, 1.131132565, tolerance = 1e-6)
  # One random term: clmm optimizes log(SD), and the ST1 row of vcov() is
  # on that scale.
  se_log <- sqrt(stats::vcov(fit)["ST1", "ST1"])
  z <- stats::qnorm(0.975)
  expect_equal(sqrt(vc$ci_lower), vc$sd * exp(-z * se_log), tolerance = 1e-12)
  expect_equal(sqrt(vc$ci_upper), vc$sd * exp(z * se_log), tolerance = 1e-12)
  expect_identical(vc$ci_method, "wald")
})

test_that("clmm: the footer LR test is against the clm without random effects", {
  fit <- .fit_clmm_wine()
  lrt <- as_regression_frame(fit)$info$random_effects$null_lrt
  fit0 <- ordinal::clm(rating ~ temp + contact, data = ordinal::wine)
  expect_equal(
    lrt$chi2,
    2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(fit0))),
    tolerance = 1e-10
  )
  expect_identical(lrt$df, 1L)
  expect_identical(lrt$family_label, "cumulative logit regression")
  expect_equal(
    lrt$p_chibar2,
    0.5 * stats::pchisq(lrt$chi2, 1, lower.tail = FALSE)
  )
  # Prior weights ride into the null.
  w <- rep(c(1, 2), length.out = nrow(ordinal::wine))
  fit_w <- .fit_clmm_wine(weights = w)
  fit0_w <- ordinal::clm(
    rating ~ temp + contact,
    data = ordinal::wine,
    weights = w
  )
  expect_equal(
    as_regression_frame(fit_w)$info$random_effects$null_lrt$chi2,
    2 * (as.numeric(stats::logLik(fit_w)) - as.numeric(stats::logLik(fit0_w))),
    tolerance = 1e-10
  )
})

test_that("clmm cloglog and loglog: the LR test equals glmmTMB's", {
  skip_if_not_installed("glmmTMB")
  # ordinal's clmm() swaps its cloglog and loglog links against clm()
  # on its single-random-intercept path only (runehaubo/ordinal#76): one
  # (1 | g) term, without clmm.control(useMatrix = TRUE). Other random
  # structures go through the general Laplace code and fit the link they
  # name. Oracle: the same model fitted by glmmTMB, whose ordinal cloglog
  # is clm's. glmmTMB has no loglog link, but a cumulative loglog model of
  # y is the cloglog model of the reversed response, F_loglog(x) =
  # 1 - F_cloglog(-x). The oracle of a swapped fit is the other link.
  w <- ordinal::wine
  w$rating_rev <- factor(
    6L - as.integer(w$rating),
    levels = 1:5,
    ordered = TRUE
  )
  ll <- function(m) as.numeric(stats::logLik(m))
  tmb_lr <- function(re, fitted_link) {
    y <- if (fitted_link == "cloglog") "rating" else "rating_rev"
    f0 <- stats::as.formula(paste(y, "~ temp + contact"))
    f1 <- stats::as.formula(paste(y, "~ temp + contact +", re))
    m0 <- glmmTMB::glmmTMB(f0, data = w, family = glmmTMB::ordinal("cloglog"))
    m1 <- glmmTMB::glmmTMB(f1, data = w, family = glmmTMB::ordinal("cloglog"))
    2 * (ll(m1) - ll(m0))
  }
  other <- c(cloglog = "loglog", loglog = "cloglog")
  # The null keeps the name of the link the call asked for, as the title.
  name <- c(
    loglog = "cumulative log-log regression",
    cloglog = "cumulative complementary log-log regression"
  )
  cases <- list(
    list(re = "(1 | judge)", use_matrix = FALSE, swapped = TRUE),
    list(re = "(1 | judge)", use_matrix = TRUE, swapped = FALSE),
    list(
      re = "(1 | judge) + (1 | bottle)",
      use_matrix = FALSE,
      swapped = FALSE
    ),
    list(re = "(1 | judge/temp)", use_matrix = FALSE, swapped = FALSE),
    list(re = "(1 + temp | judge)", use_matrix = FALSE, swapped = FALSE)
  )
  for (cs in cases) {
    for (link in names(other)) {
      fit <- ordinal::clmm(
        stats::as.formula(paste("rating ~ temp + contact +", cs$re)),
        data = w,
        link = link,
        control = ordinal::clmm.control(useMatrix = cs$use_matrix)
      )
      oracle <- tmb_lr(cs$re, if (cs$swapped) other[[link]] else link)
      lrt <- as_regression_frame(fit)$info$random_effects$null_lrt
      lab <- paste(cs$re, "useMatrix =", cs$use_matrix, link)
      expect_lt(abs(lrt$chi2 - oracle), 1e-3, label = lab)
      expect_identical(lrt$family_label, name[[link]], label = lab)
    }
  }
})

test_that("clmm: the link swap is detected, and an undetected swap prints no LR line", {
  skip_if_not_installed("glmmTMB")
  # Oracle: the single-intercept clmm cloglog fit has the logLik of
  # glmmTMB's loglog fit (cloglog on the reversed rating) when ordinal
  # swaps the links, and of glmmTMB's cloglog fit when it does not.
  w <- ordinal::wine
  w$rating_rev <- factor(
    6L - as.integer(w$rating),
    levels = 1:5,
    ordered = TRUE
  )
  ll <- function(m) as.numeric(stats::logLik(m))
  tmb <- function(y) {
    ll(glmmTMB::glmmTMB(
      stats::as.formula(paste(y, "~ temp + (1 | judge)")),
      data = w,
      family = glmmTMB::ordinal("cloglog")
    ))
  }
  ssr <- ll(ordinal::clmm(
    rating ~ temp + (1 | judge),
    data = w,
    link = "cloglog"
  ))
  expect_identical(
    spicy:::.clmm_links_swapped(),
    abs(ssr - tmb("rating_rev")) < abs(ssr - tmb("rating"))
  )

  # When the detection fails, the fitted link of a cloglog or loglog fit
  # on the single-intercept path is unknown: no LR line, rather than a
  # statistic against a null that may not be nested.
  fit <- .fit_clmm_wine(link = "cloglog")
  local_mocked_bindings(.clmm_links_swapped = function() NA)
  expect_null(as_regression_frame(fit)$info$random_effects$null_lrt)
  expect_error(
    table_regression(fit, exponentiate = TRUE),
    class = "spicy_invalid_input"
  )
  # A logit fit does not depend on the detection.
  fit_logit <- .fit_clmm_wine()
  expect_false(is.null(
    as_regression_frame(fit_logit)$info$random_effects$null_lrt
  ))
})

test_that("clmm: an ordinal that fits the link it is asked for is taken at its word", {
  # The branch that becomes live once ordinal fixes #76. Oracle: the LR
  # statistic against the clm of the requested link, by hand.
  fit <- .fit_clmm_wine(link = "cloglog")
  local_mocked_bindings(.clmm_links_swapped = function() FALSE)
  expect_identical(spicy:::.clmm_fitted_link(fit), "cloglog")
  null <- ordinal::clm(
    rating ~ temp + contact,
    data = ordinal::wine,
    link = "cloglog"
  )
  chi2 <- 2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(null)))
  fr <- as_regression_frame(fit)
  expect_equal(fr$info$random_effects$null_lrt$chi2, chi2, tolerance = 1e-6)
  expect_true(endsWith(fr$info$extras$title_prefix, "(proportional hazards)"))
})

test_that("clmm cloglog: exponentiate is refused only where the links swap", {
  skip_if_not_installed("glmmTMB")
  # A nested random term takes the general path, which fits the cloglog link:
  # exp(-B) is a hazard ratio, as for clm. Oracle: glmmTMB's cumulative
  # cloglog fit of the same model.
  w <- ordinal::wine
  f <- rating ~ temp + contact + (1 | judge / temp)
  fit <- ordinal::clmm(f, data = w, link = "cloglog")
  tmb <- glmmTMB::glmmTMB(f, data = w, family = glmmTMB::ordinal("cloglog"))
  b <- glmmTMB::fixef(tmb)$cond[["tempwarm"]]
  txt <- .snap_text(table_regression(fit, exponentiate = TRUE))
  expect_match(txt, sprintf("%.2f", exp(-b)), fixed = TRUE)
  # The single-intercept fit stays refused (see the exponentiate test).
  expect_error(
    table_regression(.fit_clmm_wine(link = "cloglog"), exponentiate = TRUE),
    class = "spicy_invalid_input"
  )
})

test_that("clmm: a boundary fit keeps its correlation row and drops the Wald SE", {
  skip_if_not_installed("ordinal")
  fit <- ordinal::clmm(
    rating ~ temp + contact + (1 + contact | judge),
    data = ordinal::wine
  )
  fr <- as_regression_frame(fit)
  vc <- fr$info$random_effects$variance_components
  expect_true(fr$info$extras$has_singular)
  expect_identical(
    vc$term,
    c("(Intercept)", "contactyes", "(Intercept), contactyes")
  )
  expect_identical(vc$is_correlation, c(FALSE, FALSE, TRUE))
  expect_equal(
    vc$corr[3],
    attr(ordinal::VarCorr(fit)$judge, "correlation")[2, 1],
    tolerance = 1e-12
  )
  expect_true(all(is.na(vc$std_error)))
  # Two variances and one covariance in the null LR test.
  expect_identical(fr$info$random_effects$null_lrt$df, 3L)
  # The note names the boundary, not a rank-deficient design.
  expect_warning(out <- table_regression(fit), class = "spicy_caveat")
  expect_match(attr(out, "note"), "Singular fit", fixed = TRUE)
  expect_no_match(attr(out, "note"), "Rank-deficient", fixed = TRUE)
})

# The fit with a Hessian that is not positive definite, for which vcov()
# stops. Rounding decides it at a group variance of 0: set here, the same on
# every platform.
.indefinite <- function(fit) {
  fit$Hessian["ST1", "ST1"] <- -1e-9
  fit
}

.warnings_of <- function(expr) {
  seen <- list()
  value <- withCallingHandlers(expr, warning = function(w) {
    seen[[length(seen) + 1L]] <<- w
    invokeRestart("muffleWarning")
  })
  list(
    value = value,
    class = vapply(seen, function(w) class(w)[1L], ""),
    text = vapply(seen, conditionMessage, "")
  )
}

test_that("clmm: a Hessian that is not positive definite leaves the estimates", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  # 0.14.1 stopped with the error of vcov(): "Hessian is not positive
  # definite".
  sound <- .fit_clmm_wine()
  fit <- .indefinite(sound)
  expect_error(stats::vcov(fit), "not positive definite")
  got <- .warnings_of(table_regression(
    fit,
    show_columns = c("b", "se", "ci", "p", "vif"),
    output = "long"
  ))
  out <- got$value
  expect_true("spicy_undefined_stat" %in% got$class)
  expect_match(
    got$text,
    "Singular information matrix of a `clmm` fit (outcome: rating)",
    fixed = TRUE,
    all = FALSE
  )
  ref <- table_regression(sound, output = "long")
  ref <- ref[match(out$term, ref$term), ]
  own <- out$estimate_type %in% c("B", "vc") & !is.na(out$estimate)
  # Two slopes, four cut-points, the SD of the judges.
  expect_identical(sum(own), 7L)
  expect_equal(out$estimate[own], ref$estimate[own], tolerance = 1e-12)
  for (col in c("std.error", "statistic", "p.value", "conf.low", "conf.high")) {
    expect_true(all(is.na(out[[col]])), info = col)
  }
  expect_true(all(is.na(out$estimate[out$estimate_type %in% "vif"])))
  # A variance that is not 0 is no singular fit.
  note <- attr(suppressWarnings(table_regression(fit)), "note")
  expect_no_match(note, "Singular fit", fixed = TRUE)
  # Beside a sound model, which keeps its standard errors.
  expect_warning(
    both <- table_regression(list(fit, sound), output = "long"),
    class = "spicy_undefined_stat"
  )
  b <- both[both$estimate_type %in% "B" & !is.na(both$estimate), ]
  expect_identical(
    as.vector(tapply(is.na(b$std.error), b$model_id, all)),
    c(TRUE, FALSE)
  )
  # Without predictors, the cut-points are the table.
  expect_warning(
    table_regression(.indefinite(ordinal::clmm(
      rating ~ 1 + (1 | judge),
      data = ordinal::wine
    ))),
    "Singular information matrix",
    class = "spicy_undefined_stat"
  )
})

test_that("clmm: a fit without its Hessian is refused", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  fit <- ordinal::clmm(
    rating ~ temp + (1 | judge),
    data = ordinal::wine,
    Hess = FALSE
  )
  expect_error(
    table_regression(fit),
    "are in its Hessian, which this one does not have",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
})

test_that("clmm: a group variance of 0 has its table and its note", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- data.frame(id = factor(rep(1:40, each = 6L)))
  withr::with_seed(2, {
    d$x <- stats::rnorm(240L)
    d$y <- cut(
      0.5 * d$x + stats::rlogis(240L),
      c(-Inf, -0.7, 0.9, Inf),
      labels = c("low", "mid", "high")
    )
  })
  fit <- ordinal::clmm(y ~ x + (1 | id), data = d)
  expect_lt(attr(ordinal::VarCorr(fit)$id, "stddev"), 1e-3)
  got <- .warnings_of(table_regression(.indefinite(fit)))
  expect_setequal(got$class, c("spicy_caveat", "spicy_undefined_stat"))
  expect_match(attr(got$value, "note"), "Singular fit", fixed = TRUE)
  # Without the variance, the model is that of clm().
  b <- as_regression_frame(.indefinite(fit))$coefs
  expect_equal(
    b$estimate,
    unname(ordinal::clm(y ~ x, data = d)$beta),
    tolerance = 1e-3
  )
})

test_that("clmm: AME, robust vcov, profile CIs, standardized and nested are refused", {
  fit <- .fit_clmm_wine()
  expect_error(
    as_regression_frame(fit, vcov = "CR2"),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(fit, vcov = "CR2", cluster = ~judge),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(fit, show_columns = c("b", "ame")),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, ci_method = "profile"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, re_ci = "profile"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, standardized = "refit"),
    class = "spicy_unsupported_standardized"
  )
  fit0 <- ordinal::clmm(rating ~ temp + (1 | judge), data = ordinal::wine)
  expect_error(
    table_regression(list(fit0, fit), nested = TRUE),
    class = "spicy_invalid_input"
  )
})

test_that("clmm: exponentiate gives odds ratios and leaves the thresholds", {
  fit <- .fit_clmm_wine()
  b <- coef(summary(fit))
  txt <- .snap_text(table_regression(fit, exponentiate = TRUE))
  expect_match(
    txt,
    sprintf("%.2f", exp(b["tempwarm", "Estimate"])),
    fixed = TRUE
  )
  expect_match(txt, sprintf("%.2f", b["1|2", "Estimate"]), fixed = TRUE)
  # A "cloglog" clmm is refused: its coefficients are not log hazard
  # ratios (see as_regression_frame.clmm).
  fit_cl <- .fit_clmm_wine(link = "cloglog")
  expect_error(
    table_regression(fit_cl, exponentiate = TRUE),
    class = "spicy_invalid_input"
  )
  expect_s3_class(table_regression(fit_cl), "spicy_regression_table")
})

test_that("clmm: show_thresholds = FALSE folds the cut-points into the note", {
  fit <- .fit_clmm_wine()
  note <- attr(table_regression(fit, show_thresholds = FALSE), "note")
  expect_match(note, nb("1|2 = -1.62"), fixed = TRUE)
})

test_that("clmm: re_test = 'lrt' tests a single random term by the null LR test", {
  fit <- .fit_clmm_wine()
  tt <- spicy:::.compute_re_term_tests(fit, "lrt")
  lrt <- as_regression_frame(fit)$info$random_effects$null_lrt
  expect_equal(tt$statistic, lrt$chi2, tolerance = 1e-12)
  expect_equal(tt$p_value, lrt$p_chibar2, tolerance = 1e-12)
})

test_that("snapshot: clmm table, default and exponentiated", {
  fit <- .fit_clmm_wine()
  expect_snapshot(cat(.snap_text(table_regression(fit))))
  expect_snapshot(cat(.snap_text(table_regression(fit, exponentiate = TRUE))))
})

test_that("a clm with all its predictors in `nominal =` keeps their effects", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  data("wine", package = "ordinal", envir = environment())
  fit <- ordinal::clm(rating ~ 1, nominal = ~contact, data = wine)
  long <- table_regression(fit, output = "long")
  own <- long[long$factor_term %in% "Non-proportional effects", ]
  expect_identical(nrow(own), 4L)
  expect_equal(
    own$estimate,
    -unname(coef(fit)[own$term]),
    tolerance = 1e-10
  )
  expect_true("Non-proportional effects:" %in% table_regression(fit)$Variable)
  # Without a predictor, the thresholds are alone.
  long <- table_regression(
    ordinal::clm(rating ~ 1, data = wine),
    output = "long"
  )
  expect_identical(unique(long$factor_term), "Thresholds")
})
