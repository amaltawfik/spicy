# ---------------------------------------------------------------------------
# as_regression_frame.mmrm() and table_regression() on mmrm::mmrm() fits.
#
# Oracles: SAS PROC MIXED output pinned in the tests of mmrm 0.3.19
# (tests/testthat/test-mmrm-methods.R, test-kenwardroger.R,
# test-empirical.R, test-interop-car.R, which cite the SAS logs of
# mmrm's design/SAS/ folder); nlme::gls(), lmerTest and clubSandwich on
# the equivalent model; marginaleffects called alone.
# dev/decisions/2026-12-17-mmrm.md.
# ---------------------------------------------------------------------------

.mmrm_fit <- function(formula, ...) {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  mmrm::mmrm(formula, data = mmrm::fev_data, ...)
}

.mmrm_row <- function(fr, term) {
  fr$coefs[fr$coefs$term == term & fr$coefs$estimate_type == "B", ]
}

.mmrm_partial <- function(fit, type) {
  st <- .partial_state
  old <- st$type
  st$type <- type
  on.exit(st$type <- old)
  fr <- as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  r <- fr$coefs[fr$coefs$estimate_type == "partial_chi2", ]
  r <- r[!duplicated(r$model_term), ]
  stats::setNames(r$estimate, r$model_term)
}

# The rows of `fev_data` an mmrm fit uses, for the equivalent gls and lmer.
.mmrm_fev_complete <- function() {
  stats::na.omit(mmrm::fev_data[, c(
    "FEV1",
    "ARMCD",
    "SEX",
    "AVISIT",
    "USUBJID",
    "FEV1_BL"
  )])
}


# ---- SAS PROC MIXED ---------------------------------------------------------

test_that("the intervals of an us fit reproduce SAS PROC MIXED, REML and ML", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  reml <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID))
  ml <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID), reml = FALSE)
  ci <- function(fit) {
    fr <- as_regression_frame(fit)
    b <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
    unname(as.matrix(b[, c("ci_lower", "ci_upper")]))
  }
  # SAS PROC MIXED, Satterthwaite df: mmrm tests/testthat/test-mmrm-methods.R
  # lines 177-190 (REML) and 162-175 (ML), from mmrm's design/SAS logs.
  sas_reml <- rbind(
    c(39.9890, 42.1634),
    c(2.5584, 5.0945),
    c(-1.4108, 1.1301)
  )
  sas_ml <- rbind(
    c(40.0071, 42.1609),
    c(2.5714, 5.0838),
    c(-1.3968, 1.1204)
  )
  # SAS prints four decimals: an absolute gap below 1e-3.
  expect_lt(max(abs(ci(reml) - sas_reml)), 1e-3)
  expect_lt(max(abs(ci(ml) - sas_ml)), 1e-3)
})

test_that("the intervals of an ar1 fit reproduce SAS PROC MIXED", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + SEX + ar1(AVISIT | USUBJID))
  fr <- as_regression_frame(fit)
  b <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  # mmrm tests/testthat/test-mmrm-methods.R lines 207-220.
  sas <- rbind(
    c(38.5119, 41.8167),
    c(2.3216, 6.1206),
    c(-1.6664, 2.1392)
  )
  expect_lt(
    max(abs(unname(as.matrix(b[, c("ci_lower", "ci_upper")])) - sas)),
    1e-3
  )
})

test_that("Kenward-Roger SE and df reproduce SAS (KR, KR-Linear)", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  kr <- function(cov, vcov) {
    fit <- .mmrm_fit(
      stats::as.formula(sprintf("FEV1 ~ ARMCD + %s(AVISIT | USUBJID)", cov)),
      method = "Kenward-Roger",
      vcov = vcov
    )
    r <- .mmrm_row(as_regression_frame(fit), "ARMCDTRT")
    c(r$std_error, r$df)
  }
  # mmrm tests/testthat/test-kenwardroger.R lines 218-228 (ar1, KR),
  # 453-464 (us, KR-Linear), 294-305 (cs, KR-Linear).
  expect_equal(
    kr("ar1", "Kenward-Roger"),
    c(0.95865439662225, 188.46934887972),
    tolerance = 1e-4
  )
  expect_equal(
    kr("us", "Kenward-Roger-Linear"),
    c(0.66124382270307, 160.733266403768),
    tolerance = 1e-3
  )
  expect_equal(
    kr("cs", "Kenward-Roger-Linear"),
    c(0.7964696053595, 177.038485931223),
    tolerance = 1e-4
  )
})

test_that("the Empirical variance reproduces SAS, with the residual df", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(
    FEV1 ~ ARMCD + ar1(AVISIT | USUBJID),
    vcov = "Empirical",
    method = "Residual"
  )
  fr <- as_regression_frame(fit)
  b <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  # mmrm tests/testthat/test-empirical.R lines 43-63: the diagonal of
  # SAS's empirical covariance.
  expect_equal(
    b$std_error,
    sqrt(c(0.27666930670945, 0.68196697308307)),
    tolerance = 1e-6
  )
  expect_equal(b$df, rep(537 - 2, 2))
  expect_identical(
    .mixed_inference_label_for_frame(fr)$dist,
    spicy_fmt("note_dist_t_df", "535")
  )
})

test_that("Type III partial chi-squared equals the SAS Type III F", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(FEV1 ~ ARMCD * FEV1_BL + ar1(AVISIT | USUBJID))
  # mmrm tests/testthat/test-interop-car.R lines 372-399, SAS Type III F
  # of one df each, so F = chi-squared.
  expect_equal(
    unname(.mmrm_partial(fit, "III")),
    c(0.03099660681111, 11.0435094615508, 0.7644368094469),
    tolerance = 1e-5
  )
})


# ---- Equivalent models ------------------------------------------------------

test_that("a cs fit equals nlme::gls and lmerTest on the same rows", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  skip_if_not_installed("nlme")
  skip_if_not_installed("lmerTest")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + SEX + cs(AVISIT | USUBJID))
  dat <- .mmrm_fev_complete()
  g <- nlme::gls(
    FEV1 ~ ARMCD + SEX,
    data = dat,
    correlation = nlme::corCompSymm(form = ~ 1 | USUBJID)
  )
  l <- lmerTest::lmer(FEV1 ~ ARMCD + SEX + (1 | USUBJID), data = dat)
  fr <- as_regression_frame(fit)
  b <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  expect_equal(b$estimate, unname(stats::coef(g)), tolerance = 1e-6)
  expect_equal(
    b$std_error,
    unname(sqrt(diag(stats::vcov(g)))),
    tolerance = 1e-6
  )
  expect_equal(
    b$df,
    unname(summary(l)$coefficients[, "df"]),
    tolerance = 1e-5
  )
  # The REML log-likelihood is the same; nlme counts the fixed effects in
  # the AIC under REML, mmrm and SAS do not: 2 x 3 apart.
  expect_equal(
    fr$info$fit_stats$log_lik,
    as.numeric(stats::logLik(g)),
    tolerance = 1e-6
  )
  expect_equal(fr$info$fit_stats$aic, stats::AIC(g) - 2 * 3, tolerance = 1e-6)
})

test_that("Empirical, Bias-Reduced and Jackknife are CR0, CR2 and CR3 by subject", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  skip_if_not_installed("nlme")
  skip_if_not_installed("clubSandwich")
  dat <- .mmrm_fev_complete()
  g <- nlme::gls(
    FEV1 ~ ARMCD + SEX,
    data = dat,
    correlation = nlme::corCompSymm(form = ~ 1 | USUBJID)
  )
  check <- function(vcov, cr) {
    fit <- .mmrm_fit(FEV1 ~ ARMCD + SEX + cs(AVISIT | USUBJID), vcov = vcov)
    fr <- as_regression_frame(fit)
    b <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
    v <- clubSandwich::vcovCR(g, cluster = dat$USUBJID, type = cr)
    expect_equal(
      b$std_error,
      unname(sqrt(diag(as.matrix(v)))),
      tolerance = 1e-5
    )
    expect_identical(
      fr$info$vcov_label,
      .robust_vcov_label(cr, "USUBJID")
    )
    expect_identical(
      .mixed_inference_label_for_frame(fr)$dist,
      spicy_str("note_dist_t_satterthwaite_cr")
    )
    list(fr = fr, v = v)
  }
  check("Empirical", "CR0")
  br <- check("Empirical-Bias-Reduced", "CR2")
  check("Empirical-Jackknife", "CR3")
  # The Satterthwaite df of a Bias-Reduced fit are those of CR2.
  ct <- clubSandwich::coef_test(g, vcov = br$v, test = "Satterthwaite")
  b <- br$fr$coefs[br$fr$coefs$estimate_type == "B" & !br$fr$coefs$is_ref, ]
  expect_equal(b$df, unname(ct$df_Satt), tolerance = 1e-3)
})


# ---- The frame --------------------------------------------------------------

test_that("the frame: class, counts, references and the fit's own df", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID))
  fr <- as_regression_frame(fit)
  expect_invisible(validate_regression_frame(fr))
  expect_identical(fr$info$class, "mmrm")
  expect_identical(fr$info$n_obs, 537L)
  expect_identical(fr$info$n_groups, c(USUBJID = 197L))
  expect_identical(
    fr$info$extras$title_prefix,
    "Mixed model for repeated measures"
  )
  ref <- fr$coefs[fr$coefs$is_ref, ]
  expect_setequal(ref$label, c("PBO", "Male"))
  tab <- summary(fit)$coefficients
  b <- .mmrm_row(fr, "ARMCDTRT")
  expect_equal(b$df, tab["ARMCDTRT", "df"])
  expect_equal(b$p_value, tab["ARMCDTRT", "Pr(>|t|)"])
  expect_identical(fr$info$vcov_label, spicy_str("note_vcov_classical_model"))
  expect_identical(
    .mixed_inference_label_for_frame(fr)$dist,
    spicy_str("note_dist_t_satterthwaite")
  )
})

test_that("the fit statistics: AIC and BIC on the likelihood's own count", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  reml <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID))
  ml <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID), reml = FALSE)
  fs <- as_regression_frame(reml)$info$fit_stats
  # Under REML the parameters are the 10 of the covariance: AIC(fit).
  expect_equal(fs$aic, stats::AIC(reml))
  expect_equal(fs$bic, stats::BIC(reml))
  expect_equal(fs$aicc, stats::AIC(reml, corrected = TRUE))
  expect_equal(fs$deviance, stats::deviance(reml))
  expect_equal(fs$log_lik, as.numeric(stats::logLik(reml)))
  expect_identical(fs$nobs, 537L)
  expect_true(is.na(fs$sigma))
  # Under ML the 3 mean parameters count too, as in anova.mmrm(); AIC(fit)
  # of mmrm leaves them out.
  fs_ml <- as_regression_frame(ml)$info$fit_stats
  expect_equal(fs_ml$aic, stats::AIC(ml) + 2 * 3)
  expect_equal(fs_ml$bic, stats::BIC(ml) + log(197) * 3)
  expect_equal(
    fs_ml$aic,
    -2 * as.numeric(stats::logLik(ml)) + 2 * (10 + 3)
  )
})

test_that("the default fit statistics: n, subjects, AIC and BIC", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID))
  df <- table_regression(fit, output = "data.frame")
  expect_identical(
    df$variable[df$.row_role == "fit_stat"],
    c("nobs", "n_groups", "aic", "bic")
  )
})

test_that("an aliased coefficient keeps its row, without estimate", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  d <- mmrm::fev_data
  d$SEX2 <- d$SEX
  fit <- mmrm::mmrm(FEV1 ~ ARMCD + SEX + SEX2 + us(AVISIT | USUBJID), data = d)
  fr <- as_regression_frame_validated(fit)
  r <- .mmrm_row(fr, "SEX2Female")
  expect_true(is.na(r$estimate) && is.na(r$std_error))
  expect_true(fr$info$extras$has_singular)
})

test_that("the response label is read from the data of the fit", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  d <- mmrm::fev_data
  attr(d$FEV1, "label") <- "Forced expiratory volume"
  fit <- mmrm::mmrm(FEV1 ~ ARMCD + us(AVISIT | USUBJID), data = d)
  expect_identical(
    as_regression_frame(fit)$info$dv_label,
    "Forced expiratory volume"
  )
  plain <- .mmrm_fit(FEV1 ~ ARMCD + us(AVISIT | USUBJID))
  expect_identical(as_regression_frame(plain)$info$dv_label, "FEV1")
})


# ---- The note -------------------------------------------------------------

test_that("the covariance line names the structure, its count and REML or ML", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  line <- function(fit) .format_mmrm_cov_for_frame(as_regression_frame(fit))
  us <- .mmrm_fit(FEV1 ~ ARMCD + us(AVISIT | USUBJID))
  expect_identical(
    line(us),
    spicy_fmt(
      "note_mmrm_cov",
      "USUBJID",
      spicy_str("note_gee_structure_unstructured"),
      spicy_fmt("note_cov_params", 10L),
      "REML"
    )
  )
  ml <- .mmrm_fit(FEV1 ~ ARMCD + toeph(AVISIT | USUBJID), reml = FALSE)
  expect_identical(
    line(ml),
    spicy_fmt(
      "note_mmrm_cov",
      "USUBJID",
      spicy_str("note_cov_structure_toeph"),
      spicy_fmt("note_cov_params", 7L),
      "ML"
    )
  )
  grouped <- .mmrm_fit(FEV1 ~ ARMCD + cs(AVISIT | ARMCD / USUBJID))
  expect_identical(
    line(grouped),
    spicy_fmt(
      "note_mmrm_cov_grouped",
      "USUBJID",
      spicy_str("note_cov_structure_cs"),
      spicy_fmt("note_cov_params", 4L),
      "REML",
      "ARMCD"
    )
  )
  sp <- .mmrm_fit(FEV1 ~ ARMCD + sp_exp(VISITN, VISITN2 | USUBJID))
  expect_identical(
    as_regression_frame(sp)$info$extras$mmrm_cov$type,
    "sp_exp"
  )
  expect_match(line(sp), spicy_str("note_cov_structure_sp_exp"), fixed = TRUE)
  # A structure without words (one a later mmrm adds) keeps its name.
  fr_new <- as_regression_frame(sp)
  fr_new$info$extras$mmrm_cov$type <- "newcov"
  expect_match(.format_mmrm_cov_for_frame(fr_new), "newcov", fixed = TRUE)
  # Every structure of mmrm has its words.
  for (ct in setdiff(mmrm::cov_types(c("abbr", "habbr")), "us")) {
    fr_new$info$extras$mmrm_cov$type <- ct
    expect_match(
      .format_mmrm_cov_for_frame(fr_new),
      spicy_str(paste0("note_cov_structure_", ct)),
      fixed = TRUE,
      label = ct
    )
  }
  # One parameter (one visit): the singular.
  fr <- as_regression_frame(us)
  fr$info$extras$mmrm_cov$n_theta <- 1L
  expect_match(
    .format_mmrm_cov_for_frame(fr),
    spicy_str("note_cov_param_one"),
    fixed = TRUE
  )
  expect_null(.format_mmrm_cov_for_frame(as_regression_frame(lm(
    mpg ~ wt,
    mtcars
  ))))
})

test_that("the note names the variance and the df of each method", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  pair <- function(...) {
    fr <- as_regression_frame(.mmrm_fit(
      FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID),
      ...
    ))
    c(fr$info$vcov_label, .mixed_inference_label_for_frame(fr)$dist)
  }
  expect_identical(
    pair(method = "Kenward-Roger"),
    c(
      spicy_str("note_vcov_kenward_roger"),
      spicy_str("note_dist_t_kenward_roger")
    )
  )
  expect_identical(
    pair(method = "Kenward-Roger", vcov = "Kenward-Roger-Linear"),
    c(
      spicy_str("note_vcov_kenward_roger_linear"),
      spicy_str("note_dist_t_kenward_roger")
    )
  )
  expect_identical(
    pair(method = "Between-Within"),
    c(
      spicy_str("note_vcov_classical_model"),
      spicy_str("note_dist_t_between_within")
    )
  )
  expect_identical(
    pair(method = "Residual", vcov = "Asymptotic"),
    c(
      spicy_str("note_vcov_classical_model"),
      spicy_fmt("note_dist_t_df", "534")
    )
  )
})

test_that("the note in French", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID))
  withr::local_options(spicy.language = "fr")
  note <- attr(table_regression(fit), "note")
  expect_match(
    note,
    "Covariance intra-individuelle (USUBJID)\u00A0: non structurée, 10 paramètres, REML.",
    fixed = TRUE
  )
  expect_match(note, "Modèle mixte pour mesures répétées.", fixed = TRUE)
})


# ---- Refusals ---------------------------------------------------------------

test_that("spicy's vcov values, cluster and standardized are refused", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID))
  for (v in c("CR0", "CR2", "CR3", "HC3", "bootstrap")) {
    expect_error(
      table_regression(fit, vcov = v),
      class = "spicy_unsupported_vcov"
    )
  }
  expect_error(
    table_regression(fit, cluster = mmrm::fev_data$USUBJID),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, standardized = "refit"),
    class = "spicy_unsupported_standardized"
  )
  # The guards of the frame itself, for a direct call.
  expect_error(
    as_regression_frame(fit, vcov = "CR2"),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    as_regression_frame(fit, cluster = mmrm::fev_data$USUBJID),
    class = "spicy_invalid_input"
  )
  expect_error(
    as_regression_frame(fit, standardized = "refit"),
    class = "spicy_unsupported_standardized"
  )
  expect_error(
    .mmrm_refuse_cluster(model_index = 2L),
    class = "spicy_invalid_input"
  )
})

test_that("the refusal of a vcov value names the refit that gives it", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + us(AVISIT | USUBJID))
  cnd <- rlang::catch_cnd(
    table_regression(fit, vcov = "CR3"),
    classes = "spicy_unsupported_vcov"
  )
  expect_match(conditionMessage(cnd), "Empirical-Jackknife", fixed = TRUE)
  expect_match(.mmrm_vcov_refit("CR0"), "\"Empirical\"", fixed = TRUE)
  expect_match(.mmrm_vcov_refit("CR2"), "Bias-Reduced", fixed = TRUE)
  expect_match(.mmrm_vcov_refit("HC1"), "CR0, CR2 or CR3", fixed = TRUE)
})

test_that("sigma, R-squared and ICC are refused with their reason", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + us(AVISIT | USUBJID))
  for (tk in c("sigma", "icc", "r2_marginal", "r2")) {
    cnd <- rlang::catch_cnd(
      table_regression(fit, show_fit_stats = c("nobs", tk)),
      classes = "spicy_invalid_input"
    )
    expect_s3_class(cnd, "spicy_invalid_input")
    expect_match(
      conditionMessage(cnd),
      .MMRM_REFUSED_STATS[[tk]],
      fixed = TRUE
    )
  }
})

test_that("partial_f is refused, exponentiate and ame_re are ignored", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + us(AVISIT | USUBJID))
  expect_error(
    table_regression(fit, show_columns = c("b", "partial_f")),
    class = "spicy_invalid_input"
  )
  expect_warning(
    table_regression(fit, exponentiate = TRUE),
    class = "spicy_ignored_arg"
  )
  expect_warning(
    table_regression(fit, show_columns = c("b", "ame"), ame_re = "marginal"),
    class = "spicy_ignored_arg"
  )
  expect_false(.ame_re_has_re(fit))
})

test_that("a low-level fit_mmrm() fit is refused", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  low <- mmrm::fit_mmrm(
    FEV1 ~ ARMCD + us(AVISIT | USUBJID),
    data = mmrm::fev_data,
    weights = rep(1, nrow(mmrm::fev_data))
  )
  expect_error(table_regression(low), class = "spicy_unsupported")
})


# ---- df -----------------------------------------------------------------

test_that("df: residual is n - p, clusters needs an Empirical fit", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID))
  fr <- as_regression_frame_validated(fit, df = "residual")
  expect_identical(unique(.mmrm_row(fr, "ARMCDTRT")$df), 534)
  expect_error(
    table_regression(fit, df = "clusters"),
    class = "spicy_unsupported"
  )
  emp <- .mmrm_fit(
    FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID),
    vcov = "Empirical"
  )
  fr <- as_regression_frame_validated(emp, df = "clusters")
  expect_identical(unique(.mmrm_row(fr, "ARMCDTRT")$df), 196)
})


# ---- AME and term tests ---------------------------------------------------

test_that("the AME of a linear mmrm equals marginaleffects called alone", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  skip_if_not_installed("marginaleffects")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + FEV1_BL + us(AVISIT | USUBJID))
  fr <- as_regression_frame(fit, show_columns = c("b", "ame", "ame_se"))
  a <- fr$coefs[fr$coefs$estimate_type == "ame" & !is.na(fr$coefs$estimate), ]
  me <- marginaleffects::avg_comparisons(fit)
  expect_equal(a$estimate, me$estimate, tolerance = 1e-6)
  # marginaleffects differentiates numerically: agreement to 1e-4.
  expect_equal(a$std_error, me$std.error, tolerance = 1e-4)
  # A linear model: the AME of a main effect is its coefficient.
  expect_equal(
    a$estimate[1],
    .mmrm_row(fr, "ARMCDTRT")$estimate,
    tolerance = 1e-8
  )
  # The note of a mixed model's AME, about random effects, is not said.
  expect_identical(.ame_mixed_kind(fr), NA_character_)
})

test_that("Type II partial chi-squared follows car on the equivalent gls", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  skip_if_not_installed("nlme")
  skip_if_not_installed("car")
  fit <- .mmrm_fit(FEV1 ~ ARMCD * AVISIT + FEV1_BL + cs(AVISIT | USUBJID))
  # car evaluates the `data` of the call in its own frame: the data frame
  # is put in the call itself.
  g <- eval(bquote(nlme::gls(
    FEV1 ~ ARMCD * AVISIT + FEV1_BL,
    data = .(.mmrm_fev_complete()),
    correlation = nlme::corCompSymm(form = ~ 1 | USUBJID)
  )))
  a <- car::Anova(g, type = 2)
  got <- .mmrm_partial(fit, "II")
  expect_equal(unname(got[rownames(a)]), a$Chisq, tolerance = 1e-5)
  fr <- as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  expect_identical(fr$info$extras$partial_chi2_test, "wald")
})


# ---- Nested -----------------------------------------------------------------

test_that("nested ML fits: the LR test of anova.mmrm()", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  m0 <- .mmrm_fit(FEV1 ~ ARMCD + us(AVISIT | USUBJID), reml = FALSE)
  m1 <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID), reml = FALSE)
  df <- table_regression(
    list(m0, m1),
    nested = TRUE,
    show_fit_stats = c("lrt_change", "p_change"),
    output = "data.frame"
  )
  a <- stats::anova(m0, m1)
  got <- df[["Model 2: B"]][match(c("lrt_change", "p_change"), df$variable)]
  expect_equal(
    got,
    c(2 * a$log_likelihood_ratio[2], a$p_value[2]),
    tolerance = 1e-6
  )
})

test_that("nested: REML across fixed effects, Empirical, mixed classes, rows", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  r0 <- .mmrm_fit(FEV1 ~ ARMCD + us(AVISIT | USUBJID))
  r1 <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID))
  expect_error(
    table_regression(list(r0, r1), nested = TRUE),
    class = "spicy_invalid_input"
  )
  # REML fits that differ in their covariance only are compared.
  rc <- .mmrm_fit(FEV1 ~ ARMCD + cs(AVISIT | USUBJID))
  expect_no_error(table_regression(list(rc, r0), nested = TRUE))
  e0 <- .mmrm_fit(
    FEV1 ~ ARMCD + us(AVISIT | USUBJID),
    reml = FALSE,
    vcov = "Empirical"
  )
  e1 <- .mmrm_fit(
    FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID),
    reml = FALSE,
    vcov = "Empirical"
  )
  expect_error(
    table_regression(list(e0, e1), nested = TRUE),
    class = "spicy_invalid_input"
  )
  skip_if_not_installed("nlme")
  g0 <- nlme::gls(FEV1 ~ ARMCD, data = .mmrm_fev_complete(), method = "ML")
  m1 <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID), reml = FALSE)
  expect_error(
    table_regression(list(g0, m1), nested = TRUE),
    class = "spicy_invalid_input"
  )
  # As many rows, not the same ones: X and Z miss on different rows.
  d <- mmrm::fev_data
  set.seed(3)
  d$X <- rnorm(nrow(d))
  d$Z <- rnorm(nrow(d))
  obs <- which(!is.na(d$FEV1))
  d$X[obs[1:50]] <- NA
  d$Z[obs[51:100]] <- NA
  s0 <- mmrm::mmrm(
    FEV1 ~ ARMCD + X + us(AVISIT | USUBJID),
    data = d,
    reml = FALSE
  )
  s1 <- mmrm::mmrm(
    FEV1 ~ ARMCD + SEX + Z + us(AVISIT | USUBJID),
    data = d,
    reml = FALSE
  )
  cnd <- rlang::catch_cnd(
    table_regression(list(s0, s1), nested = TRUE),
    classes = "spicy_invalid_input"
  )
  expect_match(conditionMessage(cnd), "different rows", fixed = TRUE)
})


# ---- Side by side, engines ------------------------------------------------

test_that("beside an lmer and a gls, the rows align", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID))
  dat <- .mmrm_fev_complete()
  l <- lme4::lmer(FEV1 ~ ARMCD + SEX + (1 | USUBJID), data = dat)
  g <- nlme::gls(
    FEV1 ~ ARMCD + SEX,
    data = dat,
    correlation = nlme::corCompSymm(form = ~ 1 | USUBJID)
  )
  df <- suppressMessages(table_regression(
    list(fit, l, g),
    output = "data.frame"
  ))
  coef_rows <- df[df$.row_role %in% c("coef", "level", "reference"), ]
  expect_identical(
    paste(coef_rows$variable, coef_rows$level),
    c("(Intercept) NA", "ARMCD PBO", "ARMCD TRT", "SEX Male", "SEX Female")
  )
  b <- coef_rows[, grepl("^B", names(coef_rows))]
  expect_false(anyNA(b[coef_rows$.row_role != "reference", ]))
})

test_that("the rich engines build an mmrm table", {
  skip_on_cran()
  skip_if_not_installed("mmrm", "0.3.16")
  fit <- .mmrm_fit(FEV1 ~ ARMCD + SEX + us(AVISIT | USUBJID))
  skip_if_not_installed("gt")
  expect_s3_class(table_regression(fit, output = "gt"), "gt_tbl")
  skip_if_not_installed("tinytable")
  expect_s4_class(table_regression(fit, output = "tinytable"), "tinytable")
  skip_if_not_installed("flextable")
  expect_s3_class(table_regression(fit, output = "flextable"), "flextable")
})
