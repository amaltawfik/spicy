# The AME of a model whose coefficients have their own df is tested on
# the df of its own contrast, the Jacobian row of the AME, as computed by
# the upstream package (decision of 2026-12-18): lmerTest's Satterthwaite
# df, mmrm's df of the method of the fit, clubSandwich's Satterthwaite df
# under CR0 to CR3 (lmer, lme, ivreg, and plm since 2026-12-19). An lme
# under its own variance keeps the containment rule.
# dev/decisions/2026-12-18-ddl-ame-mixtes-grappes-glmmTMB.md.
#
# No standard error of an AME is written here: it comes from a numerical
# Jacobian that moves by more than 1e-4 across platforms. Every reference
# is the upstream package called in the test on the Jacobian of the same
# avg_slopes() call.

acd_data <- function() {
  fd <- mmrm::fev_data
  fd <- fd[
    stats::complete.cases(fd[, c(
      "FEV1",
      "FEV1_BL",
      "ARMCD",
      "AVISIT",
      "RACE"
    )]),
  ]
  fd$USUBJID <- droplevels(fd$USUBJID)
  fd
}

acd_tidy <- function(fit, ...) {
  td <- as.data.frame(suppressMessages(broom::tidy(table_regression(
    fit,
    show_columns = c("b", "ame", "ame_ci", "ame_p"),
    ...
  ))))
  td[!is.na(td$estimate), , drop = FALSE]
}

# The Jacobian of the AME, its rows named as the coefficient rows of the
# table ("ARMCDTRT", "FEV1_BL"): the one the table used, read from the
# internal call, after a check that it is that of the public call of
# marginaleffects up to the noise of its numerical derivative (1.6e-5
# measured on the continuous predictor under Windows; 1e-2 allowed: a
# misaligned row differs by about 1). The df are compared to the
# upstream package called on the very Jacobian the table used. `wts`:
# the weights of a weighted fit, over which the table averages.
acd_jacobian <- function(fit, data, vc = NULL, wts = FALSE) {
  withr::local_options(marginaleffects_safe = FALSE)
  sl <- marginaleffects::avg_slopes(
    marginaleffects::set_modeldata(fit, data),
    newdata = data,
    wts = wts
  )
  J_pub <- marginaleffects::components(sl, "jacobian")
  lvl <- sub(" - .*$", "", sl$contrast)
  rownames(J_pub) <- ifelse(
    sl$contrast %in% "dY/dX",
    sl$term,
    paste0(sl$term, lvl)
  )
  rows <- suppressWarnings(.compute_ame_rows_for_frame(
    fit,
    0.95,
    vc = vc,
    jacobian = TRUE
  ))
  J <- attr(rows, "ame_jacobian")
  rownames(J) <- rows$term
  expect_equal(J[rownames(J_pub), colnames(J_pub)], J_pub, tolerance = 1e-2)
  J
}

# The AME rows against the df `ref` computes from a Jacobian row, and
# their p-value against the one of their estimate, standard error and df.
acd_check <- function(td, J, ref) {
  a <- td[td$estimate_type == "ame", , drop = FALSE]
  expect_setequal(a$term, rownames(J))
  want <- vapply(a$term, function(t) ref(J[t, ]), numeric(1))
  expect_equal(unname(a$df), unname(want), tolerance = 1e-8)
  expect_equal(
    a$p.value,
    2 * stats::pt(-abs(a$estimate / a$std.error), a$df),
    tolerance = 1e-8
  )
  expect_true(all(a$test_type == "t"))
  invisible(a)
}

# In an additive model the AME of a predictor is its coefficient: its df
# is that of the B row, up to the noise of the numerical Jacobian (2e-7
# measured under Windows for a continuous predictor; 1e-3 allowed, a
# margin of a hundred and more for other platforms). The smallest-df rule
# gave 417.7 against 427.8 for a level of AVISIT.
acd_same_as_b <- function(td) {
  a <- td[td$estimate_type == "ame", , drop = FALSE]
  b <- td[td$estimate_type == "B", , drop = FALSE]
  expect_equal(
    unname(a$df),
    unname(b$df[match(a$term, b$term)]),
    tolerance = 1e-3
  )
}

test_that("lmerTest: the AME takes the Satterthwaite df of its contrast", {
  skip_on_cran()
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("mmrm")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("broom")
  fd <- acd_data()
  fit <- lmerTest::lmer(
    FEV1 ~ FEV1_BL + ARMCD + AVISIT + RACE + (1 | USUBJID),
    data = fd
  )
  td <- acd_tidy(fit)
  acd_check(td, acd_jacobian(fit, fd), function(l) {
    lmerTest::contest1D(fit, l, ddf = "Satterthwaite")$df
  })
  acd_same_as_b(td)
  # The frame says the AME took the df of their contrasts.
  fr <- as_regression_frame(fit, show_columns = c("b", "ame"))
  expect_true(fr$info$extras$ame_contrast_df)

  # With an interaction the contrast is not one coefficient, and its df
  # can fall below those of every coefficient it loads on.
  fi <- lmerTest::lmer(
    FEV1 ~ FEV1_BL * ARMCD + AVISIT + RACE + (1 | USUBJID),
    data = fd
  )
  ti <- acd_tidy(fi)
  a <- acd_check(ti, acd_jacobian(fi, fd), function(l) {
    lmerTest::contest1D(fi, l, ddf = "Satterthwaite")$df
  })
  b <- ti[ti$estimate_type == "B", ]
  arm <- a$df[a$term == "ARMCDTRT"]
  expect_lt(arm, min(b$df[b$term %in% c("ARMCDTRT", "FEV1_BL:ARMCDTRT")]))
})

test_that("mmrm: the AME takes the df of the method of the fit", {
  skip_on_cran()
  skip_if_not_installed("mmrm")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("broom")
  fd <- acd_data()
  for (args in list(
    list(method = "Satterthwaite"),
    list(method = "Kenward-Roger"),
    list(vcov = "Empirical")
  )) {
    fit <- do.call(
      mmrm::mmrm,
      c(
        list(
          FEV1 ~ FEV1_BL + ARMCD + AVISIT + RACE + us(AVISIT | USUBJID),
          data = fd
        ),
        args
      )
    )
    td <- acd_tidy(fit)
    acd_check(td, acd_jacobian(fit, fd), function(l) mmrm::df_1d(fit, l)$df)
    acd_same_as_b(td)
  }
})

test_that("CR2: lmer, lme and ivreg take clubSandwich's df of the contrast", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  skip_if_not_installed("mmrm")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("broom")
  fd <- acd_data()
  fits <- list(
    lme4::lmer(
      FEV1 ~ FEV1_BL + ARMCD + AVISIT + RACE + (1 | USUBJID),
      data = fd
    ),
    nlme::lme(
      FEV1 ~ FEV1_BL + ARMCD + AVISIT + RACE,
      random = ~ 1 | USUBJID,
      data = fd
    )
  )
  for (fit in fits) {
    td <- acd_tidy(fit, vcov = "CR2", cluster = fd$USUBJID)
    V <- clubSandwich::vcovCR(fit, cluster = fd$USUBJID, type = "CR2")
    acd_check(td, acd_jacobian(fit, fd, V), function(l) {
      clubSandwich::linear_contrast(
        fit,
        vcov = V,
        contrasts = matrix(l[colnames(V)], nrow = 1L),
        test = "Satterthwaite"
      )$df
    })
    acd_same_as_b(td)
  }
})

test_that("CR2: an ivreg AME takes clubSandwich's df of the contrast", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("broom")
  cig <- get(utils::data(
    "CigarettesSW",
    package = "AER",
    envir = environment()
  ))
  cig$lpacks <- log(cig$packs)
  cig$lprice <- log(cig$price / cig$cpi)
  cig$lincome <- log(cig$income / cig$population / cig$cpi)
  cig$tdiff <- (cig$taxs - cig$tax) / cig$cpi
  cig$ltax <- log(cig$tax / cig$cpi)
  fit <- AER::ivreg(
    lpacks ~ lprice + lincome + year | lincome + year + tdiff + ltax,
    data = cig
  )
  td <- acd_tidy(fit, vcov = "CR2", cluster = cig$state)
  V <- clubSandwich::vcovCR(fit, cluster = cig$state, type = "CR2")
  acd_check(td, acd_jacobian(fit, cig, V), function(l) {
    clubSandwich::linear_contrast(
      fit,
      vcov = V,
      contrasts = matrix(l[colnames(V)], nrow = 1L),
      test = "Satterthwaite"
    )$df
  })
  acd_same_as_b(td)
})

test_that("CR0 to CR3: a plm AME takes clubSandwich's df of the contrast", {
  skip_on_cran()
  skip_if_not_installed("plm")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("broom")
  G <- get(utils::data("Grunfeld", package = "plm", envir = environment()))
  G$region <- rep(c("a", "b", "c", "d", "e"), each = 40)
  G$wf <- rep(c(1.2, 0.6, 1.9, 0.8, 1.5, 1, 0.7, 1.7, 1.1, 0.9), each = 20)
  # clubSandwich called here on its own object `V` of the fit `obj`, on
  # the Jacobian the table used. The coefficients of `obj` are those of
  # the plm fit, in its order.
  ref_of <- function(obj, V, fit) {
    function(l) {
      L <- matrix(l[names(stats::coef(fit))], nrow = 1L)
      colnames(L) <- colnames(V)
      clubSandwich::linear_contrast(
        obj,
        vcov = V,
        contrasts = L,
        test = "Satterthwaite"
      )$df
    }
  }
  fit_of <- function(model, f = inv ~ value * capital) {
    plm::plm(f, data = G, index = c("firm", "year"), model = model)
  }
  # With an interaction each AME loads on two coefficients.
  for (model in c("pooling", "within", "fd")) {
    fit <- fit_of(model)
    J <- acd_jacobian(fit, G)
    for (type in if (model == "pooling") paste0("CR", 0:3) else "CR2") {
      td <- acd_tidy(fit, vcov = type)
      V <- clubSandwich::vcovCR(fit, type = type, cluster = "individual")
      acd_check(td, J, ref_of(fit, V, fit))
    }
  }
  # The df of a contrast can fall below those of every coefficient it
  # loads on: 2.02 for the AME of `value` in the within model, 2.33 and
  # 3.66 for its two coefficients (the smallest-df rule gave 2.33).
  wi <- fit_of("within")
  ti <- acd_tidy(wi, vcov = "CR2")
  a <- ti[ti$estimate_type == "ame", ]
  b <- ti[ti$estimate_type == "B", ]
  expect_lt(
    a$df[a$term == "value"],
    min(b$df[b$term %in% c("value", "value:capital")])
  )
  fr <- as_regression_frame(wi, vcov = "CR2", show_columns = c("b", "ame"))
  expect_true(fr$info$extras$ame_contrast_df)
  tb <- table_regression(
    wi,
    vcov = "CR2",
    show_columns = c("b", "ame", "ame_p")
  )
  expect_no_match(
    paste(attr(tb, "note"), collapse = " "),
    "smallest df",
    fixed = TRUE
  )
  # Without an interaction the AME is its coefficient (df apart by
  # 8.1e-7 at most, measured under Windows; 1e-3 allowed).
  add <- fit_of("within", inv ~ value + capital)
  acd_same_as_b(acd_tidy(add, vcov = "CR2"))
  # Another cluster than the index.
  po <- fit_of("pooling")
  Vr <- clubSandwich::vcovCR(po, type = "CR2", cluster = G$region)
  acd_check(
    acd_tidy(po, vcov = "CR2", cluster = ~region),
    acd_jacobian(po, G),
    ref_of(po, Vr, po)
  )
  # A weighted pooling fit: clubSandwich reads a plm fit without its
  # weights, and the df are those of the weighted lm of the same model.
  # The AME is averaged with the weights of the fit.
  wp <- plm::plm(
    inv ~ value * capital,
    data = G,
    index = c("firm", "year"),
    model = "pooling",
    weights = wf
  )
  lmw <- stats::lm(inv ~ value * capital, data = G, weights = wf)
  Vw <- clubSandwich::vcovCR(lmw, type = "CR2", cluster = G$firm)
  acd_check(
    acd_tidy(wp, vcov = "CR2"),
    acd_jacobian(wp, G, wts = G$wf),
    ref_of(lmw, Vw, wp)
  )
  # One df for every coefficient: no contrast is computed.
  f1 <- as_regression_frame(po, vcov = "CR1S", show_columns = c("b", "ame"))
  expect_false(f1$info$extras$ame_contrast_df)
  expect_equal(unique(f1$coefs$df[f1$coefs$estimate_type == "ame"]), 9)
})

test_that("an lme under its own variance keeps the containment rule", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("mmrm")
  skip_if_not_installed("broom")
  fd <- acd_data()
  fit <- nlme::lme(
    FEV1 ~ FEV1_BL * ARMCD + AVISIT + RACE,
    random = ~ 1 | USUBJID,
    data = fd
  )
  td <- acd_tidy(fit)
  a <- td[td$estimate_type == "ame", ]
  tt <- summary(fit)$tTable
  # The smallest df of the terms that hold the variable.
  expect_equal(
    a$df[a$term == "ARMCDTRT"],
    min(tt[c("ARMCDTRT", "FEV1_BL:ARMCDTRT"), "DF"])
  )
})

test_that("an upstream failure falls back to the smallest df, said by a warning and the note", {
  skip_on_cran()
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("mmrm")
  skip_if_not_installed("broom")
  fd <- acd_data()
  fit <- lmerTest::lmer(
    FEV1 ~ FEV1_BL + ARMCD + AVISIT + RACE + (1 | USUBJID),
    data = fd
  )
  local_mocked_bindings(
    .ame_contrast_df_of = function(...) stop("no contrast today")
  )
  w <- expect_warning(
    tb <- table_regression(fit, show_columns = c("b", "ame", "ame_p")),
    class = "spicy_fallback"
  )
  msg <- conditionMessage(w)
  expect_match(msg, "`lmerModLmerTest` fit", fixed = TRUE)
  expect_match(msg, "no contrast today", fixed = TRUE)
  expect_match(msg, "smallest df among the coefficients", fixed = TRUE)
  expect_match(
    paste(attr(tb, "note"), collapse = " "),
    "smallest df among the coefficients",
    fixed = TRUE
  )
  # The smallest df of the factor, as before the decision.
  td <- as.data.frame(broom::tidy(tb))
  b <- td[td$estimate_type == "B" & grepl("^AVISIT", td$term), ]
  a <- td[td$estimate_type == "ame" & grepl("^AVISIT", td$term), ]
  expect_equal(unique(a$df), min(b$df))
})

test_that("df that are not finite fall back too, and `df` takes precedence", {
  skip_on_cran()
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("mmrm")
  skip_if_not_installed("broom")
  fd <- acd_data()
  fit <- lmerTest::lmer(
    FEV1 ~ FEV1_BL + ARMCD + AVISIT + RACE + (1 | USUBJID),
    data = fd
  )
  # Under `df`, no contrast is computed: every row is tested on 30 df.
  td <- acd_tidy(fit, df = 30)
  expect_equal(unique(td$df[td$estimate_type == "ame"]), 30)
  local_mocked_bindings(.ame_contrast_df_of = function(J, ...) {
    rep(NA_real_, nrow(J))
  })
  expect_warning(
    table_regression(fit, show_columns = c("b", "ame", "ame_p")),
    "not all finite and positive",
    class = "spicy_fallback"
  )
})

test_that("the note reads the flag of the frame, never the values of the df", {
  skip_on_cran()
  # A frame whose AME df equal those of its coefficients exactly, the
  # case of a 0/1 predictor whose Jacobian row is exactly unit.
  co <- data.frame(
    term = c("a", "b", "a", "b"),
    estimate_type = c("B", "B", "ame", "ame"),
    is_ref = FALSE,
    estimate = 1,
    df = c(10, 20, 10, 20),
    test_type = "t",
    stringsAsFactors = FALSE
  )
  f <- list(coefs = co, info = list(extras = list()))
  # Without the flag (the smallest-df rule, or its fallback): the sentence.
  expect_true(.ame_min_df_applies(f))
  # With it: no sentence, whatever the values.
  f$info$extras$ame_contrast_df <- TRUE
  expect_false(.ame_min_df_applies(f))
})

test_that("the flag is set for the four classes, and not after a fallback", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  skip_if_not_installed("mmrm")
  skip_if_not_installed("AER")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  fd <- acd_data()
  flag <- function(fit, ...) {
    fr <- suppressMessages(
      as_regression_frame(fit, show_columns = c("b", "ame"), ...)
    )
    isTRUE(fr$info$extras$ame_contrast_df)
  }
  lm4 <- lme4::lmer(
    FEV1 ~ FEV1_BL + ARMCD + AVISIT + RACE + (1 | USUBJID),
    data = fd
  )
  le <- nlme::lme(
    FEV1 ~ FEV1_BL + ARMCD + AVISIT + RACE,
    random = ~ 1 | USUBJID,
    data = fd
  )
  mm <- mmrm::mmrm(
    FEV1 ~ FEV1_BL + ARMCD + AVISIT + RACE + us(AVISIT | USUBJID),
    data = fd
  )
  e <- new.env()
  utils::data("PSID1976", package = "AER", envir = e)
  pid <- e$PSID1976[e$PSID1976$participation == "yes", ]
  pid$id <- rep(seq_len(40), length.out = nrow(pid))
  iv <- AER::ivreg(
    log(wage) ~
      education +
        experience * city |
        feducation + meducation + experience * city,
    data = pid
  )
  expect_true(flag(lm4, vcov = "CR2", cluster = fd$USUBJID))
  expect_true(flag(le, vcov = "CR2", cluster = fd$USUBJID))
  expect_true(flag(mm))
  expect_true(flag(iv, vcov = "CR2", cluster = pid$id))
  # An lme under its own variance: the containment rule, no flag.
  expect_false(flag(le))
  # After a fallback, no flag: the note keeps its sentence.
  local_mocked_bindings(
    .ame_contrast_df_of = function(...) stop("no contrast today")
  )
  expect_warning(res <- flag(mm), class = "spicy_fallback")
  expect_false(res)
})
