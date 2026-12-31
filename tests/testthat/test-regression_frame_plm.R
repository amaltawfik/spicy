# ---------------------------------------------------------------------------
# as_regression_frame() and table_regression() for plm::plm() fits: the
# rows of each estimator against summary.plm(), fixest and lm(), the fit
# statistics, the blocks, the note, the AME and the refusals
# (dev/decisions/2026-12-17-plm.md). The cluster-robust variances are in
# test-plm_vcov.R.
# ---------------------------------------------------------------------------

.plm_grunfeld <- function() {
  skip_if_not_installed("plm", "2.6-6")
  e <- new.env()
  utils::data("Grunfeld", package = "plm", envir = e)
  e$Grunfeld
}

.plm_fit <- function(model = "within", effect = "individual", ...) {
  G <- .plm_grunfeld()
  plm::plm(
    inv ~ value + capital,
    data = G,
    model = model,
    effect = effect,
    ...
  )
}

.plm_b_rows <- function(fr) {
  fr$coefs[fr$coefs$estimate_type == "B", , drop = FALSE]
}


# ---- 1. Rows against summary.plm() ------------------------------------------

test_that("plm: every estimator gives the rows and the test of summary.plm()", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  for (m in c("pooling", "within", "random", "fd", "between")) {
    fit <- .plm_fit(m)
    sm <- summary(fit)$coefficients
    fr <- as_regression_frame(fit)
    expect_invisible(spicy:::validate_regression_frame(fr))
    b <- .plm_b_rows(fr)
    expect_identical(b$term, rownames(sm))
    expect_equal(b$estimate, unname(sm[, 1L]), tolerance = 1e-10)
    expect_equal(b$std_error, unname(sm[, 2L]), tolerance = 1e-10)
    expect_equal(b$p_value, unname(sm[, 4L]), tolerance = 1e-10)
    # The test is read from the column summary() names, never assumed:
    # t on df.residual() for the least-squares estimators, z for the
    # random-effects model (plm 2.6-7).
    is_z <- startsWith(colnames(sm)[3L], "z")
    expect_identical(unique(b$test_type), if (is_z) "z" else "t")
    expect_equal(
      unique(b$df),
      if (is_z) Inf else as.numeric(stats::df.residual(fit))
    )
  }
})

test_that("plm within: coefficients, SE and df equal fixest's iid fit (O1)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("fixest")
  G <- .plm_grunfeld()
  b <- .plm_b_rows(as_regression_frame(.plm_fit("within")))
  fx <- fixest::feols(inv ~ value + capital | firm, G, vcov = "iid")
  expect_equal(b$estimate, unname(stats::coef(fx)), tolerance = 1e-8)
  expect_equal(b$std_error, as.numeric(fixest::se(fx)), tolerance = 1e-6)
  # Pinned from fixest 0.13 and plm 2.6-7 (spec O1).
  expect_equal(b$std_error, c(0.01185669, 0.01735450), tolerance = 1e-6)
  expect_equal(unique(b$df), 188)
  tw <- .plm_b_rows(as_regression_frame(.plm_fit("within", "twoways")))
  expect_equal(tw$std_error, c(0.01375128, 0.02271901), tolerance = 1e-6)
  expect_equal(unique(tw$df), 169)
})

test_that("plm pooling and fd equal lm() on the data and on the differences (O5)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_grunfeld()
  po <- .plm_b_rows(as_regression_frame(.plm_fit("pooling")))
  ref <- summary(stats::lm(inv ~ value + capital, G))$coefficients
  expect_equal(po$estimate, unname(ref[, 1L]), tolerance = 1e-8)
  expect_equal(po$std_error, unname(ref[, 2L]), tolerance = 1e-8)
  G <- G[order(G$firm, G$year), ]
  dif <- function(v) ave(v, G$firm, FUN = function(z) c(NA, diff(z)))
  dd <- data.frame(
    inv = dif(G$inv),
    value = dif(G$value),
    capital = dif(G$capital)
  )
  ref_fd <- summary(stats::lm(inv ~ value + capital, dd))$coefficients
  fd <- .plm_b_rows(as_regression_frame(.plm_fit("fd")))
  expect_equal(fd$estimate, unname(ref_fd[, 1L]), tolerance = 1e-8)
  expect_equal(fd$std_error, unname(ref_fd[, 2L]), tolerance = 1e-8)
})

test_that("plm random: the Swamy-Arora values printed by Croissant & Millo (O7)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  fr <- as_regression_frame(.plm_fit("random"))
  b <- .plm_b_rows(fr)
  # Croissant & Millo (2008), JSS 27(2), p. 10-11 (printed to 6 decimals).
  expect_equal(b$estimate, c(-57.834415, 0.109781, 0.308113), tolerance = 1e-6)
  expect_equal(b$std_error, c(28.898935, 0.010493, 0.017180), tolerance = 1e-4)
  vc <- fr$info$random_effects$variance_components
  expect_identical(vc$group, c("firm", "Residual"))
  # Same page: sigma2 id 7089.800, idios 2784.458.
  expect_equal(vc$variance, c(7089.800, 2784.458), tolerance = 1e-6)
  expect_equal(
    fr$info$random_effects$icc,
    7089.800 / (7089.800 + 2784.458),
    tolerance = 1e-6
  )
  expect_identical(fr$info$random_effects$method, "Swamy-Arora")
})


# ---- 2. Fit statistics --------------------------------------------------------

test_that("plm: within_r2 and the LSDV r2 equal fixest's wr2 and r2 (O11)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("fixest")
  G <- .plm_grunfeld()
  fs <- as_regression_frame(.plm_fit("within"))$info$fit_stats
  fx <- fixest::feols(inv ~ value + capital | firm, G)
  st <- fixest::fitstat(fx, c("r2", "wr2"))
  expect_equal(fs$within_r2, unname(st$wr2), tolerance = 1e-8)
  expect_equal(fs$r_squared, unname(st$r2), tolerance = 1e-8)
  # Pinned (spec O11).
  expect_equal(fs$within_r2, 0.7667576, tolerance = 1e-6)
  expect_equal(fs$r_squared, 0.9440725, tolerance = 1e-6)
  expect_true(is.na(fs$adj_r_squared))
})

test_that("plm: the within, between and overall R-squared of Stata (O12)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  # Spec table 4.1, the correlations of [XT] xtreg (Methods and
  # formulas), computed on Grunfeld by hand.
  fs <- function(m) as_regression_frame(.plm_fit(m))$info$fit_stats
  w <- fs("within")
  expect_equal(
    c(w$between_r2, w$overall_r2),
    c(0.8194, 0.8060),
    tolerance = 1e-3
  )
  r <- fs("random")
  expect_equal(
    c(r$within_r2, r$between_r2, r$overall_r2),
    c(0.7668, 0.8196, 0.8061),
    tolerance = 1e-3
  )
  expect_true(is.na(r$r_squared))
  b <- fs("between")
  expect_equal(
    c(b$within_r2, b$between_r2, b$overall_r2, b$r_squared),
    c(0.4778, 0.8578, 0.7551, 0.8578),
    tolerance = 1e-3
  )
})

test_that("plm: glance() carries the within, between and overall R-squared", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("broom")
  fit <- .plm_fit("random")
  fs <- as_regression_frame(fit)$info$fit_stats
  g <- broom::glance(table_regression(fit))
  expect_equal(
    c(g$within.r.squared, g$between.r.squared, g$overall.r.squared),
    c(fs$within_r2, fs$between_r2, fs$overall_r2),
    tolerance = 1e-12
  )
  expect_true(is.na(g$r.squared))
  # A least-squares fit has none of the three.
  g0 <- broom::glance(table_regression(
    lm(inv ~ value + capital, data = .plm_grunfeld())
  ))
  expect_true(all(is.na(c(
    g0$within.r.squared,
    g0$between.r.squared,
    g0$overall.r.squared
  ))))
})

test_that("plm: n counts the observations and n_groups the panel (D7, D8)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  be <- as_regression_frame(.plm_fit("between"))
  # nobs() of a between model counts its 10 groups; the table counts
  # the 200 observations, the groups beside them.
  expect_identical(be$info$n_obs, 200L)
  expect_identical(be$info$n_groups, c(firm = 10L))
  tw <- as_regression_frame(.plm_fit("within", "twoways"))
  expect_identical(tw$info$n_groups, c(firm = 10L, year = 20L))
  ti <- as_regression_frame(.plm_fit("within", "time"))
  expect_identical(ti$info$n_groups, c(year = 20L))
  expect_identical(ti$info$extras$fixef_intercept, "year")
  expect_identical(as_regression_frame(.plm_fit("fd"))$info$n_obs, 190L)
})

test_that("plm: the default fit statistics of each estimator", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  rows <- function(fit) {
    out <- capture.output(print(table_regression(fit)))
    trimws(sub("\u2502.*$", "", out))
  }
  w <- rows(.plm_fit("within"))
  expect_true(all(c("n", "Groups (firm)", "R\u00B2 (within)") %in% w))
  expect_false("R\u00B2" %in% w)
  expect_false("Adj. R\u00B2" %in% w)
  r <- rows(.plm_fit("random"))
  expect_true(all(c("R\u00B2 (overall)", "ICC") %in% r))
  expect_false("R\u00B2" %in% r)
  p <- rows(.plm_fit("pooling"))
  expect_true(all(c("R\u00B2", "Adj. R\u00B2", "Groups (firm)") %in% p))
  expect_false("Fixed effects:" %in% p)
})

test_that("plm: an R-squared a model does not report is refused with the reason", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  expect_error(
    table_regression(.plm_fit("random"), show_fit_stats = "r2"),
    "overall_r2",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(.plm_fit("within"), show_fit_stats = "adj_r2"),
    "fixed effects as parameters",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(.plm_fit("pooling"), show_fit_stats = "between_r2"),
    "within, random-effects or between",
    class = "spicy_invalid_input"
  )
  tb <- table_regression(
    .plm_fit("random"),
    show_fit_stats = c("within_r2", "between_r2", "overall_r2", "sigma")
  )
  out <- paste(capture.output(print(tb)), collapse = "\n")
  expect_match(out, "R\u00B2 (between)", fixed = TRUE)
  expect_match(out, "\u03C3", fixed = TRUE)
})


# ---- 3. Blocks ------------------------------------------------------------------

test_that("plm within beside feols shares one Fixed effects row", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("fixest")
  G <- .plm_grunfeld()
  tb <- table_regression(list(
    plm = .plm_fit("within"),
    feols = fixest::feols(inv ~ value + capital | firm, G),
    re = .plm_fit("random")
  ))
  df <- as.data.frame(tb)
  fe <- df[df$.row_role == "level" & df$variable == "fixed_effects", ]
  expect_identical(fe$level, "firm")
  expect_equal(fe[["plm: B"]], 1)
  expect_equal(fe[["feols: B"]], 1)
  # The random-effects model estimates the effect: its cell is blank.
  expect_true(is.na(fe[["re: B"]]))
  expect_equal(
    df[df$variable == "value", "plm: B"],
    df[df$variable == "value", "feols: B"],
    tolerance = 1e-10
  )
  expect_equal(
    df[df$variable == "within_r2", "plm: B"],
    df[df$variable == "within_r2", "feols: B"],
    tolerance = 1e-8
  )
})

test_that("plm random: the Random effects block, the method and the ICC (D6)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  out <- capture.output(print(table_regression(.plm_fit("random"))))
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "Random effects:", fixed = TRUE)
  expect_match(txt, "84.20", fixed = TRUE)
  expect_match(txt, "52.77", fixed = TRUE)
  expect_match(txt, "Random effects (Swamy-Arora).", fixed = TRUE)
  expect_match(txt, "classical (FGLS)", fixed = TRUE)
  expect_match(txt, "method-of-moments estimates", fixed = TRUE)
  for (m in c("amemiya", "walhus", "nerlove")) {
    fr <- as_regression_frame(.plm_fit("random", random.method = m))
    expect_identical(
      fr$info$random_effects$method,
      c(amemiya = "Amemiya", walhus = "Wallace-Hussain", nerlove = "Nerlove")[[
        m
      ]]
    )
  }
  tw <- as_regression_frame(.plm_fit("random", "twoways"))
  expect_identical(
    tw$info$random_effects$variance_components$group,
    c("firm", "year", "Residual")
  )
  expect_true(is.na(tw$info$random_effects$icc))
  expect_error(
    table_regression(.plm_fit("random"), re_test = "lrt"),
    "method-of-moments",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(.plm_fit("random"), re_ci = "profile"),
    "method-of-moments",
    class = "spicy_invalid_input"
  )
})

test_that("plm: titles and classical labels name the estimator", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_grunfeld()
  G <- G[order(G$firm, G$year), ]
  G$lagv <- ave(G$value, G$firm, FUN = function(z) c(NA, z[-length(z)]))
  iv <- function(model, ...) {
    plm::plm(
      inv ~ value + capital | capital + lagv,
      data = G,
      model = model,
      ...
    )
  }
  title <- function(fit) as_regression_frame(fit)$info$extras$title_prefix
  label <- function(fit) as_regression_frame(fit)$info$vcov_label
  expect_identical(
    title(.plm_fit("fd")),
    "Linear regression (first differences)"
  )
  expect_identical(
    title(.plm_fit("between")),
    "Linear regression (between effects)"
  )
  expect_identical(title(iv("within")), "IV regression (2SLS, fixed effects)")
  expect_identical(title(iv("pooling")), "IV regression (2SLS)")
  expect_identical(title(iv("fd")), "IV regression (2SLS, first differences)")
  expect_identical(
    title(iv("between")),
    "IV regression (2SLS, between effects)"
  )
  expect_identical(title(iv("random")), "IV regression (G2SLS, random effects)")
  expect_identical(
    title(iv("random", inst.method = "baltagi")),
    "IV regression (EC2SLS, random effects)"
  )
  expect_identical(label(iv("random")), "classical (G2SLS)")
  expect_identical(
    label(iv("random", inst.method = "baltagi")),
    "classical (EC2SLS)"
  )
  expect_identical(label(iv("within")), "classical (2SLS)")
  # Every instrumented model reports z (summary.plm()).
  expect_identical(
    unique(.plm_b_rows(as_regression_frame(iv("within")))$test_type),
    "z"
  )
  withr::local_options(spicy.language = "fr")
  out <- paste(
    capture.output(print(table_regression(.plm_fit("random")))),
    collapse = "\n"
  )
  expect_match(
    out,
    "R\u00E9gression lin\u00E9aire (effets al\u00E9atoires)",
    fixed = TRUE
  )
  expect_match(out, "R\u00B2 (global)", fixed = TRUE)
})

test_that("plm IV within: coefficients and classical SE equal fixest's IV fit (O2)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("fixest")
  G <- .plm_grunfeld()
  G <- G[order(G$firm, G$year), ]
  G$lagv <- ave(G$value, G$firm, FUN = function(z) c(NA, z[-length(z)]))
  G <- G[!is.na(G$lagv), ]
  fit <- plm::plm(
    inv ~ value + capital | capital + lagv,
    data = G,
    model = "within"
  )
  b <- .plm_b_rows(as_regression_frame(fit))
  fx <- fixest::feols(inv ~ capital | firm | value ~ lagv, G, vcov = "iid")
  ref <- stats::coef(fx)[c("fit_value", "capital")]
  expect_equal(b$estimate, unname(ref), tolerance = 1e-8)
  # fixest's iid SE divides by N - K - n + 1 as plm does.
  expect_equal(
    b$std_error,
    as.numeric(fixest::se(fx)[c("fit_value", "capital")]),
    tolerance = 1e-6
  )
})


# ---- 4. Dropped regressors and gaps --------------------------------------------

test_that("plm: a regressor the transformation drops is shown, named and warned (D12)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_grunfeld()
  G$big <- as.numeric(G$firm <= 3)
  fit <- plm::plm(inv ~ value + big + capital, data = G, model = "within")
  expect_warning(
    fr <- as_regression_frame(fit),
    "no variation within `firm`",
    class = "spicy_caveat"
  )
  expect_identical(fr$coefs$term, c("value", "big", "capital"))
  expect_true(is.na(fr$coefs$estimate[2L]))
  expect_identical(fr$info$extras$plm_invariant_terms, "big")
  tb <- suppressWarnings(table_regression(fit))
  out <- paste(capture.output(print(tb)), collapse = "\n")
  expect_match(
    out,
    "Coefficients not estimated (no variation within firm): big.",
    fixed = TRUE
  )
  # The sentence on a rank-deficient design would say less: left out.
  expect_no_match(out, "Rank-deficient", fixed = TRUE)
  # A regressor collinear with the others keeps that sentence.
  G$value2 <- 2 * G$value
  fit2 <- plm::plm(inv ~ value + value2 + capital, data = G, model = "within")
  out2 <- paste(capture.output(print(table_regression(fit2))), collapse = "\n")
  expect_match(out2, "Rank-deficient", fixed = TRUE)
})

test_that("plm fd on a panel with gaps: warning and note (D10)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_grunfeld()[-c(5, 47, 88), ]
  fit <- plm::plm(inv ~ value + capital, data = G, model = "fd")
  expect_warning(
    tb <- table_regression(fit),
    "gaps in time",
    class = "spicy_caveat"
  )
  out <- paste(capture.output(print(tb)), collapse = "\n")
  expect_match(out, "the panel has gaps in time within firm", fixed = TRUE)
  # A within model on the same data says nothing.
  expect_no_warning(table_regression(plm::plm(inv ~ value + capital, data = G)))
})

test_that("plm: the note of several models names each model's panel sentence", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_grunfeld()
  G$big <- as.numeric(G$firm <= 3)
  fit <- plm::plm(inv ~ value + big + capital, data = G, model = "within")
  tb <- suppressWarnings(table_regression(list(
    A = fit,
    B = .plm_fit("within")
  )))
  out <- paste(capture.output(print(tb)), collapse = "\n")
  expect_match(out, "A: coefficients not estimated", fixed = TRUE)
  tb2 <- suppressWarnings(table_regression(list(A = fit, B = fit)))
  out2 <- paste(capture.output(print(tb2)), collapse = "\n")
  expect_match(
    out2,
    "Coefficients not estimated (no variation within firm): big.",
    fixed = TRUE
  )
})


# ---- 5. AME ----------------------------------------------------------------------

test_that("plm: the AME equals marginaleffects with spicy's own matrix (O10)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects")
  G <- .plm_grunfeld()
  fit <- plm::plm(
    inv ~ value + I(value^2) + capital,
    data = G,
    model = "within"
  )
  for (v in c("model", "CR1S")) {
    fr <- as_regression_frame(fit, vcov = v, show_columns = c("b", "ame"))
    V <- if (identical(v, "model")) stats::vcov(fit) else fr$info$vcov_matrix
    me <- marginaleffects::avg_slopes(
      marginaleffects::set_modeldata(fit, G),
      vcov = V
    )
    ame <- fr$coefs[fr$coefs$estimate_type == "ame", ]
    ame <- ame[match(me$term, ame$term), ]
    expect_equal(ame$estimate, me$estimate, tolerance = 1e-8)
    # marginaleffects differentiates numerically, one coefficient at a time.
    expect_equal(ame$std_error, me$std.error, tolerance = 1e-3)
  }
  # The AME of a quadratic: b1 + 2 b2 mean(value) (spec 6).
  b <- stats::coef(fit)
  expect_equal(
    ame$estimate[ame$term == "value"],
    unname(b[["value"]] + 2 * b[["I(value^2)"]] * mean(G$value)),
    tolerance = 1e-6
  )
})

test_that("plm: the AME matrix is spicy's, never a string marginaleffects reads", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects")
  fit <- .plm_fit("within")
  seen <- NULL
  testthat::local_mocked_bindings(
    .attach_ame_to_frame_coefs = function(
      coefs,
      fit,
      ci_level,
      show_columns,
      vcov_type,
      cluster,
      vcov_matrix,
      ...
    ) {
      seen <<- vcov_matrix
      coefs
    }
  )
  as_regression_frame(fit, show_columns = c("b", "ame"))
  expect_true(is.matrix(seen))
  expect_equal(unname(seen), unname(as.matrix(stats::vcov(fit))))
  fr <- as_regression_frame(fit, vcov = "CR1", show_columns = c("b", "ame"))
  expect_equal(seen, fr$info$vcov_matrix)
})

test_that("plm IV: the AME is refused with its reason", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_grunfeld()
  G <- G[order(G$firm, G$year), ]
  G$lagv <- ave(G$value, G$firm, FUN = function(z) c(NA, z[-length(z)]))
  fit <- plm::plm(inv ~ value + capital | capital + lagv, data = G)
  expect_false(as_regression_frame(fit)$info$supports$ame)
  expect_error(
    table_regression(fit, show_columns = c("b", "ame")),
    "instrumented",
    class = "spicy_invalid_input"
  )
})


# ---- 6. Refusals ----------------------------------------------------------------

test_that("plm: the fits outside the first version are refused by name", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  # pldv(), pht() and the weights of plm() call plm() unqualified.
  withr::local_package("plm")
  G <- .plm_grunfeld()
  expect_error(
    table_regression(plm::plm(inv ~ value + capital, G, weights = capital)),
    "whose weights vary within `firm`",
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression(plm::plm(
      inv ~ value + capital | capital + value | value,
      G,
      model = "random"
    )),
    "instrument specification",
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression(plm::plm(
      inv ~ value + capital,
      G,
      model = "random",
      random.method = "ht",
      inst.method = "baltagi"
    )),
    "Hausman-Taylor",
    class = "spicy_unsupported"
  )
  expect_error(
    as_regression_frame(plm::plm(
      inv ~ value + capital,
      G,
      model = "random",
      random.models = c("within", "between")
    )),
    "random.models",
    class = "spicy_unsupported"
  )
  e <- new.env()
  utils::data("Produc", package = "plm", envir = e)
  nested <- plm::plm(
    log(gsp) ~ log(pcap) + unemp,
    data = e$Produc,
    index = c("state", "year", "region"),
    model = "random",
    effect = "nested"
  )
  expect_error(
    table_regression(nested),
    "Nested effects",
    class = "spicy_unsupported"
  )
  ld <- suppressWarnings(plm::pldv(
    inv ~ value + capital,
    data = G,
    model = "fd"
  ))
  expect_error(table_regression(ld), "pldv", class = "spicy_unsupported")
  ht <- suppressWarnings(plm::pht(
    inv ~ value + capital | capital,
    data = G,
    index = c("firm", "year")
  ))
  expect_error(
    table_regression(ht),
    "Hausman-Taylor",
    class = "spicy_unsupported"
  )
})

test_that("plm: the other estimators of the package are refused by name", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  withr::local_package("plm")
  G <- .plm_grunfeld()
  fits <- list(
    pgmm = suppressWarnings(plm::pgmm(
      inv ~ lag(inv, 1) + value | lag(inv, 2:5),
      data = G,
      effect = "individual"
    )),
    pvcm = plm::pvcm(inv ~ value + capital, data = G, model = "within"),
    pggls = plm::pggls(inv ~ value + capital, data = G, model = "pooling"),
    pmg = plm::pmg(inv ~ value + capital, data = G),
    pcce = plm::pcce(inv ~ value + capital, data = G)
  )
  for (k in names(fits)) {
    expect_error(
      table_regression(fits[[k]]),
      sprintf("`plm::%s()`", k),
      fixed = TRUE,
      class = "spicy_unsupported"
    )
  }
  obj <- structure(list(), class = c("pfoo", "panelmodel"))
  expect_match(
    spicy:::.plm_relative_reason(obj),
    "this plm estimator is not supported",
    fixed = TRUE
  )
})

test_that("plm: standardized, nested and the term tests are refused", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  fe <- .plm_fit("within")
  expect_error(
    table_regression(fe, standardized = "refit"),
    class = "spicy_unsupported_standardized"
  )
  expect_error(
    table_regression(list(fe, .plm_fit("random")), nested = TRUE),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fe, show_columns = c("b", "partial_f")),
    class = "spicy_invalid_input"
  )
})


# ---- 7. Rich outputs -------------------------------------------------------------

test_that("plm: the rich engines build the table", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  tabs <- list(.plm_fit("within"), .plm_fit("random"))
  cls <- c(tinytable = "tinytable", gt = "gt_tbl", flextable = "flextable")
  for (out in names(cls)) {
    skip_if_not_installed(out)
    res <- table_regression(tabs, output = out)
    expect_true(inherits(res, cls[[out]]))
  }
  df <- table_regression(tabs, output = "data.frame")
  expect_true(all(c("within_r2", "overall_r2", "n_groups") %in% df$variable))
})

test_that("plm: the helpers leave other classes alone", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  ols <- lm(mpg ~ wt, mtcars)
  expect_null(spicy:::.plm_refuse_re_args(list(ols), "lrt", "profile"))
  expect_null(spicy:::.plm_relative_reason(ols))
  expect_false(spicy:::.plm_drops_explained(as_regression_frame(ols)))
  expect_error(
    table_regression(.plm_fit("random"), re_test = "lrt", re_ci = "profile"),
    "are not available",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(.plm_fit("pooling"), show_fit_stats = "fixed_effects"),
    "within panel model",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(ols, show_fit_stats = "icc"),
    "panel model with one random effect",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(ols, show_fit_stats = "n_groups"),
    "a GEE or a panel model",
    class = "spicy_invalid_input"
  )
})

test_that("plm: a collinear regressor of a pooled model is a plain rank deficiency", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_grunfeld()
  fit <- plm::plm(inv ~ value + capital + I(2 * value), G, model = "pooling")
  dropped <- .plm_dropped_terms(fit)
  expect_identical(names(dropped), "I(2 * value)")
  expect_true(is.na(dropped[[1L]]))
})

test_that("plm: an instrumented pooled model proposes no panel R-squared", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_grunfeld()
  iv <- plm::plm(
    inv ~ value + capital | capital + lag(value),
    G,
    model = "pooling"
  )
  err <- expect_error(
    table_regression(iv, show_fit_stats = c("nobs", "r2")),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "has no R\u00B2 of its own")
  expect_false(grepl("Use", conditionMessage(err), fixed = TRUE))
  # An instrumented within model proposes the two R-squared it shows.
  ivw <- plm::plm(
    inv ~ value + capital | capital + lag(value),
    G,
    model = "within"
  )
  expect_error(
    table_regression(ivw, show_fit_stats = c("nobs", "adj_r2")),
    "Use `\"overall_r2\"` or `\"between_r2\"`.",
    fixed = TRUE
  )
  # Its unknown `vcov` cites the values of the class it cannot take.
  expect_error(
    table_regression(ivw, vcov = "HC9"),
    "CR2, CR3 (no CR2 or CR3 for an IV fit)",
    fixed = TRUE
  )
})

test_that("plm: a regressor constant within each period is dropped by time effects", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_grunfeld()
  G$late <- as.numeric(G$year > 1945)
  fit <- plm::plm(inv ~ value + late + capital, G, effect = "time")
  expect_warning(
    fr <- as_regression_frame(fit),
    "no variation within `year`",
    class = "spicy_caveat"
  )
  expect_identical(fr$info$extras$plm_invariant_terms, "late")
  # Two-way effects look in both dimensions: a firm constant is absorbed
  # by the firm effects.
  G$big <- as.numeric(G$firm <= 5)
  tw <- plm::plm(inv ~ value + big + capital, G, effect = "twoways")
  expect_identical(.plm_dropped_terms(tw), c(big = "firm"))
})

test_that("plm: an unknown vcov of a between model cites its condition", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  bw <- plm::plm(inv ~ value + capital, .plm_grunfeld(), model = "between")
  expect_error(
    table_regression(bw, vcov = "HC9"),
    paste0(
      "CR1S (classical only for a between model or a model with random ",
      "individual and time effects)."
    ),
    fixed = TRUE
  )
})

# ---- Factor predictors ------------------------------------------------------

# Grunfeld with three factors: `size` varies within each firm, `grp` is
# constant within each firm, and `per` has one level ("fixed") held by
# firm 1 alone, constant within it.
.plm_factor_data <- function() {
  G <- .plm_grunfeld()
  G$size <- cut(
    G$capital,
    c(-Inf, 80, 300, Inf),
    labels = c("low", "mid", "high")
  )
  G$grp <- factor(ifelse(G$firm <= 3, "a", ifelse(G$firm <= 6, "b", "c")))
  G$per <- factor(
    ifelse(G$firm == 1, "fixed", ifelse(G$year > 1945, "late", "early")),
    levels = c("early", "late", "fixed")
  )
  G
}

.plm_factor_cols <- c(
  "term",
  "parent_var",
  "label",
  "is_ref",
  "factor_level_pos"
)

.plm_layout <- function(fr) {
  b <- .plm_b_rows(fr)[, .plm_factor_cols]
  b <- b[order(b$term), , drop = FALSE]
  rownames(b) <- NULL
  b
}

test_that("plm: the factor rows of a pooled model are those of lm", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_factor_data()
  ref <- .plm_layout(as_regression_frame(lm(inv ~ value + size, G)))
  po <- plm::plm(inv ~ value + size, G, model = "pooling")
  expect_identical(.plm_layout(as_regression_frame(po)), ref)
  # The other estimators lay the factor out the same way (no constant
  # for within).
  for (m in c("within", "random", "fd", "between")) {
    fr <- as_regression_frame(plm::plm(inv ~ value + size, G, model = m))
    got <- .plm_layout(fr)
    want <- if (m == "within") ref[ref$term != "(Intercept)", ] else ref
    rownames(want) <- NULL
    expect_identical(got, want, label = m)
  }
  # With instruments, the factor an exogenous regressor.
  iv <- plm::plm(inv ~ value + size | capital + size, G, model = "within")
  expect_identical(
    .plm_layout(as_regression_frame(iv)),
    {
      w <- ref[ref$term != "(Intercept)", ]
      rownames(w) <- NULL
      w
    }
  )
  out <- table_regression(po, output = "data.frame")
  expect_identical(
    out$.row_role[out$variable == "size"],
    c("factor_header", "reference", "level", "level")
  )
})

test_that("plm: a factor constant within each firm keeps its block in dashes", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_factor_data()
  fe <- plm::plm(inv ~ value + grp, G, model = "within")
  expect_warning(
    fr <- as_regression_frame(fe),
    "no variation within `firm`",
    class = "spicy_caveat"
  )
  b <- .plm_b_rows(fr)
  g <- b[b$parent_var == "grp", ]
  expect_setequal(g$label, c("a", "b", "c"))
  expect_true(all(is.na(g$estimate)))
  expect_identical(g$label[g$is_ref], "a")
  expect_identical(g$factor_level_pos[order(g$label)], 1:3)
  # lm lays out an aliased factor the same way.
  G$grp2 <- G$grp
  la <- .plm_layout(as_regression_frame(lm(inv ~ value + grp + grp2, G)))
  la <- la[la$parent_var == "grp2", ]
  expect_identical(
    sub("^grp", "", g$term[order(g$term)]),
    sub("^grp2", "", la$term)
  )
  out <- suppressWarnings(table_regression(fe, output = "data.frame"))
  expect_identical(
    out$.row_role[out$variable == "grp"],
    c("factor_header", "reference", "level", "level")
  )
  expect_match(
    attr(out, "note"),
    "Coefficients not estimated (no variation within firm): grpb, grpc.",
    fixed = TRUE
  )
  expect_false(grepl("Rank-deficient", attr(out, "note"), fixed = TRUE))
})

test_that("plm: a factor with one level constant within a firm dashes that level", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_factor_data()
  fe <- plm::plm(inv ~ value + per, G, model = "within")
  fr <- suppressWarnings(as_regression_frame(fe))
  b <- .plm_b_rows(fr)
  p <- b[b$parent_var == "per", ]
  expect_identical(p$label[p$is_ref], "early")
  expect_true(is.na(p$estimate[p$label == "fixed"]))
  expect_true(is.finite(p$estimate[p$label == "late"]))
  expect_equal(
    p$estimate[p$label == "late"],
    unname(stats::coef(fe)[["perlate"]]),
    tolerance = 1e-10
  )
  expect_identical(fr$info$extras$plm_invariant_terms, "perfixed")
})

test_that("plm: a factor in an interaction, and factor(year) in the formula", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_factor_data()
  fe <- plm::plm(inv ~ value * size, G, model = "within")
  b <- .plm_b_rows(as_regression_frame(fe))
  expect_identical(
    b$label[b$parent_var == "size"],
    c("mid", "high", "low")
  )
  # The interaction rows keep the coefficient names, as for lm.
  expect_identical(
    b$parent_var[grepl(":", b$term, fixed = TRUE)],
    c("value:sizemid", "value:sizehigh")
  )
  out <- table_regression(fe, output = "data.frame")
  expect_true("value:size" %in% out$variable)
  yr <- plm::plm(inv ~ value + factor(year), G, model = "within")
  b <- .plm_b_rows(as_regression_frame(yr))
  y <- b[b$parent_var == "factor(year)", ]
  expect_identical(nrow(y), 20L)
  expect_identical(y$label[y$is_ref], "1935")
})

test_that("plm: sum contrasts lay a factor out as lm does", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_factor_data()
  stats::contrasts(G$size) <- stats::contr.sum(3)
  ref <- .plm_layout(as_regression_frame(lm(inv ~ value + size, G)))
  po <- plm::plm(inv ~ value + size, G, model = "pooling")
  expect_identical(.plm_layout(as_regression_frame(po)), ref)
})

# The data are local to the test, as they would be in a function: the
# AME reads them where the formula was written, a factor included.
test_that("plm: the AME of a factor is computed for each level", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects")
  G <- .plm_factor_data()
  for (m in c("pooling", "random", "within")) {
    f <- plm::plm(inv ~ value + size, G, model = m)
    out <- table_regression(
      f,
      show_columns = c("b", "ame"),
      output = "data.frame"
    )
    lev <- out[out$variable == "size" & out$.row_role == "level", ]
    # A linear model: the AME of a level is its coefficient.
    expect_equal(
      lev$AME,
      unname(stats::coef(f)[c("sizemid", "sizehigh")]),
      tolerance = 1e-6,
      label = m
    )
  }
})

# The AME of two fits of one model, whose rows are told by the column `by`.
# Their standard errors come from finite differences.
.expect_same_ame <- function(got, want, label, by = "term") {
  expect_identical(got[[by]], want[[by]], label = label)
  expect_equal(got$estimate, want$estimate, tolerance = 1e-6, label = label)
  expect_equal(got$std.error, want$std.error, tolerance = 1e-3, label = label)
}

test_that("plm: the AME read the index as the formula does", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects")
  G <- .plm_grunfeld()
  set.seed(8)
  G <- G[sample(which(G$year < 1940)), c("inv", "value", "firm", "year")]
  # The same model on columns that are not those of the index.
  own <- transform(
    G,
    unit = factor(firm),
    wave = factor(year),
    rank = year - 1934,
    date = year
  )
  ame <- function(f, d, model) {
    # Where the data are found.
    environment(f) <- environment()
    # plm itself warns of a `.` that takes its index.
    fit <- suppressWarnings(
      plm::plm(f, d, index = make.names(names(d)[3:4]), model = model)
    )
    lo <- as.data.frame(
      table_regression(fit, show_columns = c("b", "ame"), output = "long")
    )
    lo[lo$estimate_type == "ame", ]
  }
  same <- function(f, twin, model, n) {
    expect_no_warning(a <- ame(f, G, model))
    expect_identical(sum(is.finite(a$estimate)), n)
    .expect_same_ame(a, ame(twin, own, model), deparse1(f), "factor_level")
  }
  for (m in c("pooling", "random", "within")) {
    same(inv ~ value + year, inv ~ value + wave, m, 5L)
  }
  same(inv ~ value * year, inv ~ value * wave, "within", 5L)
  same(inv ~ ., inv ~ value + unit + wave, "pooling", 14L)
  # A number that a function makes of that factor: the rank of the year, or
  # the year.
  same(
    inv ~ value + as.numeric(year) + I(as.numeric(year)^2),
    inv ~ value + rank + I(rank^2),
    "within",
    2L
  )
  same(
    inv ~ value * as.numeric(as.character(year)),
    inv ~ value * date,
    "within",
    2L
  )
  # Under names that plm changes.
  names(G)[3:4] <- c("the firm", "the year")
  same(inv ~ value + as.numeric(the.year), inv ~ value + rank, "within", 2L)
})

test_that("plm: the AME averages over the rows the fit used", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects")
  G <- .plm_factor_data()
  # Rows the fit drops for a missing response, all in one level of the
  # factor: an average over every row of the data gives another number.
  G$inv[which(G$size == "high")[seq_len(30)]] <- NA
  used <- G[!is.na(G$inv), ]
  hand <- function(fit) {
    b <- stats::coef(fit)
    mean(
      b[["value"]] +
        b[["value:sizemid"]] * (used$size == "mid") +
        b[["value:sizehigh"]] * (used$size == "high")
    )
  }
  ame_value <- function(fit) {
    cf <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs
    cf$estimate[cf$estimate_type == "ame" & cf$term == "value"]
  }
  for (m in c("pooling", "random", "within")) {
    f <- plm::plm(inv ~ value * size, G, model = m)
    expect_equal(ame_value(f), hand(f), tolerance = 1e-6, label = m)
  }
  # A pooled model is the lm of the same rows.
  expect_equal(
    ame_value(plm::plm(inv ~ value * size, G, model = "pooling")),
    ame_value(stats::lm(inv ~ value * size, G)),
    tolerance = 1e-6
  )
  # An index plm builds itself (one name): the rows are the complete
  # cases of the variables of the formula.
  f1 <- plm::plm(inv ~ value * size, G, index = "firm", model = "pooling")
  expect_equal(nrow(spicy:::.plm_used_data(f1)), nrow(used))
  expect_equal(ame_value(f1), hand(f1), tolerance = 1e-6)
})

test_that("plm: a predictor kept outside the data is read with their rows", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects")
  G <- .plm_grunfeld()
  set.seed(7)
  G <- G[sample(nrow(G)), ]
  G$inv[seq_len(30)] <- NA
  out <- G$capital
  G$capital <- NULL
  for (m in c("pooling", "within")) {
    f <- plm::plm(inv ~ value * out, G, model = m)
    # plm sorted the data, not the variable: the rows are those of its frame.
    mf <- lapply(stats::model.frame(f), as.numeric)
    expect_gt(abs(mean(mf$out) - mean(out[!is.na(G$inv)])), 1)
    b <- stats::coef(f)
    expect_no_warning(
      cf <- as_regression_frame(f, show_columns = c("b", "ame"))$coefs
    )
    a <- cf[cf$estimate_type == "ame", ]
    expect_equal(
      a$estimate[match(c("value", "out"), a$term)],
      c(
        b[["value"]] + b[["value:out"]] * mean(mf$out),
        b[["out"]] + b[["value:out"]] * mean(mf$value)
      ),
      tolerance = 1e-6,
      label = m
    )
  }
})

test_that("plm: the rows of the fit are not guessed when they cannot be told", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  D <- .plm_factor_data()
  f <- plm::plm(inv ~ value + size, D, model = "pooling")
  expect_equal(nrow(spicy:::.plm_used_data(f)), nrow(D))
  # The data changed after the fit: five of its rows are gone.
  D <- D[-seq_len(5), ]
  expect_null(spicy:::.plm_used_data(f))
  # The data cannot be found.
  f$call$data <- quote(.plm_no_such_data)
  expect_null(spicy:::.plm_used_data(f))
})


# ---- 7. Weights (dev/decisions/2026-12-18-plm-pondere.md) ----------------------

# Grunfeld with weights constant within each firm (`wf`), within each
# year (`wy`), and varying within each firm (`wv`).
.plm_weighted_data <- function() {
  G <- .plm_grunfeld()
  G$wf <- c(1, 3, 2, 1, 2, 3, 1, 1, 2, 3)[G$firm]
  G$wy <- rep(c(1, 2, 3, 2), length.out = 20)[G$year - 1934]
  G$wv <- rep(c(1, 3, 2), length.out = nrow(G))
  G
}

test_that("plm weighted pooling: the rows and statistics of lm(weights = )", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_weighted_data()
  fit <- plm::plm(inv ~ value + capital, G, model = "pooling", weights = wv)
  ref <- stats::lm(inv ~ value + capital, G, weights = wv)
  fr <- as_regression_frame(fit)
  b <- .plm_b_rows(fr)
  sm <- summary(ref)
  expect_equal(b$estimate, unname(stats::coef(ref)), tolerance = 1e-10)
  expect_equal(b$std_error, unname(sm$coefficients[, 2L]), tolerance = 1e-10)
  expect_equal(b$p_value, unname(sm$coefficients[, 4L]), tolerance = 1e-10)
  expect_equal(unique(b$df), stats::df.residual(ref))
  # plm's own R-squared ignores the weights: 0.812204. summary(lm) gives
  # 0.812946141657 (plm 2.6-7, R 4.6.2).
  st <- fr$info$fit_stats
  expect_equal(st$r_squared, sm$r.squared, tolerance = 1e-10)
  expect_equal(st$r_squared, 0.812946141657, tolerance = 1e-9)
  expect_equal(st$adj_r_squared, sm$adj.r.squared, tolerance = 1e-10)
  expect_equal(st$sigma, sm$sigma, tolerance = 1e-10)
  expect_true(is.na(st$within_r2))
  expect_identical(fr$info$n_obs, 200L)
  expect_identical(fr$info$weights_kind, "case")
  out <- paste(capture.output(print(table_regression(fit))), collapse = "\n")
  expect_match(out, "Weights: wv.", fixed = TRUE)
  expect_match(out, "classical (WLS)", fixed = TRUE)
})

test_that("plm weighted pooling: another panel, a subset and missing weights", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  e <- new.env()
  utils::data("Produc", package = "plm", envir = e)
  P <- e$Produc
  P$w <- (P$year %% 3 + 1) * (1 + P$unemp / 10)
  P$w[c(4, 300)] <- NA
  f <- log(gsp) ~ log(pcap) + log(emp) + unemp
  fit <- plm::plm(
    f,
    P,
    model = "pooling",
    weights = w,
    subset = region != "9",
    index = c("state", "year")
  )
  ref <- stats::lm(f, P, weights = w, subset = region != "9")
  fr <- as_regression_frame(fit)
  b <- .plm_b_rows(fr)
  expect_equal(b$estimate, unname(stats::coef(ref)), tolerance = 1e-10)
  expect_equal(
    b$std_error,
    unname(summary(ref)$coefficients[, 2L]),
    tolerance = 1e-10
  )
  expect_identical(fr$info$n_obs, as.integer(stats::nobs(ref)))
  expect_equal(
    fr$info$fit_stats$r_squared,
    summary(ref)$r.squared,
    tolerance = 1e-10
  )
})

test_that("plm weighted within: the weighted fixed-effects model of fixest", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("fixest")
  G <- .plm_weighted_data()
  cases <- list(
    list(effect = "individual", w = "wf", fe = "firm"),
    list(effect = "time", w = "wy", fe = "year")
  )
  for (cs in cases) {
    G$ww <- G[[cs$w]]
    fit <- plm::plm(
      inv ~ value + capital,
      G,
      model = "within",
      effect = cs$effect,
      weights = ww
    )
    ref <- fixest::feols(
      stats::as.formula(paste("inv ~ value + capital |", cs$fe)),
      G,
      weights = ~ww,
      vcov = "iid"
    )
    fr <- as_regression_frame(fit)
    b <- .plm_b_rows(fr)
    expect_equal(b$estimate, unname(stats::coef(ref)), tolerance = 1e-10)
    expect_equal(b$std_error, as.numeric(fixest::se(ref)), tolerance = 1e-10)
    expect_equal(unique(b$df), stats::df.residual(fit))
    st <- fr$info$fit_stats
    expect_equal(st$r_squared, unname(fixest::r2(ref, "r2")), tolerance = 1e-10)
    expect_equal(
      st$within_r2,
      unname(fixest::r2(ref, "wr2")),
      tolerance = 1e-10
    )
    expect_equal(st$sigma, stats::sigma(ref), tolerance = 1e-10)
    expect_true(is.na(st$between_r2))
    expect_true(is.na(st$overall_r2))
  }
  # Individual effects, weights wf: r2 0.930254011123 and wr2
  # 0.659390260025 by fixest 0.14.2 (plm's own within R-squared is
  # 0.766327).
  G$ww <- G$wf
  fit <- plm::plm(inv ~ value + capital, G, model = "within", weights = ww)
  st <- as_regression_frame(fit)$info$fit_stats
  expect_equal(st$r_squared, 0.930254011123, tolerance = 1e-9)
  expect_equal(st$within_r2, 0.659390260025, tolerance = 1e-9)
  expect_error(
    table_regression(fit, show_fit_stats = "between_r2"),
    "has no value",
    class = "spicy_invalid_input"
  )
})

test_that("plm weighted within: an unbalanced panel fitted in a function", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  e <- new.env()
  utils::data("EmplUK", package = "plm", envir = e)
  E <- e$EmplUK
  E$w <- E$firm %% 5 + 1
  E$emp[c(5, 99)] <- NA
  fit_in <- function(dd) {
    plm::plm(
      log(emp) ~ log(wage) + log(capital),
      dd,
      model = "within",
      index = c("firm", "year"),
      weights = w
    )
  }
  fit <- fit_in(E)
  ref <- stats::lm(
    log(emp) ~ log(wage) + log(capital) + factor(firm),
    E,
    weights = w
  )
  sl <- c("log(wage)", "log(capital)")
  fr <- as_regression_frame(fit)
  b <- .plm_b_rows(fr)
  expect_equal(b$estimate, unname(stats::coef(ref)[sl]), tolerance = 1e-10)
  expect_equal(
    b$std_error,
    unname(summary(ref)$coefficients[sl, 2L]),
    tolerance = 1e-10
  )
  expect_equal(unique(b$df), stats::df.residual(ref))
  expect_identical(fr$info$n_obs, 1029L)
  expect_equal(
    fr$info$fit_stats$r_squared,
    summary(ref)$r.squared,
    tolerance = 1e-10
  )
  expect_identical(unname(fr$info$n_groups), 140L)
})

test_that("plm weighted: weights all equal leave a two-way within fit unweighted", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_weighted_data()
  G$w2 <- 2
  fw <- plm::plm(inv ~ value + capital, G, effect = "twoways", weights = w2)
  f0 <- plm::plm(inv ~ value + capital, G, effect = "twoways")
  a <- as_regression_frame(fw)
  b <- as_regression_frame(f0)
  expect_equal(a$coefs$estimate, b$coefs$estimate, tolerance = 1e-10)
  expect_equal(a$coefs$std_error, b$coefs$std_error, tolerance = 1e-10)
  expect_equal(
    a$info$fit_stats$r_squared,
    b$info$fit_stats$r_squared,
    tolerance = 1e-10
  )
  expect_equal(
    a$info$fit_stats$within_r2,
    b$info$fit_stats$within_r2,
    tolerance = 1e-10
  )
  expect_identical(a$info$weights_kind, "none")
  expect_identical(a$info$vcov_label, b$info$vcov_label)
})

test_that("plm weighted within: the AME averages with the weights", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects")
  G <- .plm_weighted_data()
  fit <- plm::plm(inv ~ value * capital, G, model = "within", weights = wf)
  cf <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs
  ame <- cf$estimate[cf$estimate_type == "ame" & cf$term == "value"]
  # By hand: b_value + b_int * capital, averaged with the weights
  # (measured gap 8e-14). The weighted dummy-variable lm gives
  # 0.0917793508497 (marginaleffects avg_slopes(wts = wf)); the unweighted
  # average differs by 1.6 %.
  b <- stats::coef(fit)
  slope <- b[["value"]] + b[["value:capital"]] * G$capital
  expect_equal(ame, stats::weighted.mean(slope, G$wf), tolerance = 1e-6)
  expect_equal(ame, 0.0917793508497, tolerance = 1e-7)
})

test_that("plm weighted: the fits without a reference are refused with the cause", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_weighted_data()
  # Weights that vary within 3 of the 10 firms.
  G$w3 <- G$wf
  G$w3[G$firm %in% c(2, 5, 9) & G$year > 1950] <- 4
  expect_error(
    table_regression(plm::plm(inv ~ value + capital, G, weights = w3)),
    "The weights vary within 3 of the 10 `firm` units",
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression(plm::plm(
      inv ~ value + capital,
      G,
      effect = "time",
      weights = wf
    )),
    "whose weights vary within `year`",
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression(plm::plm(
      inv ~ value + capital,
      G,
      effect = "twoways",
      weights = wf
    )),
    "two-way within panel model whose weights vary",
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression(plm::plm(
      inv ~ value + capital,
      G,
      model = "random",
      weights = wf
    )),
    "variance components without the weights",
    class = "spicy_unsupported"
  )
  # plm fits a weighted between model only with one row per individual
  # (it stops otherwise): one year of the panel.
  fb <- plm::plm(
    inv ~ value + capital,
    G[G$year == 1935, ],
    model = "between",
    weights = wf
  )
  expect_error(
    table_regression(fb),
    "Weighted between and first-difference panel models",
    class = "spicy_unsupported"
  )
  # Rows of weight 0: plm counts them in n and in the residual df.
  G$wz <- G$wv
  G$wz[c(3, 50)] <- 0
  fz <- plm::plm(inv ~ value + capital, G, model = "pooling", weights = wz)
  expect_identical(stats::nobs(fz), 200L)
  expect_error(
    table_regression(fz),
    "2 row(s) have a prior weight of 0",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
  # The remedy: the rows of positive weight, refitted.
  G0 <- G[G$wz > 0, ]
  f0 <- plm::plm(inv ~ value + capital, G0, model = "pooling", weights = wz)
  expect_identical(as_regression_frame(f0)$info$n_obs, 198L)
})

test_that("plm weighted pooling: the cluster-robust variances of the weighted lm", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("fixest")
  G <- .plm_weighted_data()
  G$reg <- c(1, 1, 2, 2, 3, 3, 4, 4, 5, 5)[G$firm]
  fit <- plm::plm(inv ~ value + capital, G, model = "pooling", weights = wv)
  ref <- stats::lm(inv ~ value + capital, G, weights = wv)
  for (cl in c("firm", "reg")) {
    for (v in c("CR0", "CR1", "CR2", "CR3")) {
      b <- .plm_b_rows(as_regression_frame(
        fit,
        vcov = v,
        cluster = stats::as.formula(paste0("~", cl))
      ))
      # clubSandwich on the weighted lm of the same rows, called here.
      ct <- clubSandwich::coef_test(
        ref,
        vcov = v,
        cluster = G[[cl]],
        test = "Satterthwaite"
      )
      expect_equal(b$std_error, ct$SE, tolerance = 1e-8, label = paste(cl, v))
      expect_equal(b$df, ct$df_Satt, tolerance = 1e-8, label = paste(cl, v))
    }
    # CR1S: Stata's factor, fixest's default small-sample correction
    # (measured gap 1e-14).
    b <- .plm_b_rows(as_regression_frame(
      fit,
      vcov = "CR1S",
      cluster = stats::as.formula(paste0("~", cl))
    ))
    fx <- fixest::feols(
      inv ~ value + capital,
      G,
      weights = ~wv,
      cluster = stats::as.formula(paste0("~", cl))
    )
    expect_equal(b$std_error, as.numeric(fixest::se(fx)), tolerance = 1e-6)
    expect_equal(unique(b$df), length(unique(G[[cl]])) - 1)
  }
})

test_that("plm weighted within: CR1S is fixest's, the other CR are refused", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("fixest")
  G <- .plm_weighted_data()
  G$reg <- c(1, 1, 2, 2, 3, 3, 4, 4, 5, 5)[G$firm]
  fit <- plm::plm(inv ~ value + capital, G, model = "within", weights = wf)
  for (cl in c("firm", "reg")) {
    b <- .plm_b_rows(as_regression_frame(
      fit,
      vcov = "CR1S",
      cluster = stats::as.formula(paste0("~", cl))
    ))
    # The weighted Arellano sandwich (measured gap with fixest 2e-15).
    fx <- fixest::feols(
      inv ~ value + capital | firm,
      G,
      weights = ~wf,
      cluster = stats::as.formula(paste0("~", cl))
    )
    expect_equal(b$std_error, as.numeric(fixest::se(fx)), tolerance = 1e-6)
  }
  # An unbalanced panel.
  e <- new.env()
  utils::data("EmplUK", package = "plm", envir = e)
  E <- e$EmplUK
  E$w <- E$firm %% 5 + 1.5
  fe <- plm::plm(
    log(emp) ~ log(wage) + log(capital),
    E,
    model = "within",
    index = c("firm", "year"),
    weights = w
  )
  b <- .plm_b_rows(as_regression_frame(fe, vcov = "CR1S"))
  fx <- fixest::feols(
    log(emp) ~ log(wage) + log(capital) | firm,
    E,
    weights = ~w,
    cluster = ~firm
  )
  expect_equal(b$std_error, as.numeric(fixest::se(fx)), tolerance = 1e-6)
  out <- paste(
    capture.output(print(table_regression(fit, vcov = "CR1S"))),
    collapse = "\n"
  )
  expect_match(out, "Weights: wf.", fixed = TRUE)
  for (v in c("CR0", "CR1", "CR2", "CR3")) {
    expect_error(
      table_regression(fit, vcov = v),
      "For a weighted within model",
      class = "spicy_unsupported_vcov"
    )
  }
  expect_identical(
    spicy:::.reg_vcov_values("plm", fit),
    c("classical", "CR1S")
  )
  expect_error(
    table_regression(fit, vcov = "HC1"),
    "cluster-robust variance by individual",
    class = "spicy_unsupported_vcov"
  )
})

test_that("plm weighted: a pooled model without constant, and the adj_r2 remedy", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_weighted_data()
  fit <- plm::plm(inv ~ 0 + value + capital, G, model = "pooling", weights = wv)
  sm <- summary(stats::lm(inv ~ 0 + value + capital, G, weights = wv))
  st <- as_regression_frame(fit)$info$fit_stats
  expect_equal(st$r_squared, sm$r.squared, tolerance = 1e-10)
  expect_equal(st$adj_r_squared, sm$adj.r.squared, tolerance = 1e-10)
  # A weighted within model has within_r2 alone among the panel R-squared.
  fw <- plm::plm(inv ~ value + capital, G, model = "within", weights = wf)
  expect_error(
    table_regression(fw, show_fit_stats = "adj_r2"),
    "Use `\"within_r2\"`.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})


test_that("plm: a refused variance names as remedy the variances the fit takes", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("clubSandwich")
  G <- .plm_weighted_data()
  refusal <- function(fit, ...) {
    tryCatch(
      table_regression(fit, ...),
      spicy_error = function(e) conditionMessage(e)
    )
  }
  fits <- list(
    pooling = plm::plm(inv ~ value + capital, G, model = "pooling"),
    iv = plm::plm(inv ~ value | capital, G, model = "within"),
    weighted_within = plm::plm(
      inv ~ value + capital,
      G,
      model = "within",
      weights = wf
    ),
    between = plm::plm(inv ~ value + capital, G, model = "between"),
    random_twoways = plm::plm(
      inv ~ value + capital,
      G,
      model = "random",
      effect = "twoways"
    )
  )
  # The cluster-robust variances the registry gives each fit.
  takes <- lapply(fits, function(fit) {
    setdiff(spicy:::.reg_vcov_values("plm", fit), "classical")
  })
  expect_identical(takes$pooling, c("CR0", "CR1", "CR2", "CR3", "CR1S"))
  expect_identical(takes$iv, c("CR0", "CR1", "CR1S"))
  expect_identical(takes$weighted_within, "CR1S")
  expect_identical(takes$between, character())
  expect_identical(takes$random_twoways, character())
  for (nm in names(fits)) {
    fit <- fits[[nm]]
    # The registry is the behaviour: each value it gives is computed,
    # each other one refused.
    for (v in c("CR0", "CR1", "CR2", "CR3", "CR1S")) {
      if (v %in% takes[[nm]]) {
        expect_s3_class(
          as_regression_frame(fit, vcov = v),
          "spicy_regression_frame"
        )
      } else {
        expect_error(
          table_regression(fit, vcov = v),
          class = "spicy_unsupported_vcov"
        )
      }
    }
    # A remedy names no variance the fit refuses.
    for (v in c("HC1", "bootstrap", "jackknife")) {
      m <- refusal(fit, vcov = v)
      expect_type(m, "character")
      named <- unique(regmatches(m, gregexpr("CR[0-3]S?", m))[[1L]])
      expect_true(
        all(named %in% takes[[nm]]),
        label = sprintf("%s under %s names only variances it takes", nm, v)
      )
      if (length(takes[[nm]]) > 0L) {
        expect_true("CR1S" %in% named, label = paste(nm, v, "names CR1S"))
      }
    }
    m <- refusal(fit, ci_method = "profile")
    named <- unique(regmatches(m, gregexpr("CR[0-3]S?", m))[[1L]])
    expect_setequal(named, takes[[nm]])
  }
  # A fit with its classical variance alone says why.
  for (v in c("HC1", "bootstrap", "CR1")) {
    expect_match(
      refusal(fits$between, vcov = v),
      "one row per individual",
      fixed = TRUE
    )
    expect_match(
      refusal(fits$random_twoways, vcov = v),
      "random individual and time effects",
      fixed = TRUE
    )
  }
  # A weighted within fit: the R-squared left empty names the weights.
  expect_match(
    refusal(fits$weighted_within, show_fit_stats = "between_r2"),
    "it is not computed for a weighted fit",
    fixed = TRUE
  )
})

.plm_ame_rows <- function(fit, ...) {
  long <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "ame", "ame_se"),
    output = "long",
    ...
  ))
  long[long$estimate_type == "ame", c("term", "estimate", "std.error", "df")]
}

# predict() codes a character variable by its values on the rows it is given,
# and a contrast puts them all at one level: the AME column was empty, with
# "contrasts can be applied only to factors with 2 or more levels".
test_that("plm: a character variable has the AME of its factor", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects", "1.0.0")
  G <- .plm_factor_data()
  G$size <- as.character(G$size)
  G$war <- ifelse(G$year %in% 1942:1945, "yes", "no")
  coded <- transform(G, size = factor(size), war = factor(war))
  for (m in c("pooling", "random", "within")) {
    for (f in c(inv ~ size, inv ~ war + log(value), inv ~ war * value)) {
      want <- .plm_ame_rows(plm::plm(f, coded, model = m))
      expect_gt(sum(!is.na(want$std.error)), 0L)
      expect_no_warning(got <- .plm_ame_rows(plm::plm(f, G, model = m)))
      .expect_same_ame(got, want, paste(m, deparse1(f)))
    }
  }
})

# plm sorts the data by an index of one variable, and numbers the periods.
test_that("plm: the AME takes the weight of each row under an index of one variable", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects", "1.0.0")
  utils::data("Produc", package = "plm", envir = environment())
  withr::local_seed(8)
  Produc <- Produc[sample(nrow(Produc)), setdiff(names(Produc), "year")]
  Produc$w <- Produc$unemp^2
  fit <- plm::plm(
    log(gsp) ~ I(unemp^2) + log(emp),
    Produc,
    index = "state",
    weights = w,
    model = "pooling"
  )
  tab <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "ame"),
    output = "long"
  ))
  ame <- tab$estimate[tab$estimate_type == "ame"]
  expect_length(ame, 2L)
  b <- stats::coef(fit)
  mean_of <- function(x) stats::weighted.mean(x, Produc$w)
  expect_equal(
    ame,
    c(
      2 * b[["I(unemp^2)"]] * mean_of(Produc$unemp),
      b[["log(emp)"]] * mean_of(1 / Produc$emp)
    ),
    tolerance = 1e-6
  )
})

test_that("plm: a fit on a pdata.frame has the AME of the fit on its data", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects", "1.0.0")
  G <- .plm_grunfeld()
  G$size <- factor(rep(c("s", "m", "l"), length.out = nrow(G)))
  # The first and the last year of a firm: a gap in the periods has a
  # warning of its own.
  G$value[c(1, 60)] <- NA
  pd <- plm::pdata.frame(G, index = c("firm", "year"))
  bare <- plm::pdata.frame(G, index = c("firm", "year"), drop.index = TRUE)
  f <- inv ~ value + capital + size
  for (m in c("pooling", "within", "random", "fd")) {
    ref <- .plm_ame_rows(
      plm::plm(f, data = G, index = c("firm", "year"), model = m)
    )
    expect_equal(sum(is.finite(ref$estimate)), 4L, info = m)
    expect_no_warning(got <- .plm_ame_rows(plm::plm(f, data = pd, model = m)))
    expect_equal(got, ref, tolerance = 1e-6, info = m)
    expect_no_warning(got <- .plm_ame_rows(plm::plm(f, data = bare, model = m)))
    expect_equal(got, ref, tolerance = 1e-6, info = m)
  }
})

test_that("plm: an index with the group of the individuals gives the same table", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects", "1.0.0")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("broom")
  utils::data("Produc", package = "plm", envir = environment())
  f <- log(gsp) ~ log(pcap) + log(emp) + unemp
  three <- c("state", "year", "region")
  table_of <- function(index, model, shown, data = quote(Produc)) {
    fit <- do.call(plm::plm, c(list(f, data, index = index), model))
    tab <- do.call(table_regression, c(list(fit), shown))
    list(rows = as.data.frame(broom::tidy(tab)), text = capture.output(tab))
  }
  ame <- c("b", "se", "ame", "ame_se")
  cases <- list(
    list(list(), list(vcov = "CR2", show_columns = ame)),
    list(list(effect = "twoways"), list(vcov = "CR1S")),
    list(list(effect = "time"), list(vcov = "CR1S", cluster = "year")),
    list(list(model = "random"), list(vcov = "CR1", cluster = ~region)),
    list(list(model = "fd"), list(vcov = "CR1S", show_columns = ame)),
    list(list(model = "between"), list()),
    list(list(model = "pooling"), list(vcov = "CR2", cluster = ~region))
  )
  for (case in cases) {
    got <- table_of(three, case[[1]], case[[2]])
    want <- table_of(three[1:2], case[[1]], case[[2]])
    expect_gte(nrow(want$rows), 3L)
    expect_equal(got$text, want$text)
    # The standard error of an AME comes from finite differences.
    b <- want$rows$estimate_type != "ame"
    expect_equal(got$rows[b, ], want$rows[b, ], tolerance = 1e-8)
    shown <- c("term", "estimate_type", "estimate")
    expect_equal(got$rows[shown], want$rows[shown], tolerance = 1e-6)
    expect_equal(got$rows$std.error, want$rows$std.error, tolerance = 3e-3)
  }
  # The group is a cluster of data that hold it in their index alone too.
  bare <- plm::pdata.frame(Produc, index = three, drop.index = TRUE)
  by_group <- list(vcov = "CR1S", cluster = ~region)
  expect_equal(
    table_of(NULL, list(), by_group, quote(bare)),
    table_of(three[1:2], list(), by_group),
    tolerance = 1e-8
  )
})

test_that("plm: a term that reads the panel is held at its values in the fit", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects", "1.0.0")
  G <- .plm_grunfeld()
  by_firm <- function(f) stats::ave(G$capital, G$firm, FUN = f)
  G$before <- by_firm(function(x) c(NA, x[-length(x)]))
  G$change <- by_firm(function(x) c(NA, diff(x)))
  G$level <- by_firm(mean)
  set.seed(9)
  G <- G[sample(nrow(G)), ]
  Between <- plm::Between
  held <- function(fit, column) {
    says <- paste0(
      "No AME for `capital`: the value of `",
      column,
      "` depends on the other rows of the data."
    )
    expect_warning(
      rows <- .plm_ame_rows(fit),
      says,
      fixed = TRUE,
      class = "spicy_undefined_stat"
    )
    rows
  }
  # In no order; in that of an index of one variable, plm numbering the periods;
  # in that of a number of individuals, one of them without a complete row.
  ordered <- G[order(G$firm, G$year), names(G) != "year"]
  counted <- ordered[names(ordered) != "firm"]
  counted$value[ordered$firm == 3] <- NA
  data <- list(
    list(G, c("firm", "year")),
    list(ordered, "firm"),
    list(counted, 10)
  )
  cases <- list(
    c("lag(capital)", "before", "within"),
    c("lag(capital)", "before", "pooling"),
    c("diff(capital)", "change", "within"),
    c("Between(capital)", "level", "pooling")
  )
  for (case in cases) {
    for (d in data) {
      fit <- function(x) {
        f <- stats::as.formula(paste("inv ~ value *", x))
        plm::plm(f, d[[1]], index = d[[2]], model = case[3])
      }
      want <- .plm_ame_rows(fit(case[2]))
      .expect_same_ame(
        held(fit(case[1]), case[1]),
        want[want$term == "value", ],
        paste(case[3], case[1], toString(d[[2]]))
      )
    }
  }
})

test_that("plm: no AME on data that changed after the fit", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects", "1.0.0")
  G <- kept <- .plm_grunfeld()
  for (model in c("pooling", "within")) {
    G <- kept
    fit <- plm::plm(inv ~ log(value) * capital, G, model = model)
    want <- .plm_ame_rows(fit)
    expect_identical(sum(is.finite(want$estimate)), 2L)
    # The same data in another order, with one column more.
    G <- transform(kept, more = 1)[rev(seq_len(nrow(kept))), ]
    expect_no_warning(got <- .plm_ame_rows(fit))
    .expect_same_ame(got, want, model)
    changed <- list(
      # `value` is in the model frame as its logarithm only.
      transform(kept, value = 3 * value),
      # The values of the fit, on other rows.
      transform(kept, capital = rev(capital)),
      kept[-1, ]
    )
    for (G in changed) {
      expect_warning(
        got <- .plm_ame_rows(fit),
        "the data of the fit are no longer those it was fitted on.",
        fixed = TRUE,
        class = "spicy_fallback"
      )
      expect_identical(nrow(got), 0L, info = model)
    }
  }
  # Without the individuals, whose number was the index, a row less leaves no
  # panel.
  G <- kept[c("inv", "value", "capital")]
  fit <- plm::plm(inv ~ log(value) * capital, G, index = 10)
  .expect_same_ame(.plm_ame_rows(fit), want, "index = 10")
  G <- G[-1, ]
  expect_warning(
    got <- .plm_ame_rows(fit),
    "the data of the fit are no longer those it was fitted on.",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_identical(nrow(got), 0L)
})

test_that("plm: a fit on a tibble has the AME of the fit on its data frame", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects", "1.0.0")
  G <- .plm_grunfeld()
  tb <- tibble::as_tibble(G)
  f <- inv ~ value * capital
  expect_no_warning(got <- .plm_ame_rows(plm::plm(f, tb)))
  .expect_same_ame(got, .plm_ame_rows(plm::plm(f, G)), "tibble")
})

test_that("plm: the AME of a fit whose data are gone are read off its model frame", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects", "1.0.0")
  G <- .plm_grunfeld()
  G$period <- factor(ifelse(G$year < 1945, "a", "b"))
  G$capital[7] <- NA
  # The formula is not written where the data are.
  fitted_in <- function(formula, local) {
    plm::plm(formula, local, index = c("firm", "year"))
  }
  # `value` has its column, after that of its square.
  for (f in list(
    inv ~ log(value) * capital,
    log(inv) ~ period * sqrt(value) + factor(year),
    inv ~ I(value^2) + value + capital
  )) {
    want <- .plm_ame_rows(plm::plm(f, G, index = c("firm", "year")))
    expect_gte(sum(is.finite(want$estimate)), 2L)
    expect_warning(
      got <- .plm_ame_rows(fitted_in(f, G)),
      "The AME are computed on the model frame",
      fixed = TRUE,
      class = "spicy_fallback"
    )
    .expect_same_ame(got, want, deparse1(f))
  }
  for (term in c("I(value/2)", "log(value, 2)", "lag(value)")) {
    f <- stats::reformulate(c(term, "capital"), "inv")
    expect_warning(
      got <- .plm_ame_rows(fitted_in(f, G)),
      sprintf("keeps `%s`, from which `value` cannot be read back.", term),
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_identical(nrow(got), 0L, info = term)
  }
  # The remedy the table names, with the rows the fit left out.
  f <- inv ~ log(value, 2) + capital
  given <- marginaleffects::set_modeldata(fitted_in(f, G), G)
  expect_no_warning(got <- .plm_ame_rows(given))
  .expect_same_ame(got, .plm_ame_rows(plm::plm(f, G)), "attached")
  # Data that are found, and are others.
  given <- marginaleffects::set_modeldata(given, G[-1, ])
  expect_warning(
    got <- .plm_ame_rows(given),
    "the data of the fit are no longer those it was fitted on.",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_identical(nrow(got), 0L)
})

test_that("the AME fall back to the model variance with a warning only when a robust one is asked", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("marginaleffects", "1.0.0")
  fit <- .plm_fit("within")
  warned <- function(...) {
    said <- character()
    rows <- withCallingHandlers(
      .plm_ame_rows(fit, ...),
      spicy_fallback = function(w) {
        said <<- c(said, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    list(rows = rows, said = said)
  }
  ref <- warned()
  expect_equal(nrow(ref$rows), 2L)
  expect_length(ref$said, 0L)
  # A class whose AME takes no matrix for its variance.
  real <- .spicy_avg_ame
  local_mocked_bindings(.spicy_avg_ame = function(..., vcov) {
    if (is.matrix(vcov)) stop("no matrix") else real(..., vcov = vcov)
  })
  own <- warned()
  expect_length(own$said, 0L)
  expect_equal(own$rows, ref$rows, tolerance = 1e-6)
  robust <- warned(vcov = "CR1")
  expect_length(robust$said, 1L)
  expect_match(robust$said, "Robust-vcov AME is not available", fixed = TRUE)
  expect_equal(robust$rows$estimate, ref$rows$estimate, tolerance = 1e-6)
  # No AME at all: its reason, once.
  local_mocked_bindings(.spicy_avg_ame = function(...) stop("nothing works"))
  for (v in c("classical", "CR1")) {
    none <- warned(vcov = v)
    expect_length(none$said, 1L)
    expect_match(none$said, "Reason: nothing works", fixed = TRUE)
    expect_no_match(none$said, "Robust-vcov", fixed = TRUE)
  }
})

test_that("plm: an offset is said to be left out, and the note names none", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  utils::data("Grunfeld", package = "plm", envir = environment())
  o <- Grunfeld$o <- rep(c(0, 10, 30, 70), 50)
  at <- c("firm", "year")
  fit <- function(f) plm::plm(f, Grunfeld, index = at, model = "pooling")
  f <- inv ~ value + capital
  without <- fit(f)
  offsets <- list(
    argument = plm::plm(f, Grunfeld, index = at, model = "pooling", offset = o),
    term = fit(inv ~ value + capital + offset(o))
  )
  for (form in names(offsets)) {
    # The day plm counts it, the warning has to go.
    expect_equal(coef(offsets[[form]]), coef(without), tolerance = 1e-10)
    expect_warning(
      tab <- table_regression(offsets[[form]]),
      "`plm()` left the offset out of the fit.",
      fixed = TRUE,
      class = "spicy_caveat"
    )
    expect_no_match(attr(tab, "note"), "Offset", fixed = TRUE)
  }
  # The remedy gives the model lm() fits with the offset.
  expect_equal(
    coef(fit(I(inv - o) ~ value + capital)),
    coef(lm(inv ~ value + capital + offset(o), Grunfeld)),
    tolerance = 1e-8
  )
  expect_no_warning(table_regression(without))
})
