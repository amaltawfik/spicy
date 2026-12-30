# The `df` argument of table_regression(): the reference distribution of
# the Wald tests, set by the user. The statistic and the SE stay; p and the
# interval are those of the distribution asked for. Oracles:
# lmtest::coeftest(df =), clubSandwich::coef_test() (naive-t, z) and
# marginaleffects::avg_slopes(df =). Decision of 2026-12-05.

dfa_data <- function(n = 200L, G = 25L, seed = 20261205L) {
  set.seed(seed)
  d <- data.frame(cl = rep(seq_len(G), length.out = n))
  u <- rnorm(G, 0, 0.5)[d$cl]
  d$x1 <- rnorm(n) + rnorm(G, 0, 0.5)[d$cl]
  d$x2 <- runif(n)
  d$f <- factor(sample(c("a", "b", "c"), n, TRUE))
  d$y <- 1 + 0.4 * d$x1 - 0.3 * d$x2 + as.numeric(d$f) / 4 + u + rnorm(n)
  d$y2 <- 0.5 - 0.2 * d$x1 + 0.4 * d$x2 + rnorm(n)
  d$yb <- rbinom(n, 1, plogis(-0.3 + 0.6 * d$x1 + u))
  d$cnt <- rnbinom(n, mu = exp(0.3 + 0.3 * d$x1 + u), size = 2)
  d$inst <- d$x1 + rnorm(n)
  d$xen <- d$inst + rnorm(n, 0, 0.6) + u
  d$yiv <- 1 + 0.5 * d$xen + u + rnorm(n)
  d
}

# The tidy rows of a table, warnings of the variances muffled.
dfa_tidy <- function(fit, ...) {
  as.data.frame(broom::tidy(suppressWarnings(table_regression(fit, ...))))
}

# The tested rows of the given estimate types.
dfa_rows <- function(td, types = "B") {
  td[td$estimate_type %in% types & is.finite(td$std.error), , drop = FALSE]
}

# The df of a row tested on z is Inf.
dfa_df <- function(x) {
  x[is.na(x)] <- Inf
  x
}

# The p-value column and the interval of a clubSandwich result, whose
# names carry the test ("p_t", "p_z", ...).
dfa_col <- function(x, prefix) x[[grep(prefix, names(x), value = TRUE)[1L]]]

# Each row tested on `d` df: the df and the test type of tidy().
dfa_expect_on <- function(rows, d, label = NULL) {
  expect_gt(nrow(rows), 0L)
  expect_equal(dfa_df(rows$df), rep(d, nrow(rows)), label = label)
  expect_identical(
    rows$test_type,
    rep(if (is.finite(d)) "t" else "z", nrow(rows)),
    label = label
  )
}

# ---- Coefficients: lmtest::coeftest(df =) --------------------------------

test_that("df tests the B rows of an lm on the distribution asked for", {
  skip_if_not_installed("lmtest")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  d <- dfa_data()
  fit <- lm(y ~ x1 + x2 + f, data = d)
  V <- list(
    classical = stats::vcov(fit),
    HC3 = sandwich::vcovHC(fit, type = "HC3"),
    CR1 = clubSandwich::vcovCR(fit, cluster = d$cl, type = "CR1"),
    CR2 = clubSandwich::vcovCR(fit, cluster = d$cl, type = "CR2")
  )
  for (v in names(V)) {
    for (dd in list(Inf, 30, 12.5)) {
      lab <- paste(v, dd)
      td <- dfa_rows(dfa_tidy(
        fit,
        vcov = v,
        cluster = if (startsWith(v, "CR")) d$cl,
        df = dd
      ))
      ct <- lmtest::coeftest(fit, vcov. = as.matrix(V[[v]]), df = dd)
      ci <- lmtest::coefci(fit, vcov. = as.matrix(V[[v]]), df = dd)
      i <- match(rownames(ct), td$term)
      expect_false(anyNA(i), label = lab)
      expect_equal(
        td$std.error[i],
        unname(ct[, 2L]),
        tolerance = 1e-8,
        label = lab
      )
      expect_equal(
        td$p.value[i],
        unname(ct[, 4L]),
        tolerance = 1e-10,
        label = lab
      )
      expect_equal(
        td$conf.low[i],
        unname(ci[, 1L]),
        tolerance = 1e-10,
        label = lab
      )
      expect_equal(
        td$conf.high[i],
        unname(ci[, 2L]),
        tolerance = 1e-10,
        label = lab
      )
      dfa_expect_on(td, dd, label = lab)
    }
  }
})

test_that("df tests the B rows of a negbin and an ivreg: coeftest() oracle", {
  skip_if_not_installed("lmtest")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("MASS")
  skip_if_not_installed("AER")
  d <- dfa_data()
  fits <- list(
    negbin = MASS::glm.nb(cnt ~ x1 + x2, data = d),
    ivreg = AER::ivreg(yiv ~ xen + x2 | inst + x2, data = d)
  )
  for (nm in names(fits)) {
    fit <- fits[[nm]]
    V <- list(
      classical = stats::vcov(fit),
      CR1 = as.matrix(clubSandwich::vcovCR(fit, cluster = d$cl, type = "CR1"))
    )
    for (v in names(V)) {
      for (dd in list(Inf, 30)) {
        lab <- paste(nm, v, dd)
        td <- dfa_rows(dfa_tidy(
          fit,
          vcov = v,
          cluster = if (v == "CR1") d$cl,
          df = dd
        ))
        ct <- lmtest::coeftest(fit, vcov. = V[[v]], df = dd)
        ci <- lmtest::coefci(fit, vcov. = V[[v]], df = dd)
        i <- match(rownames(ct), td$term)
        expect_false(anyNA(i), label = lab)
        expect_equal(
          td$std.error[i],
          unname(ct[, 2L]),
          tolerance = 1e-8,
          label = lab
        )
        expect_equal(
          td$p.value[i],
          unname(ct[, 4L]),
          tolerance = 1e-8,
          label = lab
        )
        expect_equal(
          td$conf.low[i],
          unname(ci[, 1L]),
          tolerance = 1e-8,
          label = lab
        )
        dfa_expect_on(td, dd, label = lab)
      }
    }
  }
})

test_that("df tests an exponentiated negbin: coefci() oracle", {
  skip_if_not_installed("lmtest")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("MASS")
  d <- dfa_data()
  # The negbin is exponentiated after the frame boundary, the glm in its
  # method: this is the other path.
  fit <- MASS::glm.nb(cnt ~ x1 + x2, data = d)
  V <- list(
    classical = stats::vcov(fit),
    CR1 = as.matrix(clubSandwich::vcovCR(fit, cluster = d$cl, type = "CR1"))
  )
  expect_length(V, 2L)
  for (v in names(V)) {
    td <- dfa_rows(dfa_tidy(
      fit,
      vcov = v,
      cluster = if (v == "CR1") d$cl,
      exponentiate = TRUE,
      df = 30
    ))
    ct <- lmtest::coeftest(fit, vcov. = V[[v]], df = 30)
    ci <- lmtest::coefci(fit, vcov. = V[[v]], df = 30)
    i <- match(rownames(ct), td$term)
    expect_length(i, 3L)
    expect_false(anyNA(i), label = v)
    expect_equal(
      td$estimate[i],
      exp(unname(ct[, 1L])),
      tolerance = 1e-8,
      label = v
    )
    expect_equal(td$p.value[i], unname(ct[, 4L]), tolerance = 1e-8, label = v)
    expect_equal(
      td$conf.low[i],
      exp(unname(ci[, 1L])),
      tolerance = 1e-8,
      label = v
    )
    expect_equal(
      td$conf.high[i],
      exp(unname(ci[, 2L])),
      tolerance = 1e-8,
      label = v
    )
    dfa_expect_on(td, 30, label = v)
  }
})

test_that("df = \"clusters\" takes G - 1 under a jackknife by clusters", {
  d <- dfa_data()
  fit <- lm(y ~ x1 + x2, data = d)
  td <- dfa_rows(dfa_tidy(
    fit,
    vcov = "jackknife",
    cluster = d$cl,
    df = "clusters"
  ))
  dfa_expect_on(td, 24)
})

test_that("df gives a glm under CR1 and CR2 the naive-t and z tests of clubSandwich", {
  skip_if_not_installed("clubSandwich")
  d <- dfa_data()
  fit <- glm(yb ~ x1 + x2, family = binomial, data = d)
  cases <- list(
    list(v = "CR1", df = "clusters", test = "naive-t", d = 24),
    list(v = "CR1", df = Inf, test = "z", d = Inf),
    list(v = "CR2", df = "clusters", test = "naive-t", d = 24),
    list(v = "CR2", df = Inf, test = "z", d = Inf)
  )
  expect_length(cases, 4L)
  for (case in cases) {
    td <- dfa_rows(dfa_tidy(fit, vcov = case$v, cluster = d$cl, df = case$df))
    ct <- clubSandwich::coef_test(
      fit,
      vcov = case$v,
      cluster = d$cl,
      test = case$test
    )
    ci <- clubSandwich::conf_int(
      fit,
      vcov = case$v,
      cluster = d$cl,
      test = case$test
    )
    expect_identical(nrow(td), 3L)
    i <- match(names(stats::coef(fit)), td$term)
    expect_equal(td$std.error[i], ct$SE, tolerance = 1e-8)
    expect_equal(td$p.value[i], dfa_col(ct, "^p_"), tolerance = 1e-8)
    expect_equal(td$conf.low[i], ci$CI_L, tolerance = 1e-8)
    expect_equal(td$conf.high[i], ci$CI_U, tolerance = 1e-8)
    dfa_expect_on(td, case$d, label = case$test)
  }
})

test_that("df = \"residual\" tests a glm on its residual df", {
  skip_if_not_installed("lmtest")
  d <- dfa_data()
  fit <- glm(yb ~ x1 + x2 + f, family = binomial, data = d)
  td <- dfa_rows(dfa_tidy(fit, df = "residual"))
  ct <- lmtest::coeftest(fit, df = stats::df.residual(fit))
  ci <- lmtest::coefci(fit, df = stats::df.residual(fit))
  i <- match(rownames(ct), td$term)
  expect_equal(td$p.value[i], unname(ct[, 4L]), tolerance = 1e-10)
  expect_equal(td$conf.low[i], unname(ci[, 1L]), tolerance = 1e-10)
  dfa_expect_on(td, stats::df.residual(fit))
})

test_that("df = \"clusters\" takes G - 1 under a bootstrap by clusters", {
  d <- dfa_data()
  fit <- lm(y ~ x1 + x2, data = d)
  set.seed(1)
  td <- dfa_rows(dfa_tidy(
    fit,
    vcov = "bootstrap",
    cluster = d$cl,
    boot_n = 30L,
    df = "clusters"
  ))
  dfa_expect_on(td, 24)
  expect_equal(
    td$p.value,
    2 * stats::pt(-abs(td$estimate / td$std.error), 24),
    tolerance = 1e-10
  )
})

# ---- AME: marginaleffects::avg_slopes(df =) ------------------------------

dfa_me_key <- function(me) {
  lvl <- sub(" - .*$", "", me$contrast)
  is_fac <- !me$contrast %in% c("dY/dX", "1 - 0")
  ifelse(is_fac, paste0(me$term, lvl), me$term)
}

test_that("df tests the AME rows of a glm and an lm", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- dfa_data()
  cases <- list(
    glm_cr1 = list(
      fit = glm(yb ~ x1 + x2 + f, family = binomial, data = d),
      vcov = "CR1",
      V = function(f) clubSandwich::vcovCR(f, cluster = d$cl, type = "CR1"),
      df = 30
    ),
    lm_hc3 = list(
      fit = lm(y ~ x1 + x2 + f, data = d),
      vcov = "HC3",
      V = function(f) sandwich::vcovHC(f, type = "HC3"),
      df = "residual"
    )
  )
  for (nm in names(cases)) {
    cs <- cases[[nm]]
    dd <- if (identical(cs$df, "residual")) {
      stats::df.residual(cs$fit)
    } else {
      cs$df
    }
    a <- dfa_rows(
      dfa_tidy(
        cs$fit,
        vcov = cs$vcov,
        cluster = if (startsWith(cs$vcov, "CR")) d$cl,
        df = cs$df,
        show_columns = c("b", "ame", "ame_ci", "ame_p")
      ),
      "ame"
    )
    me <- marginaleffects::avg_slopes(
      cs$fit,
      vcov = as.matrix(cs$V(cs$fit)),
      newdata = d,
      df = dd
    )
    i <- match(dfa_me_key(me), a$term)
    expect_false(anyNA(i), label = nm)
    expect_equal(a$std.error[i], me$std.error, tolerance = 1e-8, label = nm)
    expect_equal(a$p.value[i], me$p.value, tolerance = 1e-8, label = nm)
    expect_equal(a$conf.low[i], me$conf.low, tolerance = 1e-8, label = nm)
    dfa_expect_on(a, dd, label = nm)
  }
})

# ---- Invariance: the row's own distribution changes nothing --------------

# `df` set to the distribution the rows already have: the same p and
# bounds, and the same body of the table.
dfa_same <- function(fit, value, ..., p_tol = 1e-10) {
  t0 <- suppressWarnings(table_regression(fit, ...))
  t1 <- suppressWarnings(table_regression(fit, df = value, ...))
  a <- as.data.frame(broom::tidy(t0))
  b <- as.data.frame(broom::tidy(t1))
  expect_identical(b$term, a$term)
  expect_equal(b$std.error, a$std.error, tolerance = 1e-12)
  d <- unique(dfa_df(dfa_rows(b, c("B", "ame"))$df))
  expect_length(d, 1L)
  same <- a$estimate_type %in%
    c("B", "beta", "ame") &
    is.finite(a$std.error) &
    dfa_df(a$df) %in% d
  # Every B row had that distribution already.
  b_rows <- a$estimate_type == "B" & is.finite(a$std.error)
  expect_gt(sum(b_rows), 0L)
  expect_true(all(same[b_rows]))
  # Asked for, the AME rows are there and compared too.
  if ("ame" %in% list(...)$show_columns) {
    expect_gt(sum(same & a$estimate_type == "ame"), 0L)
  }
  expect_equal(b$p.value[same], a$p.value[same], tolerance = p_tol)
  expect_equal(b$conf.low[same], a$conf.low[same], tolerance = 1e-10)
  expect_equal(b$conf.high[same], a$conf.high[same], tolerance = 1e-10)
  if (all(same[a$estimate_type %in% c("B", "ame")])) {
    # The cells of the body; the note, an attribute, says `df`.
    cells <- function(tb) {
      body <- structure(tb, class = "data.frame")
      lapply(seq_along(body), function(j) as.vector(body[[j]]))
    }
    expect_identical(cells(t1), cells(t0))
  }
}

test_that("df set to the default distribution of the rows changes nothing", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("MASS")
  skip_if_not_installed("AER")
  d <- dfa_data()
  fl <- lm(y ~ x1 + x2 + f, data = d)
  fg <- glm(yb ~ x1 + x2 + f, family = binomial, data = d)
  fn <- MASS::glm.nb(cnt ~ x1 + x2, data = d)
  fi <- AER::ivreg(yiv ~ xen + x2 | inst + x2, data = d)
  dfa_same(fl, "residual")
  dfa_same(fl, "residual", vcov = "HC3")
  dfa_same(fl, "clusters", vcov = "CR1S", cluster = d$cl)
  dfa_same(fg, Inf)
  dfa_same(fg, Inf, vcov = "HC1", exponentiate = TRUE)
  dfa_same(fn, Inf)
  dfa_same(fi, "clusters", vcov = "CR1S", cluster = d$cl)
  if (requireNamespace("marginaleffects", quietly = TRUE)) {
    dfa_same(fg, Inf, show_columns = c("b", "ame", "ame_p"))
    dfa_same(
      fl,
      "clusters",
      vcov = "CR1S",
      cluster = d$cl,
      show_columns = c("b", "ame", "ame_p")
    )
  }
})

# ---- Crossings -----------------------------------------------------------

test_that("an exponentiated row keeps its scale: logit and cloglog", {
  skip_if_not_installed("lmtest")
  skip_if_not_installed("clubSandwich")
  d <- dfa_data()
  for (link in c("logit", "cloglog")) {
    fit <- glm(yb ~ x1 + x2, family = binomial(link), data = d)
    V <- as.matrix(clubSandwich::vcovCR(fit, cluster = d$cl, type = "CR1"))
    td <- dfa_rows(dfa_tidy(
      fit,
      vcov = "CR1",
      cluster = d$cl,
      df = 30,
      exponentiate = TRUE
    ))
    ct <- lmtest::coeftest(fit, vcov. = V, df = 30)
    ci <- exp(lmtest::coefci(fit, vcov. = V, df = 30))
    i <- match(rownames(ct), td$term)
    expect_equal(
      td$estimate[i],
      unname(exp(stats::coef(fit))),
      label = link
    )
    expect_equal(
      td$p.value[i],
      unname(ct[, 4L]),
      tolerance = 1e-10,
      label = link
    )
    expect_equal(
      td$conf.low[i],
      unname(ci[, 1L]),
      tolerance = 1e-10,
      label = link
    )
    expect_equal(
      td$conf.high[i],
      unname(ci[, 2L]),
      tolerance = 1e-10,
      label = link
    )
    dfa_expect_on(td, 30, label = link)
  }
})

test_that("standardized coefficients take the df, refit and posthoc", {
  d <- dfa_data()
  fit <- lm(y ~ x1 + x2, data = d)
  for (st in c("refit", "posthoc")) {
    td <- dfa_tidy(fit, standardized = st, df = 30)
    beta <- dfa_rows(td, "beta")
    expect_gt(nrow(beta), 0L)
    dfa_expect_on(beta, 30, label = st)
    expect_equal(
      beta$p.value,
      2 * stats::pt(-abs(beta$estimate / beta$std.error), 30),
      tolerance = 1e-10,
      label = st
    )
  }
})

test_that("standardized rows under CR keep the SE and statistic of the default", {
  skip_if_not_installed("clubSandwich")
  d <- dfa_data()
  fits <- list(
    lm = lm(y ~ x1 + x2, data = d),
    glm = glm(yb ~ x1 + x2, family = binomial, data = d)
  )
  n_cases <- 0L
  for (nm in names(fits)) {
    for (v in c("CR1", "CR2")) {
      for (st in c("refit", "posthoc")) {
        lab <- paste(nm, v, st)
        ref <- dfa_rows(
          dfa_tidy(fits[[nm]], vcov = v, cluster = d$cl, standardized = st),
          "beta"
        )
        td <- dfa_rows(
          dfa_tidy(
            fits[[nm]],
            vcov = v,
            cluster = d$cl,
            standardized = st,
            df = 30
          ),
          "beta"
        )
        expect_gt(nrow(td), 0L)
        expect_identical(td$term, ref$term, label = lab)
        expect_equal(
          td$std.error,
          ref$std.error,
          tolerance = 1e-10,
          label = lab
        )
        expect_equal(
          td$statistic,
          ref$statistic,
          tolerance = 1e-10,
          label = lab
        )
        expect_equal(
          td$p.value,
          2 * stats::pt(-abs(td$statistic), 30),
          tolerance = 1e-10,
          label = lab
        )
        dfa_expect_on(td, 30, label = lab)
        n_cases <- n_cases + 1L
      }
    }
  }
  expect_identical(n_cases, 8L)
})

test_that("p_adjust and stars read the p-values of the df", {
  skip_if_not_installed("lmtest")
  d <- dfa_data()
  fit <- lm(y ~ x1 + x2, data = d)
  td <- dfa_rows(dfa_tidy(fit, df = 30, p_adjust = "holm"))
  ct <- lmtest::coeftest(fit, df = 30)
  slopes <- c("x1", "x2")
  expect_equal(
    td$p.value[match(slopes, td$term)],
    unname(stats::p.adjust(ct[slopes, 4L], "holm")),
    tolerance = 1e-10
  )
  # x1 is far from 0 on the normal, not on t(1).
  star_row <- function(df) {
    tb <- table_regression(fit, df = df, stars = TRUE)
    body <- structure(tb, class = "data.frame")
    hit <- grepl("x1", body[[1L]])
    expect_identical(sum(hit), 1L)
    paste(unlist(body[hit, ]), collapse = " ")
  }
  expect_match(star_row(Inf), "***", fixed = TRUE)
  expect_no_match(star_row(1), "*", fixed = TRUE)
})

test_that("nested tables keep their change tests", {
  d <- dfa_data()
  m1 <- lm(y ~ x1, data = d)
  m2 <- lm(y ~ x1 + x2, data = d)
  args <- list(
    list(m1, m2),
    nested = TRUE,
    show_fit_stats = c("nobs", "r2_change")
  )
  t0 <- do.call(table_regression, args)
  t1 <- do.call(table_regression, c(args, list(df = 30)))
  dfa_expect_on(dfa_rows(as.data.frame(broom::tidy(t1))), 30)
  s0 <- as_structured(t0)$body
  s1 <- as_structured(t1)$body
  keep <- !s0[[".row_role"]] %in% c("coef", "level")
  expect_gt(sum(keep), 0L)
  expect_identical(s1[keep, ], s0[keep, ])
})

test_that("a list gives each model its df, NULL its default", {
  d <- dfa_data()
  fa <- lm(y ~ x1, data = d)
  fb <- lm(y ~ x1 + x2, data = d)
  cols <- c("b", "se", "t", "df", "p")
  st <- table_regression(
    list(A = fa, B = fb),
    layout = "stacked",
    df = list(30, NULL),
    show_columns = cols
  )
  panels <- as_structured(st)
  expect_equal(
    unlist(lapply(unname(panels), function(p) {
      p$body$df[p$body[[".row_role"]] %in% "coef"]
    })),
    c(rep(30, 2L), rep(stats::df.residual(fb), 3L))
  )
  tb <- table_regression(list(fa, fb), df = list(30, NULL))
  expect_match(attr(tb, "note"), "t distribution with 30 df", fixed = TRUE)
  expect_error(
    table_regression(list(fa, fb), df = list(30)),
    class = "spicy_invalid_input"
  )
})

test_that("the screens hand df to each fit", {
  d <- dfa_data()
  uv <- suppressWarnings(table_regression_uv(
    d,
    outcome = y,
    predictors = c(x1, x2),
    df = "residual"
  ))
  note <- attr(uv, "note")
  expect_match(note, "198 residual df (set by the df argument)", fixed = TRUE)
  expect_match(note, "197 residual df (set by the df argument)", fixed = TRUE)
  oc <- suppressWarnings(table_regression_outcomes(
    d,
    outcomes = c(y, y2),
    exposure = x1,
    covariates = x2,
    df = Inf
  ))
  expect_match(
    attr(oc, "note"),
    "normal distribution (set by the df argument)",
    fixed = TRUE
  )
})

test_that("the long output carries the df", {
  d <- dfa_data()
  fit <- lm(y ~ x1 + x2, data = d)
  out <- as.data.frame(table_regression(fit, df = 30, output = "long"))
  on <- out$estimate_type %in% "B" & !out$is_reference
  expect_identical(out$term[on], c("(Intercept)", "x1", "x2"))
  expect_equal(out$df[on], rep(30, 3L))
  expect_identical(out$test_type[on], rep("t", 3L))
  expect_equal(
    out$p.value[on],
    2 * stats::pt(-abs(out$statistic[on]), 30),
    tolerance = 1e-12
  )
  expect_equal(
    out$conf.low[on],
    out$estimate[on] - stats::qt(0.975, 30) * out$std.error[on],
    tolerance = 1e-12
  )
})

test_that("a model whose df is set skips the Satterthwaite df of its AME", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- dfa_data()
  fit <- glm(yb ~ x1 + x2, family = binomial, data = d)
  # Were the contrast tested, it would fail and warn of a z fallback.
  local_mocked_bindings(
    linear_contrast = function(...) stop("synthetic failure"),
    .package = "clubSandwich"
  )
  # The mock is reached without `df`: the warning comes.
  expect_warning(
    table_regression(
      fit,
      vcov = "CR2",
      cluster = d$cl,
      show_columns = c("b", "ame", "ame_p")
    ),
    "synthetic failure",
    class = "spicy_fallback"
  )
  expect_no_warning(
    out <- table_regression(
      fit,
      vcov = "CR2",
      cluster = d$cl,
      show_columns = c("b", "ame", "ame_p"),
      df = 30
    )
  )
  dfa_expect_on(dfa_rows(as.data.frame(broom::tidy(out)), "ame"), 30)
})

test_that("a model whose df is set skips coef_test() for its B and beta rows", {
  skip_if_not_installed("clubSandwich")
  d <- dfa_data()
  real <- clubSandwich::coef_test
  n_calls <- 0L
  local_mocked_bindings(
    coef_test = function(...) {
      n_calls <<- n_calls + 1L
      real(...)
    },
    .package = "clubSandwich"
  )
  fits <- list(
    lm = lm(y ~ x1 + x2, data = d),
    glm = glm(yb ~ x1 + x2, family = binomial, data = d)
  )
  cases <- list(
    B = list(),
    refit = list(standardized = "refit"),
    posthoc = list(standardized = "posthoc")
  )
  n_cases <- 0L
  for (nm in names(fits)) {
    for (cs in names(cases)) {
      lab <- paste(nm, cs)
      run <- function(...) {
        args <- list(fits[[nm]], vcov = "CR2", cluster = d$cl)
        do.call(dfa_tidy, c(args, cases[[cs]], list(...)))
      }
      # The control: without `df` the mock is on the path.
      n_calls <- 0L
      run()
      expect_gte(n_calls, 1L, label = lab)
      n_calls <- 0L
      td <- run(df = 30)
      expect_identical(n_calls, 0L, label = lab)
      rows <- dfa_rows(td, if (cs == "B") "B" else "beta")
      expect_gt(nrow(rows), 0L)
      dfa_expect_on(rows, 30, label = lab)
      n_cases <- n_cases + 1L
    }
  }
  expect_identical(n_cases, 6L)
})

test_that("G is counted on the clusters of the estimation sample", {
  skip_if_not_installed("clubSandwich")
  d <- dfa_data()
  # Every row of cluster 3 has a missing predictor: 24 clusters remain.
  d$x2[d$cl == 3] <- NA
  fl <- lm(y ~ x1 + x2, data = d)
  fg <- glm(yb ~ x1 + x2, family = binomial, data = d)
  cl_used <- d$cl[!is.na(d$x2)]
  # A formula, and a vector of one value per row used (a bare name is
  # refused by table_regression()).
  cls <- list(~cl, cl_used)
  for (k in seq_along(cls)) {
    b0 <- dfa_rows(dfa_tidy(fl, vcov = "CR1S", cluster = cls[[k]]))
    b1 <- dfa_rows(dfa_tidy(
      fl,
      vcov = "CR1S",
      cluster = cls[[k]],
      df = "clusters"
    ))
    expect_equal(b0$df, rep(23, 3L))
    expect_equal(b1$df, rep(23, 3L))
    expect_equal(b1$p.value, b0$p.value, tolerance = 1e-12)
    g <- dfa_rows(dfa_tidy(
      fg,
      vcov = "CR1",
      cluster = cls[[k]],
      df = "clusters"
    ))
    ct <- clubSandwich::coef_test(
      fg,
      vcov = "CR1",
      cluster = cl_used,
      test = "naive-t"
    )
    expect_equal(g$df, rep(23, 3L))
    expect_equal(g$p.value, unname(dfa_col(ct, "^p_")), tolerance = 1e-8)
  }
})

# ---- The note -----------------------------------------------------------

test_that("the note says the distribution was set by df, in English and French", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- dfa_data()
  fl <- lm(y ~ x1 + x2, data = d)
  fg <- glm(yb ~ x1 + x2, family = binomial, data = d)
  withr::local_options(spicy.language = "en")
  note <- function(...) attr(suppressWarnings(table_regression(...)), "note")
  expect_match(
    note(fg, df = Inf),
    "P-values and CIs: normal distribution (set by the df argument).",
    fixed = TRUE
  )
  expect_match(
    note(fl, df = "residual"),
    "t distribution with 197 residual df (set by the df argument).",
    fixed = TRUE
  )
  expect_match(
    note(fg, vcov = "CR1", cluster = d$cl, df = "clusters"),
    "G\u00a0\u2212\u00a01\u00a0=\u00a024 df (set by the df argument).",
    fixed = TRUE
  )
  expect_match(
    note(fl, df = 12.5, decimal_mark = ","),
    "t distribution with 12,5 df",
    fixed = TRUE
  )
  # The CR1S label drops t(G - 1) once df is set.
  expect_match(
    note(fl, vcov = "CR1S", cluster = d$cl),
    "t(G\u22121)",
    fixed = TRUE
  )
  n_cr1s <- note(fl, vcov = "CR1S", cluster = d$cl, df = Inf)
  expect_no_match(n_cr1s, "t(G\u22121)", fixed = TRUE)
  expect_match(n_cr1s, "cluster-robust (CR1S), ", fixed = TRUE)
  # The Satterthwaite sentence of the AME goes with the default test.
  ame <- c("b", "ame", "ame_p")
  expect_match(
    note(fg, vcov = "CR2", cluster = d$cl, show_columns = ame),
    "delta-method contrast",
    fixed = TRUE
  )
  expect_no_match(
    note(fg, vcov = "CR2", cluster = d$cl, show_columns = ame, df = 30),
    "Satterthwaite",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    note(fg, df = Inf),
    "loi normale (fix\u00e9e par l'argument df).",
    fixed = TRUE
  )
  expect_match(
    note(fg, vcov = "CR1", cluster = d$cl, df = "clusters"),
    "G\u00a0\u2212\u00a01\u00a0=\u00a024 degr\u00e9s de libert\u00e9",
    fixed = TRUE
  )
})

# The whole note of four tables of several models, frozen in English and
# French: no sentence of the default test stands beside the one of `df`
# for the same model.
test_that("the note of several models under df, in English and French", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- dfa_data()
  fa <- lm(y ~ x1, data = d)
  fb <- lm(y ~ x1 + x2, data = d)
  fg <- glm(yb ~ x1 + x2, family = binomial, data = d)
  notes <- function() {
    note <- function(...) {
      cat(attr(suppressWarnings(table_regression(...)), "note"), "\n\n")
    }
    note(list(fa, fb), df = 30)
    note(list(fa, fb), df = list(30, NULL))
    note(list(fa, fb), df = list(Inf, "residual"))
    note(
      fg,
      vcov = "CR2",
      cluster = d$cl,
      show_columns = c("b", "ame", "ame_p"),
      df = Inf
    )
  }
  withr::local_options(spicy.language = "en")
  expect_snapshot(notes())
  withr::local_options(spicy.language = "fr")
  expect_snapshot(notes())
})

# ---- Blocks: the rows stashed in the frame ------------------------------

test_that("the rows of the blocks of a frame take the df", {
  d <- dfa_data()
  fit <- lm(y ~ x1 + x2, data = d)
  fr <- as_regression_frame_validated(fit)
  blk <- data.frame(
    term = c("t1", "t2", "ref"),
    label = c("t1", "t2", "ref"),
    estimate = c(0.5, -1, 0),
    std_error = c(0.2, 0.4, NA),
    statistic = c(2.5, -2.5, NA),
    p_value = 2 * stats::pnorm(-2.5) * c(1, 1, NA),
    ci_lower = NA_real_,
    ci_upper = NA_real_,
    is_ref = c(FALSE, FALSE, TRUE),
    stringsAsFactors = FALSE
  )
  fr$info$extras$thresholds <- blk
  fr$info$extras$component_blocks <- list(list(label = "Zero", coefs = blk))
  out <- .apply_df_to_frame(fr, 30, fit, "classical", NULL, NULL, 0.95)
  th <- out$info$extras$thresholds
  q <- stats::qt(0.975, 30)
  expect_equal(th$p_value[1:2], rep(2 * stats::pt(-2.5, 30), 2L))
  expect_equal(th$ci_lower[1:2], c(0.5, -1) - q * c(0.2, 0.4))
  expect_equal(th$df[1:2], c(30, 30))
  expect_true(is.na(th$p_value[3L]))
  cb <- out$info$extras$component_blocks[[1L]]
  expect_true(cb$df_set)
  # The block rows of the table read the df and the test of the block.
  rows <- .append_component_rows(out$coefs, list(cb), exponentiate = FALSE)
  comp <- rows[rows$is_component & !rows$is_ref, ]
  expect_equal(comp$df, c(30, 30))
  expect_identical(comp$test_type, c("t", "t"))
  # Without `df`, the block stays on z.
  rows0 <- .append_component_rows(
    fr$coefs,
    list(list(label = "Zero", coefs = blk)),
    exponentiate = FALSE
  )
  comp0 <- rows0[rows0$is_component & !rows0$is_ref, ]
  expect_identical(comp0$test_type, c("z", "z"))
  expect_true(all(out$info$extras$df_set$df == 30))
  expect_false(out$info$extras$use_ame_satterthwaite)
})

# ---- Lot (b): the other classes of the registry ---------------------------

# The fixture of each class whose B rows have one distribution by default,
# with the value of `df` that names it: set to it, `df` changes nothing.
dfa_invariant <- list(
  lmer = Inf,
  glmer = Inf,
  glmmTMB = Inf,
  glmmTMB_zi = Inf,
  gls = "residual",
  polr = Inf,
  clm = Inf,
  clm_scale = Inf,
  clmm = Inf,
  multinom = Inf,
  mblogit = Inf,
  mlogit = Inf,
  zeroinfl = Inf,
  hurdle = Inf,
  coxph = Inf,
  survreg = Inf,
  tobit = Inf,
  cph = Inf,
  lrm = Inf,
  flexsurvreg = Inf,
  betareg = Inf,
  rlm = Inf,
  geeglm = Inf,
  rq = "residual",
  nls = "residual",
  lm_robust = "residual",
  ols = "residual",
  rms_Glm = Inf,
  gam = "residual",
  gam_logit = Inf,
  feols_nofe = "residual",
  svyglm = "residual"
)

for (id in names(dfa_invariant)) {
  local({
    id <- id
    test_that(paste0("df set to the default of ", id, " changes nothing"), {
      skip_on_cran()
      fit <- .class_fixture(id)
      expect_true(.CLASS_FIXTURES[[id]]$class %in% .reg_df_classes())
      # geepack tests on chi-squared(1): the same law as z, whose p at
      # 1e-14 differs from pchisq() in the last digits.
      dfa_same(
        fit,
        dfa_invariant[[id]],
        p_tol = if (id == "geeglm") 1e-8 else 1e-10
      )
    })
  })
}

test_that("the invariance list covers the families of the registry", {
  expect_length(dfa_invariant, 32L)
  cls <- unique(vapply(
    .CLASS_FIXTURES[names(dfa_invariant)],
    `[[`,
    "",
    "class"
  ))
  expect_gte(length(cls), 25L)
})

# The oracle of each family: the p-value and the interval recomputed here
# from the estimate and the standard error of the fit, on the df asked for.
dfa_oracle <- function(td, b, se, d, exp_rows = FALSE, label = NULL) {
  i <- match(names(b), td$term)
  expect_false(anyNA(i), label = label)
  q <- if (is.finite(d)) stats::qt(0.975, d) else stats::qnorm(0.975)
  p <- if (is.finite(d)) {
    2 * stats::pt(-abs(b / se), d)
  } else {
    2 * stats::pnorm(-abs(b / se))
  }
  lo <- b - q * se
  hi <- b + q * se
  if (exp_rows) {
    lo <- exp(lo)
    hi <- exp(hi)
  }
  expect_equal(td$p.value[i], unname(p), tolerance = 1e-8, label = label)
  expect_equal(td$conf.low[i], unname(lo), tolerance = 1e-8, label = label)
  expect_equal(td$conf.high[i], unname(hi), tolerance = 1e-8, label = label)
  dfa_expect_on(td[i, , drop = FALSE], d, label = label)
}

test_that("mixed models: n - rank(X) under \"residual\", exponentiated rows", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  d <- dfa_data()
  fm <- suppressMessages(lme4::lmer(y ~ x1 + x2 + (1 | cl), data = d))
  b <- lme4::fixef(fm)
  se <- sqrt(diag(as.matrix(stats::vcov(fm))))
  names(se) <- names(b)
  # n - rank(X): 200 - 3, not the df.residual() of lme4.
  dfa_oracle(
    dfa_rows(dfa_tidy(fm, df = "residual")),
    b,
    se,
    197,
    label = "lmer"
  )
  fl <- nlme::lme(y ~ x1 + x2, random = ~ 1 | cl, data = d)
  b <- nlme::fixef(fl)
  se <- sqrt(diag(stats::vcov(fl)))
  dfa_oracle(dfa_rows(dfa_tidy(fl, df = "residual")), b, se, 197, label = "lme")
  # A glmer exponentiated by its frame: the bounds of the link scale.
  fg <- lme4::glmer(yb ~ x1 + x2 + (1 | cl), family = binomial, data = d)
  b <- lme4::fixef(fg)
  se <- sqrt(diag(as.matrix(stats::vcov(fg))))
  names(se) <- names(b)
  td <- dfa_rows(dfa_tidy(fg, df = 30, exponentiate = TRUE))
  expect_equal(td$estimate[match(names(b), td$term)], unname(exp(b)))
  dfa_oracle(td, b, se, 30, exp_rows = TRUE, label = "glmer exp")
  # Under a cluster-robust variance, G - 1.
  td <- dfa_rows(dfa_tidy(fm, vcov = "CR2", cluster = d$cl, df = "clusters"))
  dfa_expect_on(td, 24, label = "lmer CR2")
})

test_that("mixed models: ci_method is honored or refused under df", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("clubSandwich")
  d <- dfa_data()
  fm <- suppressMessages(lme4::lmer(y ~ x1 + x2 + (1 | cl), data = d))
  # Kenward-Roger is a value of `vcov`, and a mixed model has no profile
  # path: "wald" is its one ci_method, and takes df.
  td <- dfa_rows(dfa_tidy(fm, ci_method = "wald", df = Inf))
  dfa_expect_on(td, Inf, label = "wald")
  td <- dfa_rows(dfa_tidy(
    fm,
    ci_method = "wald",
    vcov = "CR1",
    cluster = d$cl,
    df = 30
  ))
  dfa_expect_on(td, 30, label = "wald under CR1")
  # "profile" is refused before `df` is read, with or without CR.
  for (v in c("classical", "CR1")) {
    expect_error(
      suppressWarnings(table_regression(
        fm,
        ci_method = "profile",
        vcov = v,
        cluster = if (v == "CR1") d$cl,
        df = Inf
      )),
      class = "spicy_invalid_input"
    )
  }
})

test_that("ordinal and count models: the rows of the blocks take the df", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("pscl")
  d <- dfa_data()
  d$ord <- cut(d$y, 3, labels = c("lo", "mid", "hi"), ordered_result = TRUE)
  fp <- MASS::polr(ord ~ x1 + x2, data = d, Hess = TRUE)
  cf <- stats::coef(summary(fp))
  td <- dfa_rows(dfa_tidy(fp, df = 30))
  # The slopes and the two cut-points, on the variance the table reads:
  # that of MASS, from a numerical Hessian, is 1e-8 away.
  b <- cf[, 1L]
  se <- sqrt(diag(.fit_vcov(fp)))[names(b)]
  expect_length(b, 4L)
  expect_equal(unname(se), unname(cf[, 2L]), tolerance = 1e-3)
  dfa_oracle(td, b, se, 30, label = "polr")
  d$zc <- ifelse(stats::runif(nrow(d)) < 0.3, 0L, d$cnt)
  fz <- pscl::zeroinfl(zc ~ x1 | x2, data = d)
  td <- dfa_rows(dfa_tidy(fz, df = 30))
  expect_gte(nrow(td), 4L)
  dfa_expect_on(td, 30, label = "zeroinfl, both parts")
})

test_that("survival models: exponentiated hazard ratios on the df", {
  skip_if_not_installed("survival")
  d <- dfa_data()
  d$time <- stats::rexp(nrow(d), exp(0.3 * d$x1))
  fc <- survival::coxph(survival::Surv(time, yb) ~ x1 + x2, data = d)
  b <- stats::coef(fc)
  se <- sqrt(diag(stats::vcov(fc)))
  td <- dfa_rows(dfa_tidy(fc, df = 30, exponentiate = TRUE))
  dfa_oracle(td, b, se, 30, exp_rows = TRUE, label = "coxph exp")
  td <- dfa_rows(dfa_tidy(fc, vcov = "CR0", cluster = d$cl, df = "clusters"))
  dfa_expect_on(td, 24, label = "coxph CR0")
})

test_that("rq, gam and geeglm: their residual df and their own clusters", {
  skip_if_not_installed("quantreg")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("geepack")
  d <- dfa_data()
  fq <- suppressWarnings(quantreg::rq(y ~ x1 + x2, data = d))
  cf <- suppressWarnings(summary(fq, se = "nid"))$coefficients
  td <- dfa_rows(dfa_tidy(fq, df = 30))
  dfa_oracle(td, cf[, 1L], cf[, 2L], 30, label = "rq")
  # gam: n less the edf of the model, the df.residual() of mgcv.
  fg <- mgcv::gam(y ~ x1 + s(x2), data = d)
  b <- stats::coef(fg)[c("(Intercept)", "x1")]
  se <- sqrt(diag(stats::vcov(fg)))[names(b)]
  dr <- stats::df.residual(fg)
  expect_false(dr == round(dr))
  td <- dfa_rows(dfa_tidy(fg, df = "residual"))
  dfa_oracle(td, b, se, dr, label = "gam")
  # geeglm: G - 1 on the ids of the fit, without `cluster`.
  d <- d[order(d$cl), ]
  fe <- geepack::geeglm(yb ~ x1 + x2, family = binomial, data = d, id = cl)
  cf <- summary(fe)$coefficients
  td <- dfa_rows(dfa_tidy(fe, df = "clusters"))
  b <- stats::setNames(cf[, 1L], rownames(cf))
  se <- stats::setNames(cf[, 2L], rownames(cf))
  dfa_oracle(td, b, se, 24, label = "geeglm")
})

test_that("estimatr: \"clusters\" takes G - 1 on the clusters of the fit", {
  skip_if_not_installed("estimatr")
  d <- dfa_data()
  fit <- estimatr::lm_robust(
    y ~ x1 + x2,
    data = d,
    clusters = cl,
    se_type = "stata"
  )
  td <- dfa_rows(dfa_tidy(fit, df = "clusters"))
  b <- stats::coef(fit)
  dfa_oracle(td, b, fit$std.error[names(b)], 24, label = "lm_robust")
  # Stata's se_type: estimatr itself tests on G - 1.
  expect_equal(unname(fit$df), rep(24, 3L))
  expect_error(
    table_regression(
      estimatr::lm_robust(y ~ x1 + x2, data = d),
      df = "clusters"
    ),
    class = "spicy_unsupported"
  )
})

test_that("fixest: \"clusters\" is the G - 1 of its own clustered test", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  d <- dfa_data()
  d$h <- rep(1:7, length.out = nrow(d))
  one <- fixest::feols(y ~ x1 + x2 | f, d, cluster = ~cl)
  two <- fixest::feols(y ~ x1 + x2 | f, d, cluster = ~ cl + h)
  # The default of a clustered fixest is t(G - 1), min(G) - 1 for two
  # ways: "clusters" changes nothing.
  dfa_same(one, "clusters")
  dfa_same(two, "clusters")
  dfa_expect_on(dfa_rows(dfa_tidy(one, df = "clusters")), 24)
  dfa_expect_on(dfa_rows(dfa_tidy(two, df = "clusters")), 6)
  # Not clustered: refused.
  expect_error(
    table_regression(fixest::feols(y ~ x1 + x2 | f, d), df = "clusters"),
    class = "spicy_unsupported"
  )
})

test_that("vcov and df both given as lists: each model its own", {
  skip_if_not_installed("clubSandwich")
  d <- dfa_data()
  fl <- lm(y ~ x1 + x2, data = d)
  fg <- glm(yb ~ x1 + x2, family = binomial, data = d)
  td <- dfa_tidy(
    list(fl, fg),
    vcov = list("CR1", "HC1"),
    cluster = d$cl,
    df = list("clusters", Inf)
  )
  td <- dfa_rows(td)
  expect_identical(nrow(td), 6L)
  dfa_expect_on(td[td$model_id == unique(td$model_id)[1L], ], 24, "lm CR1")
  dfa_expect_on(td[td$model_id == unique(td$model_id)[2L], ], Inf, "glm HC1")
  # The list is read model by model: "clusters" with HC1 is refused.
  expect_error(
    suppressWarnings(table_regression(
      list(fl, fg),
      vcov = list("CR1", "HC1"),
      cluster = d$cl,
      df = "clusters"
    )),
    class = "spicy_unsupported"
  )
})

test_that("a screen whose fits differ in df says so: G - 1 and residual df", {
  skip_if_not_installed("clubSandwich")
  d <- dfa_data()
  # Every row of cluster 3 misses x2: its fit has 24 clusters and 190
  # residual df, the fit of x1 25 clusters and 198 residual df.
  d$x2[d$cl == 3] <- NA
  note <- function(...) attr(suppressWarnings(table_regression_uv(...)), "note")
  withr::local_options(spicy.language = "en")
  n_res <- note(
    d,
    outcome = y,
    predictors = c(x1, x2),
    multivariable = FALSE,
    df = "residual"
  )
  expect_match(
    n_res,
    "t distribution with the residual df of each model (set by the df argument)",
    fixed = TRUE
  )
  n_cl <- note(
    d,
    outcome = yb,
    predictors = c(x1, x2),
    method = "glm",
    multivariable = FALSE,
    vcov = "CR1",
    cluster = d$cl,
    df = "clusters"
  )
  expect_match(n_cl, "G the number of clusters of each model", fixed = TRUE)
  # A fit of the screen whose class lacks the value is named.
  d$time <- stats::rexp(nrow(d), exp(0.3 * d$x1))
  expect_error(
    table_regression_uv(
      d,
      outcome = survival::Surv(time, yb),
      predictors = c(x1, x2),
      method = "coxph",
      df = "residual"
    ),
    "is not available for model 1 (class `coxph`)",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
})

test_that(".df_rows() leaves a frame without rows to test as it is", {
  rows <- data.frame(
    term = c("a", "ref"),
    estimate_type = "B",
    estimate = c(1, 0),
    std_error = c(NA, NA),
    is_ref = c(FALSE, TRUE),
    p_value = NA_real_,
    stringsAsFactors = FALSE
  )
  # No row has a standard error: nothing is tested, not even a df column
  # is added.
  expect_identical(.df_rows(rows, 30, 0.95), rows)
  expect_identical(.df_rows(rows[0L, ], 30, 0.95), rows[0L, ])
  # An intercept-only ordinal model: no coefficient row, its cut-points
  # alone take the df.
  skip_if_not_installed("MASS")
  d <- dfa_data()
  d$ord <- cut(d$y, 3, labels = c("lo", "mid", "hi"), ordered_result = TRUE)
  fp <- MASS::polr(ord ~ 1, data = d, Hess = TRUE)
  td <- dfa_rows(dfa_tidy(fp, df = 30))
  expect_identical(nrow(td), 2L)
  dfa_expect_on(td, 30, label = "polr ~ 1")
})

# The scope of the note: named when the table shows tests that `df` did
# not set, and only then.
test_that("the note names the scope of df beside the tests it leaves", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- dfa_data()
  note <- function(...) attr(suppressWarnings(table_regression(...)), "note")
  fl <- lm(y ~ x1 + x2 + f, data = d)
  fg <- mgcv::gam(y ~ x1 + s(x2), data = d)
  withr::local_options(spicy.language = "en")
  # Nothing else tested: no scope.
  expect_match(
    note(fl, df = 30),
    "P-values and CIs: t distribution",
    fixed = TRUE
  )
  # The smooth keeps its own test.
  expect_match(
    note(fg, df = "residual"),
    "P-values and CIs of the coefficients: t distribution",
    fixed = TRUE
  )
  # The intervals of the variance components, and the error terms of a
  # selection model, keep theirs.
  if (requireNamespace("lme4", quietly = TRUE)) {
    fm <- suppressMessages(lme4::lmer(y ~ x1 + (1 | cl), data = d))
    expect_match(
      note(fm, df = Inf),
      "P-values and CIs of the coefficients: normal distribution",
      fixed = TRUE
    )
  }
  if (requireNamespace("sampleSelection", quietly = TRUE)) {
    # Not decided by `x2` alone, which would leave no variance to test on.
    d$sel <- as.integer(d$x2 + d$y2 > 0.7)
    d$ysel <- ifelse(d$sel == 1L, d$y, NA)
    fs <- sampleSelection::selection(sel ~ x2, ysel ~ x1, data = d)
    expect_match(
      note(fs, df = 30),
      "P-values of the coefficients: t distribution with 30 df",
      fixed = TRUE
    )
  }
  # A partial F beside the coefficients and the AME.
  expect_match(
    note(fl, df = 30, show_columns = c("b", "p", "ame", "ame_p", "partial_f")),
    "P-values of the coefficients and AME: t distribution",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  nbsp <- intToUtf8(160L)
  expect_match(
    note(fg, df = "residual"),
    paste0("Valeurs", nbsp, "p et IC des coefficients", nbsp, ": loi t"),
    fixed = TRUE
  )
  expect_match(
    note(fl, df = 30, show_columns = c("b", "p", "ame", "ame_p", "partial_f")),
    paste0("Valeurs", nbsp, "p des coefficients et des AME", nbsp, ":"),
    fixed = TRUE
  )
})

# ---- Refusals ------------------------------------------------------------

test_that("df refuses what it cannot set", {
  skip_if_not_installed("survival")
  skip_if_not_installed("quantreg")
  d <- dfa_data()
  fl <- lm(y ~ x1 + x2, data = d)
  fg <- glm(yb ~ x1 + x2, family = binomial, data = d)
  d$time <- stats::rexp(nrow(d), exp(0.3 * d$x1))
  fc <- survival::coxph(survival::Surv(time, yb) ~ x1 + x2, data = d)
  fq <- suppressWarnings(quantreg::rq(y ~ x1 + x2, data = d))
  sat <- lm(y ~ x1 + x2, data = d[1:3, ])
  for (bad in list(
    "satterthwaite",
    "kenward-roger",
    0.5,
    -1,
    NA,
    c(1, 2),
    TRUE
  )) {
    expect_error(
      table_regression(fl, df = bad),
      class = "spicy_invalid_input"
    )
  }
  expect_error(
    table_regression(fl, df = "clusters"),
    class = "spicy_unsupported"
  )
  expect_error(
    # The warning that HC3 ignores `cluster` comes first.
    suppressWarnings(
      table_regression(fl, vcov = "HC3", cluster = d$cl, df = "clusters")
    ),
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression(fg, ci_method = "profile", df = Inf),
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression(fc, df = "residual"),
    class = "spicy_unsupported"
  )
  expect_error(
    suppressWarnings(table_regression(fq, vcov = "rank", df = 30)),
    class = "spicy_unsupported"
  )
  # The same fits take the values their cells list.
  expect_no_error(table_regression(fc, df = 30))
  expect_no_error(suppressWarnings(table_regression(fq, df = "residual")))
  expect_error(
    suppressWarnings(table_regression(sat, df = "residual")),
    class = "spicy_unsupported"
  )
  # A profile interval replaced by a Wald one under a robust variance
  # takes df.
  expect_no_error(suppressWarnings(
    table_regression(fg, ci_method = "profile", vcov = "HC1", df = Inf)
  ))
  expect_snapshot(error = TRUE, {
    table_regression(fl, df = "satterthwaite")
    table_regression(list(fl, fl), df = list(30))
    table_regression(fl, df = "clusters")
    table_regression(fg, ci_method = "profile", df = Inf)
    table_regression(
      fl,
      vcov = "bootstrap",
      ci_method = "boot_percentile",
      df = 30
    )
    table_regression(fc, df = "residual")
    table_regression(fq, vcov = "rank", df = 30)
    table_regression(sat, df = "residual")
  })
})
