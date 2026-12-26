# `vcov = "kenward-roger"` for lmer() fits (R/vcov_kenward_roger.R).
#
# References, computed when the tests run: lmerTest (`ddf =
# "Kenward-Roger"`), parameters and car, which call pbkrtest; the formulas
# of Kenward & Roger (1997) written out on dense matrices (kr_dense()) and
# glmmTMB::dof_KR(), whose code is not pbkrtest's.

KR <- "kenward-roger"

kr_skip <- function(...) {
  for (p in c("lme4", "pbkrtest", ...)) {
    skip_if_not_installed(p)
  }
}

# sleepstudy without every fourth row of the first twelve subjects, so
# that the subjects have 7 to 10 rows.
kr_sleep <- function() {
  d <- lme4::sleepstudy
  drop <- d$Subject %in%
    levels(d$Subject)[1:12] &
    seq_len(nrow(d)) %% 4 == 0
  d[!drop, ]
}

# Unbalanced, with a factor of three levels that interacts with another.
kr_data <- function() {
  withr::local_seed(20261224)
  n <- 140L
  d <- data.frame(
    g = factor(sample(16L, n, TRUE)),
    a = factor(sample(c("p", "q", "r"), n, TRUE, c(0.5, 0.3, 0.2))),
    b = factor(sample(c("u", "v"), n, TRUE, c(0.7, 0.3))),
    x = stats::rnorm(n)
  )
  d$y <- 0.4 *
    d$x +
    (d$a == "q") * d$x +
    stats::rnorm(16L)[d$g] +
    stats::rnorm(n)
  d
}

kr_tidy <- function(fit, ...) {
  as.data.frame(broom::tidy(table_regression(fit, vcov = KR, ...)))
}

kr_rows <- function(td, type = "B") {
  out <- td[td$estimate_type == type & !is.na(td$estimate), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# The adjusted variance and the df of each coefficient of a model with one
# grouping factor `g` and, with `x`, a random slope: Kenward & Roger
# (1997), for a covariance linear in its parameters. The df of one
# contrast is 2 / A, A the A1 = A2 of the article.
kr_dense <- function(fit, g, x = NULL) {
  X <- lme4::getME(fit, "X")
  same <- outer(g, g, "==") * 1
  vc <- lme4::VarCorr(fit)[[1L]]
  G <- list(same)
  gam <- vc[1L, 1L]
  if (!is.null(x)) {
    G <- c(G, list(same * outer(x, x, "+"), same * outer(x, x)))
    gam <- c(gam, vc[1L, 2L], vc[2L, 2L])
  }
  G <- c(G, list(diag(nrow(X))))
  gam <- c(gam, stats::sigma(fit)^2)
  Vi <- solve(Reduce(`+`, Map(`*`, gam, G)))
  Phi <- solve(t(X) %*% Vi %*% X)
  VG <- lapply(G, function(m) Vi %*% m)
  P <- lapply(VG, function(m) -t(X) %*% m %*% Vi %*% X)
  k <- length(G)
  Q <- function(i, j) t(X) %*% VG[[i]] %*% VG[[j]] %*% Vi %*% X
  info <- matrix(0, k, k)
  for (i in seq_len(k)) {
    for (j in seq_len(k)) {
      info[i, j] <- sum(VG[[i]] * t(VG[[j]])) -
        2 * sum(Phi * t(Q(i, j))) +
        sum((Phi %*% P[[i]]) * t(Phi %*% P[[j]]))
    }
  }
  W <- 2 * solve(info)
  adj <- matrix(0, ncol(X), ncol(X))
  for (i in seq_len(k)) {
    for (j in seq_len(k)) {
      adj <- adj + W[i, j] * (Q(i, j) - P[[i]] %*% Phi %*% P[[j]])
    }
  }
  A <- vapply(
    seq_len(ncol(X)),
    function(r) {
      u <- vapply(P, function(m) (Phi %*% m %*% Phi)[r, r], numeric(1))
      drop(u %*% W %*% u) / Phi[r, r]^2
    },
    numeric(1)
  )
  list(
    se = unname(sqrt(diag(Phi + 2 * Phi %*% adj %*% Phi))),
    df = 2 / A
  )
}

test_that("SE, df, t and p are those of lmerTest, the CIs those of parameters", {
  skip_on_cran()
  kr_skip("lmerTest", "parameters")
  d <- kr_data()
  s <- kr_sleep()
  fits <- list(
    intercept = lme4::lmer(Reaction ~ Days + (1 | Subject), s),
    slope = lme4::lmer(Reaction ~ Days + (Days | Subject), s),
    uncorrelated = lme4::lmer(Reaction ~ Days + (Days || Subject), s),
    factor = lme4::lmer(y ~ a + x + (1 | g), d),
    crossed = lme4::lmer(y ~ x + (1 | g) + (1 | b), d)
  )
  for (nm in names(fits)) {
    fit <- fits[[nm]]
    td <- kr_rows(kr_tidy(fit))
    ref <- stats::coef(summary(
      lmerTest::as_lmerModLmerTest(fit),
      ddf = "Kenward-Roger"
    ))
    expect_identical(td$term, rownames(ref), label = nm)
    for (col in list(
      c("estimate", "Estimate"),
      c("std.error", "Std. Error"),
      c("df", "df"),
      c("statistic", "t value"),
      c("p.value", "Pr(>|t|)")
    )) {
      expect_equal(
        td[[col[1L]]],
        unname(ref[, col[2L]]),
        tolerance = 1e-6,
        label = paste(nm, col[1L])
      )
    }
    ci <- as.data.frame(parameters::model_parameters(
      fit,
      ci_method = "kenward",
      effects = "fixed"
    ))
    expect_equal(td$conf.low, ci$CI_low, tolerance = 1e-6, label = nm)
    expect_equal(td$conf.high, ci$CI_high, tolerance = 1e-6, label = nm)
    expect_true(all(td$test_type == "t"), label = nm)
  }
})

test_that("SE and df are those of the formulas of Kenward and Roger", {
  skip_on_cran()
  kr_skip()
  s <- kr_sleep()
  cases <- list(
    list(lme4::lmer(Reaction ~ Days + (1 | Subject), s), NULL),
    list(lme4::lmer(Reaction ~ Days + (Days | Subject), s), s$Days)
  )
  for (case in cases) {
    td <- kr_rows(kr_tidy(case[[1L]]))
    ref <- kr_dense(case[[1L]], s$Subject, case[[2L]])
    expect_equal(td$std.error, ref$se, tolerance = 1e-6)
    expect_equal(td$df, ref$df, tolerance = 1e-5)
  }
})

test_that("glmmTMB gives the same SE and df for a random intercept", {
  skip_on_cran()
  kr_skip("glmmTMB")
  skip_if_not("dof_KR" %in% getNamespaceExports("glmmTMB"))
  s <- kr_sleep()
  td <- kr_rows(kr_tidy(lme4::lmer(Reaction ~ Days + (1 | Subject), s)))
  ref <- glmmTMB::dof_KR(glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject),
    s,
    REML = TRUE
  ))
  expect_equal(td$std.error, unname(attr(ref, "se")), tolerance = 1e-3)
  expect_equal(td$df, as.numeric(ref), tolerance = 1e-3)
})

test_that("balanced data keep the SE of the fit and its exact df", {
  skip_on_cran()
  kr_skip()
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  td <- kr_rows(kr_tidy(fit))
  # 18 subjects with the same ten days: 17 df, and no adjustment.
  expect_equal(td$df, c(17, 17), tolerance = 1e-4)
  expect_equal(td$std.error, c(6.8246, 1.5458), tolerance = 1e-4)
  expect_equal(td$conf.low[2L], 7.2059, tolerance = 1e-4)
})

test_that("a plain lmer and an lmerTest fit give the same table", {
  skip_on_cran()
  kr_skip("lmerTest")
  fit <- lme4::lmer(y ~ a * b + x + (1 | g), kr_data())
  cols <- c("b", "se", "ci", "df", "p", "partial_f")
  # No message on the normal distribution of a plain lmer fit.
  expect_no_message(plain <- kr_tidy(fit, show_columns = cols))
  test <- kr_tidy(lmerTest::as_lmerModLmerTest(fit), show_columns = cols)
  expect_gt(nrow(plain), 0L)
  expect_equal(plain, test, tolerance = 1e-10)
})

test_that("merDeriv's vcov() method does not change the table", {
  skip_on_cran()
  kr_skip("merDeriv")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), kr_sleep())
  loadNamespace("merDeriv")
  ref <- kr_dense(fit, kr_sleep()$Subject)
  expect_equal(kr_rows(kr_tidy(fit))$std.error, ref$se, tolerance = 1e-6)
})

test_that("`df` replaces the distribution and keeps the adjusted SE", {
  skip_on_cran()
  kr_skip()
  fit <- lme4::lmer(y ~ a + x + (1 | g), kr_data())
  base <- kr_rows(kr_tidy(fit))
  for (d in c(12, Inf)) {
    td <- kr_rows(kr_tidy(fit, df = d))
    expect_equal(td$std.error, base$std.error, tolerance = 1e-10)
    expect_equal(td$df, rep(d, nrow(td)))
    expect_equal(
      td$p.value,
      2 * stats::pt(-abs(td$estimate / td$std.error), d),
      tolerance = 1e-10
    )
  }
  # The F of a term keeps its own denominator df, and the note says so.
  tab <- table_regression(
    fit,
    vcov = KR,
    df = 12,
    show_columns = c("b", "p", "partial_f")
  )
  expect_match(
    attr(tab, "note"),
    "P-values of the coefficients: t distribution with 12 df",
    fixed = TRUE
  )
  expect_error(
    table_regression(fit, vcov = KR, df = "clusters"),
    class = "spicy_unsupported"
  )
})

test_that("each AME takes the df of its own contrast", {
  skip_on_cran()
  kr_skip("lmerTest", "marginaleffects")
  d <- kr_data()
  d$z <- d$x^2 + as.integer(d$g) / 10
  fit <- lme4::lmer(y ~ x * z + b + (1 | g), d)
  td <- kr_tidy(
    fit,
    show_columns = c("b", "ame", "ame_se", "ame_ci", "ame_p", "ame_df")
  )
  ame <- kr_rows(td, "ame")
  b <- lme4::fixef(fit)
  # The AME of a variable of `x * z`: its coefficient plus the interaction
  # at the mean of the other.
  L <- list(
    x = c(0, 1, 0, 0, mean(d$z)),
    z = c(0, 0, 1, 0, mean(d$x)),
    bv = c(0, 0, 0, 1, 0)
  )
  expect_identical(names(b), c("(Intercept)", "x", "z", "bv", "x:z"))
  expect_setequal(ame$term, names(L))
  lt <- lmerTest::as_lmerModLmerTest(fit)
  for (v in names(L)) {
    ref <- lmerTest::contest1D(lt, L[[v]], ddf = "Kenward-Roger")
    row <- ame[ame$term == v, ]
    expect_equal(row$estimate, sum(L[[v]] * b), tolerance = 1e-5, label = v)
    expect_equal(row$std.error, ref[["Std. Error"]], tolerance = 1e-4)
    expect_equal(row$df, ref$df, tolerance = 1e-4, label = v)
    expect_equal(row$p.value, ref[["Pr(>|t|)"]], tolerance = 1e-3, label = v)
  }
  # Under `df`, the AME takes it too.
  set <- kr_rows(kr_tidy(fit, df = 9, show_columns = c("b", "ame")), "ame")
  expect_equal(set$df, rep(9, 3))
})

test_that("partial_f is the F of car (Type II) and of lmerTest (Type III)", {
  skip_on_cran()
  kr_skip("car", "lmerTest")
  fit <- lme4::lmer(y ~ a * b + x + (1 | g), kr_data())
  first <- function(td) td[!duplicated(td$statistic), ]
  shown <- function(type) {
    first(kr_rows(
      kr_tidy(fit, partial_type = type, show_columns = c("b", "partial_f")),
      "partial_f"
    ))
  }
  ref2 <- as.data.frame(car::Anova(fit, type = 2, test.statistic = "F"))
  two <- shown(2)
  expect_identical(nrow(two), 4L)
  expect_equal(two$statistic, ref2$F, tolerance = 1e-6)
  expect_equal(two$df, ref2$Df)
  expect_equal(two$df.residual, ref2$Df.res, tolerance = 1e-6)
  expect_equal(two$p.value, ref2[["Pr(>F)"]], tolerance = 1e-6)
  expect_true(all(two$test_type == "F"))

  lt <- lmerTest::as_lmerModLmerTest(fit)
  ref3 <- as.data.frame(stats::anova(lt, type = 3, ddf = "Kenward-Roger"))
  three <- shown(3)
  expect_equal(three$statistic, ref3[["F value"]], tolerance = 1e-6)
  expect_equal(three$df.residual, ref3$DenDF, tolerance = 1e-6)
  expect_equal(three$p.value, ref3[["Pr(>F)"]], tolerance = 1e-6)

  # Without an interaction the Type II of lmerTest is that of car.
  add <- lme4::lmer(y ~ a + x + (1 | g), kr_data())
  ref <- as.data.frame(stats::anova(
    lmerTest::as_lmerModLmerTest(add),
    type = 2,
    ddf = "Kenward-Roger"
  ))
  td <- first(kr_rows(
    kr_tidy(add, show_columns = c("b", "partial_f")),
    "partial_f"
  ))
  expect_equal(td$statistic, ref[["F value"]], tolerance = 1e-6)
  expect_equal(td$df.residual, ref$DenDF, tolerance = 1e-6)
})

test_that("partial_chi2 is the Wald chi-square of the adjusted matrix", {
  skip_on_cran()
  kr_skip()
  fit <- lme4::lmer(y ~ a + x + (1 | g), kr_data())
  V <- as.matrix(pbkrtest::vcovAdj(fit))
  b <- lme4::fixef(fit)
  a <- grep("^a", names(b))
  td <- kr_tidy(fit, show_columns = c("b", "partial_chi2", "partial_f"))
  chi2 <- kr_rows(td, "partial_chi2")
  expect_equal(
    chi2$statistic[chi2$term == "aq"],
    drop(b[a] %*% solve(V[a, a], b[a])),
    tolerance = 1e-8
  )
  # Both tests, each with its rows.
  expect_identical(nrow(kr_rows(td, "partial_f")), nrow(chi2))
})

test_that("partial_p is the p of the F, but beside partial_chi2 alone", {
  skip_on_cran()
  kr_skip()
  fit <- lme4::lmer(y ~ a + x + (1 | g), kr_data())
  b <- lme4::fixef(fit)
  a <- grep("^a", names(b))
  L <- diag(length(b))
  f <- c(
    pbkrtest::KRmodcomp(fit, L[a, ])$test["Ftest", "p.value"],
    pbkrtest::KRmodcomp(fit, L[4L, , drop = FALSE])$test["Ftest", "p.value"]
  )
  V <- as.matrix(pbkrtest::vcovAdj(fit))
  chi2 <- stats::pchisq(
    c(drop(b[a] %*% solve(V[a, a], b[a])), b[[4L]]^2 / V[4L, 4L]),
    c(2, 1),
    lower.tail = FALSE
  )
  # The p-values of `a` and of `x`, read under their header, typed and
  # as printed.
  shows <- function(tokens, header, p, ...) {
    args <- list(fit, vcov = KR, show_columns = c("b", tokens), ...)
    df <- do.call(table_regression, c(args, output = "data.frame"))
    expect_identical(grep("^p", names(df), value = TRUE), header)
    expect_equal(
      unique(as.numeric(stats::na.omit(df[[header]]))),
      p,
      tolerance = 1e-6
    )
    body <- do.call(table_regression, args)
    printed <- setdiff(trimws(body[[header]]), c("", "\u2013"))
    expect_equal(
      as.numeric(sub("^<?[.]", "0.", unique(printed))),
      pmax(p, 0.001),
      tolerance = 0.01
    )
  }
  both <- c("partial_f", "partial_chi2", "partial_p")
  shows(both, "p (F)", f)
  shows(c("partial_chi2", "partial_f", "partial_p"), "p (F)", f)
  shows(c("partial_f", "partial_p"), "p (F)", f)
  shows("partial_p", "p (F)", f)
  shows(c("partial_chi2", "partial_p"), "p (\u03c7\u00b2)", chi2)

  # Its family under `p_adjust` is that of the F; the chi-squares, which
  # no p column shows, are adjusted apart.
  shows(both, "p (F)", stats::p.adjust(f, "holm"), p_adjust = "holm")
  adj <- table_regression(
    fit,
    vcov = KR,
    show_columns = c("b", both),
    p_adjust = "holm"
  )
  expect_match(
    attr(adj, "note"),
    "p (F): p-values adjusted for 2",
    fixed = TRUE
  )
  td <- as.data.frame(broom::tidy(adj))
  expect_equal(
    unique(kr_rows(td, "partial_chi2")$p.value),
    stats::p.adjust(chi2, "holm"),
    tolerance = 1e-6
  )
  # A renamed column is defined by the F alone.
  own <- table_regression(
    fit,
    vcov = KR,
    show_columns = c("b", both),
    column_labels = c(partial_p = "Global p")
  )
  note <- gsub("\u00a0", " ", attr(own, "note"))
  expect_match(note, "Global p = p-value of the partial F", fixed = TRUE)
  expect_no_match(note, "p-value of the partial Wald", fixed = TRUE)
})

test_that("a Kenward-Roger F that fails leaves its cell empty, with a warning", {
  skip_on_cran()
  kr_skip()
  fit <- lme4::lmer(y ~ a + x + (1 | g), kr_data())
  local_mocked_bindings(
    KRmodcomp = function(...) stop("no F"),
    .package = "pbkrtest"
  )
  expect_warning(
    td <- kr_tidy(fit, show_columns = c("b", "partial_f")),
    "The partial F of `a` in the model is not computed: its Kenward-Roger F",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(kr_rows(td, "partial_f")$term, "x")
})

test_that("the change test of a hierarchy is the F of KRmodcomp()", {
  skip_on_cran()
  kr_skip()
  d <- kr_data()
  small <- lme4::lmer(y ~ x + (1 | g), d)
  large <- lme4::lmer(y ~ x + a * b + (1 | g), d)
  ref <- pbkrtest::KRmodcomp(large, small)$test["Ftest", ]
  td <- table_regression(
    list(small, large),
    vcov = KR,
    nested = TRUE,
    output = "data.frame"
  )
  value <- function(row) {
    col <- grep("Model 2.*B$", names(td), value = TRUE)
    expect_length(col, 1L)
    as.numeric(td[[col]][td$label == row])
  }
  expect_equal(value("Wald F-change"), ref$stat, tolerance = 1e-6)
  expect_equal(value("p (change)"), ref$p.value, tolerance = 1e-6)
})

test_that("the standardized coefficients take the adjusted SE and the df", {
  skip_on_cran()
  kr_skip()
  fit <- lme4::lmer(y ~ x + b + (1 | g), kr_data())
  td <- kr_tidy(fit, standardized = "refit")
  b <- kr_rows(td)[-1L, ]
  beta <- kr_rows(td, "beta")[-1L, ]
  expect_identical(beta$term, b$term)
  expect_equal(beta$df, b$df, tolerance = 1e-10)
  expect_equal(beta$p.value, b$p.value, tolerance = 1e-4)
})

test_that("the note names the method, in English and in French", {
  skip_on_cran()
  kr_skip()
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), kr_sleep())
  note <- attr(table_regression(fit, vcov = KR), "note")
  expect_match(note, "Std. errors: Kenward-Roger adjusted.", fixed = TRUE)
  expect_match(
    note,
    "P-values and CIs: t distribution with Kenward-Roger df.",
    fixed = TRUE
  )
  expect_no_match(note, "pbkrtest", fixed = TRUE)
  # The F of the terms is named by its method too.
  f_note <- function() {
    tab <- table_regression(fit, vcov = KR, show_columns = c("b", "partial_f"))
    gsub("\u00a0", " ", attr(tab, "note"))
  }
  expect_match(
    f_note(),
    "F = partial F statistic, Kenward-Roger test (Type II)",
    fixed = TRUE
  )
  withr::with_options(list(spicy.language = "fr"), {
    expect_match(
      f_note(),
      "F = statistique F partielle, test de Kenward-Roger (type II)",
      fixed = TRUE
    )
  })
  # Beside the same fit under its own variance: each model by its method.
  both <- attr(
    suppressMessages(table_regression(
      list(fit, fit),
      vcov = list("classical", KR)
    )),
    "note"
  )
  expect_match(
    both,
    "Model 1: classical (model-based), Model 2: Kenward-Roger adjusted.",
    fixed = TRUE
  )
  expect_match(
    both,
    "Model 2: p-values: t distribution with Kenward-Roger df.",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  fr <- gsub(
    "[\u00a0\u202f]",
    " ",
    attr(table_regression(fit, vcov = KR), "note")
  )
  expect_match(fr, "ajust\u00e9es selon Kenward-Roger", fixed = TRUE)
  expect_match(
    fr,
    "loi t aux degr\u00e9s de libert\u00e9 de Kenward-Roger",
    fixed = TRUE
  )
})

test_that("a fit pbkrtest would compute as another model is refused", {
  skip_on_cran()
  kr_skip()
  d <- kr_data()
  refused <- function(fit, why) {
    err <- expect_error(
      table_regression(fit, vcov = KR),
      class = "spicy_unsupported_vcov"
    )
    expect_match(conditionMessage(err), why, fixed = TRUE)
    # The frame refuses it too, without the gate.
    expect_error(.kr_vcov(fit), class = "spicy_unsupported_vcov")
    expect_false(KR %in% .robust_vcov_support(fit))
  }
  refused(
    lme4::lmer(y ~ x + (1 | g), d, REML = FALSE),
    "Refit with `REML = TRUE`"
  )
  refused(
    lme4::lmer(y ~ x + (1 | g), d, weights = rep(2, nrow(d))),
    "leaves out the prior weights"
  )
  # Weights of 1 are no weights.
  one <- lme4::lmer(y ~ x + (1 | g), d, weights = rep(1, nrow(d)))
  none <- lme4::lmer(y ~ x + (1 | g), d)
  expect_equal(
    kr_rows(kr_tidy(one))$df,
    kr_rows(kr_tidy(none))$df,
    tolerance = 1e-6
  )
  # An unknown value cites the value the class takes, with its condition.
  expect_error(
    table_regression(
      lme4::lmer(y ~ x + (1 | g), d, REML = FALSE),
      vcov = "kr"
    ),
    "Its class also supports kenward-roger (no kenward-roger for a fit by ML",
    fixed = TRUE
  )
})

test_that("a structured covariance of lme4 is refused", {
  skip_on_cran()
  kr_skip()
  skip_if_not_installed("lme4", "2.0")
  s <- kr_sleep()
  fit <- lme4::lmer(Reaction ~ Days + diag(Days | Subject), s)
  expect_error(
    table_regression(fit, vcov = KR),
    "takes the covariance of each random term as unstructured",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
})

test_that("the other classes and pooled fits refuse the value", {
  skip_on_cran()
  kr_skip("glmmTMB", "nlme", "mmrm", "mice", "quantreg")
  s <- kr_sleep()
  s$long <- as.integer(s$Reaction > 300)
  s$day <- factor(s$Days)
  fits <- list(
    stats::lm(Reaction ~ Days, s),
    lme4::glmer(long ~ Days + (1 | Subject), s, family = stats::binomial),
    glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), s, REML = TRUE),
    nlme::lme(Reaction ~ Days, random = ~ 1 | Subject, data = s),
    quantreg::rq(Reaction ~ Days, data = s)
  )
  for (fit in fits) {
    expect_error(
      table_regression(fit, vcov = KR),
      "The Kenward-Roger method is available for the linear mixed models",
      fixed = TRUE,
      class = "spicy_unsupported_vcov"
    )
  }
  expect_error(
    compute_model_vcov(fits[[1L]], KR),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(
      mmrm::mmrm(Reaction ~ Days + cs(day | Subject), s),
      vcov = KR
    ),
    "Refit the model: `method = \"Kenward-Roger\"` gives",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(
      pool_fits(quote(lme4::lmer(y ~ x + g + (1 | id)))),
      vcov = KR
    ),
    "The Kenward-Roger variance is not pooled.",
    fixed = TRUE
  )
})

test_that("a missing pbkrtest and a failed computation are said", {
  skip_on_cran()
  kr_skip()
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), kr_sleep())
  local({
    local_mocked_bindings(
      spicy_pkg_available = function(pkg) !identical(pkg, "pbkrtest"),
      .package = "spicy"
    )
    expect_error(
      table_regression(fit, vcov = KR),
      "`vcov = \"kenward-roger\"` requires the 'pbkrtest' package.",
      fixed = TRUE,
      class = "spicy_missing_pkg"
    )
  })
  local_mocked_bindings(
    vcovAdj = function(...) stop("no inverse"),
    .package = "pbkrtest"
  )
  expect_error(
    table_regression(fit, vcov = KR),
    "pbkrtest::vcovAdj() failed: no inverse",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
})
