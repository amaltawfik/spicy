# clm fits on imputed data sets (R/regression_pool.R): the location
# coefficients, the cut-points, the non-proportional and the scale effects.

skip_pool <- function(...) {
  skip_on_cran()
  for (p in c("mice", "broom", "ordinal", ...)) {
    skip_if_not_installed(p)
  }
}

# The data sets of pool_sets(), with an outcome of four levels.
four_levels <- function(m = 5L) {
  lapply(pool_sets(m), function(d) {
    transform(d, o4 = cut(y, c(-Inf, -1, 0, 1, Inf), labels = 1:4))
  })
}

# Rubin (1987) from one row per data set.
rubin <- function(q, se) {
  m <- nrow(q)
  within <- colMeans(se^2)
  extra <- (1 + 1 / m) * apply(q, 2L, stats::var)
  list(
    estimate = unname(colMeans(q)),
    std.error = unname(sqrt(within + extra)),
    df = unname((m - 1) * (1 + within / extra)^2)
  )
}

# D1 of the hypothesis `L` on the coefficients of the fits.
d1 <- function(fits, L) {
  m <- length(fits$analyses)
  k <- nrow(L)
  q <- L %*% vapply(fits$analyses, stats::coef, numeric(ncol(L)))
  U <- L %*% (Reduce(`+`, lapply(fits$analyses, stats::vcov)) / m) %*% t(L)
  r <- (1 + 1 / m) * sum(diag(stats::cov(t(q)) %*% solve(U))) / k
  b <- rowMeans(q)
  t <- k * (m - 1)
  list(
    f = drop(b %*% solve(U, b)) / (k * (1 + r)),
    # One coefficient has the df of Rubin (1987).
    df = if (k == 1L) {
      (m - 1) * (1 + 1 / r)^2
    } else {
      4 + (t - 4) * (1 + (1 - 2 / t) / r)^2
    }
  )
}

term_f <- function(...) {
  td <- as.data.frame(broom::tidy(table_regression(
    ...,
    show_columns = c("b", "partial_f")
  )))
  td[td$estimate_type %in% "partial_f", ]
}

change <- function(small, large, ...) {
  tab <- table_regression(list(small, large), nested = TRUE, ...)
  as.data.frame(broom::glance(tab))[2L, ]
}

test_that("a clm on data imputed by mice matches mice::pool()", {
  skip_pool()
  d <- pool_sets(1L)[[1L]][c("x", "g", "w", "y")]
  withr::with_seed(3, {
    d$x[sample(240L, 50L)] <- NA
    d$g[sample(240L, 40L)] <- NA
  })
  d$o <- cut(d$y, c(-Inf, -1, 1, Inf), labels = c("low", "mid", "high"))
  d$o4 <- cut(d$y, c(-Inf, -1, 0, 1, Inf), labels = 1:4)
  from <- mice::make.predictorMatrix(d)
  from[, c("o", "o4")] <- 0
  imp <- mice::mice(
    d,
    m = 5L,
    seed = 27,
    print = FALSE,
    predictorMatrix = from
  )
  fits <- list(
    with(imp, ordinal::clm(o ~ x + g)),
    with(imp, ordinal::clm(o ~ x + g, link = "cloglog")),
    with(imp, ordinal::clm(o ~ x, nominal = ~g, scale = ~w, link = "probit")),
    with(imp, ordinal::clm(o4 ~ x + g, threshold = "symmetric")),
    with(imp, ordinal::clm(o4 ~ x, nominal = ~g, threshold = "equidistant"))
  )
  for (i in seq_along(fits)) {
    ref <- mice::pool(fits[[i]])$pooled
    ref$term <- sub(".(Intercept)", "", ref$term, fixed = TRUE)
    # The sign of the table: the opposite of that of the nominal effects.
    ref$estimate <- ref$estimate * ifelse(grepl("[.]g[bc]$", ref$term), -1, 1)
    for (df in list(NULL, "residual")) {
      got <- pool_rows(table_regression(fits[[i]], df = df))
      got$term <- sub("^scale_", "", got$term)
      expect_setequal(got$term, ref$term)
      r <- ref[match(got$term, ref$term), ]
      expect_equal(got$estimate, r$estimate, tolerance = 1e-10, info = i)
      expect_equal(got$std.error, sqrt(r$t), tolerance = 1e-10, info = i)
      expect_equal(got$riv, r$riv, tolerance = 1e-8, info = i)
      expect_equal(got$lambda, r$lambda, tolerance = 1e-8, info = i)
      # Rubin (1987) for a test on z, Barnard and Rubin (1999) from the
      # residual df of mice.
      rule <- if (is.null(df)) 4 / r$lambda^2 else r$df
      expect_equal(got$df, rule, tolerance = 1e-8, info = i)
      if (is.null(df)) {
        expect_equal(
          got$fmi,
          (r$riv + 2 / (got$df + 3)) / (r$riv + 1),
          tolerance = 1e-8,
          info = i
        )
      }
    }
  }
})

test_that("one coefficient of a pooled clm, written out", {
  skip_pool()
  fits <- pool_fits(pool_calls()$clm)
  b <- vapply(fits$analyses, function(f) f$beta[["gb"]], 1)
  v <- vapply(fits$analyses, function(f) stats::vcov(f)["gb", "gb"], 1)
  estimate <- (b[1] + b[2] + b[3] + b[4] + b[5]) / 5
  within <- (v[1] + v[2] + v[3] + v[4] + v[5]) / 5
  between <- sum((b - estimate)^2) / 4
  total <- within + (1 + 1 / 5) * between
  row <- pool_rows(table_regression(fits))
  row <- row[row$term == "gb", ]
  expect_equal(row$estimate, estimate, tolerance = 1e-10)
  expect_equal(row$std.error, sqrt(total), tolerance = 1e-10)
  expect_equal(row$df, 4 * (total / (1.2 * between))^2, tolerance = 1e-8)
  or <- pool_rows(table_regression(fits, exponentiate = TRUE))
  or <- or[or$term == "gb", ]
  half <- stats::qt(0.975, row$df) * sqrt(total)
  expect_equal(or$estimate, exp(estimate), tolerance = 1e-10)
  expect_equal(or$conf.low, exp(estimate - half), tolerance = 1e-8)
  expect_equal(or$conf.high, exp(estimate + half), tolerance = 1e-8)
})

test_that("a pooled clm agrees with the pooled polr, beside it too", {
  skip_pool("MASS")
  sets <- pool_sets()
  links <- c(logit = "logistic", probit = "probit", cloglog = "cloglog")
  for (l in names(links)) {
    a <- pool_fits(bquote(ordinal::clm(o ~ x + g, link = .(l))), sets)
    b <- pool_fits(
      bquote(MASS::polr(o ~ x + g, method = .(links[[l]]), Hess = TRUE)),
      sets
    )
    rows <- pool_rows(table_regression(list(clm = a, polr = b)))
    one <- rows[rows$model_id == "clm", ]
    two <- rows[rows$model_id == "polr", ]
    expect_identical(one$term, two$term)
    expect_equal(nrow(one), 5L)
    # Two optimizers: 3e-5 apart at most on Windows.
    expect_true(all(abs(one$estimate - two$estimate) < 1e-3), info = l)
    expect_true(all(abs(one$std.error / two$std.error - 1) < 1e-3), info = l)
  }
})

test_that("the effects of nominal and of scale are pooled, each on its rows", {
  skip_pool()
  # `x` in both formulas: mice::pool() averages the two under one name.
  fits <- pool_fits(quote(
    ordinal::clm(o ~ x + g, nominal = ~w, scale = ~ x + g)
  ))
  tab <- table_regression(fits)
  rows <- pool_rows(tab)
  sm <- lapply(fits$analyses, function(f) stats::coef(summary(f)))
  get <- function(col, i) {
    t(vapply(sm, function(s) s[i, col], numeric(length(i))))
  }
  want <- list(
    location = list(c("x", "gb", "gc"), 5:7, 1),
    nominal = list(c("low|mid.w", "mid|high.w"), 3:4, -1),
    scale = list(c("scale_x", "scale_gb", "scale_gc"), 8:10, 1),
    thresholds = list(c("low|mid", "mid|high"), 1:2, 1)
  )
  expect_setequal(rows$term, unlist(lapply(want, `[[`, 1L)))
  for (part in names(want)) {
    w <- want[[part]]
    ref <- rubin(w[[3L]] * get("Estimate", w[[2L]]), get("Std. Error", w[[2L]]))
    got <- rows[match(w[[1L]], rows$term), ]
    for (col in names(ref)) {
      expect_equal(got[[col]], ref[[col]], tolerance = 1e-8, info = part)
    }
    expect_false(anyNA(got$fmi), info = part)
  }
  # The ratios are those of the pooled coefficients, the scale effects and
  # the cut-points stay.
  or <- pool_rows(table_regression(fits, exponentiate = TRUE))
  or <- or[match(rows$term, or$term), ]
  ratio <- rows$term %in% c(want$location[[1L]], want$nominal[[1L]])
  expect_equal(or$estimate[ratio], exp(rows$estimate[ratio]))
  expect_equal(or$estimate[!ratio], rows$estimate[!ratio])
  note <- attr(tab, "note")
  for (text in c(
    "Non-proportional effects have the sign of the other coefficients",
    "Estimates pooled over 5 imputed data sets (Rubin's rules).",
    "Scale effects: covariate effects on the log standard deviation"
  )) {
    expect_match(note, text, fixed = TRUE)
  }
  expect_no_match(as.data.frame(tab)$variable, "mcfadden|aic")
})

test_that("the title and the note follow what is free at each cut-point", {
  skip_pool()
  sets <- four_levels(3L)
  title <- function(fits) attr(table_regression(fits), "title")
  po <- pool_fits(quote(ordinal::clm(o4 ~ x + g)), sets)
  some <- pool_fits(quote(ordinal::clm(o4 ~ x, nominal = ~g)), sets)
  all <- pool_fits(quote(ordinal::clm(o4 ~ 1, nominal = ~g)), sets)
  expect_match(title(po), "(proportional odds)", fixed = TRUE)
  expect_match(title(some), "(partial proportional odds)", fixed = TRUE)
  expect_match(title(all), "(non-proportional odds)", fixed = TRUE)
  spaced <- pool_fits(
    quote(ordinal::clm(o4 ~ x, nominal = ~g, threshold = "equidistant")),
    sets
  )
  expect_match(
    attr(table_regression(spaced), "note"),
    "lowers a threshold or narrows a spacing",
    fixed = TRUE
  )
  expect_error(
    table_regression(po, ci_method = "profile"),
    "Rubin's rules give an interval from the pooled standard error",
    class = "spicy_unsupported"
  )
  # The cut-points alone.
  rows <- pool_rows(table_regression(
    pool_fits(quote(ordinal::clm(o4 ~ 1)), sets)
  ))
  expect_equal(nrow(rows), 3L)
})

test_that("data sets that agree give the table of one clm", {
  skip_pool("sandwich")
  d <- four_levels(1L)[[1L]]
  same <- rep(list(d), 3L)
  calls <- list(
    quote(ordinal::clm(o4 ~ x, nominal = ~g, scale = ~w)),
    quote(ordinal::clm(o4 ~ x + g, threshold = "symmetric2", link = "loglog"))
  )
  for (cl in calls) {
    a <- table_regression(pool_fits(cl, same), show_fit_stats = "nobs")
    b <- table_regression(eval(cl, d, globalenv()), show_fit_stats = "nobs")
    expect_equal(as.data.frame(a), as.data.frame(b), ignore_attr = TRUE)
  }
  # The Wald change test of the cluster-robust table.
  small <- quote(ordinal::clm(o4 ~ x))
  large <- quote(ordinal::clm(o4 ~ x + g))
  got <- change(
    pool_fits(small, same),
    pool_fits(large, same),
    vcov = "CR1",
    cluster = d$id
  )
  ref <- change(
    eval(small, d, globalenv()),
    eval(large, d, globalenv()),
    vcov = "CR1",
    cluster = d$id
  )
  cols <- c("wald.chisq.change", "wald.df1.change", "p.value.change")
  expect_equal(got[cols], ref[cols], tolerance = 1e-8)
  expect_false(anyNA(got[cols]))
})

test_that("the location terms of a pooled clm are tested by D1", {
  skip_pool()
  sets <- pool_sets()
  on <- function(at, p) diag(p)[at, , drop = FALSE]
  fits <- pool_fits(quote(ordinal::clm(o ~ x + g, scale = ~x)), sets)
  got <- term_f(fits)
  ref <- d1(fits, on(4:5, 6L))
  expect_equal(got$statistic[got$term == "gb"], ref$f, tolerance = 1e-8)
  expect_equal(got$df.residual[got$term == "gb"], ref$df, tolerance = 1e-8)
  # Type III: the own coefficients of a term under sum-to-zero contrasts.
  type3 <- pool_fits(quote(ordinal::clm(o ~ w * g)), sets)
  summed <- pool_fits(
    quote(ordinal::clm(o ~ w * g, contrasts = list(g = "contr.sum"))),
    sets
  )
  expect_warning(
    got <- term_f(type3, partial_type = "III"),
    "tested where the covariate is 0",
    class = "spicy_caveat"
  )
  # Two fits of one model.
  for (at in list(3L, 4:5, 6:7)) {
    ref <- d1(summed, on(at, 7L))
    if (length(at) > 1L) {
      row <- got[got$term == c("gb", "w:gb")[(at[1L] > 4L) + 1L], ]
      expect_equal(row$statistic, ref$f, tolerance = 1e-4)
    } else {
      expect_equal(got$statistic[got$term == "w"], ref$f, tolerance = 1e-4)
    }
  }
  # An ordinary clm keeps its refusal.
  expect_error(
    table_regression(
      fits$analyses[[1L]],
      show_columns = c("b", "partial_f")
    ),
    class = "spicy_invalid_input"
  )
})

test_that("a term free at each cut-point has no D1, and the warning says why", {
  skip_pool()
  sets <- pool_sets(3L)
  fits <- pool_fits(
    quote(ordinal::clm(o ~ x + w + g, nominal = ~ x:w)),
    sets
  )
  w <- capture_warnings(got <- term_f(fits))
  expect_length(w, 3L)
  for (term in c("x:w", "x", "w")) {
    expect_match(
      w,
      sprintf(
        "The partial F of `%s` in the model is not computed: its effect is not the same at every cut-point.",
        term
      ),
      fixed = TRUE,
      all = FALSE
    )
  }
  expect_setequal(got$term, c("gb", "gc"))
})

test_that("nested clm are compared on what the second adds or frees", {
  skip_pool()
  sets <- four_levels()
  fit <- function(cl) pool_fits(cl, sets)
  expect_change <- function(small, large, L, ...) {
    got <- change(small, large, ...)
    ref <- d1(large, L)
    expect_equal(got$wald.F.change, ref$f, tolerance = 1e-8)
    expect_equal(got$wald.df1.change, nrow(L))
    expect_equal(got$wald.df2.change, ref$df, tolerance = 1e-8)
  }
  base <- fit(quote(ordinal::clm(o4 ~ x)))
  expect_change(base, fit(quote(ordinal::clm(o4 ~ x + g))), diag(6)[5:6, ])
  # A scale effect of a predictor of the location part.
  expect_change(
    base,
    fit(quote(ordinal::clm(o4 ~ x, scale = ~ x + w))),
    diag(6)[5:6, ],
    show_thresholds = FALSE
  )
  expect_change(
    base,
    fit(quote(ordinal::clm(o4 ~ x, nominal = ~w))),
    diag(7)[4:6, ]
  )
  # `g` moved to `nominal`: the same effect at the three cut-points. An
  # effect left in both formulas is that model.
  both <- fit(quote(ordinal::clm(o4 ~ x + g)))
  equal <- rbind(c(1, -1, 0), c(0, 1, -1))
  zero <- matrix(0, 2L, 3L)
  L <- rbind(
    cbind(zero, equal, zero, 0),
    cbind(zero, zero, equal, 0)
  )
  free <- fit(quote(ordinal::clm(o4 ~ x, nominal = ~g)))
  expect_change(both, free, L)
  expect_equal(
    change(
      both,
      fit(quote(ordinal::clm(o4 ~ x + g, nominal = ~g)))
    )$wald.F.change,
    change(both, free)$wald.F.change,
    tolerance = 1e-6
  )
  # Equidistant cut-points: the same effect is one on the first alone.
  expect_change(
    fit(quote(ordinal::clm(o4 ~ x + w, threshold = "equidistant"))),
    fit(quote(ordinal::clm(o4 ~ x, nominal = ~w, threshold = "equidistant"))),
    t(diag(5)[4L, ])
  )
})

test_that("clm that are not nested have no change test, with the reason", {
  skip_pool()
  sets <- four_levels(3L)
  fit <- function(cl) pool_fits(cl, sets)
  refuse <- function(a, b, why) {
    err <- expect_error(
      table_regression(
        list(fit(a), fit(b)),
        nested = TRUE,
        show_fit_stats = c("nobs", "p_change")
      ),
      class = "spicy_invalid_input"
    )
    expect_match(conditionMessage(err), why, fixed = TRUE)
  }
  refuse(
    quote(ordinal::clm(o4 ~ x)),
    quote(ordinal::clm(o4 ~ x + g, link = "probit")),
    "differ by their class, family or link"
  )
  refuse(
    quote(ordinal::clm(o4 ~ x, threshold = "equidistant")),
    quote(ordinal::clm(o4 ~ x + g)),
    "differ by their threshold structure"
  )
  expect_warning(
    refuse(
      quote(ordinal::clm(o4 ~ x, scale = ~x)),
      quote(ordinal::clm(o4 ~ x + g)),
      "lacks the coefficient(s) `x (scale)`"
    ),
    "does not contain the term(s) `x` of `scale =`",
    fixed = TRUE
  )
  # The thresholds of "symmetric2" cannot all shift.
  sets <- lapply(sets, transform, o4 = cut(y, c(-Inf, -1:2, Inf)))
  expect_warning(
    refuse(
      quote(ordinal::clm(o4 ~ x + w, threshold = "symmetric2")),
      quote(ordinal::clm(o4 ~ x, nominal = ~w, threshold = "symmetric2")),
      "lacks the coefficient(s) `w`"
    ),
    "does not contain the term(s) `w`",
    fixed = TRUE
  )
})

test_that("the AME of a clm with nominal or scale effects are pooled", {
  skip_pool("marginaleffects")
  sets <- pool_sets(3L)
  calls <- list(
    quote(ordinal::clm(o ~ x + g)),
    quote(ordinal::clm(o ~ x, nominal = ~w, scale = ~g)),
    quote(ordinal::clm(o ~ 1, nominal = ~w))
  )
  on <- list(c("x", "g"), c("x", "w", "g"), "w")
  for (i in seq_along(calls)) {
    # with() leaves no `data` in the call of the fits.
    expect_no_warning(
      tab <- table_regression(
        pool_fits(calls[[i]], sets),
        show_columns = c("b", "ame", "ame_se")
      )
    )
    td <- as.data.frame(broom::tidy(tab))
    rows <- td[td$estimate_type == "ame" & !is.na(td$estimate), ]
    by_fit <- lapply(sets, function(d) {
      cl <- calls[[i]]
      cl$data <- d
      as.data.frame(marginaleffects::avg_slopes(
        eval(cl),
        variables = on[[i]],
        newdata = d
      ))
    })
    n <- nrow(by_fit[[1L]])
    expect_equal(nrow(rows), n)
    get <- function(col) t(vapply(by_fit, `[[`, numeric(n), col))
    ref <- rubin(get("estimate"), get("std.error"))
    a <- order(rows$estimate)
    b <- order(ref$estimate)
    expect_equal(rows$estimate[a], ref$estimate[b], tolerance = 1e-6)
    expect_equal(rows$std.error[a], ref$std.error[b], tolerance = 1e-3)
  }
})

test_that("clm that are not one model are refused by what differs", {
  skip_pool()
  sets <- four_levels(3L)
  refuse <- function(fits, ...) {
    err <- expect_error(table_regression(fits), class = "spicy_invalid_input")
    for (text in c(...)) {
      expect_match(conditionMessage(err), text, fixed = TRUE)
    }
  }
  one <- quote(ordinal::clm(o4 ~ x + g))
  other <- list(
    "family or link" = quote(ordinal::clm(o4 ~ x + g, link = "probit")),
    "threshold structure" = quote(
      ordinal::clm(o4 ~ x + g, threshold = "equidistant")
    ),
    "`nominal` formula" = quote(ordinal::clm(o4 ~ x + g, nominal = ~w)),
    "`scale` formula" = quote(ordinal::clm(o4 ~ x + g, scale = ~x)),
    "formula" = quote(ordinal::clm(o4 ~ x))
  )
  for (what in names(other)) {
    fits <- mice::as.mira(list(
      eval(one, sets[[1L]], globalenv()),
      eval(other[[what]], sets[[2L]], globalenv())
    ))
    refuse(
      fits,
      "must be one model fitted on each data set",
      sprintf("Their %s differs.", what)
    )
  }
  # The levels of the outcome, absent or in another order.
  gone <- sets
  gone[[2L]] <- subset(gone[[2L]], o4 != "4")
  refuse(
    pool_fits(one, gone),
    "Level \"4\" of the outcome `o4` is absent from imputed data set 2."
  )
  moved <- sets
  moved[[2L]]$o4 <- factor(moved[[2L]]$o4, levels = 4:1)
  refuse(pool_fits(one, moved), "Their order of the outcome levels differs.")
  # A factor of the scale or nominal part alone.
  gone <- sets
  gone[[2L]] <- droplevels(subset(gone[[2L]], g != "c"))
  moved <- sets
  moved[[3L]]$g <- stats::relevel(moved[[3L]]$g, "b")
  for (s in list(gone, moved)) {
    for (cl in list(
      quote(ordinal::clm(o4 ~ x, nominal = ~g)),
      quote(ordinal::clm(o4 ~ x, scale = ~g))
    )) {
      refuse(
        pool_fits(cl, s),
        "The levels of a factor of `nominal` or `scale` are not the same"
      )
    }
  }
  # A term of these parts computed from the data.
  refuse(
    pool_fits(quote(ordinal::clm(o4 ~ w, scale = ~ scale(x))), sets),
    "The columns of `scale(x)` are not the same"
  )
  refuse(
    pool_fits(quote(ordinal::clm(o4 ~ w, nominal = ~ I(x - mean(x)))), sets),
    "The columns of `I(x - mean(x))` are not the same"
  )
  # A scale effect one data set cannot estimate.
  part <- lapply(sets, transform, x2 = w)
  part[[3L]]$x2 <- 2 * part[[3L]]$x
  refuse(
    pool_fits(quote(ordinal::clm(o4 ~ w, scale = ~ x + x2)), part),
    "`scale_x2` cannot be estimated in imputed data set 3."
  )
})

test_that("an ordinal fit without its model frame is refused by name", {
  skip_pool("MASS")
  sets <- pool_sets(2L)
  for (cl in list(
    quote(ordinal::clm(o ~ x, model = FALSE)),
    quote(MASS::polr(o ~ x, model = FALSE, Hess = TRUE))
  )) {
    expect_error(
      table_regression(pool_fits(cl, sets)),
      "keeps no model frame",
      class = "spicy_unsupported"
    )
  }
})

test_that("a pooled clm takes the robust variance of an ordinary one", {
  skip_pool("sandwich")
  sets <- pool_sets(3L)
  fits <- pool_fits(quote(ordinal::clm(o ~ x + g)), sets)
  rows <- pool_rows(table_regression(fits, vcov = "CR1", cluster = ~id))
  se <- t(vapply(
    seq_along(sets),
    function(k) {
      sqrt(diag(sandwich::vcovCL(
        fits$analyses[[k]],
        sets[[k]]$id,
        type = "HC0"
      )))
    },
    numeric(5L)
  ))
  q <- t(vapply(fits$analyses, stats::coef, numeric(5L)))
  ref <- rubin(q, se)
  at <- match(rows$term, colnames(q))
  expect_equal(rows$std.error, ref$std.error[at], tolerance = 1e-8)
  # The rows of the scale part follow.
  fits <- pool_fits(quote(ordinal::clm(o ~ x, scale = ~g)), sets)
  rows <- pool_rows(table_regression(fits, vcov = "CR1", cluster = ~id))
  se <- t(vapply(
    seq_along(sets),
    function(k) {
      V <- compute_model_vcov(fits$analyses[[k]], "CR1", sets[[k]]$id)
      sqrt(diag(V))
    },
    numeric(length(stats::coef(fits$analyses[[1L]])))
  ))
  q <- t(vapply(fits$analyses, stats::coef, numeric(ncol(se))))
  ref <- rubin(q, se)
  scale <- grep("^scale_", rows$term)
  expect_gt(length(scale), 0L)
  expect_equal(
    rows$std.error[scale],
    utils::tail(ref$std.error, length(scale)),
    tolerance = 1e-8
  )
})
