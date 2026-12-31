# The AME of an lm under a cluster-robust matrix, for any formula: the
# contrast c of each AME is the sample average of the derivative of the
# design row (or of its change), so the AME is c'b, its SE sqrt(c'Vc) and
# its df those of clubSandwich::linear_contrast(). Also: the note names
# Satterthwaite only for the rows that took those df, the tobit AME is
# named as computed on the latent outcome, and an rlm fit gets its AME.

.ame_lm_data <- function() {
  set.seed(11)
  n <- 120
  d <- data.frame(
    x = rnorm(n, 10, 3),
    z = runif(n, 1, 5),
    g = factor(sample(c("a", "b", "c"), n, TRUE)),
    b = rbinom(n, 1, 0.4),
    k = sample(c(4, 6, 8), n, TRUE),
    cl = rep(1:6, each = 20)
  )
  d$y <- 1 +
    0.5 * d$x -
    0.03 * d$x^2 +
    log(d$z) +
    (d$g == "b") +
    0.3 * d$b +
    rnorm(n)
  d$w <- runif(n, 0.5, 2)
  d
}

.ame_A <- function(fit, d, type = "slope") {
  spicy:::extract_ame_satterthwaite(
    fit,
    "CR2",
    d$cl,
    0.95,
    "M1",
    "y",
    ame_type = type
  )
}

test_that("the AME of an lm with I(x^2) under CR2 is the contrast c'b, with clubSandwich's SE and df", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  d <- .ame_lm_data()
  fit <- lm(y ~ x + I(x^2) + g, data = d)
  # The contrast of x: 1 on x, twice the mean of x on the square.
  cv <- spicy:::build_numeric_ame_contrast(fit, "x", slope = TRUE)
  expect_equal(
    unname(cv),
    c(0, 1, 2 * mean(d$x), 0, 0),
    tolerance = 1e-8
  )
  rows <- .ame_A(fit, d)
  me <- as.data.frame(marginaleffects::avg_slopes(fit))
  expect_equal(
    rows$estimate[rows$term == "x"],
    me$estimate[me$term == "x"],
    tolerance = 1e-8
  )
  V <- clubSandwich::vcovCR(fit, cluster = d$cl, type = "CR2")
  lc <- clubSandwich::linear_contrast(
    fit,
    vcov = V,
    contrasts = rbind(x = cv),
    test = "Satterthwaite"
  )
  expect_equal(
    rows$se[rows$term == "x"],
    sqrt(drop(t(cv) %*% as.matrix(V) %*% cv)),
    tolerance = 1e-10
  )
  expect_equal(rows$df[rows$term == "x"], lc$df, tolerance = 1e-10)
})

test_that("table_regression() keeps the Satterthwaite path for an lm with I(x^2)", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  d <- .ame_lm_data()
  fit <- lm(y ~ x + I(x^2) + g, data = d)
  expect_no_warning(
    tb <- table_regression(
      fit,
      vcov = "CR2",
      cluster = ~cl,
      show_columns = c("b", "se", "p", "ame", "ame_p")
    )
  )
  lo <- as.data.frame(broom::tidy(tb))
  b <- lo[lo$estimate_type == "B" & lo$term == "gb", ]
  a <- lo[lo$estimate_type == "ame" & lo$term == "gb", ]
  # In an additive model the AME of a level is its coefficient: same
  # test, same df, same p.
  expect_equal(a$df, b$df, tolerance = 1e-10)
  expect_equal(a$p.value, b$p.value, tolerance = 1e-10)
  expect_match(
    paste(capture.output(print(tb)), collapse = " "),
    "AME inference: t distribution with Satterthwaite df.",
    fixed = TRUE
  )
})

test_that("poly(), log(), factor() and interactions give the AME of avg_slopes()", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  d <- .ame_lm_data()
  fits <- list(
    lm(y ~ poly(x, 2) + log(z) + g, data = d),
    lm(y ~ poly(x, 3) * g + z, data = d),
    lm(y ~ x * z + I(x^2) + b + factor(k), data = d)
  )
  ids <- list(
    c(x = "x", z = "log(z)", gb = "gb"),
    c(x = "x", z = "z", gc = "gc"),
    c(x = "x", z = "z", b = "b", `6` = "factor(k)6")
  )
  for (i in seq_along(fits)) {
    rows <- .ame_A(fits[[i]], d)
    # marginaleffects warns that factor(k) is numeric in the data.
    me <- as.data.frame(suppressWarnings(
      marginaleffects::avg_slopes(fits[[i]])
    ))
    me$id <- ifelse(
      grepl(" - ", me$contrast) & me$term %in% c("g", "k"),
      sub(" - .*$", "", paste0(me$term, me$contrast)),
      me$term
    )
    me$id <- sub("^k", "", me$id)
    for (j in seq_along(ids[[i]])) {
      expect_equal(
        rows$estimate[rows$term == ids[[i]][[j]]],
        me$estimate[me$id == names(ids[[i]])[j]],
        tolerance = 1e-8
      )
    }
    expect_true(all(is.finite(rows$df)))
    expect_true(all(rows$df < stats::df.residual(fits[[i]])))
  }
})

test_that("the unit and SD quantities of a transformed predictor match avg_comparisons()", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  d <- .ame_lm_data()
  fit <- lm(y ~ x + I(x^2) + g, data = d)
  for (type in c("unit", "sd")) {
    rows <- .ame_A(fit, d, type)
    me <- as.data.frame(spicy:::.spicy_avg_ame(fit, type))
    expect_equal(
      rows$estimate[rows$term == "x"],
      me$estimate[me$term == "x"],
      tolerance = 1e-8
    )
  }
})

test_that("a weighted lm with I(x^2) averages the slopes with the fit's weights", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  d <- .ame_lm_data()
  fit <- lm(y ~ x + I(x^2) + g, data = d, weights = w)
  rows <- .ame_A(fit, d)
  me <- as.data.frame(marginaleffects::avg_slopes(fit, wts = d$w))
  expect_equal(
    rows$estimate[rows$term == "x"],
    me$estimate[me$term == "x"],
    tolerance = 1e-8
  )
})

test_that("a model under another matrix in the table does not try the Satterthwaite path", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  d <- .ame_lm_data()
  f1 <- lm(y ~ x + g, data = d)
  f2 <- lm(y ~ x + I(x^2) + g, data = d)
  expect_no_warning(
    tb <- table_regression(
      list(f1, f2),
      vcov = list("CR2", "HC3"),
      cluster = list(~cl, NULL),
      show_columns = c("b", "se", "p", "ame", "ame_p")
    )
  )
  lo <- as.data.frame(broom::tidy(tb))
  a2 <- lo[lo$estimate_type == "ame" & lo$model == unique(lo$model)[2], ]
  expect_true(all(a2$df == stats::df.residual(f2), na.rm = TRUE))
})

test_that("the AME of an lm under CR1S takes the t(G - 1) of its coefficients", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  d <- .ame_lm_data()
  fit <- lm(y ~ x + g, data = d)
  tb <- table_regression(
    fit,
    vcov = "CR1S",
    cluster = d$cl,
    show_columns = c("b", "ame", "ame_ci", "ame_p")
  )
  td <- as.data.frame(broom::tidy(tb))
  a <- td[td$estimate_type == "ame", ]
  b <- td[td$estimate_type == "B", ]
  # G = 6 clusters: 5 df, for the AME as for the coefficients.
  expect_true(all(a$df == 5))
  expect_true(all(a$test_type == "t"))
  # The AME of x is its coefficient: same SE, same test.
  cols <- c("estimate", "std.error", "p.value", "conf.low", "conf.high")
  expect_equal(
    unlist(a[match("x", a$term), cols]),
    unlist(b[match("x", b$term), cols]),
    tolerance = 1e-10
  )
  # clubSandwich's naive-t contrast.
  V <- clubSandwich::vcovCR(fit, cluster = d$cl, type = "CR1S")
  lc <- clubSandwich::linear_contrast(
    fit,
    vcov = V,
    contrasts = rbind(x = c(0, 1, 0, 0)),
    test = "naive-t"
  )
  expect_equal(a$df[a$term == "x"], lc$df)
  expect_equal(a$conf.low[a$term == "x"], lc$CI_L, tolerance = 1e-10)
  # No AME sentence: the estimator label already says t(G - 1).
  expect_no_match(attr(tb, "note"), "AME inference", fixed = TRUE)
})

test_that("the note names Satterthwaite only for the AME rows that took its df", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  d <- .ame_lm_data()
  d$yb <- as.integer(d$y > stats::median(d$y))
  sc <- c("b", "se", "p", "ame", "ame_p")
  note <- function(tb) paste(capture.output(print(tb)), collapse = " ")
  f1 <- lm(y ~ x + g, data = d)
  g1 <- glm(yb ~ x + g, family = binomial, data = d)
  # lm under HC3, glm under CR2: the qualifier is the glm one alone.
  tb <- table_regression(
    list(f1, g1),
    vcov = list("HC3", "CR2"),
    cluster = list(NULL, ~cl),
    show_columns = sc
  )
  # ...and it names the model it is about.
  expect_match(
    note(tb),
    "Model 2: AME inference: t distribution with Satterthwaite df (delta-method contrast).",
    fixed = TRUE
  )
  # A Path A failure: the AME rows fall back, and the note says nothing
  # of Satterthwaite for them. The coefficient rows keep their cluster-
  # robust Satterthwaite df, which the p-value sentence names.
  testthat::local_mocked_bindings(
    extract_ame_satterthwaite = function(...) stop("synthetic failure"),
    .package = "spicy"
  )
  expect_warning(
    tb <- table_regression(
      f1,
      vcov = "CR2",
      cluster = ~cl,
      show_columns = sc
    ),
    class = "spicy_fallback"
  )
  expect_no_match(note(tb), "AME inference", fixed = TRUE)
  expect_match(
    note(tb),
    "P-values: t distribution with cluster-robust Satterthwaite df.",
    fixed = TRUE
  )
})

test_that("the note says the AME of a tobit model is on the latent outcome", {
  skip_if_not_installed("AER")
  skip_if_not_installed("marginaleffects")
  d <- .ame_lm_data()
  d$yc <- pmax(d$y, stats::quantile(d$y, 0.3))
  fit <- AER::tobit(yc ~ x + g, left = min(d$yc), data = d)
  tb <- table_regression(fit, show_columns = c("b", "ame"))
  txt <- paste(capture.output(print(tb)), collapse = " ")
  expect_match(txt, spicy:::spicy_str("note_ame_tobit"), fixed = TRUE)
  expect_match(txt, "latent (uncensored) outcome", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  tb_fr <- table_regression(fit, show_columns = c("b", "ame"))
  txt_fr <- paste(capture.output(print(tb_fr)), collapse = " ")
  expect_match(txt_fr, "variable latente (non censur\u00E9e)", fixed = TRUE)
  # No AME column, no sentence.
  withr::local_options(spicy.language = "en")
  expect_no_match(
    paste(capture.output(print(table_regression(fit))), collapse = " "),
    "latent",
    fixed = TRUE
  )
  reg <- table_regression_models()
  expect_match(reg$ame[reg$class == "tobit"], "latent", fixed = TRUE)
})

test_that("an rlm fit gets its AME rows, on the fit's own variance", {
  skip_if_not_installed("marginaleffects")
  d <- .ame_lm_data()
  fit <- MASS::rlm(y ~ x + I(x^2) + g, data = d)
  lo <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "se", "ame", "ame_se"),
    output = "long"
  ))
  a <- lo[lo$estimate_type == "ame" & !is.na(lo$estimate), ]
  expect_setequal(a$term, c("x", "gb", "gc"))
  me <- as.data.frame(marginaleffects::avg_slopes(fit))
  expect_equal(
    a$estimate[a$term == "x"],
    me$estimate[me$term == "x"],
    tolerance = 1e-8
  )
  expect_equal(
    a$std.error[a$term == "x"],
    me$std.error[me$term == "x"],
    tolerance = 1e-6
  )
  # By hand: c'b and sqrt(c'Vc), c the contrast of x on the design.
  cv <- c(0, 1, 2 * mean(d$x), 0, 0)
  V <- stats::vcov(fit)
  expect_equal(
    a$estimate[a$term == "x"],
    sum(cv * stats::coef(fit)),
    tolerance = 1e-8
  )
  expect_equal(
    a$std.error[a$term == "x"],
    sqrt(drop(t(cv) %*% V %*% cv)),
    tolerance = 1e-6
  )
  expect_true(all(a$test_type == "z"))
})

.ame_long <- function(fit, ...) {
  out <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "ame", "ame_se"),
    output = "long",
    ...
  ))
  out[out$estimate_type == "ame" & !(out$is_reference %in% TRUE), ]
}

test_that("a date, a date-time and a difftime have the AME of their number", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("clubSandwich")
  d <- .ame_lm_data()
  set.seed(5)
  s <- sample(nrow(d))
  d$bin <- as.integer(d$y > median(d$y))
  same <- function(a, b, label) {
    expect_identical(nrow(a), 2L, label = label)
    expect_equal(a$estimate, b$estimate, tolerance = 1e-6, label = label)
    expect_equal(a$std.error, b$std.error, tolerance = 1e-3, label = label)
    expect_equal(a$df, b$df, tolerance = 1e-6, label = label)
  }
  times <- list(
    as.Date("2020-01-01") + s,
    as.POSIXct("2020-01-01", tz = "UTC") + 3600 * s,
    as.difftime(s + 0, units = "weeks")
  )
  for (when in times) {
    d$when <- when
    d$num <- as.numeric(when)
    for (vc in c("classical", "HC3", "CR2")) {
      cl <- if (vc == "CR2") d$cl else NULL
      same(
        .ame_long(lm(y ~ x + when, d), vcov = vc, cluster = (cl)),
        .ame_long(lm(y ~ x + num, d), vcov = vc, cluster = (cl)),
        paste(class(when)[1L], vc)
      )
    }
    same(
      .ame_long(lm(y ~ x + when, d), ame_type = "sd"),
      .ame_long(lm(y ~ x + num, d), ame_type = "sd"),
      paste(class(when)[1L], "sd")
    )
    same(
      .ame_long(glm(bin ~ x + when, binomial, d)),
      .ame_long(glm(bin ~ x + num, binomial, d)),
      paste(class(when)[1L], "glm")
    )
  }
  # A comparison of a date is a threshold, as that of a number.
  d$when <- times[[1L]]
  expect_warning(
    a <- .ame_long(lm(y ~ x + I(when > as.Date("2020-03-01")), d)),
    "jumps at a threshold",
    class = "spicy_undefined_stat"
  )
  expect_identical(a$term, "x")
  # A comparison with a text is not that of the number: no wrong AME.
  expect_warning(
    a <- .ame_long(lm(y ~ x + I(when > "2020-03-01"), d)),
    class = "spicy_fallback"
  )
  expect_identical(nrow(a), 0L)
})

test_that("a date without an AME is named, with what to do", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  d <- .ame_lm_data()
  d$when <- as.Date("2020-01-01") + seq_len(nrow(d))
  # As under marginaleffects before 1.0.0.
  local_mocked_bindings(.ame_on_numbers = function(...) NULL)
  w <- expect_warning(
    a <- .ame_long(glm(b ~ x + when, binomial, d)),
    class = "spicy_fallback"
  )
  expect_identical(nrow(a), 0L)
  expect_match(conditionMessage(w), "`when`, of class `Date`", fixed = TRUE)
  expect_match(conditionMessage(w), "as.numeric()", fixed = TRUE)
  # The AME of an lm under CR2 does not go through marginaleffects.
  a <- .ame_long(lm(y ~ x + when, d), vcov = "CR2", cluster = d[["cl"]])
  expect_identical(a$term, c("x", "when"))
  expect_true(all(is.finite(a$std.error)))
})

test_that("a difftime has its AME in a mixed model", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("lme4")
  d <- .ame_lm_data()
  d$grp <- rep(1:30, 4)
  d$y <- d$y + rep(rnorm(30, 0, 2), 4)
  d$when <- as.difftime(rep(1:40, 3) + 0, units = "days")
  d$num <- as.numeric(d$when)
  a <- .ame_long(lme4::lmer(y ~ x + when + (1 | grp), d))
  b <- .ame_long(lme4::lmer(y ~ x + num + (1 | grp), d))
  expect_identical(a$term, c("x", "when"))
  expect_equal(a$estimate, b$estimate, tolerance = 1e-6)
  expect_equal(a$std.error, b$std.error, tolerance = 1e-3)
})

test_that("the AME rows follow the formula and keep one name", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  d <- .ame_lm_data()
  d$lg <- d$z > 3
  mid <- 2
  for (vc in c("classical", "HC3", "CR2")) {
    terms_of <- function(f, fun = lm, ...) {
      cl <- if (vc == "CR2") d$cl
      .ame_long(fun(f, data = d, ...), vcov = vc, cluster = (cl))$term
    }
    expect_identical(
      terms_of(y ~ x:g + x:lg),
      c("x", "gb", "gc", "lgTRUE"),
      label = vc
    )
    expect_identical(terms_of(y ~ z + x:g), c("z", "x", "gb", "gc"))
    # A constant of the formula is no variable of the term.
    expect_identical(terms_of(y ~ I(x - mid) + g), c("I(x - mid)", "gb", "gc"))
    expect_identical(terms_of(y ~ I(x - 2) + g), c("I(x - 2)", "gb", "gc"))
    if (vc != "HC3") {
      expect_identical(
        terms_of(b ~ z:g + I(x - mid), glm, family = binomial),
        c("I(x - mid)", "z", "gb", "gc")
      )
    }
  }
})

test_that("an AME row of no variable, or without a parent, keeps its place last", {
  fit <- lm(y ~ z + x, .ame_lm_data())
  rows <- data.frame(term = c("1", "x", "z", "other"))
  sorted <- function(parent) {
    .ame_in_formula_order(cbind(rows, parent_var = parent), fit)$term
  }
  expect_no_warning(a <- sorted(rows$term))
  expect_identical(a, c("z", "x", "1", "other"))
  # The term stands in for a missing parent.
  expect_identical(sorted(c(NA, "x", NA, NA)), a)
})

test_that("a variable only in an interaction, a logical and a character have their AME under CR2 and CR3", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  d <- .ame_lm_data()
  d$lg <- d$z > 3
  d$ch <- as.character(d$g)
  d$o <- factor(d$g, ordered = TRUE)
  # The design of `fit` with a variable moved, and the mean change of its
  # rows: x by one unit (every formula here is linear in x and z), a
  # category from the first to each of the others.
  moved <- function(fit, v, value) {
    nd <- d
    nd[[v]] <- if (is.factor(d[[v]])) {
      factor(value, levels(d[[v]]), ordered = is.ordered(d[[v]]))
    } else {
      value
    }
    tt <- delete.response(terms(fit))
    mf <- model.frame(tt, nd, xlev = fit$xlevels)
    colMeans(model.matrix(tt, mf, contrasts.arg = fit$contrasts))
  }
  rows_of <- function(fit, v) {
    if (is.numeric(d[[v]])) {
      return(rbind(moved(fit, v, d[[v]] + 1) - moved(fit, v, d[[v]])))
    }
    lv <- sort(unique(d[[v]]))
    t(sapply(as.list(lv[-1L]), function(l) {
      moved(fit, v, l) - moved(fit, v, lv[1L])
    }))
  }
  abc <- function(v) paste0(v, c("b", "c"))
  cases <- list(
    list(y ~ x + x:g, c("x", abc("g"))),
    list(y ~ x:g, c("x", abc("g"))),
    list(y ~ x + g:z, c("x", abc("g"), "z")),
    list(y ~ x + lg, c("x", "lgTRUE")),
    list(y ~ x:lg, c("x", "lgTRUE")),
    list(y ~ x + ch, c("x", abc("ch"))),
    list(y ~ x:ch, c("x", abc("ch"))),
    list(y ~ x:o, c("x", abc("o")))
  )
  for (case in cases) {
    fit <- lm(case[[1L]], d)
    C <- do.call(rbind, lapply(all.vars(case[[1L]])[-1L], rows_of, fit = fit))
    for (type in c("CR2", "CR3")) {
      label <- paste(deparse(case[[1L]]), type)
      ref <- clubSandwich::linear_contrast(
        fit,
        vcov = clubSandwich::vcovCR(fit, cluster = d$cl, type = type),
        contrasts = C,
        test = "Satterthwaite"
      )
      out <- as.data.frame(table_regression(
        fit,
        vcov = type,
        cluster = d$cl,
        show_columns = c("b", "ame", "ame_se"),
        output = "long"
      ))
      out <- out[out$estimate_type == "ame" & !(out$is_reference %in% TRUE), ]
      expect_setequal(out$term, case[[2L]])
      out <- out[match(case[[2L]], out$term), ]
      expect_equal(out$estimate, ref$Est, tolerance = 1e-8, label = label)
      expect_equal(out$std.error, ref$SE, tolerance = 1e-8, label = label)
      expect_equal(out$df, ref$df, tolerance = 1e-8, label = label)
    }
  }
})

test_that("an offset counts in the AME of a predictor it reads, without variance", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  d <- .ame_lm_data()
  own_se <- function(fit, term, vc) {
    V <- if (vc == "CR2") {
      as.matrix(clubSandwich::vcovCR(fit, cluster = d$cl, type = "CR2"))
    } else {
      stats::vcov(fit)
    }
    sqrt(V[term, term])
  }
  both <- function(fit, term, estimate, by = 1) {
    for (vc in c("classical", "CR2")) {
      cl <- if (vc == "CR2") d$cl
      a <- .ame_long(fit, vcov = vc, cluster = (cl))
      a <- a[a$term == term, ]
      expect_equal(a$estimate, estimate, tolerance = 1e-6, label = vc)
      # Closed-form under CR2, a numerical derivative otherwise.
      tol <- if (vc == "CR2") 1e-6 else 1e-3
      expect_equal(a$std.error, own_se(fit, term, vc) * by, tolerance = tol)
      # The test and the interval are those of this estimate.
      expect_equal((a$conf.low + a$conf.high) / 2, a$estimate)
      expect_equal(a$statistic, a$estimate / a$std.error)
    }
  }
  # Through a transform, in the formula or as an argument.
  fits <- list(
    lm(y ~ log(z) + x + offset(log(z)), data = d),
    lm(y ~ log(z) + x, data = d, offset = log(z))
  )
  for (fit in fits) {
    b <- stats::coef(fit)[["log(z)"]]
    both(fit, "log(z)", (b + 1) * mean(1 / d$z), by = mean(1 / d$z))
  }
  # Bare, a 0/1 predictor and a level of a factor.
  fit <- lm(y ~ x + z + offset(2 * x), data = d)
  both(fit, "x", stats::coef(fit)[["x"]] + 2)
  fit <- lm(y ~ x + b + offset(3 * b), data = d)
  both(fit, "b", stats::coef(fit)[["b"]] + 3)
  fit <- lm(y ~ x + g + offset(ifelse(g == "b", 2, 0)), data = d)
  both(fit, "gb", stats::coef(fit)[["gb"]] + 2)
  both(fit, "gc", stats::coef(fit)[["gc"]])
  # That of other variables adds nothing.
  fit <- lm(y ~ x + g, data = d, offset = log(z))
  both(fit, "x", stats::coef(fit)[["x"]])
})

test_that("a factor another term reads moves there too", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  d <- .ame_lm_data()
  fit <- lm(y ~ g + I(g == "b"):x + z, data = d)
  b <- stats::coef(fit)
  by_x <- b[["I(g == \"b\")TRUE:x"]] - b[["I(g == \"b\")FALSE:x"]]
  for (vc in c("classical", "CR2")) {
    cl <- if (vc == "CR2") d$cl
    a <- .ame_long(fit, vcov = vc, cluster = (cl))
    expect_equal(
      a$estimate[match(c("gb", "gc"), a$term)],
      c(b[["gb"]] + by_x * mean(d$x), b[["gc"]]),
      tolerance = 1e-6,
      label = vc
    )
  }
  # `labels` needs every value of the variable, which stands at one here. The
  # rows are those of the term, on either route.
  d$m <- as.integer(d$g)
  want <- a[match(c("gb", "gc"), a$term), ]
  for (term in c(
    "factor(m, labels = c(\"a\", \"b\", \"c\"))",
    "factor(m, 1:3, c(\"a\", \"b\", \"c\"))"
  )) {
    labelled <- lm(reformulate(c(term, "I(m == 2):x", "z"), "y"), data = d)
    rows <- .ame_long(labelled)
    got <- .ame_long(labelled, vcov = "CR2", cluster = d$cl)
    expect_identical(got$term, rows$term, label = term)
    got <- got[startsWith(got$term, "factor(m"), ]
    got <- got[match(c("b", "c"), got$factor_level), ]
    for (col in c("estimate", "std.error", "df")) {
      expect_equal(
        got[[col]],
        want[[col]],
        tolerance = 1e-8,
        label = paste(term, col)
      )
    }
  }
})

test_that("the rows of zero weight are left out of the AME of an lm under CR2", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  d <- .ame_lm_data()
  # Without a slope there: these rows are no observations of the fit.
  d$z[1:20] <- 0
  d$w[1:20] <- 0
  fit <- lm(y ~ sqrt(z) + x, data = d, weights = w)
  used <- d[d$w > 0, ]
  slope <- stats::weighted.mean(0.5 / sqrt(used$z), used$w)
  for (vc in c("classical", "CR2", "CR3", "CR1S")) {
    cl <- if (vc != "classical") d$cl
    expect_no_warning(a <- .ame_long(fit, vcov = vc, cluster = (cl)))
    expect_equal(
      a$estimate[a$term == "sqrt(z)"],
      stats::coef(fit)[["sqrt(z)"]] * slope,
      tolerance = 1e-6,
      label = vc
    )
    expect_true(all(is.finite(a$std.error)))
  }
  # Nor does a value out of the domain after an increase empty the cell.
  d$z[1:20] <- 5.5
  fit <- lm(y ~ sqrt(6 - z) + x, data = d, weights = w)
  a <- .ame_long(fit, vcov = "CR2", cluster = d$cl, ame_type = "unit")
  expect_equal(
    a$estimate[a$term == "sqrt(6 - z)"],
    stats::coef(fit)[["sqrt(6 - z)"]] *
      stats::weighted.mean(sqrt(5 - used$z) - sqrt(6 - used$z), used$w),
    tolerance = 1e-6
  )
})

test_that("bs() says nothing of the values the slope moves past its knots", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  d <- .ame_lm_data()
  fit <- lm(y ~ splines::bs(x, df = 5) + z, data = d)
  expect_no_warning(cr <- .ame_long(fit, vcov = "CR2", cluster = d$cl))
  expect_equal(cr$estimate, .ame_long(fit)$estimate, tolerance = 1e-6)
  # Any other warning goes through.
  expect_warning(.without_beyond_knots(warning("another")), "another")
})

test_that("the AME of a bare predictor is its coefficient in any unit", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  d <- .ame_lm_data()
  for (unit in c(1e-17, 1, 1e17)) {
    d$u <- d$x * unit
    fit <- lm(y ~ u + z, data = d)
    a <- .ame_long(fit, vcov = "CR2", cluster = d$cl)
    b <- stats::coef(fit)[["u"]]
    expect_equal(a$estimate[a$term == "u"] / b, 1, tolerance = 1e-12)
  }
})
