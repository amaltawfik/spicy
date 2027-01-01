# The AME of a stats::nls() fit (R/regression_ame_nls.R): on the variables its
# formula reads, on rows of their own under the parameters, averaged over the
# rows the fit used. Every value is checked against a closed form or against
# the twin lm() or glm() of the model.

nls_tight <- stats::nls.control(tol = 1e-8, maxiter = 200, scaleOffset = 1)

nls_mm <- function(...) {
  nls(
    rate ~ Vm * conc / (K + conc),
    data = datasets::Puromycin,
    subset = state == "treated",
    start = c(Vm = 200, K = 0.05),
    control = nls_tight,
    ...
  )
}

nls_mm_state <- function(data = datasets::Puromycin) {
  nls(
    rate ~ Vm[state] * conc / (K + conc),
    data = data,
    start = list(Vm = c(200, 160), K = 0.05),
    control = nls_tight
  )
}

nls_data <- function() {
  set.seed(20261229)
  d <- data.frame(
    x = stats::rnorm(120),
    z = stats::runif(120),
    g = factor(rep(c("a", "b", "c"), 40)),
    w = stats::runif(120, 0.5, 2)
  )
  d$y <- 1 + d$x + 2 * d$z + 0.5 * d$x * d$z + stats::rnorm(120)
  d$mu <- exp(0.3 + 0.4 * d$z) + stats::rnorm(120, sd = 0.2)
  d
}

# The AME rows of the long table, references left out.
nls_ame_long <- function(fit, ...) {
  op <- options(marginaleffects_numDeriv = list(method = "Richardson"))
  on.exit(options(op), add = TRUE)
  lo <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "ame", "ame_se", "ame_ci", "ame_p"),
    output = "long",
    ...
  ))
  a <- lo[lo$estimate_type == "ame" & !(lo$is_reference %in% TRUE), ]
  rownames(a) <- a$term
  a
}

# The AME of the twin `twin` of the nls fit, over the rows `d`.
expect_nls_as_twin <- function(a, twin, d, terms, wts = FALSE, tol = 1e-5) {
  m <- as.data.frame(marginaleffects::avg_slopes(
    twin,
    newdata = d,
    wts = wts,
    numderiv = "richardson"
  ))
  expect_setequal(a$term, terms)
  i <- match(sub("^g.$", "g", terms), m$term)
  i[grepl("^g.$", terms)] <- match(
    paste(sub("^g", "", grep("^g.$", terms, value = TRUE)), "- a"),
    m$contrast
  )
  expect_false(anyNA(i))
  expect_equal(a[terms, "estimate"], m$estimate[i], tolerance = tol)
  expect_equal(a[terms, "std.error"], m$std.error[i], tolerance = 1e-3)
}

test_that("the AME of Michaelis-Menten is its mean slope, on t", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  fit <- nls_mm()
  a <- nls_ame_long(fit)
  expect_identical(a$term, "conc")
  x <- with(datasets::Puromycin, conc[state == "treated"])
  b <- stats::coef(fit)
  slope <- mean(b[["Vm"]] * b[["K"]] / (b[["K"]] + x)^2)
  G <- c(
    mean(b[["K"]] / (b[["K"]] + x)^2),
    mean(b[["Vm"]] * (x - b[["K"]]) / (b[["K"]] + x)^3)
  )
  se <- sqrt(drop(G %*% stats::vcov(fit) %*% G))
  expect_equal(a$estimate, slope, tolerance = 1e-5)
  expect_equal(a$std.error, se, tolerance = 1e-3)
  expect_equal(a$df, stats::df.residual(fit))
  expect_equal(a$statistic, slope / se, tolerance = 1e-3)
  expect_equal(
    a$conf.high - a$conf.low,
    2 * stats::qt(0.975, 10) * se,
    tolerance = 1e-3
  )
  # The same model by a self-starting function, and by the port algorithm.
  self <- nls(
    rate ~ SSmicmen(conc, Vm, K),
    data = datasets::Puromycin,
    subset = state == "treated"
  )
  s <- nls_ame_long(self)
  expect_equal(s$estimate, slope, tolerance = 1e-4)
  expect_equal(s$std.error, se, tolerance = 1e-3)
  p <- nls_ame_long(nls_mm(algorithm = "port"))
  expect_equal(p$estimate, slope, tolerance = 1e-4)
  expect_equal(p$std.error, se, tolerance = 1e-3)
})

test_that("a factor that selects a parameter has its contrasts", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  fit <- nls_mm_state()
  a <- nls_ame_long(fit)
  expect_identical(a$term, c("stateuntreated", "conc"))
  x <- datasets::Puromycin$conc
  b <- unname(stats::coef(fit))
  f <- mean(x / (b[3L] + x))
  G <- c(-f, f, mean(-(b[2L] - b[1L]) * x / (b[3L] + x)^2))
  se <- sqrt(drop(G %*% stats::vcov(fit) %*% G))
  expect_equal(a$estimate[1L], (b[2L] - b[1L]) * f, tolerance = 1e-5)
  expect_equal(a$std.error[1L], se, tolerance = 1e-3)

  # The batch as a number, and as text through ifelse().
  d <- datasets::Puromycin
  d$batch <- as.integer(d$state)
  d$text <- as.character(d$state)
  num <- nls_ame_long(nls(
    rate ~ Vm[batch] * conc / (K + conc),
    data = d,
    start = list(Vm = c(200, 160), K = 0.05)
  ))
  expect_identical(num$term, c("batch2", "conc"))
  expect_equal(num$estimate, a$estimate, tolerance = 1e-4)
  expect_equal(num$std.error, a$std.error, tolerance = 1e-3)
  text <- nls_ame_long(nls(
    rate ~ ifelse(text == "treated", V1, V2) * conc / (K + conc),
    data = d,
    start = list(V1 = 200, V2 = 160, K = 0.05)
  ))
  expect_identical(text$term, c("textuntreated", "conc"))
  expect_equal(text$estimate, a$estimate, tolerance = 1e-4)
  expect_equal(text$std.error, a$std.error, tolerance = 1e-3)

  # A 0/1 number keeps one row, the contrast of its values.
  d$off <- d$batch - 1
  one <- nls_ame_long(nls(
    rate ~ Vm[1 + off] * conc / (K + conc),
    data = d,
    start = list(Vm = c(200, 160), K = 0.05)
  ))
  expect_identical(one$term, c("off", "conc"))
  expect_equal(one$estimate, a$estimate, tolerance = 1e-4)
  expect_equal(one$std.error, a$std.error, tolerance = 1e-3)
})

test_that("factor() in the formula keeps the levels of the fit", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- nls_data()
  d$text <- as.character(d$g)
  d$batch <- as.integer(d$g)
  d$out <- c(1, 3, 6)[d$g] * (1 + d$z) + d$x / 10
  start <- list(V = c(1, 3, 6), k = 1)
  for (index in list(
    quote(factor(g)),
    quote(as.factor(text)),
    quote(factor(batch))
  )) {
    fit <- nls(
      stats::as.formula(bquote(out ~ V[.(index)] * (1 + z)^k)),
      d,
      start = start,
      control = nls_tight
    )
    b <- unname(stats::coef(fit))
    a <- nls_ame_long(fit)
    m <- mean((1 + d$z)^b[4L])
    expect_equal(a$estimate[1:2], (b[2:3] - b[1L]) * m, tolerance = 1e-5)
    expect_equal(
      a$estimate[3L],
      mean(b[d$batch] * b[4L] * (1 + d$z)^(b[4L] - 1)),
      tolerance = 1e-5
    )
  }
  # A level that only the high values of the number hold.
  d$out <- c(1, 3, 6)[d$g] * d$w + d$x / 10
  used <- d[d$g != "c" | d$w > 1.6, ]
  fit <- nls(
    out ~ V[factor(g)] * w,
    used,
    start = list(V = c(1, 3, 6)),
    control = nls_tight
  )
  b <- unname(stats::coef(fit))
  a <- nls_ame_long(fit)
  expect_equal(
    a$estimate,
    c((b[2:3] - b[1L]) * mean(used$w), mean(b[used$batch])),
    tolerance = 1e-5
  )
  # Beyond 100 levels, marginaleffects no longer keeps them.
  many <- data.frame(id = rep(1:101, 3), x = d$z[rep_len(1:120, 303)])
  many$id <- as.character(many$id)
  many$out <- as.numeric(many$id) * (1 + many$x) + rep_len(d$x, 303)
  fit <- nls(
    out ~ V[factor(id)] * (1 + x),
    many,
    start = list(V = rep(1, 101))
  )
  expect_warning(
    a <- nls_ame_long(fit),
    "the lag or the factor it reads",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_true(all(is.na(a$estimate)))
  # A number compared with `==` is a factor too, not a threshold.
  fit <- nls(
    out ~ ((batch == 1) * V1 + (batch == 2) * V2 + (batch == 3) * V3) * (1 + z),
    d,
    start = c(V1 = 1, V2 = 3, V3 = 6),
    control = nls_tight
  )
  b <- unname(stats::coef(fit))
  expect_no_warning(a <- nls_ame_long(fit))
  expect_identical(a$term, c("batch2", "batch3", "z"))
  expect_equal(
    a$estimate[1:2],
    (b[2:3] - b[1L]) * mean(1 + d$z),
    tolerance = 1e-5
  )
})

test_that("a logical, a date and a duration have their AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- nls_data()
  d$on <- d$g == "b"
  d$day <- as.Date("2026-01-01") + seq_len(120)
  d$wait <- as.difftime(d$z, units = "days")
  fit <- nls(
    y ~ a + b * on + c1 * as.numeric(day) + d1 * as.numeric(wait),
    d,
    start = c(a = 0, b = 0, c1 = 0, d1 = 0)
  )
  a <- nls_ame_long(fit)
  expect_identical(a$term, c("onTRUE", "day", "wait"))
  s <- summary(fit)$coefficients[-1L, ]
  expect_equal(a$estimate, unname(s[, "Estimate"]), tolerance = 1e-5)
  expect_equal(a$std.error, unname(s[, "Std. Error"]), tolerance = 1e-3)
  # The logical as the selector of a parameter.
  by <- nls(y ~ V[factor(on)] * w, d, start = list(V = c(1, 1)))
  expect_equal(
    nls_ame_long(by)["onTRUE", "estimate"],
    unname(diff(stats::coef(by))) * mean(d$w),
    tolerance = 1e-5
  )
  # `df = Inf`, for the AME as for the parameters.
  z <- nls_ame_long(fit, df = Inf)
  expect_equal(
    z$conf.high - z$conf.low,
    2 * stats::qnorm(0.975) * unname(s[, "Std. Error"]),
    tolerance = 1e-3
  )
})

test_that("the AME of a linear nls() are those of lm()", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- nls_data()
  d$x[4] <- NA
  start <- list(a = c(0, 0, 0), b1 = 0, c1 = 0, d1 = 0)
  used <- d[!is.na(d$x) & d$z > 0.1, ]
  terms <- c("gb", "gc", "x", "z")
  fit <- nls(
    y ~ a[g] + b1 * x + c1 * z + d1 * x * z,
    data = d,
    subset = z > 0.1,
    weights = w,
    start = start,
    control = nls_tight
  )
  expect_nls_as_twin(
    nls_ame_long(fit),
    lm(y ~ g + x * z, used, weights = w),
    used,
    terms,
    wts = used$w
  )
  # The padded residuals of na.exclude() are not rows of the fit.
  padded <- nls(
    y ~ a[g] + b1 * x + c1 * z + d1 * x * z,
    data = d,
    subset = z > 0.1,
    weights = w,
    na.action = stats::na.exclude,
    start = start,
    control = nls_tight
  )
  expect_equal(
    nls_ame_long(padded)[terms, "estimate"],
    nls_ame_long(fit)[terms, "estimate"],
    tolerance = 1e-8
  )
  # Rows of zero weight, and a level no row holds.
  d$w[d$g == "c"] <- 0
  d$g2 <- factor(d$g, levels = c("a", "b", "c", "none"))
  d$g2[d$g == "c"] <- "a"
  used <- d[!is.na(d$x) & d$w > 0, ]
  zero <- nls_ame_long(
    nls(
      y ~ a[g2] + b1 * x + c1 * z + d1 * x * z,
      data = d,
      weights = w,
      start = c(list(a = c(0, 0)), start[-1L]),
      control = nls_tight
    ),
    ame_type = "sd"
  )
  twin <- as.data.frame(table_regression(
    lm(y ~ g2 + x * z, droplevels(used), weights = w),
    show_columns = c("b", "ame"),
    ame_type = "sd",
    output = "long"
  ))
  twin <- twin[
    twin$estimate_type == "ame" & !(twin$is_reference %in% TRUE),
  ]
  expect_setequal(zero$term, c("g2b", "x", "z"))
  expect_setequal(twin$term, zero$term)
  expect_equal(
    zero$estimate,
    twin$estimate[match(zero$term, twin$term)],
    tolerance = 1e-5
  )
  expect_equal(
    zero$std.error,
    twin$std.error[match(zero$term, twin$term)],
    tolerance = 1e-3
  )
})

test_that("a level that only rows of zero weight hold is not one of the fit", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- nls_data()
  d$text <- as.character(d$g)
  d$w <- as.numeric(d$g != "a")
  used <- d[d$w > 0, ]
  for (g in c("text", "g")) {
    fit <- nls(
      stats::as.formula(bquote(
        y ~ ifelse(.(as.name(g)) == "b", B, C) * z
      )),
      d,
      start = c(B = 1, C = 1),
      weights = w,
      control = nls_tight
    )
    a <- nls_ame_long(fit)
    expect_identical(a$term, c(paste0(g, "c"), "z"))
    b <- stats::coef(fit)
    expect_equal(
      a$estimate[1L],
      (b[["C"]] - b[["B"]]) * mean(used$z),
      tolerance = 1e-5
    )
  }
  # One level left.
  fit <- nls(
    y ~ ifelse(g == "a", 1, 2) * b * z,
    d,
    start = c(b = 1),
    weights = as.numeric(g == "c")
  )
  expect_warning(
    a <- nls_ame_long(fit),
    "`g`: it takes one value on the rows of the fit",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(is.na(a$estimate), c(TRUE, FALSE))
  # A formula that reads the position of the levels cannot lose one.
  fit <- nls(y ~ c(5, 1, 2)[g] * b * z, d, start = c(b = 1), weights = w)
  expect_warning(
    a <- nls_ame_long(fit),
    "`g`: one of its levels has no row in the fit",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(is.na(a$estimate), c(TRUE, FALSE))
})

test_that("the AME of an exponential nls() are those of the log-link glm()", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- nls_data()
  fit <- nls(
    mu ~ exp(a + b * z),
    d,
    start = c(a = 0, b = 0),
    control = nls_tight
  )
  twin <- glm(
    mu ~ z,
    gaussian("log"),
    d,
    start = c(0, 0),
    epsilon = 1e-14
  )
  expect_nls_as_twin(nls_ame_long(fit), twin, d, "z")
  # One more unit: exp(b) - 1 times the mean prediction.
  unit <- nls_ame_long(fit, ame_type = "unit")
  b <- stats::coef(fit)[["b"]]
  expect_equal(
    unit$estimate,
    (exp(b) - 1) * mean(stats::fitted(fit)),
    tolerance = 1e-6
  )
})

test_that("a term without a parameter gives no AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- nls_data()
  d$time <- d$w
  fit <- nls(y ~ a + b * x + log(time), d, start = c(a = 0, b = 0))
  a <- nls_ame_long(fit)
  expect_identical(a$term, "x")
  expect_equal(a$estimate, stats::coef(fit)[["b"]], tolerance = 1e-6)
  # The offset of a log-link glm(), inside the exponential. The default
  # tolerance: beside these residuals, 1e-8 is within the rounding of the sum
  # of squares, and the fit stops or fails by platform.
  fit <- nls(
    mu ~ exp(a + b * z + offset(log(time))),
    d,
    start = c(a = 0, b = 0)
  )
  a <- nls_ame_long(fit)
  expect_identical(a$term, "z")
  expect_equal(
    a$estimate,
    stats::coef(fit)[["b"]] * mean(stats::fitted(fit)),
    tolerance = 1e-5
  )
  # Without another term, the model has no AME and says so.
  alone <- nls(y ~ a + log(time), d, start = c(a = 0))
  expect_error(
    table_regression(alone, show_columns = c("b", "ame")),
    "No variable of the formula has a parameter",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_warning(
    a <- nls_ame_long(list(alone, fit)),
    "no variable of the formula has a parameter",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_true("z" %in% a$term)
})

test_that("the rows are read in the fit, whatever became of the data", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  made <- function() {
    local_data <- datasets::Puromycin
    twice <- 2
    nls(
      rate ~ a + b * conc * twice,
      data = local_data,
      start = c(a = 0, b = 1)
    )
  }
  fit <- made()
  before <- list(stats::coef(fit), stats::fitted(fit), stats::vcov(fit))
  # Another object of that name where the table is built.
  local_data <- data.frame(conc = 1:3, rate = 1:3)
  a <- nls_ame_long(fit)
  expect_identical(a$term, "conc")
  expect_equal(a$estimate, 2 * stats::coef(fit)[["b"]], tolerance = 1e-6)
  # The fit is left as it came.
  expect_equal(
    list(stats::coef(fit), stats::fitted(fit), stats::vcov(fit)),
    before
  )

  # Without `data`, a one-column matrix, and a name in backticks.
  xs <- scale(datasets::Puromycin$conc)
  rate <- datasets::Puromycin$rate
  b <- nls(rate ~ a + b * xs, start = c(a = 0, b = 1))
  expect_equal(
    nls_ame_long(b)$estimate,
    stats::coef(b)[["b"]],
    tolerance = 1e-6
  )
  # A vector beside the data, and a constant.
  d <- data.frame(rate = rate, z = seq_along(rate))
  dose <- datasets::Puromycin$conc
  half <- 0.5
  m <- nls(
    rate ~ a + b * dose * half + c1 * z,
    d,
    subset = z > 2,
    start = c(a = 0, b = 1, c1 = 0)
  )
  a <- nls_ame_long(m)
  expect_identical(a$term, c("dose", "z"))
  expect_equal(
    a$estimate,
    unname(stats::coef(m)[c("b", "c1")]) * c(0.5, 1),
    tolerance = 1e-5
  )
  d <- data.frame("my dose" = datasets::Puromycin$conc, check.names = FALSE)
  d$rate <- rate
  fit <- nls(rate ~ a + b * `my dose`, d, start = c(a = 0, b = 1))
  k <- nls_ame_long(fit)
  expect_identical(k$term, "`my dose`")
  expect_equal(k$estimate, stats::coef(fit)[["b"]], tolerance = 1e-6)
})

test_that("the table and its note", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  fit <- nls_mm_state()
  tab <- table_regression(
    fit,
    show_columns = c("b", "ame", "ame_ci"),
    labels = c(conc = "Concentration", state = "Group", Vm1 = "Vmax")
  )
  expect_identical(
    trimws(tab$Variable)[1:7],
    c(
      "Vmax",
      "Vm2",
      "K",
      "Group:",
      "treated (ref.)",
      "untreated",
      "Concentration"
    )
  )
  sentence <- paste(
    "AME of a nonlinear model: average over the observed values of the",
    "predictors. It changes with these values."
  )
  expect_match(attr(tab, "note"), sentence, fixed = TRUE)
  expect_no_match(attr(table_regression(fit), "note"), sentence, fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(
    attr(table_regression(fit, show_columns = c("b", "ame")), "note"),
    paste0(
      "AME d'un mod\u00E8le non lin\u00E9aire\u00A0: moyenne sur les ",
      "valeurs observ\u00E9es des pr\u00E9dicteurs. Elle change avec ces valeurs."
    ),
    fixed = TRUE
  )
})

test_that("the plinear algorithm and a formula without response are refused", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  pl <- nls(
    rate ~ conc / (K + conc),
    data = datasets::Puromycin,
    subset = state == "treated",
    start = c(K = 0.05),
    algorithm = "plinear"
  )
  expect_error(
    table_regression(pl, show_columns = c("b", "ame")),
    "the linear parameter is solved again from the others each time they move",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # Beside a fit that has the AME, its cells stay empty, with the reason.
  expect_warning(
    tab <- table_regression(list(pl, nls_mm()), show_columns = c("b", "ame")),
    "Write this parameter in the formula and refit with the default algorithm",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_true("conc" %in% trimws(tab$Variable))
  res <- nls(
    ~ rate - Vm * conc / (K + conc),
    data = datasets::Puromycin,
    subset = state == "treated",
    start = c(Vm = 200, K = 0.05)
  )
  expect_error(
    table_regression(res, show_columns = c("b", "ame")),
    "The formula has no response",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a formula that reads the other rows has dashes and a warning", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- datasets::Puromycin
  for (rhs in list(
    quote(a + b * (conc - mean(conc))),
    quote(a + b * conc / max(conc)),
    quote(a + b * cumsum(conc))
  )) {
    fit <- nls(
      stats::as.formula(call("~", quote(rate), rhs)),
      data = d,
      start = c(a = 1, b = 1)
    )
    expect_warning(
      a <- nls_ame_long(fit),
      "depends on the other rows of the data",
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_identical(a$term, "conc")
    expect_true(is.na(a$estimate))
  }
  # The share of a group, in a formula without a number.
  fit <- nls(
    rate ~ a + b * (state == "treated") * mean(state == "treated"),
    d,
    start = c(a = 1, b = 1)
  )
  expect_warning(
    a <- nls_ame_long(fit),
    "depends on the other rows of the data",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_identical(a$term, "stateuntreated")
  expect_true(is.na(a$estimate))
})

test_that("the AME needs a marginaleffects that leaves the fit alone", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  local_mocked_bindings(
    spicy_pkg_version = function(pkg) package_version("0.32.0")
  )
  fit <- nls_mm()
  expect_error(
    table_regression(fit, show_columns = c("b", "ame")),
    "The AME of an `nls()` fit requires marginaleffects >= 1.0.0",
    fixed = TRUE,
    class = "spicy_outdated_pkg"
  )
  expect_s3_class(table_regression(fit), "spicy_regression_table")
})

test_that("a function changed since the fit gives dashes and a warning", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  curve_of <- function(x, a, b) a + b * x
  fit <- nls(rate ~ curve_of(conc, a, b), datasets::Puromycin, c(a = 1, b = 1))
  expect_equal(
    nls_ame_long(fit)$estimate,
    stats::coef(fit)[["b"]],
    tolerance = 1e-6
  )
  curve_of <- function(x, a, b) a + 2 * b * x
  expect_warning(
    a <- nls_ame_long(fit),
    "does not give back its fitted values",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_true(is.na(a$estimate))
})

test_that("a computation that fails gives dashes and its reason", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  testthat::local_mocked_bindings(
    .spicy_avg_ame = function(...) stop("no slope today")
  )
  expect_warning(
    a <- nls_ame_long(nls_mm_state()),
    "no slope today",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_identical(a$term, c("stateuntreated", "conc"))
  expect_true(all(is.na(a$estimate)))
})

test_that("a variable without an AME keeps its row, with the reason", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- nls_data()
  # A number that selects a parameter and is one of the terms too.
  d$k <- as.integer(d$g)
  fit <- nls(
    y ~ a[k] + b * x * k,
    d,
    start = list(a = c(0, 0, 0), b = 1),
    control = nls_tight
  )
  expect_warning(
    a <- nls_ame_long(fit),
    "`k`: it selects a parameter and enters the formula as a number too",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(a$term, c("k", "x"))
  expect_true(is.na(a$estimate[1L]))
  expect_equal(
    a$estimate[2L],
    stats::coef(fit)[["b"]] * mean(d$k),
    tolerance = 1e-5
  )
  # A factor of one value.
  fit <- nls(
    y ~ a + b * w * (g == "a"),
    d,
    subset = g == "a",
    start = c(a = 0, b = 0)
  )
  expect_warning(
    a <- nls_ame_long(fit),
    "`g`: it takes one value on the rows of the fit",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(a$term, c("w", "g"))
  expect_identical(is.na(a$estimate), c(FALSE, TRUE))
  # The only variable of the formula.
  fit <- nls(y ~ b * (g == "a"), d, subset = g == "a", start = c(b = 1))
  expect_warning(
    a <- nls_ame_long(fit),
    "`g`: it takes one value on the rows of the fit",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(a$term, "g")
  expect_true(is.na(a$estimate))
  # A complex number.
  d$cplx <- complex(real = d$x, imaginary = 1)
  fit <- nls(y ~ a + b * Re(cplx) + c1 * z, d, start = c(a = 0, b = 0, c1 = 0))
  expect_warning(
    a <- nls_ame_long(fit),
    "`cplx`: it is of class `complex`",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(a$term, c("cplx", "z"))
  expect_identical(is.na(a$estimate), c(TRUE, FALSE))
  # A matrix of predictors, read by column, in a formula terms() refuses.
  d$X <- cbind(d$x, d$z)
  fit <- nls(
    y ~ a + X[, 1] * b1 + b2 * w^0.5,
    d,
    start = c(a = 0, b1 = 1, b2 = 1)
  )
  slope <- mean(0.5 / sqrt(d$w))
  expect_warning(
    a <- nls_ame_long(fit),
    "`X`: it is a matrix, and the AME moves one variable at a time",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(a$term, c("X", "w"))
  expect_identical(is.na(a$estimate), c(TRUE, FALSE))
  expect_equal(
    a$estimate[2L],
    stats::coef(fit)[["b2"]] * slope,
    tolerance = 1e-6
  )
  expect_equal(
    a$std.error[2L],
    sqrt(stats::vcov(fit)["b2", "b2"]) * slope,
    tolerance = 1e-3
  )
  # A matrix that selects a parameter.
  d$K <- cbind(as.integer(d$g), 1L)
  fit <- nls(y ~ a[K[, 1]] + b * x, d, start = list(a = c(0, 0, 0), b = 1))
  expect_warning(
    a <- nls_ame_long(fit),
    "`K`: it is a matrix, and the AME moves one variable at a time",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(a$term, c("K", "x"))
  expect_identical(is.na(a$estimate), c(TRUE, FALSE))
  expect_equal(a$estimate[2L], stats::coef(fit)[["b"]], tolerance = 1e-6)
})

test_that("a slope or an increase that does not exist empties the cells", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- datasets::Puromycin
  d$over <- pmax(d$conc - 0.06, 0)
  d$z <- rep(c(1, 2, 4), length.out = nrow(d))
  fit <- nls(
    rate ~ a + b * sqrt(over) + k * z,
    d,
    start = c(a = 1, b = 1, k = 1)
  )
  expect_warning(
    a <- nls_ame_long(fit),
    "No AME for `over`: the prediction of the model does not exist just",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(a$term, c("over", "z"))
  expect_true(is.na(a$estimate[1L]) && is.na(a$std.error[1L]))
  expect_equal(a$estimate[2L], stats::coef(fit)[["k"]], tolerance = 1e-6)
  # The increase of one unit exists, and is that of the formula.
  a <- nls_ame_long(fit, ame_type = "unit")
  expect_equal(
    a["over", "estimate"],
    stats::coef(fit)[["b"]] * mean(sqrt(d$over + 1) - sqrt(d$over)),
    tolerance = 1e-6
  )
  # One unit more leaves the domain of the logarithm.
  fit <- nls(rate ~ a + b * log(1.2 - conc), d, start = c(a = 1, b = 1))
  expect_warning(
    a <- nls_ame_long(fit, ame_type = "unit"),
    "No AME for `conc`: the prediction of the model does not exist one unit",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(a$estimate) && is.na(a$std.error))
  a <- nls_ame_long(fit)
  expect_equal(
    a$estimate,
    -stats::coef(fit)[["b"]] * mean(1 / (1.2 - d$conc)),
    tolerance = 1e-6
  )
})

test_that("a threshold has no slope, and a kink has one", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- datasets::Puromycin
  jump <- nls(rate ~ a + b * (conc > 0.3) * conc, d, start = c(a = 1, b = 1))
  expect_warning(
    a <- nls_ame_long(jump),
    "jumps at a threshold",
    class = "spicy_undefined_stat"
  )
  expect_identical(a$term, "conc")
  expect_true(is.na(a$estimate))
  kink <- nls(rate ~ a + b * pmin(conc, 0.5), d, start = c(a = 1, b = 1))
  a <- nls_ame_long(kink)
  expect_equal(
    a$estimate,
    stats::coef(kink)[["b"]] * mean(d$conc < 0.5),
    tolerance = 1e-5
  )
})
