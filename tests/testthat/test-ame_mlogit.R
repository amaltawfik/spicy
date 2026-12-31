# ---------------------------------------------------------------------------
# The average marginal effects of an mlogit fit (R/regression_ame_mlogit.R).
#
# Three oracles, none of them spicy's own code:
#   * the closed form of the multinomial logit: g mean(P_j (1 - P_j)) for the
#     own effect of an attribute of coefficient g, mean(P_j (b_j - sum_k P_k
#     b_k)) for a variable of the chooser, with the delta method on a numDeriv
#     Jacobian;
#   * mlogit's effects(), one choice situation at a time;
#   * the multinom fit of the same model, for the variables of the chooser.
# ---------------------------------------------------------------------------

.aml_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("mlogit")
}

.aml_alts <- c("beach", "boat", "charter", "pier")

.aml_wide <- function() {
  data("Fishing", package = "mlogit", envir = environment())
  Fishing$inc <- Fishing$income / 1000
  Fishing$wt <- rep_len(c(1, 1, 2, 4, 3), nrow(Fishing))
  Fishing
}

.aml_long <- function(data = .aml_wide()) {
  mlogit::dfidx(data, varying = 2:9, choice = "mode", shape = "wide")
}

# The AME rows of the table, one per effect.
.aml_rows <- function(fit, ...) {
  lg <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "ame", "ame_se", "ame_p"),
    output = "long",
    ...
  ))
  a <- lg[lg$estimate_type == "ame" & !(lg$is_reference %in% TRUE), ]
  expect_gt(nrow(a), 0L)
  a
}

# The rows of one variable, in the order of `alts`.
.aml_of <- function(a, name, alts = .aml_alts) {
  r <- a[match(paste0(name, ":", alts), a$term), ]
  expect_false(anyNA(r$term), label = name)
  expect_identical(r$outcome_level, alts)
  r
}

# mean over the situations of f(P), its delta-method SE by numDeriv, for the
# model `mode ~ price + catch | inc` on the columns of the wide data `d`. `f`
# reads the coefficients and the probabilities; `w` weighs the situations.
.aml_oracle <- function(fit, d, f, V = stats::vcov(fit), w = NULL) {
  w <- if (is.null(w)) rep(1, nrow(d)) else w
  X <- lapply(.aml_alts, function(a) {
    asc <- as.numeric(.aml_alts[-1L] == a)
    out <- cbind(
      matrix(asc, nrow(d), 3L, byrow = TRUE),
      d[[paste0("price.", a)]],
      d[[paste0("catch.", a)]],
      outer(d$inc, asc)
    )
    colnames(out) <- c(
      paste0("(Intercept):", .aml_alts[-1L]),
      "price",
      "catch",
      paste0("inc:", .aml_alts[-1L])
    )
    out[, names(stats::coef(fit))]
  })
  value <- function(b) {
    eta <- vapply(X, function(x) drop(x %*% b), numeric(nrow(d)))
    P <- exp(eta) / rowSums(exp(eta))
    colnames(P) <- .aml_alts
    colSums(w * f(b, P)) / sum(w)
  }
  b <- stats::coef(fit)
  J <- numDeriv::jacobian(function(p) value(stats::setNames(p, names(b))), b)
  list(est = unname(value(b)), se = sqrt(rowSums((J %*% V) * J)))
}

# The linear predictors of the coefficients of `fit`, a row per situation, and
# their probabilities: mlogit() may keep those of one more step.
.aml_eta <- function(fit) {
  eta <- drop(stats::model.matrix(fit) %*% stats::coef(fit))
  eta[is.na(eta)] <- -Inf
  matrix(eta, ncol = ncol(fit$probabilities), byrow = TRUE)
}
.aml_prob <- function(fit) {
  eta <- .aml_eta(fit)
  p <- exp(eta - apply(eta, 1L, max))
  p / rowSums(p)
}

.aml_own <- function(v) function(b, P) b[[v]] * P * (1 - P)
.aml_inc <- function(b, P) {
  bj <- c(0, b[paste0("inc:", .aml_alts[-1L])])
  P * (matrix(bj, nrow(P), 4L, byrow = TRUE) - drop(P %*% bj))
}

.aml_expect <- function(r, or) {
  expect_equal(r$estimate, or$est, tolerance = 1e-6)
  expect_equal(r$std.error, or$se, tolerance = 1e-5)
}


# ---- Against the closed form ------------------------------------------------

test_that("own effects and effects of the chooser meet the closed form", {
  .aml_skip()
  skip_if_not_installed("numDeriv")
  d <- .aml_wide()
  fit <- mlogit::mlogit(mode ~ price + catch | inc, data = .aml_long(d))
  a <- .aml_rows(fit)
  expect_identical(nrow(a), 12L)
  .aml_expect(.aml_of(a, "price"), .aml_oracle(fit, d, .aml_own("price")))
  .aml_expect(.aml_of(a, "catch"), .aml_oracle(fit, d, .aml_own("catch")))
  .aml_expect(.aml_of(a, "inc"), .aml_oracle(fit, d, .aml_inc))
  # The effects of a variable of the chooser sum to zero.
  expect_equal(sum(.aml_of(a, "inc")$estimate), 0, tolerance = 1e-9)
  expect_equal(a$statistic, a$estimate / a$std.error, tolerance = 1e-10)
  # The reference alternative takes no part in the choice of the effects. The
  # two optimizations end 5e-10 from each other and 1e-7 from the maximum (30
  # times that is below the tolerance).
  long <- .aml_long(d)
  b <- .aml_rows(
    mlogit::mlogit(mode ~ price + catch | inc, long, reflevel = "pier")
  )
  for (v in c("price", "catch", "inc")) {
    x <- .aml_of(a, v)
    y <- .aml_of(b, v)
    expect_equal(y$estimate, x$estimate, tolerance = 1e-5)
    expect_equal(y$std.error, x$std.error, tolerance = 1e-5)
  }
})

test_that("the effects are the mean of mlogit's effects() over the situations", {
  .aml_skip()
  d <- .aml_wide()[1:40, ]
  long <- .aml_long(d)
  fit <- mlogit::mlogit(mode ~ price + catch | inc, data = long)
  a <- .aml_rows(fit)
  # The attributes of one situation, a row per alternative.
  attribute <- function(v, i) unlist(d[i, paste0(v, ".", .aml_alts)])
  mean_of <- function(v) {
    e <- lapply(seq_len(nrow(d)), function(i) {
      one <- data.frame(
        price = attribute("price", i),
        catch = attribute("catch", i),
        inc = d$inc[i]
      )
      stats::effects(fit, covariate = v, data = one)
    })
    Reduce(`+`, e) / length(e)
  }
  own <- mean_of("price")
  expect_identical(dim(own), c(4L, 4L))
  expect_equal(
    .aml_of(a, "price")$estimate,
    unname(diag(own)),
    tolerance = 1e-5
  )
  expect_equal(
    .aml_of(a, "inc")$estimate,
    as.vector(mean_of("inc")),
    tolerance = 1e-5
  )
})

test_that("weights enter the average, and the SE takes the shown variance", {
  .aml_skip()
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("sandwich")
  d <- .aml_wide()
  d$cl <- rep_len(1:200, nrow(d))
  long <- .aml_long(d)
  fw <- mlogit::mlogit(mode ~ price + catch | inc, long, weights = wt)
  a <- .aml_rows(fw)
  or <- .aml_oracle(fw, d, .aml_own("price"), w = d$wt)
  .aml_expect(.aml_of(a, "price"), or)
  .aml_expect(.aml_of(a, "inc"), .aml_oracle(fw, d, .aml_inc, w = d$wt))
  # Without them, the average of the same fit is another one.
  flat <- .aml_oracle(fw, d, .aml_own("price"))
  expect_gt(max(abs(flat$est / or$est - 1)), 1e-3)

  fit <- mlogit::mlogit(mode ~ price + catch | inc, long)
  V <- sandwich::vcovCL(fit, cluster = d$cl)
  a <- .aml_rows(fit, vcov = "CR1", cluster = ~cl)
  or <- .aml_oracle(fit, d, .aml_own("catch"), V = V)
  .aml_expect(.aml_of(a, "catch"), or)
  model <- .aml_oracle(fit, d, .aml_own("catch"))
  expect_gt(max(abs(model$se / or$se - 1)), 1e-3)
})

test_that("a situation without an alternative counts for 0 in its effect", {
  .aml_skip()
  d <- .aml_wide()
  long <- .aml_long(d)
  i <- as.integer(mlogit::idx(long, 1))
  gone <- mlogit::idx(long, 2) == "pier" & i %% 5L == 0L & !long$mode
  expect_gt(sum(gone), 100L)
  fit <- mlogit::mlogit(mode ~ price | inc, data = long[!gone, ])
  P <- .aml_prob(fit)
  expect_identical(sum(P == 0), sum(gone))
  g <- stats::coef(fit)[["price"]]
  a <- .aml_rows(fit)
  expect_equal(
    .aml_of(a, "price")$estimate,
    unname(colMeans(g * P * (1 - P))),
    tolerance = 1e-6
  )
  expect_equal(sum(.aml_of(a, "inc")$estimate), 0, tolerance = 1e-9)
  # The weight of a situation is read on the rows it has.
  first <- mlogit::idx(long, 2) == "beach" & i %% 5L == 0L & !long$mode
  expect_gt(sum(first), 100L)
  part <- long[!first, ]
  fw <- mlogit::mlogit(mode ~ price | inc, data = part, weights = wt)
  expect_equal(.fit_prior_weights(fw), d$wt)
  P <- .aml_prob(fw)
  g <- stats::coef(fw)[["price"]]
  expect_equal(
    .aml_of(.aml_rows(fw), "price")$estimate,
    unname(colSums(d$wt * g * P * (1 - P)) / sum(d$wt)),
    tolerance = 1e-6
  )
})


# ---- The terms that hold the variable ----------------------------------------

test_that("a transformed attribute has its effect per unit of the variable", {
  .aml_skip()
  long <- .aml_long()
  fit <- mlogit::mlogit(
    mode ~ log(price) + catch:inc | log(inc),
    data = long
  )
  P <- .aml_prob(fit)
  by_alt <- function(v) matrix(long[[v]], ncol = 4L, byrow = TRUE)
  b <- stats::coef(fit)
  a <- .aml_rows(fit)
  expect_equal(
    .aml_of(a, "price")$estimate,
    unname(colMeans(b[["log(price)"]] * P * (1 - P) / by_alt("price"))),
    tolerance = 1e-5
  )
  expect_equal(
    .aml_of(a, "catch")$estimate,
    unname(colMeans(b[["catch:inc"]] * P * (1 - P) * by_alt("inc"))),
    tolerance = 1e-5
  )
  # `inc` enters two terms: its effect counts both, on a row of its own.
  bj <- c(0, b[paste0("log(inc):", .aml_alts[-1L])])
  slope <- outer(1 / by_alt("inc")[, 1L], bj) +
    b[["catch:inc"]] * by_alt("catch")
  expect_equal(
    .aml_of(a, "inc")$estimate,
    unname(colMeans(P * (slope - rowSums(P * slope)))),
    tolerance = 1e-5
  )
  # Alone in its term, it takes the row of its coefficient, and the note says
  # that the two are not per the same unit.
  own <- mlogit::mlogit(mode ~ price | log(inc), data = long)
  .aml_of(.aml_rows(own), "log(inc)")
  sentence <- "AME of a transformed predictor: per unit of the variable itself."
  note <- function(fit) {
    attr(table_regression(fit, show_columns = c("b", "ame")), "note")
  }
  expect_match(note(own), sentence, fixed = TRUE)
  plain <- mlogit::mlogit(mode ~ price | inc, data = long)
  expect_no_match(note(plain), sentence, fixed = TRUE)
})

test_that("a categorical attribute moves in one alternative at a time", {
  .aml_skip()
  long <- .aml_long()
  long$dear <- factor(ifelse(long$price > 60, "yes", "no"))
  fit <- mlogit::mlogit(mode ~ dear + catch, data = long)
  eta <- .aml_eta(fit)
  now <- matrix(long$dear == "yes", ncol = 4L, byrow = TRUE)
  b <- stats::coef(fit)[["dearyes"]]
  own <- vapply(
    1:4,
    function(j) {
      p <- function(to) {
        e <- eta
        e[, j] <- e[, j] + b * (to - now[, j])
        exp(e[, j]) / rowSums(exp(e))
      }
      mean(p(1) - p(0))
    },
    numeric(1)
  )
  a <- .aml_rows(fit)
  expect_equal(.aml_of(a, "dearyes")$estimate, own, tolerance = 1e-6)
  # An attribute whose coefficient goes by alternative shares its rows.
  fit <- mlogit::mlogit(mode ~ price | inc | catch, data = long)
  P <- .aml_prob(fit)
  b <- stats::coef(fit)[paste0("catch:", .aml_alts)]
  a <- .aml_rows(fit)
  expect_equal(
    .aml_of(a, "catch")$estimate,
    unname(b * colMeans(P * (1 - P))),
    tolerance = 1e-6
  )
})

# A simulated choice whose predictors are those of the chooser, and the two
# fits of one model of it.
.aml_twin_data <- function(n = 900) {
  set.seed(20261229)
  d <- data.frame(
    x = stats::rnorm(n),
    z = stats::runif(n, 0.1, 1.1),
    g = factor(sample(c("a", "b", "c"), n, TRUE)),
    s = sample(c("p", "q"), n, TRUE),
    l = stats::runif(n) > 0.5,
    o = stats::rbinom(n, 1, 0.4),
    k = sample(3:5, n, TRUE),
    wt = sample(1:3, n, TRUE)
  )
  eta <- cbind(
    0,
    0.3 + 0.6 * d$x - 0.4 * (d$g == "b"),
    -0.2 - 0.5 * d$x + 0.7 * (d$g == "c") + 0.4 * d$x * d$z
  )
  u <- eta - log(-log(matrix(stats::runif(3 * n), n)))
  d$y <- factor(c("u", "v", "w")[max.col(u)])
  d$x[c(3, 50, 77)] <- NA
  d$g[10] <- NA
  d
}

.aml_twins <- function(d, rhs, ...) {
  long <- mlogit::dfidx(d, shape = "wide", choice = "y")
  dots <- as.list(substitute(list(...)))[-1L]
  both <- list(
    c(
      list(quote(mlogit::mlogit), str2lang(paste("y ~ 0 |", rhs))),
      list(data = quote(long), tol = 1e-12),
      dots
    ),
    c(
      list(quote(nnet::multinom), str2lang(paste("y ~", rhs))),
      list(data = quote(d), trace = FALSE, reltol = 1e-14, maxit = 1000),
      dots
    )
  )
  lapply(both, function(cl) eval(as.call(cl)))
}

# The AME of the mlogit fit against those of its multinom twin.
.aml_expect_twins <- function(fits, names, se = TRUE, ...) {
  a <- .aml_rows(fits[[1L]], ...)
  b <- .aml_rows(fits[[2L]], ...)
  b$term <- sub("^(.*?): (.*)$", "\\2:\\1", b$term, perl = TRUE)
  lev <- c("u", "v", "w")
  expect_setequal(a$term, as.vector(outer(names, lev, paste, sep = ":")))
  for (v in names) {
    x <- .aml_of(a, v, lev)
    y <- .aml_of(b, v, lev)
    expect_equal(x$estimate, y$estimate, tolerance = 1e-4, label = v)
    if (se) {
      expect_equal(x$std.error, y$std.error, tolerance = 1e-3, label = v)
    }
  }
}

test_that("the effects of the chooser are those of the multinom twin", {
  .aml_skip()
  skip_if_not_installed("nnet")
  skip_if_not_installed("marginaleffects")
  d <- .aml_twin_data()
  # Missing values, a factor, an interaction, a subset.
  .aml_expect_twins(.aml_twins(d, "x * z + g"), c("x", "z", "gb", "gc"))
  .aml_expect_twins(
    .aml_twins(d, "x + g", subset = z > 0.3),
    c("x", "gb", "gc")
  )
  # A 0/1 number, a character, a logical, factor() of a number.
  .aml_expect_twins(
    .aml_twins(d, "log(z) + s + l + o + factor(k)"),
    c("log(z)", "sq", "lTRUE", "o", "factor(k)4", "factor(k)5")
  )
  # Terms that read the other rows are held at the values of the fit.
  .aml_expect_twins(
    .aml_twins(d, "poly(z, 2) + I(k - mean(k))"),
    c("z", "I(k - mean(k))")
  )
  # The weights: mlogit divides them by their mean, so the SE differ.
  .aml_expect_twins(
    .aml_twins(d, "x + g", weights = wt),
    c("x", "gb", "gc"),
    se = FALSE
  )
})

test_that("`ame_type` moves the predictor by one unit or one SD", {
  .aml_skip()
  skip_if_not_installed("nnet")
  skip_if_not_installed("marginaleffects")
  d <- .aml_twin_data()
  fits <- .aml_twins(d, "x + z")
  .aml_expect_twins(fits, c("x", "z"), ame_type = "unit")
  .aml_expect_twins(fits, c("x", "z"), ame_type = "sd")
  .aml_expect_twins(
    .aml_twins(d, "x + z", weights = wt),
    c("x", "z"),
    se = FALSE,
    ame_type = "sd"
  )
  # The SD of an attribute is that of all its rows, each with the weight of
  # its situation (the weights brought to the number of rows).
  d <- .aml_wide()
  long <- .aml_long(d)
  sd_of <- function(w) {
    w <- w / mean(w)
    m <- mean(w * long$price)
    sqrt(sum(w * (long$price - m)^2) / (length(w) - 1))
  }
  by_sd <- function(fit, size, w) {
    eta <- .aml_eta(fit)
    P <- .aml_prob(fit)
    step <- stats::coef(fit)[["price"]] * size
    vapply(
      1:4,
      function(j) {
        e <- eta
        e[, j] <- e[, j] + step
        change <- exp(e[, j]) / rowSums(exp(e)) - P[, j]
        sum(w * change) / sum(w)
      },
      numeric(1)
    )
  }
  fit <- mlogit::mlogit(mode ~ price, data = long)
  a <- .aml_rows(fit, ame_type = "sd")
  own <- by_sd(fit, stats::sd(long$price), rep(1, nrow(d)))
  expect_equal(.aml_of(a, "price")$estimate, own, tolerance = 1e-6)
  fit <- mlogit::mlogit(mode ~ price, data = long, weights = wt)
  a <- .aml_rows(fit, ame_type = "sd")
  own <- by_sd(fit, sd_of(long$wt), d$wt)
  expect_equal(.aml_of(a, "price")$estimate, own, tolerance = 1e-6)
  # The SD without the weights is another one.
  expect_gt(abs(sd_of(long$wt) / stats::sd(long$price) - 1), 1e-3)
})

test_that("a constant of the chooser has its slope, and no effect of its SD", {
  .aml_skip()
  long <- .aml_long()
  long$k5 <- 5
  fit <- mlogit::mlogit(mode ~ price | 0 + k5, data = long)
  P <- .aml_prob(fit)
  g <- c(0, stats::coef(fit)[paste0("k5:", .aml_alts[-1L])])
  g <- matrix(g, nrow(P), 4L, byrow = TRUE)
  a <- .aml_rows(fit)
  expect_equal(
    .aml_of(a, "k5")$estimate,
    unname(colMeans(P * (g - rowSums(P * g)))),
    tolerance = 1e-6
  )
  expect_true(all(.aml_of(a, "k5")$std.error > 0))
  # As in the table of a glm, an effect of 0 without a standard error.
  a <- .aml_rows(fit, ame_type = "sd")
  expect_equal(.aml_of(a, "k5")$estimate, rep(0, 4L), tolerance = 1e-12)
  expect_true(all(is.na(.aml_of(a, "k5")$std.error)))
  expect_true(all(.aml_of(a, "price")$std.error > 0))
})

test_that("a factor reordered in the formula is compared with its reference", {
  .aml_skip()
  d <- .aml_twin_data()
  d$g2 <- stats::relevel(d$g, "b")
  long <- mlogit::dfidx(d, shape = "wide", choice = "y")
  a <- .aml_rows(mlogit::mlogit(y ~ 0 | relevel(g, "b") + x, data = long))
  b <- .aml_rows(mlogit::mlogit(y ~ 0 | g2 + x, data = long))
  lev <- c("u", "v", "w")
  for (l in c("a", "c")) {
    x <- .aml_of(a, paste0("relevel(g, \"b\")", l), lev)
    y <- .aml_of(b, paste0("g2", l), lev)
    expect_equal(x$estimate, y$estimate, tolerance = 1e-8)
    expect_equal(x$std.error, y$std.error, tolerance = 1e-8)
  }
  # A term that joins levels has the effect of each level of the variable.
  a <- .aml_rows(mlogit::mlogit(y ~ 0 | I(g == "c") + x, data = long))
  expect_equal(.aml_of(a, "gb", lev)$estimate, rep(0, 3L))
  expect_gt(abs(.aml_of(a, "gc", lev)$estimate[3L]), 0.05)
  # So has a factor() of a number that joins some of its values.
  d$k2 <- as.numeric(d$k == 5)
  long <- mlogit::dfidx(d, shape = "wide", choice = "y")
  a <- .aml_rows(mlogit::mlogit(
    y ~ 0 | factor(k, 3:5, c("low", "low", "high")) + x,
    data = long
  ))
  b <- .aml_rows(mlogit::mlogit(y ~ 0 | k2 + x, data = long))
  expect_equal(.aml_of(a, "k4", lev)$estimate, rep(0, 3L))
  expect_equal(
    .aml_of(a, "k5", lev)$estimate,
    .aml_of(b, "k2", lev)$estimate,
    tolerance = 1e-8
  )
})

test_that("a column of one value takes part in the terms that hold it", {
  .aml_skip()
  long <- .aml_long()
  long$top <- max(long$price) + 1
  long$only <- factor("a")
  fit <- mlogit::mlogit(
    mode ~ log(top - price) + I((only == "a") * catch) | 0,
    data = long
  )
  expect_no_warning(a <- .aml_rows(fit))
  expect_setequal(sub(":.*$", "", a$term), c("price", "top", "catch"))
  # d log(top - price) / d top, the same in every alternative but by price.
  P <- .aml_prob(fit)
  slope <- stats::coef(fit)[["log(top - price)"]] /
    matrix(long$top - long$price, ncol = 4L, byrow = TRUE)
  expect_equal(
    .aml_of(a, "top")$estimate,
    unname(colMeans(P * (slope - rowSums(P * slope)))),
    tolerance = 1e-5
  )
  expect_equal(
    .aml_of(a, "price")$estimate,
    unname(colMeans(-slope * P * (1 - P))),
    tolerance = 1e-5
  )
})


# ---- The data ----------------------------------------------------------------

test_that("the data are read as mlogit() reads them", {
  .aml_skip()
  wide <- .aml_wide()
  long <- .aml_long(wide)
  a <- .aml_rows(mlogit::mlogit(mode ~ price | inc, data = long))
  same <- function(fit) {
    b <- .aml_rows(fit)
    expect_identical(b$term, a$term)
    expect_equal(b$estimate, a$estimate, tolerance = 1e-8)
    expect_equal(b$std.error, a$std.error, tolerance = 1e-8)
  }
  # In the wide shape, inside a function, with a constant of the workspace.
  same(mlogit::mlogit(
    mode ~ price | inc,
    data = wide,
    shape = "wide",
    varying = 2:9
  ))
  inside <- function() {
    own <- long
    mlogit::mlogit(mode ~ price | inc, data = own)
  }
  same(inside())
  shift <- 50
  same(mlogit::mlogit(mode ~ I(price - shift) | inc, data = long))
  # A choice set reduced to some alternatives.
  three <- c("beach", "boat", "pier")
  fit <- mlogit::mlogit(mode ~ price | inc, long, alt.subset = three)
  P <- .aml_prob(fit)
  g <- stats::coef(fit)[["price"]]
  expect_equal(
    .aml_of(.aml_rows(fit), "price", three)$estimate,
    unname(colMeans(g * P * (1 - P))),
    tolerance = 1e-6
  )
  # No predictor, no effect.
  empty <- mlogit::mlogit(mode ~ 1, data = long)
  expect_warning(
    lg <- as.data.frame(table_regression(
      empty,
      show_columns = c("b", "ame"),
      output = "long"
    )),
    "the model has no predictor of its outcome",
    class = "spicy_fallback"
  )
  expect_identical(unique(lg$estimate_type), "B")
})

# mlogit() evaluates a term on the rows of `subset`, those of the alternatives
# that `alt.subset` leaves out included, and fills the absent alternatives
# afterwards.
test_that("a term that reads the other rows is held on the rows of the fit", {
  .aml_skip()
  long <- .aml_long()
  i <- as.integer(mlogit::idx(long, 1))
  gone <- mlogit::idx(long, 2) == "pier" & i %% 5L == 0L & !long$mode
  expect_gt(sum(gone), 100L)
  part <- long[!gone, ]
  term <- "I(price - mean(price))"
  f <- mode ~ I(price - mean(price)) | inc
  three <- c("beach", "boat", "pier")
  fits <- list(
    mlogit::mlogit(f, data = part),
    mlogit::mlogit(f, data = long, alt.subset = three),
    mlogit::mlogit(f, data = part, subset = inc > 2, alt.subset = three)
  )
  # The mean is not that of the rows of the fit alone.
  used <- fits[[2L]]$model
  expect_gt(abs(mean(used[[term]])), 0.1)
  for (fit in fits) {
    P <- .aml_prob(fit)
    expect_no_warning(a <- .aml_rows(fit))
    expect_equal(
      .aml_of(a, "price", colnames(fit$probabilities))$estimate,
      stats::coef(fit)[[term]] * colMeans(P * (1 - P)),
      tolerance = 1e-6
    )
  }
})

# The table of `fit` with an AME column, its AME refused with a warning that
# matches `why`.
.aml_expect_empty <- function(fit, why) {
  w <- expect_warning(
    r <- table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long"
    ),
    class = "spicy_fallback"
  )
  expect_match(conditionMessage(w), why, fixed = TRUE)
  lg <- as.data.frame(r)
  expect_true("B" %in% lg$estimate_type)
  expect_false("ame" %in% lg$estimate_type)
}

test_that("data that are not those of the fit give no AME, with the reason", {
  .aml_skip()
  long <- .aml_long()
  long$g <- factor(ifelse(long$inc > 4, "hi", ifelse(long$inc > 2, "mi", "lo")))
  long$wide <- withr::with_seed(7, exp(stats::runif(nrow(long), 0, log(5e4))))
  fit <- mlogit::mlogit(
    mode ~ price + log(catch) + wide | inc + g,
    data = long
  )
  whole <- long
  other <- function(v) {
    sprintf(
      "the data of the fit are no longer those it was fitted on (`%s` differs).",
      v
    )
  }
  # One value, a small one beside much larger ones; the values in another
  # order; one level.
  long$price[10] <- long$price[10] + 0.01
  .aml_expect_empty(fit, other("price"))
  long <- whole
  i <- which.min(long$wide)
  long$wide[i] <- long$wide[i] + 0.01
  expect_lt(0.01 / max(long$wide), 1e-6)
  .aml_expect_empty(fit, other("wide"))
  long <- whole
  long$catch <- rev(long$catch)
  .aml_expect_empty(fit, other("log(catch)"))
  long <- whole
  long$g[1:4] <- setdiff(levels(long$g), as.character(long$g[1]))[1]
  .aml_expect_empty(fit, other("g"))
  # A value added to every row leaves the probabilities as they are.
  long <- whole
  long$price <- long$price + 1
  .aml_expect_empty(fit, other("price"))
  # A column that is no longer a number.
  long <- whole
  long$price <- as.character(long$price)
  .aml_expect_empty(fit, other("price"))
  # The rows in another order are found by their index.
  long <- whole
  before <- .aml_rows(fit)
  long <- whole[rev(seq_len(nrow(whole))), ]
  after <- .aml_rows(fit)
  expect_equal(after$estimate, before$estimate, tolerance = 1e-10)
  expect_equal(after$std.error, before$std.error, tolerance = 1e-10)
  long <- whole
  fit <- mlogit::mlogit(mode ~ price | inc, data = long)
  long <- whole[-(1:8), ]
  .aml_expect_empty(fit, "the rows of the fit are no longer found in its data.")
  long <- whole
  outside <- function(f) {
    held <- long
    mlogit::mlogit(f, data = held)
  }
  .aml_expect_empty(
    outside(mode ~ price | inc),
    "its data, `held`, are not found."
  )
  .aml_expect_empty(
    mlogit::mlogit(mode ~ price | rank(inc), data = long),
    "the value of `rank(inc)` depends on the other rows of the data"
  )
})

# mlogit() stops on `ftol` before it moves its coefficients, and keeps the
# probabilities of the step it leaves out. The effects are those of the
# coefficients.
test_that("a fit whose probabilities are a step ahead has its AME", {
  .aml_skip()
  skip_if_not_installed("numDeriv")
  d <- .aml_wide()
  d$cat <- factor(cut(d$inc, c(0, 2, 5, 99), labels = c("lo", "mi", "hi")))
  long <- .aml_long(d)
  ahead <- function(fit) max(abs(.aml_prob(fit) - fit$probabilities))
  fit <- mlogit::mlogit(mode ~ price + catch | inc, data = long, ftol = 1)
  expect_gt(ahead(fit), 1e-4)
  expect_no_warning(a <- .aml_rows(fit))
  .aml_expect(.aml_of(a, "price"), .aml_oracle(fit, d, .aml_own("price")))
  .aml_expect(.aml_of(a, "inc"), .aml_oracle(fit, d, .aml_inc))
  # With weights, a factor, a basis and a term that reads the other rows.
  fit <- mlogit::mlogit(
    mode ~ poly(price, 2) + I(catch - mean(catch)) | cat,
    data = long,
    weights = wt,
    ftol = 0.1
  )
  expect_gt(ahead(fit), 1e-4)
  expect_no_warning(a <- .aml_rows(fit))
  expect_true(all(is.finite(a$estimate) & a$std.error > 0))
})

test_that("contrasts changed since the fit give no AME, with the reason", {
  .aml_skip()
  long <- .aml_long()
  long$cat <- factor(cut(
    long$inc,
    c(0, 2, 5, 99),
    labels = c("lo", "mi", "hi")
  ))
  ame_of <- function(fit) {
    a <- .aml_rows(fit)
    a[order(a$term), c("term", "estimate", "std.error")]
  }
  ref <- ame_of(mlogit::mlogit(mode ~ price | cat, data = long))
  fit <- withr::with_options(
    list(contrasts = c("contr.sum", "contr.poly")),
    {
      fit <- mlogit::mlogit(mode ~ price | cat, data = long)
      expect_equal(ame_of(fit), ref, tolerance = 1e-5, ignore_attr = TRUE)
      fit
    }
  )
  # The coefficients of `contr.helmert` bear the names of those of the fit.
  withr::local_options(contrasts = c("contr.helmert", "contr.poly"))
  why <- "the contrasts of its factors are no longer those it was fitted with."
  .aml_expect_empty(fit, why)
  withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
  .aml_expect_empty(fit, why)
})

test_that("a value without prediction beside it empties the cells", {
  .aml_skip()
  long <- .aml_long()
  long$over <- pmax(long$price - 20, 0)
  expect_gt(sum(long$over == 0), 100L)
  # The AME of a table that empties those of `over`, with its reason.
  others <- function(fit, why, ...) {
    w <- expect_warning(
      a <- .aml_rows(fit, ...),
      class = "spicy_undefined_stat"
    )
    expect_match(conditionMessage(w), why, fixed = TRUE)
    lost <- a[grepl("over", a$term, fixed = TRUE), ]
    expect_gt(nrow(lost), 0L)
    expect_true(all(is.na(lost$estimate) & is.na(lost$std.error)))
    a
  }
  # The square root has no slope at 0; x^1.5 has one, 0, but no prediction
  # below. The other predictor keeps its effects, those of the closed form.
  below <- "No AME for `over`: the prediction of the model does not exist just"
  for (f in c(
    mode ~ sqrt(over) + catch | inc,
    mode ~ I(over^1.5) + catch | inc
  )) {
    fit <- eval(bquote(mlogit::mlogit(.(f), data = long)))
    a <- others(fit, below)
    P <- .aml_prob(fit)
    expect_equal(
      .aml_of(a, "catch")$estimate,
      unname(stats::coef(fit)[["catch"]] * colMeans(P * (1 - P))),
      tolerance = 1e-6
    )
    # The change for one unit is defined.
    a <- .aml_rows(fit, ame_type = "unit")
    expect_true(all(is.finite(.aml_of(a, "over")$estimate)))
  }
  # One unit above the largest value of a bounded term.
  long$top <- max(long$price)
  fit <- mlogit::mlogit(mode ~ sqrt(top - price) + catch | 0, data = long)
  w <- expect_warning(
    a <- .aml_rows(fit, ame_type = "unit"),
    class = "spicy_undefined_stat"
  )
  expect_match(
    conditionMessage(w),
    "No AME for `price`: the prediction of the model does not exist one unit",
    fixed = TRUE
  )
  expect_warning(
    .aml_rows(fit, ame_type = "sd"),
    "does not exist one standard deviation above",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  # The cells of the only predictor are empty.
  alone <- mlogit::mlogit(mode ~ sqrt(over) | 0, data = long)
  expect_warning(
    lg <- as.data.frame(table_regression(
      alone,
      show_columns = c("b", "ame"),
      output = "long"
    )),
    class = "spicy_undefined_stat"
  )
  expect_true(all(is.na(lg$estimate[lg$estimate_type == "ame"])))
})

# `log()` bends within a step scaled on the whole range near the small values
# of a predictor over several orders of magnitude, `sqrt()` near its smallest.
# A large mean leaves few digits to a small step.
test_that("the slope of a skewed or a large predictor is its derivative", {
  .aml_skip()
  d <- .aml_wide()
  withr::with_seed(7, {
    d$rich <- exp(stats::rnorm(nrow(d), 0, 3))
    long <- .aml_long(d)
    n <- nrow(long)
    long$wide <- exp(stats::runif(n, 0, log(5e4)))
    long$skew <- exp(stats::rnorm(n, 0, 3))
    long$date <- 1.7e9 + stats::rnorm(n)
    long$far <- 1e13 + stats::rnorm(n)
  })
  # The first coefficient times `of`, the derivative of its term.
  own <- function(f, v, of) {
    fit <- eval(bquote(mlogit::mlogit(.(f), data = long)))
    P <- .aml_prob(fit)
    of <- matrix(rep_len(of, n), ncol = 4L, byrow = TRUE)
    expect_no_warning(a <- .aml_rows(fit))
    expect_equal(
      .aml_of(a, v)$estimate,
      stats::coef(fit)[[1L]] * colMeans(P * (1 - P) * of),
      tolerance = 1e-5,
      label = deparse1(f)
    )
  }
  own(mode ~ log(wide) + catch | 0, "wide", 1 / long$wide)
  own(mode ~ log(skew) + catch | 0, "skew", 1 / long$skew)
  own(mode ~ sqrt(skew) + catch | 0, "skew", 1 / (2 * sqrt(long$skew)))
  own(mode ~ I(date - 1.7e9) + catch | 0, "date", 1)
  own(mode ~ I(far - 1e13) + catch | 0, "far", 1)
  # A predictor of the chooser.
  fit <- mlogit::mlogit(mode ~ price | log(rich), data = long)
  P <- .aml_prob(fit)
  g <- c(0, stats::coef(fit)[paste0("log(rich):", .aml_alts[-1L])])
  g <- outer(1 / d$rich, g)
  expect_equal(
    .aml_of(.aml_rows(fit), "log(rich)")$estimate,
    unname(colMeans(P * (g - rowSums(P * g)))),
    tolerance = 1e-5
  )
})

# These values are 2 apart: the smallest step they tell is wide on the curve.
test_that("an attribute that tells no step small enough has no slope", {
  .aml_skip()
  long <- .aml_long()
  long$far <- 1e16 + long$price
  fit <- mlogit::mlogit(mode ~ I(far - 1e16) + catch | 0, data = long)
  w <- expect_warning(a <- .aml_rows(fit), class = "spicy_undefined_stat")
  expect_match(conditionMessage(w), "does not settle", fixed = TRUE)
  expect_true(all(is.na(.aml_of(a, "far")$estimate)))
  expect_true(all(is.finite(.aml_of(a, "catch")$estimate)))
})

test_that("a predictor whose prediction jumps has no slope", {
  .aml_skip()
  skip_if_not_installed("marginaleffects")
  long <- .aml_long()
  slope <- function(fit) {
    w <- expect_warning(
      r <- table_regression(fit, show_columns = c("b", "ame")),
      class = "spicy_undefined_stat"
    )
    expect_match(conditionMessage(w), "No AME for `inc`", fixed = TRUE)
    expect_match(attr(r, "note"), "modeled with a threshold", fixed = TRUE)
    expect_warning(a <- .aml_rows(fit), class = "spicy_undefined_stat")
    a
  }
  # By the formula alone, then by the values of the term.
  a <- slope(mlogit::mlogit(mode ~ price | cut(inc, 3), data = long))
  expect_true(all(is.finite(.aml_of(a, "price")$estimate)))
  expect_false(any(grepl("inc", a$term) & !is.na(a$estimate)))
  step <- mlogit::mlogit(mode ~ price | ifelse(inc > 3, inc, 0), data = long)
  a <- slope(step)
  expect_false(any(grepl("inc", a$term) & !is.na(a$estimate)))
  # The change for one unit is defined.
  a <- .aml_rows(step, ame_type = "unit")
  expect_true(all(is.finite(a$estimate)))
})


# ---- The refusals -------------------------------------------------------------

test_that("another model than the multinomial logit has no AME, and says why", {
  .aml_skip()
  long <- .aml_long()
  closed <- "The AME is computed for the multinomial logit alone."
  refused <- function(fit, why) {
    e <- expect_error(
      table_regression(fit, show_columns = c("b", "ame")),
      class = "spicy_invalid_input"
    )
    expect_match(conditionMessage(e), why, fixed = TRUE)
  }
  het <- mlogit::mlogit(mode ~ price | 0, data = long, heterosc = TRUE)
  refused(het, closed)
  refused(
    mlogit::mlogit(
      mode ~ price + catch | 0,
      data = long,
      nests = list(shore = c("beach", "pier"), sea = c("boat", "charter"))
    ),
    closed
  )
  # The refusal reads the parameters of a fit by simulation, not their values:
  # it stays at its starting values, and the table says so.
  few <- long[as.integer(mlogit::idx(long, 1)) <= 100, ]
  at_start <- function(fit) {
    expect_warning(refused(fit, closed), class = "spicy_nonconvergence")
  }
  at_start(mlogit::mlogit(
    mode ~ price + catch | 0,
    data = few,
    probit = TRUE,
    R = 5,
    iterlim = 0
  ))
  # The coefficient of a law "zbu" or "zbt" varies without a scale to
  # estimate: the fit has the parameters of a multinomial logit.
  for (law in c("n", "zbu", "zbt")) {
    mixed <- mlogit::mlogit(
      mode ~ price + catch | 0,
      data = few,
      rpar = c(catch = law),
      R = 5,
      iterlim = 0
    )
    expect_identical(sum(mixed$npar), if (law == "n") 3L else 2L)
    at_start(mixed)
  }
  # The draws of a fit without random coefficients change nothing.
  drawn <- mlogit::mlogit(mode ~ price + catch | 0, data = few, R = 5)
  expect_true(all(is.finite(.aml_rows(drawn)$estimate)))
  # Beside a multinomial logit, its cells stay empty.
  ml <- mlogit::mlogit(mode ~ price | 0, data = long)
  w <- expect_warning(
    r <- table_regression(
      list(ml, het),
      show_columns = c("b", "ame"),
      output = "long"
    ),
    class = "spicy_fallback"
  )
  expect_match(
    conditionMessage(w),
    "Model 2 (`mlogit`): the AME is computed for the multinomial logit alone.",
    fixed = TRUE
  )
  lg <- as.data.frame(r)
  expect_identical(unique(lg$model_id[lg$estimate_type == "ame"]), "M1")
  # A coefficient held at a value.
  held <- mlogit::mlogit(
    mode ~ price + catch | 0,
    data = long,
    constPar = c(catch = 0.4)
  )
  refused(held, "partly held at a value (`constPar`).")
})


# ---- The table ----------------------------------------------------------------

test_that("each effect stands in the section of its alternative", {
  .aml_skip()
  long <- .aml_long()
  fit <- mlogit::mlogit(mode ~ price + catch | inc, data = long)
  r <- table_regression(fit, show_columns = c("b", "ame"))
  v <- trimws(r$Variable)
  section <- c("inc", "price", "catch")
  i <- match("All alternatives:", v)
  expect_identical(
    v[seq(i, length.out = 22L)],
    c(
      "All alternatives:",
      "price",
      "catch",
      as.vector(vapply(
        c("boat:", "charter:", "pier:"),
        function(h) c(h, "(Intercept)", section),
        character(5)
      )),
      "beach:",
      section
    )
  )
  note <- attr(r, "note")
  expect_match(note, "Reference alternative: beach.", fixed = TRUE)
  expect_match(
    note,
    paste(
      "AME of a predictor that varies across alternatives: effect of its value",
      "for an alternative on the probability of that alternative (own effect);",
      "cross effects are not shown."
    ),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    attr(table_regression(fit, show_columns = c("b", "ame")), "note"),
    "effet de sa valeur pour une alternative sur la probabilit\u00E9 de cette",
    fixed = TRUE
  )
})

test_that("the section of the shared coefficients has one name in every output", {
  .aml_skip()
  skip_if_not_installed("broom")
  long <- .aml_long(.aml_wide()[1:300, ])
  fit <- mlogit::mlogit(mode ~ price + catch | inc, data = long)
  one <- "All alternatives"
  shared <- c("price", "catch")
  in_every_output <- function() {
    r <- table_regression(fit)
    lg <- as.data.frame(table_regression(fit, output = "long"))
    expect_identical(lg$factor_term[match(shared, lg$term)], rep(one, 2L))
    td <- as.data.frame(broom::tidy(r))
    expect_identical(td$factor_term[match(shared, td$term)], rep(one, 2L))
    # The term names the row where the output has no column for it.
    wide <- table_regression(fit, output = "data.frame")
    expect_identical(wide$variable[match(shared, wide$level)], rep(one, 2L))
    body <- as_structured(r)$body
    expect_identical(body$.level[body$.variable %in% one], c(NA, shared))
    b <- body$B[match("catch", body$.level)]
    expect_equal(b, stats::coef(fit)[["catch"]], tolerance = 1e-10)
    expect_equal(
      as.numeric(sub(
        ",",
        ".",
        inline(r, "All alternatives", level = "catch", column = "b"),
        fixed = TRUE
      )),
      round(b, 2)
    )
  }
  in_every_output()
  withr::local_options(spicy.language = "fr")
  in_every_output()
})

test_that("the raw p-values of the shared coefficients stay with their rows", {
  .aml_skip()
  long <- .aml_long(.aml_wide()[1:300, ])
  fit <- mlogit::mlogit(mode ~ price + catch | inc, data = long)
  raw <- as_structured(table_regression(fit))$body
  s <- as_structured(table_regression(fit, p_adjust = "holm"))
  expect_identical(s$body$.level, raw$.level)
  p <- raw$p[raw$.row_role == "level"]
  expect_gt(sum(!is.na(p)), 7L)
  expect_equal(
    s$col_meta$p$p_unadjusted[s$body$.row_role == "level"],
    p,
    tolerance = 1e-12
  )
})

test_that("a name is shown without its backticks in every section", {
  .aml_skip()
  long <- .aml_long(.aml_wide()[1:300, ])
  long[["the price"]] <- long$price
  long[["my income"]] <- long$inc
  fit <- mlogit::mlogit(mode ~ `the price` | `my income`, data = long)
  shown <- function(...) trimws(table_regression(fit, ...)$Variable)
  v <- shown(show_columns = c("b", "ame"))
  expect_identical(sum(v == "the price"), 5L)
  expect_identical(sum(v == "my income"), 4L)
  expect_false(any(grepl("`", v, fixed = TRUE)))
  # The term is the coefficient, and the AME on the same row bears its name.
  a <- .aml_rows(fit)
  expect_setequal(
    a$term,
    paste0(rep(c("`the price`:", "`my income`:"), each = 4L), .aml_alts)
  )
  expect_identical(sum(shown(keep = "^`the price`$") == "the price"), 1L)
  v <- shown(labels = c("`the price`" = "Price (USD)"))
  expect_identical(sum(v == "Price (USD)"), 1L)
})

# As the intercepts of a multinom fit.
test_that("the rows without an AME leave a table of AME columns alone", {
  .aml_skip()
  long <- .aml_long(.aml_wide()[1:300, ])
  fit <- mlogit::mlogit(mode ~ price + catch | inc, data = long)
  section <- c("inc", "price", "catch")
  rows <- unlist(lapply(
    c("boat:", "charter:", "pier:", "beach:"),
    function(h) c(h, section)
  ))
  r <- table_regression(fit, show_columns = c("ame", "ame_p"))
  expect_identical(trimws(r$Variable), c(rows, "n", "AIC"))
  body <- as_structured(r)$body
  expect_identical(trimws(body$Variable), c(rows, "n", "AIC"))
  # The long output keeps them.
  lg <- as.data.frame(table_regression(
    fit,
    show_columns = c("ame", "ame_p"),
    output = "long"
  ))
  expect_true(all(c("price", "(Intercept):boat") %in% lg$term))
})

test_that("the note says what the table shows", {
  .aml_skip()
  long <- .aml_long()
  long$rich <- factor(ifelse(long$inc > 4, "yes", "no"))
  note <- function(fit) {
    attr(table_regression(fit, show_columns = c("b", "ame")), "note")
  }
  own <- "varies across alternatives"
  slope <- "AME of a continuous predictor"
  n <- note(mlogit::mlogit(mode ~ 0 | rich, data = long))
  expect_no_match(n, own, fixed = TRUE)
  expect_no_match(n, slope, fixed = TRUE)
  n <- note(mlogit::mlogit(mode ~ 0 | inc, data = long))
  expect_no_match(n, own, fixed = TRUE)
  expect_match(n, slope, fixed = TRUE)
})

test_that("coefficients shared by all the alternatives keep one AME column", {
  .aml_skip()
  long <- .aml_long()
  fit <- mlogit::mlogit(mode ~ price + catch | 0, data = long)
  r <- table_regression(fit, show_columns = c("b", "ame"))
  expect_identical(ncol(r), 3L)
  v <- trimws(r$Variable)
  expect_identical(sum(v == "price"), 5L)
  # Beside another fit, each model has its own column.
  fit2 <- mlogit::mlogit(mode ~ price + catch | inc, data = long)
  r2 <- table_regression(list(fit, fit2), show_columns = c("b", "ame"))
  expect_identical(ncol(r2), 5L)
})
