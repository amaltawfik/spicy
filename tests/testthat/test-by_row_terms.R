# A term whose value depends on the other rows of the data (`I(age -
# mean(age))`, `cut(age, 3)`, `rank(age)`). The reference is the twin model,
# fitted on the same column written with numbers: same coefficients, so the
# same AME and the same survival differences.

rt_data <- function(n = 160) {
  withr::local_seed(41)
  d <- data.frame(
    age = round(stats::runif(n, 20, 80)),
    sex = factor(rep(c("m", "f"), length.out = n)),
    g = factor(sample(letters[1:8], n, TRUE)),
    z = stats::rnorm(n)
  )
  eta <- 0.02 * (d$age - 50) + 0.6 * (d$sex == "f")
  d$y <- eta + stats::rnorm(n)
  d$b <- stats::rbinom(n, 1, stats::plogis(eta))
  d$k <- stats::rpois(n, exp(eta / 2)) * stats::rbinom(n, 1, 0.7)
  d$p <- stats::plogis(eta + stats::rnorm(n))
  d$o <- cut(
    eta + stats::rlogis(n),
    c(-Inf, -0.5, 1, Inf),
    labels = c("lo", "mi", "hi")
  )
  d$time <- stats::rexp(n, exp(-eta - 1))
  d$ev <- stats::rbinom(n, 1, 0.8)
  d
}

# The AME rows of a fit, by term.
rt_ame <- function(fit, ...) {
  tab <- suppressMessages(table_regression(
    fit,
    show_columns = c("b", "ame"),
    ...
  ))
  x <- as.data.frame(broom::tidy(tab))
  x <- x[x$estimate_type == "ame" & !is.na(x$estimate), ]
  x[order(grepl("sex", x$term)), ]
}

# The breaks of `cut(x, 3)`.
rt_breaks <- function(x) {
  r <- range(x)
  at <- seq(r[1], r[2], length.out = 4)
  at[c(1, 4)] <- r + c(-1, 1) * diff(r) / 1000
  at
}

rt_expect_twin <- function(got, want, rows) {
  expect_gte(nrow(want), rows)
  expect_equal(nrow(got), nrow(want))
  expect_equal(got$estimate, want$estimate, tolerance = 1e-5)
  expect_equal(got$std.error, want$std.error, tolerance = 1e-3)
}

test_that("the AME of a lm or glm with a centered term are those of the twin", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- rt_data()
  m <- mean(d$age)
  s <- stats::sd(d$age)
  pairs <- list(
    list(~ I(age - mean(age)) + sex, ~ I(age - m) + sex),
    list(~ I(age / sd(age)) + sex, ~ I(age / s) + sex),
    list(~ log(age / mean(age)) + sex, ~ log(age / m) + sex),
    list(~ I(scale(age)^2) + sex, ~ I(((age - m) / s)^2) + sex),
    list(~ poly(age, 2) + sex, ~ age + I(age^2) + sex),
    list(~ poly(age - mean(age), 2) + sex, ~ age + I(age^2) + sex)
  )
  for (p in pairs) {
    fit <- function(f, y) {
      f <- stats::update(f, stats::reformulate(".", y))
      environment(f) <- environment()
      if (y == "y") {
        stats::lm(f, d)
      } else {
        stats::glm(f, stats::binomial, d)
      }
    }
    for (y in c("y", "b")) {
      rt_expect_twin(rt_ame(fit(p[[1]], y)), rt_ame(fit(p[[2]], y)), 2)
    }
  }
  # One more unit, the design of the cluster-robust route, an offset.
  for (type in c("unit", "sd")) {
    rt_expect_twin(
      rt_ame(fit(pairs[[3]][[1]], "b"), ame_type = type),
      rt_ame(fit(pairs[[3]][[2]], "b"), ame_type = type),
      2
    )
  }
  rt_expect_twin(
    rt_ame(stats::glm(k ~ offset(log(age / mean(age))) + z + sex, poisson, d)),
    rt_ame(stats::glm(k ~ offset(log(age / m)) + z + sex, poisson, d)),
    2
  )
  skip_if_not_installed("clubSandwich")
  rt_expect_twin(
    rt_ame(
      stats::lm(y ~ I((age - mean(age))^2) + sex, d),
      vcov = "CR2",
      cluster = ~g
    ),
    rt_ame(stats::lm(y ~ I((age - m)^2) + sex, d), vcov = "CR2", cluster = ~g),
    2
  )
})

test_that("the mean is that of the rows the model evaluated it on", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- rt_data()
  d$age[c(5, 9)] <- NA
  d$z[20:40] <- NA
  m <- mean(d$age, na.rm = TRUE)
  rt_expect_twin(
    rt_ame(stats::lm(
      y ~ I((age - mean(age, na.rm = TRUE))^2) + z + sex,
      d,
      subset = z < 1
    )),
    rt_ame(stats::lm(y ~ I((age - m)^2) + z + sex, d, subset = z < 1)),
    3
  )
  # Data changed since the fit are refused as for any model.
  d <- rt_data()
  fit <- stats::lm(y ~ I(age - mean(age)) + sex, d)
  d$age[1:9] <- 99
  expect_warning(
    rows <- rt_ame(fit),
    "no longer match its fitted values",
    class = "spicy_fallback"
  )
  expect_equal(nrow(rows), 0L)
})

test_that("the AME of the other classes are those of the twin", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- rt_data()
  d$y <- d$y + seq(-1, 1, length.out = 8)[d$g]
  m <- mean(d$age)
  held <- ~ I(age - mean(age)) + sex
  # The number itself: a design takes no name from outside its data.
  twin <- stats::as.formula(bquote(~ I(age - .(m)) + sex))
  on <- function(f, y) stats::update(f, stats::as.formula(paste(y, "~ .")))
  Surv <- survival::Surv
  fits <- list(
    survival = function(f) survival::survreg(on(f, "Surv(time, ev)"), d),
    MASS = function(f) MASS::polr(on(f, "o"), d, Hess = TRUE),
    ordinal = function(f) ordinal::clm(on(f, "o"), data = d),
    nnet = function(f) {
      nnet::multinom(on(f, "o"), d, Hess = TRUE, trace = FALSE, reltol = 1e-14)
    },
    lme4 = function(f) {
      lme4::lmer(stats::update(on(f, "y"), . ~ . + (1 | g)), d)
    },
    glmmTMB = function(f) {
      glmmTMB::glmmTMB(stats::update(on(f, "y"), . ~ . + (1 | g)), d)
    },
    nlme = function(f) nlme::gls(on(f, "y"), data = d),
    # gam() does not keep the environment of its formula.
    mgcv = function(f) {
      f <- stats::update(on(f, "y"), . ~ . + s(z))
      marginaleffects::set_modeldata(mgcv::gam(f, data = d), d)
    },
    VGAM = function(f) VGAM::vglm(on(f, "k"), VGAM::poissonff, data = d),
    plm = function(f) {
      plm::plm(on(f, "y"), d[setdiff(names(d), "time")], index = "g")
    },
    betareg = function(f) betareg::betareg(on(f, "p"), data = d),
    pscl = function(f) pscl::zeroinfl(on(f, "k"), data = d),
    estimatr = function(f) estimatr::lm_robust(on(f, "y"), d),
    survey = function(f) {
      survey::svyglm(
        on(f, "y"),
        survey::svydesign(~1, weights = ~1, data = d)
      )
    }
  )
  for (pkg in names(fits)) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      next
    }
    got <- rt_ame(suppressMessages(fits[[pkg]](held)))
    want <- rt_ame(suppressMessages(fits[[pkg]](twin)))
    expect_gte(nrow(want), 2L)
    expect_equal(got$estimate, want$estimate, tolerance = 1e-4, info = pkg)
  }
})

test_that("a step computed on the data empties its own cells alone", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- rt_data()
  at <- rt_breaks(d$age)
  half <- stats::median(d$age)
  fits <- list(
    list(
      stats::lm(y ~ cut(age, 3) + sex, d),
      stats::lm(y ~ cut(age, at) + sex, d)
    ),
    list(
      stats::lm(y ~ I(age > median(age)) + sex, d),
      stats::lm(y ~ I(age > half) + sex, d)
    ),
    list(
      stats::glm(b ~ I(age > median(age)) + sex, stats::binomial, d),
      stats::glm(b ~ I(age > half) + sex, stats::binomial, d)
    ),
    list(
      stats::lm(y ~ cut(age, quantile(age), include.lowest = TRUE) + sex, d),
      stats::lm(
        y ~
          I(findInterval(age, quantile(d$age)[2:4], left.open = TRUE) == 1) +
            I(findInterval(age, quantile(d$age)[2:4], left.open = TRUE) == 2) +
            I(findInterval(age, quantile(d$age)[2:4], left.open = TRUE) == 3) +
            sex,
        d
      )
    )
  )
  for (f in fits[1:3]) {
    expect_warning(got <- rt_ame(f[[1]]), "jumps at a threshold")
    expect_warning(want <- rt_ame(f[[2]]), "jumps at a threshold")
    expect_equal(got$term, "sexm")
    rt_expect_twin(got, want, 1)
  }
  # In classes of its quartiles, also on the cluster-robust route.
  expect_warning(got <- rt_ame(fits[[4]][[1]]), "jumps at a threshold")
  expect_equal(got$term, "sexm")
  expect_equal(got$estimate, unname(stats::coef(fits[[4]][[1]])["sexm"]))
  skip_if_not_installed("clubSandwich")
  expect_warning(
    got <- rt_ame(fits[[4]][[1]], vcov = "CR2", cluster = ~g),
    "jumps at a threshold"
  )
  expect_equal(got$term, "sexm")
  # One more unit is defined, but past the last break.
  rt_expect_twin(
    rt_ame(fits[[2]][[1]], ame_type = "unit"),
    rt_ame(fits[[2]][[2]], ame_type = "unit"),
    2
  )
  for (fit in fits[[1]]) {
    expect_warning(
      got <- rt_ame(fit, ame_type = "unit"),
      "does not exist one unit above",
      class = "spicy_undefined_stat"
    )
    expect_equal(got$term, "sexm")
  }
})

test_that("a term no expression can hold empties the AME of its variables", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- rt_data()
  d$r <- rank(d$age)
  d$a <- stats::ave(d$age, d$g)
  d$y <- d$y + seq(-1, 1, length.out = 8)[d$g]
  # The fit, and its twin on the computed column.
  fits <- list(
    "`age`: the value of `rank(age)`" = function(x) {
      stats::lm(stats::reformulate(c(x[[1]], "age", "sex"), "y"), d)
    },
    "`age`, `g`: the value of `ave(age, g)`" = function(x) {
      stats::glm(
        stats::reformulate(c(x[[2]], "z", "sex"), "b"),
        stats::binomial,
        d,
        subset = age > 25
      )
    }
  )
  if (requireNamespace("lme4", quietly = TRUE)) {
    fits[["`age`: the value of `rank(age)` "]] <- function(x) {
      f <- paste("y ~", x[[1]], "+ sex + (1 | g)")
      lme4::lmer(stats::as.formula(f), d)
    }
  }
  if (requireNamespace("MASS", quietly = TRUE)) {
    fits[["`age`: the value of `rank(age)`  "]] <- function(x) {
      MASS::polr(stats::reformulate(c(x[[1]], "sex"), "o"), d, Hess = TRUE)
    }
  }
  Surv <- survival::Surv
  fits[["`age`: the value of `rank(age)`   "]] <- function(x) {
    f <- paste("Surv(time, ev) ~", x[[1]], "+ sex")
    survival::survreg(stats::as.formula(f), d)
  }
  if (requireNamespace("plm", quietly = TRUE)) {
    fits[["`age`: the value of `rank(age)`    "]] <- function(x) {
      f <- stats::reformulate(c(x[[1]], "sex"), "y")
      plm::plm(f, d[setdiff(names(d), "time")], index = "g")
    }
  }
  others <- function(x) x[x$term %in% c("sexm", "z"), ]
  for (what in names(fits)) {
    for (type in c("slope", "unit")) {
      expect_warning(
        got <- rt_ame(
          fits[[what]](c("rank(age)", "ave(age, g)")),
          ame_type = type
        ),
        paste("No AME for", trimws(what), "depends on the other rows"),
        fixed = TRUE,
        class = "spicy_undefined_stat"
      )
      want <- rt_ame(fits[[what]](c("r", "a")), ame_type = type)
      expect_equal(nrow(got), nrow(others(want)))
      rt_expect_twin(got, others(want), 1)
    }
  }
  # The cluster-robust route of lm.
  if (requireNamespace("clubSandwich", quietly = TRUE)) {
    cr <- function(fit) rt_ame(fit, vcov = "CR2", cluster = ~g)
    expect_warning(
      got <- cr(stats::lm(y ~ rank(age) * sex, d)),
      "No AME for `age`",
      class = "spicy_undefined_stat"
    )
    rt_expect_twin(got, others(cr(stats::lm(y ~ r * sex, d))), 1)
  }
  # A basis of it, or a matrix bound in the formula: two columns.
  expect_warning(
    got <- rt_ame(stats::lm(y ~ poly(rank(age), 2) + sex, d)),
    "No AME for `age`",
    class = "spicy_undefined_stat"
  )
  want <- rt_ame(stats::lm(y ~ poly(r, 2) + sex, d))
  rt_expect_twin(got, others(want), 1)
  expect_warning(
    got <- rt_ame(stats::lm(y ~ cbind(rank(age), z) + sex, d)),
    "No AME for `age`, `z`",
    class = "spicy_undefined_stat"
  )
  want <- rt_ame(stats::lm(y ~ r + z + sex, d))
  rt_expect_twin(got, want[want$term == "sexm", ], 1)
  # The columns of a matrix have one mean, which is held.
  d$m <- cbind(d$age, d$z)
  at <- mean(d$m)
  matrix_only <- function(fit) {
    expect_warning(
      rows <- rt_ame(fit),
      "`m` is a matrix",
      fixed = TRUE,
      class = "spicy_undefined_stat"
    )
    rows
  }
  got <- matrix_only(stats::lm(y ~ I(m - mean(m)) + sex, d))
  rt_expect_twin(got, matrix_only(stats::lm(y ~ I(m - at) + sex, d)), 1)
  # A class that evaluates the term again: no AME at all.
  skip_if_not_installed("nlme")
  expect_warning(
    rows <- rt_ame(nlme::gls(y ~ rank(age) + sex, d)),
    "the value of `rank(age)` depends on the other rows",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_equal(nrow(rows), 0L)
})

# The residuals of another model, and `get()`. The twin has them as a column.
test_that("a term that names no column leaves the AME of the others", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- rt_data()
  # In the order plm gives the rows.
  d <- d[order(d$g), ]
  d$t <- stats::ave(d$age, d$g, FUN = seq_along)
  d$y <- d$y + seq(-1, 1, length.out = 8)[d$g]
  first <- stats::lm(z ~ age, d)
  d$r <- stats::resid(first)
  fits <- list(
    lm = function(x) stats::lm(stats::reformulate(c("age", "sex", x), "y"), d),
    glm = function(x) {
      stats::glm(stats::reformulate(c("g", x), "b"), stats::binomial, d)
    }
  )
  if (requireNamespace("lme4", quietly = TRUE)) {
    fits$lmer <- function(x) {
      f <- paste("y ~ age + sex +", x, "+ (1 | g)")
      suppressMessages(lme4::lmer(stats::as.formula(f), d))
    }
  }
  if (requireNamespace("MASS", quietly = TRUE)) {
    fits$polr <- function(x) {
      MASS::polr(stats::reformulate(c("age", "sex", x), "o"), d, Hess = TRUE)
    }
  }
  if (requireNamespace("survival", quietly = TRUE)) {
    Surv <- survival::Surv
    fits$survreg <- function(x) {
      f <- paste("Surv(time, ev) ~ age + sex +", x)
      survival::survreg(stats::as.formula(f), d)
    }
  }
  if (requireNamespace("plm", quietly = TRUE)) {
    fits$plm <- function(x) {
      f <- stats::reformulate(c("age", "sex", x), "y")
      plm::plm(f, d, index = c("g", "t"), model = "pooling")
    }
  }
  twins <- c(
    "resid(first)" = "r",
    "poly(resid(first), 2)" = "poly(r, 2)",
    "get(\"z\")" = "z"
  )
  compared <- function(fit, term, ...) {
    expect_warning(
      got <- rt_ame(fit(term), ...),
      paste0(
        "No AME for `",
        term,
        "`: no column of the data is named there."
      ),
      fixed = TRUE,
      class = "spicy_undefined_stat"
    )
    want <- rt_ame(fit(twins[[term]]), ...)
    rt_expect_twin(got, want[!want$term %in% c("r", "z"), ], 2)
  }
  # No other warning than that one.
  for (fit in fits) {
    for (term in names(twins)) {
      expect_no_warning(compared(fit, term))
    }
  }
  if (requireNamespace("clubSandwich", quietly = TRUE)) {
    for (term in names(twins)) {
      expect_no_warning(compared(fits$lm, term, vcov = "CR2", cluster = ~g))
    }
  }
  # fixest fits no term of an object that is not a column.
  if (requireNamespace("fixest", quietly = TRUE)) {
    feols <- function(x) {
      f <- stats::reformulate(c("age", "sex", x), "y")
      fixest::feols(f, d, notes = FALSE)
    }
    expect_no_warning(compared(feols, "get(\"z\")"))
  }
  # No other predictor: no AME.
  none <- list(
    stats::lm(y ~ get("z"), d),
    stats::glm(b ~ resid(first), stats::binomial, d)
  )
  for (fit in none) {
    expect_warning(
      rows <- rt_ame(fit),
      "no column of the data is named in `",
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_equal(nrow(rows), 0L)
  }
})

test_that("a term on the levels of the fit is no term of the other rows", {
  skip_on_cran()
  d <- rt_data()
  env <- environment()
  # The levels in reverse, by frequency (as fct_rev(), fct_infreq()), and the
  # rare ones in one (fct_lump()).
  turned <- function(x) factor(x, rev(levels(x)))
  by_count <- function(x) factor(x, names(sort(-table(x))))
  lumped <- function(x) {
    x <- as.character(x)
    factor(ifelse(table(x)[x] < length(x) / 8, "other", x))
  }
  free <- list(
    quote(factor(k)),
    quote(as.factor(k)),
    quote(relevel(g, "b")),
    quote(factor(g, levels = c("c", "a", "b", "d", "e", "f", "g", "h"))),
    quote(turned(g)),
    quote(by_count(g)),
    quote(C(g, contr.sum)),
    quote(reorder(g, age))
  )
  for (e in free) {
    # An expression that fails is by row as well.
    expect_length(eval(e, d, env), nrow(d))
    expect_true(.by_row(e, d, env), info = deparse1(e))
  }
  bound <- list(
    quote(lumped(g)),
    quote(cut(age, 3)),
    quote(I(age > median(age))),
    quote(rank(age)),
    quote(ave(age, g))
  )
  for (e in bound) {
    expect_false(.by_row(e, d, env), info = deparse1(e))
  }
})

test_that("a name in backticks inside a reordered factor keeps its AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- rt_data()
  d$g <- factor(rep(c("a", "b", "c", "a"), 40))
  d[["my g"]] <- d$g
  d$age_c <- d$age - mean(d$age)
  twin <- d
  twin$g <- stats::relevel(twin$g, "b")
  fits <- list(
    y ~ relevel(`my g`, "b") + I(age - mean(age)) + sex,
    y ~ factor(`my g`, levels = c("b", "a", "c")) + age + sex
  )
  routes <- list(list())
  if (requireNamespace("clubSandwich", quietly = TRUE)) {
    routes <- c(routes, list(list(vcov = "CR2", cluster = ~id)))
  }
  d$id <- twin$id <- rep(1:20, 8)
  for (args in routes) {
    ame <- function(fit) {
      x <- do.call(rt_ame, c(list(fit), args))
      x[order(x$factor_level, x$term), ]
    }
    want <- ame(stats::lm(y ~ g + age + sex, twin))
    expect_equal(want$factor_level[1:3], c("a", "c", "m"))
    for (f in fits) {
      got <- ame(stats::lm(f, d))
      expect_equal(got$factor_level, want$factor_level)
      rt_expect_twin(got, want, 4)
      # Each level on the row of its coefficient.
      expect_true(all(got$term[1:2] %in% names(stats::coef(stats::lm(f, d)))))
    }
  }
})

test_that("a class that evaluates its terms again gives no AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- rt_data()
  said <- "depends on the other rows of the data"
  if (requireNamespace("fixest", quietly = TRUE)) {
    fit <- fixest::feols(y ~ I(age - mean(age)) + sex, d, notes = FALSE)
    expect_warning(rows <- rt_ame(fit), said, class = "spicy_fallback")
    expect_equal(nrow(rows), 0L)
    # Its own functions keep their levels, not the bounds of `bin::`.
    withr::local_package("fixest")
    fit <- fixest::feols(y ~ age + i(g, ref = "b") + sex, d, notes = FALSE)
    rows <- rt_ame(fit)
    expect_equal(
      rows$estimate[rows$term %in% c("age", "sexm")],
      unname(stats::coef(fit)[c("age", "sexm")]),
      tolerance = 1e-6
    )
    expect_gte(nrow(rows), 9L)
    d$w <- as.integer(d$age / 10)
    fit <- fixest::feols(y ~ z + bin(w, "bin::2"), d, notes = FALSE)
    expect_warning(rows <- rt_ame(fit), said, class = "spicy_fallback")
    expect_equal(nrow(rows), 0L)
    # Nor the other periods of its panel, which the copies of the rows made
    # for an AME do not have.
    d$id <- rep(1:16, each = 10)
    d$t <- rep(1:10, 16)
    panel <- function(f) {
      fixest::feols(f, d, panel.id = ~ id + t, notes = FALSE)
    }
    for (f in c(y ~ f(age) * z, y ~ z + log(l(age)), d(y) ~ d(age) + z)) {
      expect_warning(rows <- rt_ame(panel(f)), said, class = "spicy_fallback")
      expect_equal(nrow(rows), 0L)
    }
    # Nor the mean that an endogenous regressor takes away: the AME of `age`
    # was half its coefficient, and that of `z` a tenth of its own. A term of
    # the fixed effects and of the regressors is read as one of these.
    for (f in c(
      y ~ z | I(age - mean(age)) ~ w,
      y ~ z | id | I(age - mean(age)) ~ w,
      y ~ z | l(age) ~ l(w),
      y ~ z * ave(age, id) | ave(age, id)
    )) {
      expect_warning(rows <- rt_ame(panel(f)), said, class = "spicy_fallback")
      expect_equal(nrow(rows), 0L)
    }
  }
  skip_if_not_installed("rms")
  fit <- rms::ols(y ~ I(age - mean(age)) + sex, d, x = TRUE, y = TRUE)
  expect_warning(rows <- rt_ame(fit), said, class = "spicy_fallback")
  expect_equal(nrow(rows), 0L)
})

test_that("a panel model keeps what its terms read off the data", {
  skip_on_cran()
  skip_if_not_installed("plm")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- rt_data()
  d$time <- NULL
  d$y <- d$y + seq(-1, 1, length.out = 8)[d$g] + ((d$age - 50) / 20)^2
  m <- mean(d$age)
  pairs <- list(
    c("poly(age, 2)", "age + I(age^2)"),
    c("I((age - mean(age))^2)", "I((age - m)^2)")
  )
  # plm sorts its data by the index, in no order here.
  d$year <- stats::ave(d$z, d$g, FUN = rank)
  panels <- list(
    list(d, "g"),
    list(d, c("g", "year")),
    list(plm::pdata.frame(d, c("g", "year")), NULL)
  )
  for (model in c("within", "pooling")) {
    for (panel in panels) {
      fit <- function(x) {
        f <- stats::as.formula(paste("y ~ sex +", x))
        data <- panel[[1]]
        plm::plm(f, data, index = panel[[2]], model = model)
      }
      for (p in pairs) {
        expect_no_warning(got <- rt_ame(fit(p[1])))
        rt_expect_twin(got, rt_ame(fit(p[2])), 2)
      }
    }
  }
})

test_that("the survival differences of a centered term are those of the twin", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("broom")
  d <- rt_data()
  m <- mean(d$age)
  Surv <- survival::Surv
  rows <- function(fit) {
    withr::local_seed(7)
    tab <- table_regression(
      fit,
      show_columns = c("b", "rmst", "risk_diff"),
      tau = 2,
      at_time = 2,
      boot_n = 4
    )
    x <- as.data.frame(broom::tidy(tab))
    x[x$estimate_type != "B" & !is.na(x$estimate), ]
  }
  fits <- list(
    survival::coxph,
    survival::survreg
  )
  for (f in fits) {
    # The replicates estimate their own mean, which moves no curve.
    got <- rows(f(Surv(time, ev) ~ I(age - mean(age)) + sex, d))
    want <- rows(f(Surv(time, ev) ~ I(age - m) + sex, d))
    expect_equal(nrow(want), 4L)
    expect_equal(got$estimate, want$estimate, tolerance = 1e-6)
    expect_equal(got$std.error, want$std.error, tolerance = 1e-4)
  }
  # The mean is that of every row of the data, those outside `subset` too.
  got <- rows(survival::coxph(
    Surv(time, ev) ~ I((age - mean(age))^2) + sex,
    d,
    subset = z < 1
  ))
  want <- rows(survival::coxph(
    Surv(time, ev) ~ I((age - m)^2) + sex,
    d,
    subset = z < 1
  ))
  expect_equal(nrow(want), 4L)
  expect_equal(got$estimate, want$estimate, tolerance = 1e-6)
  # Neither the variable nor the group of ave() has a difference.
  d$r <- stats::ave(d$age, d$g)
  got <- rows(survival::coxph(Surv(time, ev) ~ ave(age, g) + sex, d))
  want <- rows(survival::coxph(Surv(time, ev) ~ r + sex, d))
  expect_equal(got$term, c("sexm", "sexm"))
  expect_equal(
    got$estimate,
    want$estimate[want$term == "sexm"],
    tolerance = 1e-6
  )
})

test_that(".freeze_call() writes what a term reads off all the rows", {
  skip_on_cran()
  d <- data.frame(x = c(1, 2, 3, 6), g = c("a", "b", "a", "b"))
  env <- environment()
  freeze <- function(e) .freeze_call(e, d, env)
  expect_equal(freeze(quote(I(x - mean(x)))), quote(I(x - 3)))
  expect_equal(freeze(quote(x / x[1])), quote(x / 1))
  expect_equal(freeze(quote(log(x))), quote(log(x)))
  # Without a value, or without a variable of the data, nothing changes.
  expect_equal(freeze(quote(nowhere(x))), quote(nowhere(x)))
  expect_equal(freeze(quote(sum(1:3))), quote(sum(1:3)))
  codes <- quote(as.numeric(factor(x)))
  expect_equal(freeze(codes), codes)
  f <- function(x) x - mean(x)
  expect_equal(freeze(quote(f(x))), quote(f(x)))
  expect_equal(
    eval(freeze(quote(cut(x, 2))), d[1:2, ]),
    cut(d$x, 2)[1:2]
  )
  expect_equal(
    eval(freeze(quote(cut(x, 2, labels = FALSE))), d[4, ]),
    2L
  )
  expect_equal(freeze(quote(cut(x, c(0, 3, 9)))), quote(cut(x, c(0, 3, 9))))
  expect_false(.by_row(quote(f(x)), d, env))
  expect_false(.by_row(quote(cut(x, quantile(x))), d, env))
  expect_true(.by_row(quote(factor(g)), d, env))
  expect_true(.by_row(quote(nowhere(x)), d, env))
  # A matrix is a column too.
  d$m <- cbind(d$x, -9:-6)
  expect_true(.by_row(quote(m), d, env))
  expect_false(.by_row(quote(m[, 1] - mean(m)), d, env))
  # A vector of the workspace is no column of the data.
  out <- c(4, 5, 6, 7)
  expect_true(.by_row(quote(x - out), d, env))
})
