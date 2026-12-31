# A number that the formula reads as classes, `haven::as_factor(q)` on a
# labelled column or `interaction(a, b)`, has the AME of its levels: those of
# the same model on a factor computed in the data. The value of the term tells
# it, whatever its function.

nac_data <- function() {
  withr::local_seed(4)
  n <- 240L
  k <- rep(1:3, length.out = n)
  s <- rep(c(0, 1, 1, 0, 0), length.out = n)
  d <- data.frame(
    x = stats::rnorm(n),
    k = k,
    s = s,
    a = rep(1:2, each = 3L, length.out = n),
    b = rep(2:4, length.out = n),
    m = replace(k, seq(5L, n, by = 9L), NA),
    w = rep(c(1, 2, 0.5), length.out = n),
    id = factor(rep(1:24, each = 10L))
  )
  d$q <- haven::labelled(as.numeric(k), c(low = 1, mid = 2, high = 3))
  d$sex <- haven::labelled(s, c(man = 0, woman = 1))
  d$chr <- haven::labelled(c("M", "F")[s + 1], c(Male = "M", Female = "F"))
  eta <- 0.5 * d$x + c(0, 0.6, -0.5)[k] + 0.4 * s
  d$y <- eta + stats::rnorm(n) + 0.8 * stats::rnorm(24L)[d$id]
  d$z <- as.integer(eta + stats::rlogis(n) > 0)
  d$level <- cut(
    eta + stats::rlogis(n),
    c(-Inf, -0.5, 1, Inf),
    labels = c("low", "mid", "high"),
    ordered_result = TRUE
  )
  d$time <- stats::rexp(n, exp(eta))
  d$event <- rep(c(1, 1, 1, 0), length.out = n)
  d
}

nac_rows <- function(call, term, d, show_columns, ...) {
  call <- do.call(substitute, list(call, list(TERM = str2lang(term))))
  fit <- suppressMessages(eval(call))
  rows <- withr::with_seed(
    1,
    as.data.frame(
      table_regression(fit, show_columns = show_columns, output = "long", ...)
    )
  )
  for (col in c("term", "factor_term")) {
    rows[[col]] <- sub(term, "made", rows[[col]], fixed = TRUE)
  }
  rows[c(
    "term",
    "estimate_type",
    "factor_term",
    "factor_level",
    "is_reference",
    "estimate",
    "std.error",
    "df"
  )]
}

# The table of the fit `call`, whose TERM is `term`, is that of the fit whose
# TERM is a column `made` of the data.
expect_made <- function(call, term, ..., show_columns = c("b", "ame")) {
  d <- nac_data()
  info <- paste(term, "in", deparse1(call))
  expect_no_warning(got <- nac_rows(call, term, d, show_columns, ...))
  d$made <- eval(str2lang(term), d)
  want <- nac_rows(call, "made", d, show_columns, ...)
  levels <- want$estimate_type != "B" & want$factor_term %in% "made"
  expect_gte(sum(!is.na(want$estimate[levels])), 1L)
  expect_equal(got, want, tolerance = 1e-3, ignore_attr = TRUE, info = info)
}

# The rows of the levels of TERM in a model that reads the number as it is too,
# in `NUMBER:x`: the coefficient of the level, and that of the slope for the
# distance between the two values at the mean of `x`, both read in the fit on
# the classes put in the data.
expect_levels_beside <- function(call, term, number, ...) {
  d <- nac_data()
  call <- do.call(substitute, list(call, list(NUMBER = as.name(number))))
  info <- paste(term, "in", deparse1(call))
  expect_no_warning(got <- nac_rows(call, term, d, c("b", "ame"), ...))
  got <- got[got$estimate_type == "ame" & got$factor_term %in% "made", ]
  d$made <- as.factor(eval(str2lang(term), d))
  fit <- eval(do.call(substitute, list(call, list(TERM = quote(made)))))
  b <- if (isS4(fit)) lme4::fixef(fit) else stats::coef(fit)
  V <- if (...length() > 0L) {
    clubSandwich::vcovCR(fit, d$id, "CR2")
  } else {
    stats::vcov(fit)
  }
  lv <- levels(d$made)
  at <- as.numeric(d[[number]])[match(lv, d$made)]
  want <- vapply(
    seq_along(lv)[-1L],
    function(i) {
      w <- replace(b, TRUE, 0)
      w[[paste0("made", lv[i])]] <- 1
      w[grepl(":", names(b))] <- (at[i] - at[1L]) * mean(d$x)
      c(sum(w * b), sqrt(sum(w * (as.matrix(V) %*% w))))
    },
    c(0, 0)
  )
  expect_equal(got$factor_level, lv, info = info)
  expect_equal(got$estimate, c(NA, want[1L, ]), tolerance = 1e-5, info = info)
  expect_equal(got$std.error, c(NA, want[2L, ]), tolerance = 1e-3, info = info)
}

test_that("a labelled number read by as_factor() has the AME of its labels", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("haven")
  skip_if_not_installed("clubSandwich")
  linear <- quote(lm(y ~ x + TERM, d))
  for (term in c(
    "haven::as_factor(q)",
    "haven::as_factor(sex)",
    "haven::as_factor(chr)",
    "relevel(haven::as_factor(q), \"mid\")",
    "factor(k, levels = 1:3, labels = c(\"c\", \"b\", \"a\"))",
    "ordered(k)",
    "paste0(\"L\", k)",
    "cut(k, 3)",
    "addNA(m)",
    "as.logical(s)"
  )) {
    expect_made(linear, term)
    expect_made(linear, term, vcov = "CR2", cluster = ~id)
  }
  expect_made(quote(lm(y ~ x * TERM, d)), "haven::as_factor(q)")
  expect_made(quote(glm(z ~ x + TERM, binomial, d)), "haven::as_factor(q)")
})

test_that("a labelled number has the AME of its labels in the other classes", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  for (pkg in c("haven", "lme4", "MASS", "nlme", "survival", "fixest")) {
    skip_if_not_installed(pkg)
  }
  for (call in list(
    quote(lme4::lmer(y ~ x + TERM + (1 | id), d)),
    quote(MASS::polr(level ~ x + TERM, d, Hess = TRUE)),
    quote(fixest::feols(y ~ x + TERM, d))
  )) {
    expect_made(call, "haven::as_factor(q)")
    expect_made(call, "haven::as_factor(sex)")
  }
  expect_made(quote(nlme::gls(y ~ x + TERM, d)), "ordered(k)")
  # The replicates of a survival estimand evaluate the term again.
  cox <- quote(survival::coxph(survival::Surv(time, event) ~ x + TERM, d))
  for (term in c(
    "haven::as_factor(q)",
    "factor(k, levels = 1:3, labels = c(\"c\", \"b\", \"a\"))"
  )) {
    expect_made(
      cox,
      term,
      show_columns = c("b", "rmst"),
      tau = 1,
      boot_n = 5
    )
  }
})

test_that("a number read as classes has the AME of its levels in a survey", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("haven")
  skip_if_not_installed("survey")
  linear <- quote(survey::svyglm(
    y ~ x + TERM,
    survey::svydesign(~id, weights = ~w, data = d)
  ))
  ordinal <- quote(survey::svyolr(
    level ~ x + TERM,
    survey::svydesign(~id, weights = ~w, data = d)
  ))
  for (term in c(
    "haven::as_factor(q)",
    "factor(k, levels = 1:3, labels = c(\"c\", \"b\", \"a\"))"
  )) {
    expect_made(linear, term)
    expect_made(ordinal, term)
  }
  expect_made(linear, "cut(k, 3)")
})

# lme4 and fixest evaluate their formula as it is written: the number stays
# one in the data, and its levels take the names of the term, in its order.
test_that("the levels of a number are named as its term names them", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  for (pkg in c("haven", "lme4", "fixest")) {
    skip_if_not_installed(pkg)
  }
  for (call in list(
    quote(lme4::lmer(y ~ x + TERM + (1 | id), d)),
    quote(fixest::feols(y ~ x + TERM, d))
  )) {
    for (term in c(
      "factor(k, levels = 1:3, labels = c(\"c\", \"b\", \"a\"))",
      "factor(k, levels = 3:1, labels = c(\"a\", \"b\", \"c\"))",
      "factor(k, labels = c(\"2\", \"3\", \"1\"))",
      "factor(s, levels = 1:0, labels = c(\"yes\", \"no\"))"
    )) {
      expect_made(call, term)
    }
  }
})

# Without `levels`, the labels go to the values of the rows the term is
# evaluated on, and a prediction at one value has one of them.
test_that("the labels of factor() stay those of the fit", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  for (pkg in c("haven", "lme4", "clubSandwich")) {
    skip_if_not_installed(pkg)
  }
  term <- "factor(k, labels = c(\"c\", \"b\", \"a\"))"
  expect_made(quote(lm(y ~ TERM, d)), term)
  expect_made(quote(lme4::lmer(y ~ TERM + (1 | id), d)), term)
})

# The AME of `fit`, the rows of its coefficients apart, without a warning.
nac_ame <- function(fit, ...) {
  expect_no_warning(
    rows <- as.data.frame(
      table_regression(fit, show_columns = c("b", "ame"), output = "long", ...)
    )
  )
  rows[rows$estimate_type == "ame", ]
}

# `at`: the effect of the values 2 and 3 of the number, against 1, in the
# coefficient of the second class.
test_that("the values that a term joins are compared as the others are", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("haven")
  skip_if_not_installed("clubSandwich")
  d <- nac_data()
  joined <- function(term, number, at) {
    fit <- lm(stats::reformulate(term, "y"), d)
    want <- c(NA, at * stats::coef(fit)[[2L]])
    for (args in list(list(), list(vcov = "CR2", cluster = ~id))) {
      rows <- do.call(nac_ame, c(list(fit), args))
      expect_equal(rows$factor_term, rep(number, 3L))
      expect_equal(rows$factor_level, c("1", "2", "3"))
      expect_equal(rows$is_reference, c(TRUE, FALSE, FALSE))
      expect_equal(rows$estimate, want, tolerance = 1e-6, info = term)
    }
  }
  joined("factor(k, labels = c(\"lo\", \"lo\", \"hi\"))", "k", 0:1)
  joined(
    "factor(haven::as_factor(q), labels = c(\"lo\", \"lo\", \"hi\"))",
    "q",
    0:1
  )
  joined("factor(k %% 2)", "k", c(-1, 0))
})

test_that("a labelled number of an mlogit fit has the AME of its labels", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("mlogit")
  d <- nac_data()
  d$choice <- d$level
  d$made <- haven::as_factor(d$q)
  long <- mlogit::dfidx(
    d[c("choice", "x", "q", "made")],
    shape = "wide",
    choice = "choice"
  )
  ame <- function(formula) {
    rows <- as.data.frame(table_regression(
      mlogit::mlogit(formula, long),
      show_columns = "ame",
      output = "long"
    ))
    rows[rows$estimate_type == "ame", c("factor_level", "estimate")]
  }
  got <- ame(choice ~ 0 | haven::as_factor(q) + x)
  got$factor_level <- sub(
    "haven::as_factor(q)",
    "made",
    got$factor_level,
    fixed = TRUE
  )
  want <- ame(choice ~ 0 | made + x)
  expect_gte(sum(!is.na(want$estimate)), 3L)
  expect_equal(got, want, tolerance = 1e-6, ignore_attr = TRUE)
})

test_that("the numbers of interaction() in an mlogit fit go by value", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("mlogit")
  ame <- function(as) {
    d <- nac_data()
    d$choice <- d$level
    d[c("a", "b")] <- lapply(d[c("a", "b")], as)
    long <- mlogit::dfidx(
      d[c("choice", "x", "a", "b")],
      shape = "wide",
      choice = "choice"
    )
    rows <- as.data.frame(table_regression(
      mlogit::mlogit(choice ~ 0 | interaction(a, b) + x, long),
      show_columns = "ame",
      output = "long"
    ))
    rows[rows$estimate_type == "ame", c("factor_level", "estimate")]
  }
  want <- ame(factor)
  expect_gte(sum(!is.na(want$estimate)), 4L)
  expect_equal(ame(identity), want, tolerance = 1e-6, ignore_attr = TRUE)
})

test_that("the numbers of interaction() are compared by value", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("clubSandwich")
  numbers <- nac_data()
  classes <- numbers
  classes[c("a", "b")] <- lapply(classes[c("a", "b")], factor)
  show <- c("b", "ame")
  for (call in list(
    quote(lm(y ~ x + interaction(a, b), d)),
    quote(glm(z ~ x + interaction(a, b), binomial, d))
  )) {
    got <- nac_rows(call, "x", numbers, show)
    want <- nac_rows(call, "x", classes, show)
    expect_equal(sum(want$factor_term %in% c("a", "b")), 5L)
    expect_equal(got, want, tolerance = 1e-3, ignore_attr = TRUE)
  }
  call <- quote(lm(y ~ x + interaction(a, b), d))
  expect_equal(
    nac_rows(call, "x", numbers, show, vcov = "CR2", cluster = ~id),
    nac_rows(call, "x", classes, show, vcov = "CR2", cluster = ~id),
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
  # 0.3 and 0.1 * 3 are one level, as for factor().
  numbers$dose <- c(0.3, 0.1 * 3, 0.5)[numbers$k]
  classes$dose <- factor(numbers$dose)
  call <- quote(lm(y ~ x + interaction(dose, a), d))
  want <- nac_rows(call, "x", classes, show)
  expect_equal(sum(want$factor_term %in% "dose"), 2L)
  expect_equal(
    nac_rows(call, "x", numbers, show),
    want,
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
  # `a` has a slope too: the predictions with each number at each value.
  fit <- lm(y ~ x + interaction(a, b) + a:x, numbers)
  at <- function(v, value) {
    mean(stats::predict(fit, replace(numbers, v, value)))
  }
  want <- c(
    a2 = at("a", 2) - at("a", 1),
    b3 = at("b", 3) - at("b", 2),
    b4 = at("b", 4) - at("b", 2)
  )
  for (args in list(list(), list(vcov = "CR2", cluster = ~id))) {
    rows <- do.call(nac_ame, c(list(fit), args))
    got <- stats::setNames(rows$estimate, rows$term)
    expect_equal(got[names(want)], want, tolerance = 1e-6)
  }
})

test_that("a number stored with a dim is compared by value as its vector", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("haven")
  skip_if_not_installed("MASS")
  skip_if_not_installed("lme4")
  vector <- nac_data()
  array <- matrix <- vector
  # tapply() gives an array of one dimension, and scale() a matrix.
  array$a <- as.array(vector$a)
  matrix$a <- as.matrix(vector$a)
  expect_length(dim(array$a), 1L)
  expect_length(dim(matrix$a), 2L)
  for (call in list(
    quote(lm(y ~ x + interaction(a, b), d)),
    quote(lm(y ~ x + interaction(a, b, s), d)),
    quote(glm(z ~ x + interaction(a, b), binomial, d)),
    quote(MASS::polr(level ~ x + interaction(a, b), d, Hess = TRUE)),
    quote(lme4::lmer(y ~ x + interaction(a, b) + (1 | id), d))
  )) {
    want <- nac_rows(call, "x", vector, c("b", "ame"))
    of_a <- want$factor_term %in% "a" & !want$is_reference
    expect_gte(sum(!is.na(want$estimate[of_a])), 1L)
    for (d in list(array, matrix)) {
      expect_no_warning(got <- nac_rows(call, "x", d, c("b", "ame")))
      expect_equal(got$estimate, want$estimate, tolerance = 1e-6)
      expect_equal(got, want, tolerance = 1e-3, ignore_attr = TRUE)
    }
  }
})

test_that("a 0/1 number of interaction() has a row of its own", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("haven")
  skip_if_not_installed("clubSandwich")
  d <- nac_data()
  fit <- lm(y ~ interaction(haven::as_factor(sex), k) + x, d)
  at <- function(value) {
    moved <- d
    moved$sex[] <- value
    mean(stats::predict(fit, moved))
  }
  for (args in list(list(), list(vcov = "CR2", cluster = ~id))) {
    rows <- do.call(nac_ame, c(list(fit), args))
    rows <- rows[!rows$is_reference, ]
    expect_setequal(rows$term, c("sex", "x", "k2", "k3"))
    expect_equal(
      rows$estimate[rows$term == "sex"],
      at(1) - at(0),
      tolerance = 1e-6
    )
  }
})

test_that("a number that another term reads as it is has its levels compared", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  for (pkg in c("haven", "lme4", "clubSandwich")) {
    skip_if_not_installed(pkg)
  }
  linear <- quote(lm(y ~ x + TERM + NUMBER:x, d))
  terms <- c(
    k = "factor(k)",
    k = "factor(k, levels = 1:3, labels = c(\"c\", \"b\", \"a\"))",
    k = "factor(k, labels = c(\"2\", \"3\", \"1\"))",
    k = "factor(k, levels = 3:1)",
    k = "relevel(factor(k), \"2\")",
    k = "paste0(\"L\", k)",
    q = "haven::as_factor(q)",
    sex = "haven::as_factor(sex)",
    s = "as.logical(s)"
  )
  for (i in seq_along(terms)) {
    beside <- function(call, ...) {
      expect_levels_beside(call, terms[[i]], names(terms)[i], ...)
    }
    beside(linear)
    beside(linear, vcov = "CR2", cluster = ~id)
    beside(quote(lme4::lmer(y ~ x + TERM + NUMBER:x + (1 | id), d)))
  }
})

test_that("a 0/1 number that a call turns into a logical has its own row", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("lme4")
  d <- nac_data()
  no <- function(s) s == 0
  for (fit in list(
    stats::lm(y ~ x + I(as.logical(s)), d),
    stats::lm(y ~ x + no(s), d),
    lme4::lmer(y ~ x + I(as.logical(s)) + (1 | id), d)
  )) {
    rows <- as.data.frame(
      table_regression(fit, show_columns = c("b", "ame"), output = "long")
    )
    ame <- rows[rows$estimate_type == "ame", ]
    b <- rows[rows$estimate_type == "B" & grepl("TRUE$", rows$term), ]
    expect_equal(ame$term, c("x", "s"))
    expect_equal(nrow(b), 1L)
    sign <- if (startsWith(b$term, "no(")) -1 else 1
    expect_equal(ame$estimate[2L], sign * b$estimate, tolerance = 1e-6)
  }
})

# A term that is a number, or tells whether a number passes a value, has no
# levels to compare: the AME of that number alone is empty, with the reason.
nac_refused <- function(formula, reason, fit_with = stats::lm, ...) {
  fit <- fit_with(formula, nac_data())
  expect_warning(
    rows <- as.data.frame(
      table_regression(fit, show_columns = c("b", "ame"), output = "long", ...)
    ),
    reason,
    class = "spicy_undefined_stat"
  )
  rows <- rows[rows$estimate_type == "ame", ]
  expect_equal(
    rows$estimate[rows$term == "x"],
    stats::coef(fit)[["x"]],
    tolerance = 1e-6
  )
  expect_true(all(is.na(rows$estimate[rows$term != "x"])))
}

# `factor(k)[at]` gives a row the value of another, and more rows none.
test_that("a term that puts the rows in another order makes no classes", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- nac_data()
  at <- order(d$x)
  fit <- stats::lm(y ~ factor(k)[at] + x, data = d)
  expect_true(.reads_classes("factor(k)", "k", d, fit))
  expect_false(.reads_classes("factor(k)[at]", "k", d, fit))
})

test_that("a comparison of a number stays a threshold", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("fixest")
  nac_refused(y ~ x + I(a == 2), "jumps at a threshold")
  nac_refused(y ~ x + I(a == 2), "jumps at a threshold", fixest::feols)
})

test_that("a number that a function recodes at its values has no slope", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  scores <- c(`1` = 10, `2` = 20, `3` = 5)
  # Between two values, the first has no number and the second fails.
  by_name <- function(k) unname(scores[as.character(k)])
  by_case <- function(k) vapply(as.character(k), function(v) scores[[v]], 0)
  slope <- "does not settle as the step of the numerical derivative decreases"
  nac_refused(y ~ x + by_name(k), slope)
  nac_refused(y ~ x + by_case(k), slope)
  nac_refused(
    y ~ x + by_name(k),
    "one unit above 80 of its 240 observed values",
    ame_type = "unit"
  )
  nac_refused(
    y ~ x + by_case(k),
    "one unit above 240 of its 240 observed values",
    ame_type = "unit"
  )
})
