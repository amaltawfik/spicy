# ---------------------------------------------------------------------------
# The AME of a number the data hold under a class (.ame_is_classed()): the
# counts of `table(g)[g]`, a month. The oracle is the same model on the plain
# number.
# ---------------------------------------------------------------------------

# A month as a number of years, whose sum is rounded to the month, and which
# does not say that it is a number.
as_month <- function(x) {
  structure(floor(12 * x + 1e-3) / 12, class = "spicy_month")
}
.S3method("is.numeric", "spicy_month", function(x) FALSE)
.S3method("[", "spicy_month", function(x, i, ...) {
  structure(unclass(x)[i], class = "spicy_month")
})
.S3method("Ops", "spicy_month", function(e1, e2) {
  out <- get(.Generic)(as.numeric(e1), as.numeric(e2))
  if (.Generic %in% c("+", "-")) as_month(out) else out
})

# A class that gives no number, and one that reads another number in it.
.S3method("as.double", "spicy_bare", function(x, ...) stop("no number"))
.S3method("as.double", "spicy_cents", function(x, ...) unclass(x) / 100)

classed_data <- function() {
  withr::local_seed(5)
  n <- 240L
  k <- sample(1:9, n, TRUE)
  d <- data.frame(
    x = stats::rnorm(n),
    k = k,
    g = factor(rep(c("a", "b", "c"), length.out = n)),
    id = rep(1:24, each = 10L)
  )
  d$size <- table(k)[as.character(k)]
  d$month <- as_month(4 * k / 12)
  d$bare <- structure(k + 0, class = "spicy_bare")
  d$y <- d$x + k / 10 + stats::rnorm(24L)[d$id] + stats::rnorm(n)
  d$z <- as.integer(d$y > stats::median(d$y))
  d$level <- cut(
    d$y,
    stats::quantile(d$y, 0:3 / 3),
    labels = c("low", "mid", "high"),
    include.lowest = TRUE,
    ordered_result = TRUE
  )
  d$time <- stats::rexp(n, exp(0.3 * d$x + k / 30))
  d$event <- rep(c(1, 1, 1, 0), length.out = n)
  d
}

classed_rows <- function(fit, ..., show_columns = c("b", "ame")) {
  # The same samples for the two fits of a bootstrap.
  withr::local_seed(1)
  a <- as.data.frame(
    table_regression(fit, show_columns = show_columns, output = "long", ...)
  )
  a[a$estimate_type != "B" & !a$is_reference %in% TRUE, ]
}

# The rows of the fit `call` makes with `v`, each of the columns `types`, are
# those it has with their numbers.
expect_as_number <- function(call, ..., types = c("size", "month")) {
  d <- classed_data()
  for (type in types) {
    d$v <- d[[type]]
    rows <- classed_rows(suppressMessages(eval(call)), ...)
    d$v <- as.numeric(unclass(d[[type]]))
    plain <- classed_rows(suppressMessages(eval(call)), ...)
    info <- paste(type, "in", deparse1(call))
    expect_true(any(grepl("v", plain$term)), info = info)
    expect_true(all(is.finite(plain$estimate)), info = info)
    expect_identical(rows$term, plain$term, info = info)
    expect_equal(rows$estimate, plain$estimate, tolerance = 1e-4, info = info)
    expect_equal(rows$std.error, plain$std.error, tolerance = 1e-3, info = info)
  }
}

test_that("a table() and a month have the AME of their number in a lm", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("clubSandwich")
  expect_as_number(quote(lm(y ~ x + v, d)))
  expect_as_number(quote(lm(y ~ x + v, d)), vcov = "HC3")
  expect_as_number(quote(lm(y ~ x + v, d)), vcov = "CR2", cluster = "id")
  expect_as_number(quote(lm(y ~ x + v, d)), ame_type = "sd")
  expect_as_number(quote(lm(y ~ g * v, d)))
  expect_as_number(quote(lm(y ~ x + log(v), d)), vcov = "HC3")
  expect_as_number(quote(lm(y ~ x + v, d)), types = "bare")
})

test_that("they have it on every route to the AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  for (pkg in c("MASS", "nnet", "numDeriv", "lme4", "mgcv")) {
    skip_if_not_installed(pkg)
  }
  expect_as_number(quote(glm(z ~ x + v, binomial, d)))
  expect_as_number(quote(glm(z ~ x + v, binomial, d)), ame_type = "unit")
  expect_as_number(quote(glm(z ~ x + v, binomial, d)), types = "bare")
  expect_as_number(quote(nnet::multinom(level ~ x + v, d, trace = FALSE)))
  expect_as_number(quote(lme4::lmer(y ~ x + v + (1 | id), d)))
  expect_as_number(quote(MASS::polr(level ~ x + v + offset(x / 5), d)))
  # predict.gam() compares the classes of its two terms objects.
  expect_as_number(quote(mgcv::gam(y ~ s(x) + v, data = d)))
  start <- c(a = 0, b = 0, h = 0)
  expect_as_number(bquote(nls(y ~ a + b * x + h * v, d, start = .(start))))
})

test_that("they have their effect on the survival curve", {
  skip_on_cran()
  skip_if_not_installed("survival")
  expect_as_number(
    quote(survival::coxph(survival::Surv(time, event) ~ x + v, d, x = TRUE)),
    show_columns = c("b", "rmst", "risk_diff"),
    tau = 1,
    at_time = 1,
    boot_n = 20
  )
})

test_that("they have their AME in a discrete-choice model", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  data("Fishing", package = "mlogit", envir = environment())
  k <- as.integer(cut(Fishing$income, 9))
  for (v in list(table(k)[as.character(k)], as_month(k / 12))) {
    d <- Fishing
    d$v <- v
    d$num <- as.numeric(v)
    long <- mlogit::dfidx(d, varying = 2:9, choice = "mode", shape = "wide")
    expect_true(is.object(long$v))
    a <- classed_rows(mlogit::mlogit(mode ~ price | v, long))
    b <- classed_rows(mlogit::mlogit(mode ~ price | num, long))
    expect_identical(a$term, sub("num", "v", b$term))
    expect_true(all(is.finite(b$estimate)))
    expect_equal(a$estimate, b$estimate, tolerance = 1e-4)
    expect_equal(a$std.error, b$std.error, tolerance = 1e-3)
  }
})

test_that("a class that reads another number is named, with what to do", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- classed_data()
  d$price <- structure(100 * d$k + 0, class = "spicy_cents")
  w <- expect_warning(
    a <- classed_rows(glm(z ~ x + price, binomial, d)),
    class = "spicy_fallback"
  )
  expect_identical(nrow(a), 0L)
  said <- conditionMessage(w)
  expect_match(said, "`price`, of class `spicy_cents`", fixed = TRUE)
  expect_match(said, "as.numeric()", fixed = TRUE)
  # What the message says to do gives the AME of both predictors.
  d$price <- as.numeric(d$price)
  a <- classed_rows(glm(z ~ x + price, binomial, d))
  expect_identical(a$term, c("x", "price"))
  expect_true(all(is.finite(a$std.error)))
})
