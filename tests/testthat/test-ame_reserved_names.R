# marginaleffects keeps some names for the columns of its tables (`group`,
# `term`, `estimate`) and refuses the data that hold one, read by the model or
# not. `lm(weight ~ group, PlantGrowth)`, the example of ?lm, had no AME. The
# table of a model is that of the same model on other names.

# `num1` is a number, `fac1` a factor, `grp1` the group of a mixed model. No
# model reads `spare1`.
rn_data <- function() {
  withr::local_seed(15)
  n <- 240L
  d <- data.frame(
    num1 = stats::rnorm(n, 5),
    fac1 = factor(rep(c("a", "b", "c"), length.out = n)),
    x = stats::rnorm(n),
    grp1 = factor(rep(1:24, each = 10L)),
    spare1 = rep(c(3, 1, 2, 0, -1), length.out = n),
    visit = factor(rep(1:10, 24L)),
    year = 2000 + rep(1:24, 10L)
  )
  eta <- 0.5 * (d$num1 - 5) + 0.6 * (d$fac1 == "b")
  d$y <- eta + 0.4 * stats::rnorm(24L)[d$grp1] + stats::rnorm(n)
  d$z <- as.integer(eta + stats::rlogis(n) > 0)
  d$count <- stats::rpois(n, exp(eta / 2)) * rep(c(1, 1, 0), length.out = n)
  d$level <- cut(
    eta + stats::rlogis(n),
    c(-Inf, -0.5, 1, Inf),
    labels = c("low", "mid", "high"),
    ordered_result = TRUE
  )
  d$time <- stats::rexp(n, exp(eta / 2))
  d$event <- rep(c(1, 1, 1, 0), length.out = n)
  d
}

# The rows of the table of the fit `call` makes on data whose columns
# `names(to)` are called `to`, its note and its warnings.
rn_table <- function(call, to = character(), ...) {
  d <- rn_data()
  names(d) <- replace(names(d), match(names(to), names(d)), to)
  call <- do.call(substitute, list(call, lapply(to, as.name)))
  fit <- suppressMessages(eval(call))
  said <- character()
  tab <- withCallingHandlers(
    table_regression(fit, ..., show_columns = c("b", "ame")),
    warning = function(w) {
      said <<- c(said, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  note <- paste(attr(tab, "note"), collapse = " ")
  list(
    rows = as.data.frame(broom::tidy(tab)),
    said = said,
    note = gsub("[\u00a0\n ]+", " ", note)
  )
}

rn_expect_same <- function(call, to, ..., want = rn_table(call, ...)) {
  info <- paste(deparse1(call), "under", toString(to))
  got <- rn_table(call, to, ...)
  expect_gt(sum(want$rows$estimate_type == "ame"), 0L)
  named <- function(x) {
    for (nm in names(to)) {
      x <- gsub(nm, to[[nm]], x, fixed = TRUE)
    }
    x
  }
  expect_equal(got$said, named(want$said), info = info)
  expect_equal(got$note, named(want$note), info = info)
  texts <- c("term", "factor_term", "factor_level", "outcome_level")
  want$rows[texts] <- lapply(want$rows[texts], named)
  same <- c(texts, "estimate_type")
  expect_equal(got$rows[same], want$rows[same], info = info)
  expect_equal(
    got$rows$estimate,
    want$rows$estimate,
    tolerance = 1e-5,
    info = info
  )
  expect_equal(
    got$rows$std.error,
    want$rows$std.error,
    tolerance = 1e-3,
    info = info
  )
}

skip_unless <- function(...) {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  for (pkg in c("broom", ...)) {
    skip_if_not_installed(pkg)
  }
}

test_that("the AME of the example of ?lm are its coefficients", {
  skip_unless()
  ame <- function(fit) {
    rows <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long"
    ))
    rows[rows$estimate_type == "ame", ]
  }
  fit <- lm(weight ~ group, datasets::PlantGrowth)
  expect_no_warning(rows <- ame(fit))
  expect_equal(rows$term, c("groupctrl", "grouptrt1", "grouptrt2"))
  expect_equal(rows$estimate[2:3], c(-0.371, 0.494), tolerance = 1e-6)
  se <- summary(fit)$coefficients[2:3, 2L]
  expect_equal(rows$std.error[2:3], unname(se), tolerance = 1e-3)
  # An outcome of that name.
  fit <- glm(group ~ extra, binomial, datasets::sleep)
  expect_no_warning(rows <- ame(fit))
  expect_equal(rows$term, "extra")
  p <- stats::fitted(fit)
  expect_equal(
    rows$estimate,
    mean(p * (1 - p)) * stats::coef(fit)[["extra"]],
    tolerance = 1e-5
  )
})

# The names refused, one that begins as `contrast`, by whose values the AME
# were split, and `rowid`, the row number of a prediction. Each in turn is a
# number, a factor and a column the model does not read.
test_that("a column may have a name that marginaleffects keeps", {
  skip_unless()
  own <- c(
    "group",
    "term",
    "contrast",
    "by",
    "estimate",
    "std.error",
    "statistic",
    "p.value",
    "conf.low",
    "conf.high",
    "contrast_a",
    "rowid"
  )
  call <- quote(lm(y ~ num1 + fac1 + x, d))
  want <- rn_table(call)
  for (i in seq_along(own)) {
    to <- own[(i + 0:2) %% length(own) + 1L]
    names(to) <- c("num1", "fac1", "spare1")
    rn_expect_same(call, to, want = want)
  }
})

test_that("a name kept for a column stands in any term", {
  skip_unless("fixest", "clubSandwich")
  to <- c(num1 = "term", fac1 = "group", grp1 = "by", spare1 = "contrast")
  for (call in list(
    quote(lm(y ~ num1 * fac1 + fac1:x, d)),
    quote(lm(y ~ log(num1) + relevel(fac1, "b") * x, d)),
    quote(lm(y ~ poly(num1, 2) + I(num1 * x), d)),
    quote(lm(y ~ factor(fac1, c("c", "b", "a")) + round(num1), d)),
    quote(glm(z ~ fac1 * num1, binomial, d)),
    quote(fixest::feols(y ~ num1 + i(fac1), d)),
    quote(fixest::feols(y ~ x + i(fac1, num1), d)),
    quote(fixest::feols(y ~ x + i(spare1, num1), d)),
    quote(fixest::feols(y ~ num1 * fac1 | grp1, d))
  )) {
    rn_expect_same(call, to)
  }
  linear <- quote(lm(y ~ num1 * fac1, d))
  rn_expect_same(linear, to, vcov = "CR2", cluster = ~visit)
  for (type in c("unit", "sd")) {
    rn_expect_same(linear, to, ame_type = type)
  }
  # The basis of `poly()` is checked on some rows, found by their place.
  rn_expect_same(quote(lm(y ~ poly(num1, 2), d)), c(spare1 = "rowid"))
})

test_that("a number read as classes keeps its rows under such a name", {
  skip_unless()
  to <- c(spare1 = "term", num1 = "estimate", fac1 = "contrast_b")
  for (call in list(
    quote(lm(y ~ factor(spare1) + num1, d)),
    quote(lm(y ~ spare1 + factor(spare1):x + fac1, d)),
    quote(glm(z ~ spare1 * fac1 + cut(num1, 3), binomial, d))
  )) {
    rn_expect_same(call, to)
  }
})

test_that("the standard error holds beside a year of such a name", {
  skip_unless("clubSandwich", "mgcv")
  # The AME are differentiated again, along the axes of the variance.
  to <- c(year = "estimate", fac1 = "group", spare1 = "term")
  rn_expect_same(
    quote(mgcv::gam(
      z ~ fac1 + factor(spare1) + year + I(year^2),
      binomial,
      d
    )),
    to
  )
  rn_expect_same(
    quote(glm(
      z ~ fac1 + factor(spare1) + year + I(year^2) + offset(x),
      binomial,
      d
    )),
    to,
    vcov = "CR2",
    cluster = ~visit
  )
})

test_that("the AME of the other classes go by such a column", {
  skip_unless(
    "betareg",
    "estimatr",
    "fixest",
    "geepack",
    "glmmTMB",
    "lme4",
    "MASS",
    "mclogit",
    "mgcv",
    "nlme",
    "nnet",
    "ordinal",
    "plm",
    "pscl",
    "quantreg",
    "survey",
    "survival",
    "VGAM"
  )
  to <- c(num1 = "estimate", fac1 = "group", grp1 = "by", spare1 = "term")
  for (call in list(
    quote(lme4::lmer(y ~ num1 + fac1 + (1 | grp1), d)),
    quote(lme4::glmer(z ~ num1 + fac1 + (1 | grp1), d, binomial)),
    quote(glmmTMB::glmmTMB(y ~ num1 + fac1 + (1 | grp1), d)),
    quote(nlme::lme(y ~ num1 + fac1, d, random = ~ 1 | grp1)),
    quote(nlme::gls(y ~ num1 + fac1, d)),
    quote(geepack::geeglm(z ~ num1 + fac1, binomial, d, id = grp1)),
    quote(MASS::polr(level ~ num1 + fac1, d, Hess = TRUE)),
    quote(ordinal::clm(level ~ num1 + fac1, data = d)),
    quote(nnet::multinom(level ~ num1 + fac1, d, trace = FALSE)),
    quote(mclogit::mblogit(level ~ num1 + fac1, data = d, trace = FALSE)),
    quote(survival::survreg(survival::Surv(time, event) ~ num1 + fac1, d)),
    quote(survey::svyglm(
      z ~ num1 + fac1,
      survey::svydesign(ids = ~grp1, weights = ~1, data = d),
      family = stats::quasibinomial()
    )),
    quote(quantreg::rq(y ~ num1 + fac1, 0.33, d)),
    quote(estimatr::lm_robust(y ~ num1 + fac1, d, clusters = grp1)),
    quote(betareg::betareg(plogis(y) ~ num1 + fac1, d)),
    quote(pscl::zeroinfl(count ~ num1 + fac1 | num1, d)),
    quote(mgcv::gam(z ~ s(num1) + fac1, binomial, d)),
    quote(nls(y ~ a + b * num1, d, start = list(a = 0, b = 0))),
    quote(VGAM::vglm(z ~ num1 + fac1, VGAM::binomialff, d))
  )) {
    rn_expect_same(call, to)
  }
  # The index is given by its names.
  panel <- quote(plm::plm(y ~ num1 + fac1, d, index = c("grp1", "visit")))
  rn_expect_same(panel, to[names(to) != "grp1"])
})

test_that("the messages name the columns of the data", {
  skip_unless()
  own <- c("group", rep("term", 8L), "estimate")
  names(own) <- paste0(".spicy_name", 1:10)
  expect_warning(
    .saying_own_names(warning("no `.spicy_name10` here"), own),
    "no `estimate` here",
    fixed = TRUE
  )
  expect_error(
    .saying_own_names(stop("`.spicy_name1` is wrong"), own),
    "`group` is wrong",
    fixed = TRUE
  )
  expect_warning(.saying_own_names(warning("as it is"), own), "as it is")
  # So do the rows and the note, beside a matrix, which has names of its own.
  d <- rn_data()
  d$estimate <- cbind(d$num1, d$x)
  d$group <- d$fac1
  fit <- lm(y ~ estimate + group, d)
  said <- capture_warnings(
    tab <- table_regression(fit, show_columns = c("b", "ame"))
  )
  rows <- as.data.frame(broom::tidy(tab))
  expect_equal(
    rows$estimate[rows$estimate_type == "ame" & rows$term == "groupb"],
    stats::coef(fit)[["groupb"]],
    tolerance = 1e-6
  )
  shown <- c(said, rows$term, attr(tab, "note"))
  expect_false(any(grepl("spicy_name", shown, fixed = TRUE)))
})

test_that("the names spicy replaces are those marginaleffects refuses", {
  skip_unless()
  refuse <- get0("sanity_reserved", asNamespace("marginaleffects"))
  skip_if_not(is.function(refuse))
  written <- function(e) {
    if (is.character(e)) {
      e
    } else if (is.call(e)) {
      unlist(lapply(e, written))
    }
  }
  names <- Filter(function(x) x == make.names(x), written(body(refuse)))
  expect_setequal(names, .AME_TABLE_COLUMNS)
})
