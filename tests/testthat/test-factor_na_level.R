# A factor may hold its missing values as a level, NA (`addNA(g)`,
# `factor(g, exclude = NULL)`). Its coefficient is then "gNA", as that of a
# level named "NA": the tables of the two fits are the same.

na_level_data <- function(na) {
  withr::local_seed(40)
  n <- 240L
  k <- sample(1:3, n, TRUE, c(0.45, 0.35, 0.2))
  lv <- c("low", "high", na)
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(lv[k], levels = lv, exclude = NULL),
    first = factor(lv[k], levels = lv[c(3L, 1L, 2L)], exclude = NULL),
    h = factor(rep(c("u", "v"), length.out = n)),
    third = as.integer(k == 3L),
    id = factor(rep(1:24, each = 10L)),
    visit = factor(rep(1:10, 24L))
  )
  eta <- 0.5 * d$x + c(0, 0.8, -0.4)[k]
  d$y <- eta + 0.5 * stats::rnorm(24L)[d$id] + stats::rnorm(n)
  d$z <- as.integer(eta + stats::rlogis(n) > 0)
  d$count <- stats::rpois(n, exp(0.5 * eta)) * stats::rbinom(n, 1L, 0.7)
  d$level <- cut(
    eta + stats::rlogis(n),
    c(-Inf, -0.5, 1, Inf),
    labels = c("a", "b", "c"),
    ordered_result = TRUE
  )
  d$time <- stats::rexp(n, exp(eta))
  d$event <- rep(c(1, 1, 1, 0), length.out = n)
  d
}

# The long rows of the table of `call`, on data whose third level is NA.
# They must be, with the warnings, those of the data that name it "NA".
na_level_rows <- function(call, ..., change = identity) {
  of <- function(na) {
    d <- na_level_data(na)
    fit <- suppressMessages(eval(call))
    d <- change(d)
    withr::local_seed(1)
    said <- character()
    rows <- withCallingHandlers(
      as.data.frame(table_regression(fit, ..., output = "long")),
      warning = function(w) {
        said <<- c(said, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    attributes(rows) <- attributes(rows)[c("names", "row.names", "class")]
    list(rows = rows, said = said)
  }
  held <- of(NA_character_)
  named <- of("NA")
  info <- deparse1(call)
  expect_equal(held$said, named$said, info = info)
  numbers <- setdiff(names(named$rows), "p.value")
  expect_equal(
    held$rows[numbers],
    named$rows[numbers],
    tolerance = 1e-3,
    info = info
  )
  gap <- abs(held$rows$p.value - named$rows$p.value)
  expect_lt(max(c(0, gap), na.rm = TRUE), 1e-3)
  held$rows
}

# The row of the level in the block of its factor, `term`, with a number for
# each quantity of `types`, and no row of the level outside. The rows of a
# multinomial fit start with their outcome, "b: ".
expect_na_row <- function(rows, term = "g", types = c("B", "ame")) {
  bare <- function(x) sub("^.*: ", "", x)
  is_na <- rows$factor_term %in% term & bare(rows$factor_level) %in% "NA"
  expect_setequal(rows$estimate_type[is_na], types)
  expect_true(all(is.finite(rows$estimate[is_na])))
  expect_equal(bare(rows$term) == paste0(term, "NA"), is_na)
}

# A sample-selection fit that holds the coefficient of the third level of `g`
# in the equation of its outcome.
na_level_selection <- function(d) {
  d$y[d$z == 0L] <- NA
  free <- sampleSelection::selection(z ~ x + g + h, y ~ x + g, d)
  sampleSelection::selection(
    z ~ x + g + h,
    y ~ x + g,
    d,
    start = stats::coef(free),
    fixed = free$param$index$betaO[4L]
  )
}

skip_unless <- function(...) {
  skip_on_cran()
  for (pkg in c("marginaleffects", ...)) {
    skip_if_not_installed(pkg)
  }
}

both <- c("b", "se", "p", "ame", "ame_se", "ame_p")

test_that("the NA level of a factor has its row in the block of the factor", {
  skip_unless()
  rows <- na_level_rows(quote(lm(y ~ x + g, data = d)), show_columns = both)
  expect_na_row(rows)
  d <- na_level_data(NA)
  shown <- capture.output(print(table_regression(
    lm(y ~ x + g, data = d),
    show_columns = c("b", "ame")
  )))
  at <- grep("^ g: ", shown)
  expect_length(at, 1L)
  expect_match(shown[at + 1:3], "^   (low \\(ref\\.\\)|high|NA) ")
  expect_false(any(grepl("gNA", shown, fixed = TRUE)))
})

# Each term reads the variable of the same name, whose third level is NA or
# made so by the term.
test_that("the NA level is in the tables of lm and glm fits", {
  skip_unless("clubSandwich")
  expect_na_row(na_level_rows(
    quote(lm(y ~ x * g + h, data = d)),
    show_columns = both,
    vcov = "CR2",
    cluster = ~id
  ))
  for (term in c("stats::relevel(g, \"high\")", "addNA(g)")) {
    call <- do.call(
      substitute,
      list(quote(lm(y ~ x + TERM, data = d)), list(TERM = str2lang(term)))
    )
    expect_na_row(na_level_rows(call, show_columns = both), term = term)
  }
  expect_na_row(na_level_rows(
    quote(glm(z ~ x + g, family = binomial, data = d)),
    show_columns = both
  ))
  rows <- na_level_rows(
    quote(glm(z ~ x + g, family = binomial, data = d)),
    show_columns = c("b", "n_events")
  )
  expect_na_row(rows, types = "B")
  expect_true(all(is.finite(rows$n_events[rows$factor_level %in% "NA"])))
})

test_that("the NA level is the reference where the coding makes it so", {
  skip_unless()
  references <- function(call) {
    rows <- na_level_rows(call, show_columns = both)
    ref <- rows$is_reference %in% TRUE
    expect_gt(sum(ref), 0L)
    unique(rows$factor_level[ref])
  }
  expect_equal(references(quote(lm(y ~ x + first, data = d))), "NA")
  expect_equal(
    references(quote(
      lm(y ~ x + g, data = d, contrasts = list(g = "contr.SAS"))
    )),
    "NA"
  )
  expect_equal(
    references(quote(glm(
      z ~ x + g,
      family = binomial,
      data = d,
      contrasts = list(g = "contr.SAS")
    ))),
    "NA"
  )
  # The coefficients of a sum coding have no level: the AME have.
  rows <- na_level_rows(
    quote(lm(y ~ x + g, data = d, contrasts = list(g = "contr.sum"))),
    show_columns = both
  )
  expect_na_row(rows, types = "ame")
})

test_that("the NA level is in the tables of mixed and gls fits", {
  skip_unless("lme4", "nlme")
  for (call in list(
    quote(lme4::lmer(y ~ x + g + (1 | id), data = d)),
    quote(nlme::gls(y ~ x + g, data = d)),
    quote(nlme::lme(y ~ x + g, random = ~ 1 | id, data = d))
  )) {
    expect_na_row(na_level_rows(call, show_columns = both))
  }
  rows <- na_level_rows(
    quote(nlme::gls(y ~ x + stats::relevel(g, "high"), data = d)),
    show_columns = both
  )
  expect_na_row(rows, term = "stats::relevel(g, \"high\")")
})

test_that("the NA level is in the tables of ordinal and multinomial fits", {
  skip_unless("MASS", "ordinal", "nnet", "mclogit")
  for (call in list(
    quote(MASS::polr(level ~ x + g, data = d, Hess = TRUE)),
    quote(ordinal::clm(level ~ x + g, scale = ~h, data = d)),
    quote(nnet::multinom(level ~ x + g, data = d, trace = FALSE)),
    quote(mclogit::mblogit(level ~ x + g, data = d, trace = FALSE))
  )) {
    expect_na_row(na_level_rows(call, show_columns = both))
  }
})

test_that("the NA level that a fit drops as aliased has a row without number", {
  skip_unless("MASS", "ordinal", "survey")
  design <- quote(survey::svydesign(ids = ~1, weights = ~1, data = d))
  for (call in list(
    quote(lm(y ~ third + x + g, d)),
    quote(MASS::polr(level ~ third + x + g, d, Hess = TRUE)),
    bquote(survey::svyolr(level ~ third + x + g, .(design))),
    # No AME for this class. Its response is one that `id` moves.
    quote(ordinal::clmm(cut(y, c(-9, 0, 1, 9)) ~ third + x + g + (1 | id), d))
  )) {
    types <- if (any(grepl("clmm", call))) "B" else c("B", "ame")
    rows <- suppressWarnings(na_level_rows(call, show_columns = tolower(types)))
    at <- rows$factor_level %in% "NA"
    expect_setequal(rows$estimate_type[at], types)
    expect_true(all(is.na(rows$estimate[at])), info = deparse1(call))
  }
})

test_that("the NA level is in the tables of survival and two-part fits", {
  skip_unless("survival", "glmmTMB", "pscl")
  rows <- na_level_rows(
    quote(survival::coxph(survival::Surv(time, event) ~ x + g, data = d)),
    show_columns = c("b", "rmst"),
    tau = 1,
    boot_n = 5
  )
  expect_na_row(rows, types = c("B", "rmst"))
  expect_na_row(na_level_rows(
    quote(survival::survreg(survival::Surv(time, event) ~ x + g, data = d)),
    show_columns = both
  ))
  for (call in list(
    quote(glmmTMB::glmmTMB(
      count ~ x + g,
      ziformula = ~g,
      family = poisson,
      data = d
    )),
    quote(pscl::zeroinfl(count ~ x + g | g, data = d))
  )) {
    rows <- na_level_rows(call, show_columns = both)
    expect_na_row(rows)
    part <- rows[rows$factor_term %in% "Zero-inflation", ]
    expect_equal(sum(part$factor_level == "g: NA"), 1L)
  }
})

test_that("the NA level held in a selection fit has a constant AME", {
  skip_unless("sampleSelection")
  rows <- na_level_rows(quote(na_level_selection(d)), show_columns = both)
  rows <- rows[rows$estimate_type == "ame" & !rows$is_reference %in% TRUE, ]
  held <- rows$term == "outcome: gNA"
  expect_equal(sum(held), 1L)
  expect_true(is.finite(rows$estimate[held]))
  expect_equal(is.na(rows$std.error), held)
})

# predict() of these classes loses the rows put at the level NA.
test_that("the NA level is in the tables of classes that lose it", {
  skip_unless("mgcv", "plm", "logistf", "rms", "mmrm")
  for (call in list(
    quote(mgcv::gam(y ~ g + s(x), data = d)),
    quote(plm::plm(y ~ x + g, data = d, index = c("id", "visit"))),
    quote(logistf::logistf(z ~ x + g, data = d)),
    quote(rms::ols(y ~ x + g, data = d)),
    quote(rms::lrm(z ~ x + g, data = d)),
    quote(mmrm::mmrm(y ~ x + g + cs(visit | id), data = d))
  )) {
    expect_na_row(na_level_rows(call, show_columns = both))
  }
  rows <- na_level_rows(
    quote(nls(y ~ a + b[g] * x, d, start = list(a = 0, b = c(1, 1, 1)))),
    show_columns = both
  )
  expect_na_row(rows, types = "ame")
})

test_that("the NA level is in the tables of fixest fits", {
  skip_unless("fixest")
  for (call in list(
    quote(fixest::feols(y ~ x + g, data = d, notes = FALSE)),
    quote(fixest::feols(y ~ x + g | id, data = d, notes = FALSE)),
    quote(fixest::feols(y ~ x + i(g), data = d, notes = FALSE)),
    quote(fixest::feols(y ~ x + i(g, ref = "high"), data = d, notes = FALSE))
  )) {
    expect_na_row(na_level_rows(call, show_columns = both))
  }
})

# `raw` has missing values: the formula makes them a level. The rows of the
# data are those of the fit, though a reader of `raw` leaves some out.
test_that("missing values made a level in the formula are in the tables", {
  skip_unless("fixest", "mgcv", "plm", "logistf", "nnet", "mmrm")
  d <- na_level_data(NA)
  d$raw <- factor(as.character(d$g), levels = c("low", "high"))
  for (call in list(
    quote(lm(y ~ x + TERM, data = d)),
    quote(fixest::feols(y ~ x + TERM, data = d, notes = FALSE)),
    quote(mgcv::gam(y ~ TERM + s(x), data = d)),
    quote(plm::plm(y ~ x + TERM, data = d, index = c("id", "visit"))),
    quote(logistf::logistf(z ~ x + TERM, data = d)),
    quote(nnet::multinom(level ~ x + TERM, data = d, trace = FALSE)),
    quote(mmrm::mmrm(y ~ x + TERM + cs(visit | id), data = d))
  )) {
    rows <- lapply(list(quote(g), quote(addNA(raw))), function(term) {
      fit <- eval(do.call(substitute, list(call, list(TERM = term))))
      rows <- as.data.frame(
        table_regression(fit, show_columns = both, output = "long")
      )
      rows <- rows[rows$factor_term %in% deparse1(term), ]
      rows[c("factor_level", "estimate_type", "estimate", "std.error")]
    })
    expect_true(any(grepl("(^|: )NA$", rows[[1L]]$factor_level)))
    expect_equal(
      rows[[2L]],
      rows[[1L]],
      tolerance = 1e-3,
      ignore_attr = TRUE,
      info = deparse1(call)
    )
  }
})

# The levels of the data reversed since the fit: the AME are those of the
# coefficients, on the rows of the coefficients.
test_that("the NA level stays on its row when the levels are reordered", {
  skip_unless("lme4", "nlme", "fixest")
  reversed <- function(d) {
    d$g <- factor(d$g, levels = rev(levels(d$g)), exclude = NULL)
    d
  }
  for (call in list(
    quote(lm(y ~ x + g, data = d)),
    quote(lme4::lmer(y ~ x + g + (1 | id), data = d)),
    quote(nlme::gls(y ~ x + g, data = d)),
    quote(fixest::feols(y ~ x + g, data = d, notes = FALSE))
  )) {
    rows <- na_level_rows(call, show_columns = both, change = reversed)
    expect_na_row(rows)
    expect_equal(
      rows$estimate,
      na_level_rows(call, show_columns = both)$estimate,
      tolerance = 1e-3
    )
  }
})

test_that("the NA level is in the unadjusted and adjusted table", {
  skip_unless()
  rows <- lapply(c(NA, "NA"), function(na) {
    as.data.frame(table_regression_uv(
      na_level_data(na),
      outcome = y,
      predictors = c(x, g),
      show_columns = both,
      output = "long"
    ))
  })
  expect_true("NA" %in% rows[[1L]]$factor_level)
  expect_equal(rows[[1L]], rows[[2L]], tolerance = 1e-6, ignore_attr = TRUE)
})

# A level called "NA" (Namibia) beside the missing values: both coefficients
# are "gNA".
test_that("two levels of the name NA are refused", {
  skip_on_cran()
  d <- na_level_data(NA)
  lv <- c("low", "NA", NA)
  d$g <- factor(lv[as.integer(d$g)], levels = lv, exclude = NULL)
  for (call in list(
    quote(table_regression(lm(y ~ x + g, data = d))),
    quote(table_regression(
      nls(y ~ a + b[g] * x, d, start = list(a = 0, b = c(1, 1, 1)))
    )),
    quote(table_regression_uv(d, outcome = y, predictors = c(x, g)))
  )) {
    expect_error(
      eval(call),
      "`g` has a level named \"NA\", and its missing values are another level.",
      fixed = TRUE,
      class = "spicy_invalid_data"
    )
  }
})
