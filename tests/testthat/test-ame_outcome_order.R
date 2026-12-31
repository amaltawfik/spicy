# The AME of a categorical outcome come in the order of its categories.
# marginaleffects knows it only for an outcome that is a factor of the data
# without an empty level: it sorts by name the categories the formula makes.

outcome_levels <- c("very low", "low", "high", "very high")

outcome_data <- function() {
  withr::local_seed(41)
  n <- 240L
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(rep(c("a", "b", "c"), length.out = n)),
    w = stats::runif(n, 0.5, 2)
  )
  d$y <- 5 + 3 * d$x + (d$g == "b") + stats::rlogis(n)
  d$level <- cut(d$y, c(-Inf, 2, 5, 10, Inf), labels = outcome_levels)
  d$chr <- as.character(d$level)
  d
}

# The outcome of the fits below, computed in their formula or put in the data.
by_cut <- quote(cut(y, c(-Inf, 2, 5, 10, Inf), labels = outcome_levels))
by_factor <- quote(factor(chr, levels = outcome_levels))

outcome_rows <- function(call, outcome, d) {
  fit <- suppressMessages(eval(do.call(
    substitute,
    list(call, list(OUTCOME = outcome))
  )))
  rows <- as.data.frame(
    table_regression(fit, show_columns = c("b", "ame"), output = "long")
  )
  rows[rows$estimate_type == "ame", ]
}

# The categories come in the order `shown`, for each term, with the AME of
# the model of the column `level`.
expect_outcome_order <- function(call, outcome, shown = outcome_levels) {
  d <- outcome_data()
  info <- deparse1(call)
  column <- outcome_rows(call, quote(level), d)
  expect_gt(nrow(column), 0L)
  rows <- outcome_rows(call, outcome, d)
  # The rows of a multinomial fit start with their category, "low: x".
  terms <- sub("^.*: ", "", rows$term)
  for (term in unique(terms)) {
    expect_equal(
      unique(rows$outcome_level[terms == term]),
      shown,
      info = info
    )
  }
  expect_equal(rows$outcome_level, column$outcome_level, info = info)
  expect_equal(rows$estimate, column$estimate, tolerance = 1e-4, info = info)
  expect_equal(rows$std.error, column$std.error, tolerance = 1e-3, info = info)
}

test_that("the AME of a polr come in the order of the outcome", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  expect_outcome_order(
    quote(MASS::polr(OUTCOME ~ x + g, d, Hess = TRUE)),
    by_cut
  )
  # Their columns too, in the printed table.
  d <- outcome_data()
  fit <- MASS::polr(factor(chr, levels = outcome_levels) ~ x, d, Hess = TRUE)
  shown <- capture.output(print(
    table_regression(fit, show_columns = c("b", "ame"))
  ))
  head <- grep("AME very low", shown, value = TRUE)[1L]
  at <- vapply(
    paste("AME", outcome_levels),
    function(h) regexpr(h, head, fixed = TRUE)[[1L]],
    1L
  )
  expect_true(all(at > 0L))
  expect_false(is.unsorted(at))
})

test_that("the AME of the other ordinal fits come in the order of the outcome", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("survey")
  skip_if_not_installed("VGAM")
  skip_if_not_installed("rms")
  expect_outcome_order(
    quote(survey::svyolr(
      OUTCOME ~ x,
      survey::svydesign(ids = ~1, weights = ~w, data = d)
    )),
    by_cut
  )
  expect_outcome_order(
    quote(VGAM::vglm(
      ordered(OUTCOME) ~ x,
      VGAM::cumulative(parallel = TRUE),
      d
    )),
    by_factor
  )
  expect_outcome_order(quote(rms::lrm(OUTCOME ~ x, d)), by_factor)
})

# survey looks for the design again where the formula was written. Out of the
# session, model.frame() fails, and the categories came by name.
test_that("the AME of a svyolr whose design is gone keep that order", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("survey")
  outcome <- level ~ x
  fit_on <- function(d) {
    own_design <- survey::svydesign(ids = ~1, weights = ~w, data = d)
    survey::svyolr(outcome, own_design)
  }
  fit <- fit_on(outcome_data())
  expect_error(stats::model.frame(fit))
  rows <- as.data.frame(
    table_regression(fit, show_columns = c("b", "ame"), output = "long")
  )
  rows <- rows[rows$estimate_type == "ame", ]
  expect_equal(rows$outcome_level, outcome_levels)
  # The columns of the printed table.
  shown <- capture.output(print(
    table_regression(fit, show_columns = c("b", "ame"))
  ))
  head <- grep("AME very low", shown, value = TRUE)[1L]
  named <- regmatches(head, gregexpr("(very )?(low|high)", head))[[1L]]
  expect_equal(named, outcome_levels)
})

# The reference category has no coefficients: its AME come last.
test_that("the AME of a multinomial fit come in the order of the outcome", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("nnet")
  skip_if_not_installed("mclogit")
  shown <- outcome_levels[c(2:4, 1L)]
  expect_outcome_order(
    quote(nnet::multinom(OUTCOME ~ x, d, trace = FALSE)),
    by_cut,
    shown
  )
  expect_outcome_order(
    quote(mclogit::mblogit(OUTCOME ~ x, data = d, trace = FALSE)),
    by_factor,
    shown
  )
})

test_that("an empty level of the outcome leaves the others in their order", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("ordinal")
  d <- outcome_data()
  d$more <- factor(d$chr, levels = c(outcome_levels, "never"))
  fit <- quote(ordinal::clm(OUTCOME ~ x, data = d))
  rows <- outcome_rows(fit, quote(more), d)
  expect_equal(rows$outcome_level, outcome_levels)
  own <- outcome_rows(fit, quote(level), d)
  expect_equal(rows$estimate, own$estimate, tolerance = 1e-6)
})

# marginaleffects takes the categories of these fits for the levels of the
# outcome in the data: the AME of a category the formula renames had no name.
test_that("the categories a formula renames have the AME of the column", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  fits <- list(
    MASS = quote(MASS::polr(OUTCOME ~ x + g, d, Hess = TRUE)),
    ordinal = quote(ordinal::clm(OUTCOME ~ x + g, data = d)),
    survey = quote(survey::svyolr(
      OUTCOME ~ x + g,
      survey::svydesign(ids = ~1, weights = ~w, data = d)
    ))
  )
  fits <- fits[vapply(names(fits), requireNamespace, NA, quietly = TRUE)]
  d <- outcome_data()
  ranks <- c("1st", "2nd", "3rd", "4th")
  d$ranked <- factor(d$level, labels = ranks)
  same <- c("term", "outcome_level", "estimate", "std.error")
  for (engine in names(fits)) {
    column <- outcome_rows(fits[[engine]], quote(ranked), d)
    expect_setequal(column$outcome_level, ranks)
    # One category, as forcats::fct_recode(level, top = "very high"), all of
    # them, and one to the empty string.
    for (named in list(
      c("very low", "low", "high", "top"),
      c("I", "II", "III", "IV"),
      c("", "low", "high", "very high")
    )) {
      outcome <- bquote(factor(level, labels = .(named)))
      want <- column[same]
      want$outcome_level <- named[match(want$outcome_level, ranks)]
      rows <- outcome_rows(fits[[engine]], outcome, d)
      expect_equal(rows[same], want, tolerance = 1e-6, info = engine)
    }
  }
})

# predict() of a clm evaluated the outcome again, on data without its
# variable: the AME were empty, or one number for every category.
test_that("a clm whose formula computes the outcome has the AME of the column", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("ordinal")
  expect_outcome_order(quote(ordinal::clm(OUTCOME ~ x + g, data = d)), by_cut)
  expect_outcome_order(quote(ordinal::clm(OUTCOME ~ x, data = d)), by_factor)
  expect_outcome_order(
    quote(ordinal::clm(OUTCOME ~ x, nominal = ~g, data = d)),
    by_cut
  )
  expect_outcome_order(
    quote(ordinal::clm(OUTCOME ~ x, scale = ~w, data = d)),
    by_factor
  )
})
