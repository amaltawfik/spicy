# ---------------------------------------------------------------------------
# A `subset` that the fitting function ignored.
#
# logistf(), flic() and flac() take no `subset` (logistf 1.26.1): one
# given goes into `...` and the fit uses every row. A two-step fit of
# sampleSelection (heckit(), selection(method = "2step"), 1.2.16) ignores
# it too, where a fit by maximum likelihood applies it. The table shows
# the fit the object holds, with a spicy_ignored_subset warning (under
# spicy_caveat), once per model, whose remedy is to filter the data
# before fitting. No warning when the subset was applied, when it drops
# no row of the fit, or when its data can no longer be read. Decision
# record: dev/decisions/2026-12-18-selection-logistf-subset.md.
#
# Each engine has its sentinel: the day it applies `subset`, the test is
# skipped with what to do.
# ---------------------------------------------------------------------------

# MASS::birthwt: `age > 18` keeps 154 rows and drops 35.
.isub_data <- function() {
  d <- MASS::birthwt
  d$smoke <- factor(d$smoke, labels = c("no", "yes"))
  d$race <- factor(d$race, labels = c("white", "black", "other"))
  d
}

# The spicy warnings of `expr` (other warnings muffled), deprecations
# left out, and its value.
.isub_warnings <- function(expr) {
  seen <- list()
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      if (inherits(w, "spicy_warning") && !inherits(w, "deprecatedWarning")) {
        seen[[length(seen) + 1L]] <<- w
      }
      invokeRestart("muffleWarning")
    },
    message = function(m) invokeRestart("muffleMessage")
  )
  list(value = value, warnings = seen)
}

.isub_expect_warned <- function(fit, title, n_in, n, remedy) {
  res <- .isub_warnings(table_regression(fit))
  cls <- vapply(res$warnings, function(w) class(w)[1L], "")
  expect_identical(cls, "spicy_ignored_subset")
  w <- res$warnings[[1L]]
  expect_s3_class(w, "spicy_caveat")
  msg <- conditionMessage(w)
  expect_match(msg, title, fixed = TRUE)
  expect_match(
    msg,
    sprintf("the fit uses %d row(s) that `subset", n_in),
    fixed = TRUE
  )
  expect_match(msg, sprintf("(n = %d)", n), fixed = TRUE)
  expect_match(msg, remedy, fixed = TRUE)
  invisible(res$value)
}

.isub_expect_silent <- function(fit) {
  res <- .isub_warnings(table_regression(fit))
  cls <- vapply(res$warnings, function(w) class(w)[1L], "")
  expect_false("spicy_ignored_subset" %in% cls)
  invisible(res$value)
}

# ---- logistf, flic, flac ---------------------------------------------------

test_that("logistf ignores `subset`: a warning, and the remedy tried", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("logistf")
  d <- .isub_data()
  keep <- d$age > 18
  expect_identical(sum(!keep), 35L)
  fit <- logistf::logistf(low ~ age + smoke, data = d, subset = age > 18)
  # Sentinel, logistf 1.26.1: the fit uses every row.
  if (fit$n == sum(keep)) {
    skip(paste0(
      "logistf now applies `subset`: drop .logistf_warn_ignored_subset() ",
      "and the subset branch of .logistf_ame_rows()."
    ))
  }
  expect_identical(as.integer(fit$n), nrow(d))
  .isub_expect_warned(
    fit,
    "This `logistf` fit did not apply its `subset`.",
    35L,
    189L,
    "Filter the data before fitting, without `subset`: `data = subset(d, age > 18)`."
  )
  # The table is that of the fit on every row, n included.
  fr <- .isub_warnings(as_regression_frame(fit))$value
  expect_identical(as.integer(fr$info$n_obs), 189L)
  # The remedy: the data filtered first, no warning, n 154.
  fixed <- logistf::logistf(low ~ age + smoke, data = subset(d, age > 18))
  frf <- .isub_warnings(as_regression_frame(fixed))
  expect_length(frf$warnings, 0L)
  expect_identical(as.integer(frf$value$info$n_obs), 154L)
  # Row indices: the remedy indexes the rows.
  .isub_expect_warned(
    logistf::logistf(low ~ age + smoke, data = d, subset = which(keep)),
    "This `logistf` fit did not apply its `subset`.",
    35L,
    189L,
    "`data = d[which(keep), ]`"
  )
  expect_identical(
    nrow(d[which(keep), ]),
    nrow(logistf::logistf(low ~ age + smoke, data = d[which(keep), ])$model)
  )
})

test_that("flic and flac ignore a `subset` given as a vector", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("logistf")
  # flic() and flac() fit their logistf model in their own frame, where
  # only data written as an expression found anywhere are seen.
  d <- .isub_data()
  keep <- d$age > 18
  fc <- logistf::flic(low ~ age + smoke, data = MASS::birthwt, subset = keep)
  fa <- logistf::flac(low ~ age + smoke, data = MASS::birthwt, subset = keep)
  if (fc$n == sum(keep) || fa$n == sum(keep)) {
    skip(
      "logistf now applies `subset` in flic() or flac(): see .logistf_warn_ignored_subset()."
    )
  }
  .isub_expect_warned(
    fc,
    "This `flic` fit did not apply its `subset`.",
    35L,
    189L,
    "`data = subset(MASS::birthwt, keep)`"
  )
  .isub_expect_warned(
    fa,
    "This `flac` fit did not apply its `subset`.",
    35L,
    189L,
    "`data = subset(MASS::birthwt, keep)`"
  )
  # A flic fit made from a logistf fit keeps its own call, without
  # `subset`: no warning (the first call is gone).
  .isub_expect_silent(logistf::flic(
    logistf::logistf(low ~ age + smoke, data = d, subset = keep)
  ))
})

test_that("no warning only when the subset provably drops no row of the fit", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("logistf")
  d <- .isub_data()
  # Keeps every row.
  .isub_expect_silent(logistf::logistf(low ~ age, data = d, subset = age > 0))
  # Drops only rows a missing value drops anyway.
  dn <- d
  dn$lwt[dn$age <= 18] <- NA
  .isub_expect_silent(logistf::logistf(low ~ lwt, data = dn, subset = age > 18))
})

# The message that stays true without the data: the fit ignored `subset`.
.isub_unread <- "the fit was made on the rows of its data without regard to `subset = age > 18` (n = 189)."

test_that("data that cannot be read, or changed since the fit: the warning without the count", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("logistf")
  d <- .isub_data()
  title <- "This `logistf` fit did not apply its `subset`."
  # Data that cannot be found where the formula was written.
  f <- low ~ age + smoke
  local_fit <- function() {
    dl <- d
    logistf::logistf(f, data = dl, subset = age > 18)
  }
  fit <- local_fit()
  expect_identical(as.integer(fit$n), 189L)
  res <- .isub_warnings(table_regression(fit))
  expect_length(res$warnings, 1L)
  msg <- conditionMessage(res$warnings[[1L]])
  expect_s3_class(res$warnings[[1L]], "spicy_ignored_subset")
  expect_match(msg, title, fixed = TRUE)
  expect_match(msg, .isub_unread, fixed = TRUE)
  expect_match(
    msg,
    "Filter the data before fitting, without `subset`.",
    fixed = TRUE
  )
  # Data changed since the fit: its rows are not those of the fit.
  d2 <- d
  fit <- logistf::logistf(low ~ age + smoke, data = d2, subset = age > 18)
  d2 <- d2[-(1:5), ]
  res <- .isub_warnings(table_regression(fit))
  expect_length(res$warnings, 1L)
  expect_match(conditionMessage(res$warnings[[1L]]), .isub_unread, fixed = TRUE)
})

test_that("a subset without data, a fit without model frame, a subset that cannot be read", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("logistf")
  d <- .isub_data()
  keep <- d$age > 18
  # Variables of the environment, no `data`: the rows are 1 to n.
  low <- d$low
  age <- d$age
  .isub_expect_warned(
    logistf::logistf(low ~ age, subset = keep),
    "This `logistf` fit did not apply its `subset`.",
    35L,
    189L,
    "Fit the model on the rows `subset` keeps, without `subset`."
  )
  # No model frame (`model = FALSE`): its n says at least as many rows.
  fa <- logistf::flac(
    low ~ age + smoke,
    data = MASS::birthwt,
    subset = keep,
    model = FALSE
  )
  expect_null(fa$model)
  res <- .isub_warnings(as_regression_frame(fa))
  expect_length(res$warnings, 1L)
  expect_match(
    conditionMessage(res$warnings[[1L]]),
    "the fit uses at least 35 row(s)",
    fixed = TRUE
  )
  # Indices of both signs, which model.frame() refuses, and data that are
  # not a data frame: the subset is not read, and the fit still ignored
  # it.
  for (fit in list(
    logistf::logistf(low ~ age, data = d, subset = c(-1, 2)),
    logistf::logistf(low ~ age, data = as.list(d), subset = keep)
  )) {
    res <- .isub_warnings(table_regression(fit))
    expect_length(res$warnings, 1L)
    expect_match(
      conditionMessage(res$warnings[[1L]]),
      "the fit was made on the rows of its data without regard to `subset",
      fixed = TRUE
    )
  }
})

test_that("the warning comes once per model", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("logistf")
  d <- .isub_data()
  keep <- d$age > 18
  res <- .isub_warnings(table_regression(list(
    logistf::logistf(low ~ age, data = d, subset = keep),
    logistf::logistf(low ~ age + smoke, data = d, subset = keep)
  )))
  cls <- vapply(res$warnings, function(w) class(w)[1L], "")
  expect_identical(cls, rep("spicy_ignored_subset", 2L))
})

# ---- sampleSelection -------------------------------------------------------

test_that("a two-step selection fit ignores `subset`; a fit by maximum likelihood applies it", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("sampleSelection")
  d <- .isub_data()
  keep <- d$age > 18
  fs <- I(smoke == "yes") ~ age + lwt + race
  fo <- bwt ~ age + lwt + ht
  h <- sampleSelection::heckit(fs, fo, data = d, subset = age > 18)
  # Sentinel, sampleSelection 1.2.16: the two-step fit uses every row.
  if (h$param$nObs == sum(keep)) {
    skip(paste0(
      "sampleSelection now applies `subset` in two steps: drop ",
      ".selection_warn_ignored_subset()."
    ))
  }
  expect_identical(as.integer(h$param$nObs), 189L)
  remedy <- "Filter the data before fitting, without `subset`: `data = subset(d, age > 18)`."
  .isub_expect_warned(
    h,
    "This two-step `selection` fit did not apply its `subset`.",
    35L,
    189L,
    remedy
  )
  .isub_expect_warned(
    sampleSelection::selection(
      fs,
      fo,
      data = d,
      subset = keep,
      method = "2step"
    ),
    "This two-step `selection` fit did not apply its `subset`.",
    35L,
    189L,
    "`data = subset(d, keep)`"
  )
  # Data local to a function, the formulas written outside: the data
  # cannot be read again, the warning says what stays true.
  local_fit <- function() {
    dl <- d
    sampleSelection::heckit(fs, fo, data = dl, subset = age > 18)
  }
  res <- .isub_warnings(table_regression(local_fit()))
  expect_length(res$warnings, 1L)
  expect_match(
    conditionMessage(res$warnings[[1L]]),
    .isub_unread,
    fixed = TRUE
  )
  # The remedy: no warning, n 154.
  hf <- sampleSelection::heckit(fs, fo, data = subset(d, age > 18))
  frf <- .isub_warnings(as_regression_frame(hf))
  expect_length(frf$warnings, 0L)
  expect_identical(as.integer(frf$value$info$n_obs), 154L)
  # Maximum likelihood applies it (n 154, the estimates of the fit on the
  # filtered rows): no warning.
  ml <- .isub_warnings(sampleSelection::selection(
    fs,
    fo,
    data = d,
    subset = age > 18
  ))$value
  expect_identical(as.integer(ml$param$nObs), 154L)
  fr <- .isub_expect_silent(ml)
  expect_identical(
    as.integer(.isub_warnings(as_regression_frame(ml))$value$info$n_obs),
    154L
  )
})
