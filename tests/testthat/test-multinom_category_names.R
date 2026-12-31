# The names of the categories of a multinomial model. nnet and mclogit name the
# columns of a matrix of counts without column names by their rank, and leave
# empty the name of a column beside named ones, that of `m - s` in
# `cbind(m - s, s)`. The table gives that one its rank too, wherever it names a
# category: the rows, the AME, the columns, the notes.

counts_data <- function() {
  withr::local_seed(2)
  n <- 120L
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(rep(c("a", "b", "c"), length.out = n)),
    m = rep(1:8, length.out = n),
    w = rep(c(0.5, 1, 2), each = 40L),
    id = rep(1:30, length.out = n)
  )
  p <- exp(cbind(0, 0.6 * d$x + 0.3, -0.5 * d$x))
  Y <- t(vapply(
    seq_len(n),
    function(i) as.numeric(stats::rmultinom(1L, d$m[i], p[i, ])),
    numeric(3L)
  ))
  d$a <- Y[, 1L]
  d$s <- Y[, 2L]
  d$b <- Y[, 3L]
  d$Y <- Y
  d$f <- factor(ifelse(d$a > d$m / 2, "", ifelse(d$s > d$b, "no", "yes")))
  d
}

# The arguments of the engines that fit a matrix of counts, but for the data.
count_engines <- function() {
  held <- list(
    nnet = function() {
      list(nnet::multinom, trace = FALSE, reltol = 1e-12, maxit = 500)
    },
    mclogit = function() list(mclogit::mblogit, trace = FALSE),
    VGAM = function() {
      list(VGAM::vglm, family = VGAM::multinomial(refLevel = 1))
    }
  )
  held <- held[vapply(names(held), requireNamespace, NA, quietly = TRUE)]
  lapply(held, function(args) args())
}

# The fit of the outcome `y`, code, on `d`, found by the formula.
fit_counts <- function(engine, y, d, ...) {
  formula <- stats::as.formula(paste(y, "~ x + g"))
  args <- c(list(formula, data = quote(d)), engine[-1L], list(...))
  do.call(engine[[1L]], args)
}

count_rows <- function(fit, ...) {
  rows <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "se", "ame"),
    output = "long",
    ...
  ))
  rows <- rows[!rows$is_reference %in% TRUE, ]
  rows[c("term", "outcome_level", "estimate_type", "estimate", "std.error")]
}

test_that("a column of counts without a name takes its rank", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- counts_data()
  engines <- count_engines()
  skip_if(length(engines) == 0L)
  # VGAM fits the same matrix as ordered categories.
  if ("VGAM" %in% names(engines)) {
    engines$cumulative <- engines$VGAM
    engines$cumulative$family <- VGAM::cumulative(parallel = TRUE)
  }
  # Each outcome as it is written, and with a name for every column. The total
  # of a row, 1 to 8, weights its AME.
  outcomes <- c(
    "cbind(m - s, s)" = "cbind(`1` = m - s, s = s)",
    "cbind(a, m - a - b, b)" = "cbind(a = a, `2` = m - a - b, b = b)",
    "Y" = "cbind(`1` = a, `2` = s, `3` = b)"
  )
  for (engine in names(engines)) {
    for (y in names(outcomes)) {
      # The matrix alone has weights too, and the variance of a cluster, which
      # a multinom() has for one category per row only.
      alone <- y == "Y"
      given <- if (alone && engine != "nnet") {
        list(vcov = "CR1", cluster = d$id)
      }
      twins <- lapply(c(y, outcomes[[y]]), function(y) {
        fit <- if (alone) {
          fit_counts(engines[[engine]], y, d, weights = quote(w))
        } else {
          fit_counts(engines[[engine]], y, d)
        }
        do.call(count_rows, c(list(fit), given))
      })
      ame <- twins[[2L]]$estimate[twins[[2L]]$estimate_type == "ame"]
      expect_gt(min(abs(ame)), 1e-4)
      info <- paste(engine, y)
      expect_equal(twins[[1L]], twins[[2L]], tolerance = 1e-8, info = info)
    }
  }
})

test_that("two columns of counts without names have the AME of the glm", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- counts_data()
  logistic <- stats::glm(cbind(s, m - s) ~ x + g, stats::binomial(), d)
  want <- as.data.frame(table_regression(
    logistic,
    show_columns = c("b", "se", "ame"),
    output = "long"
  ))
  want <- want[!want$is_reference %in% TRUE, ]
  key <- function(rows) paste(rows$estimate_type, sub("^2: ", "", rows$term))
  engines <- count_engines()
  for (engine in names(engines)) {
    rows <- count_rows(
      fit_counts(engines[[engine]], "cbind(m - s, m - a - b)", d)
    )
    rows <- rows[rows$outcome_level == "2", ]
    at <- match(key(want), key(rows))
    expect_false(anyNA(at), info = engine)
    expect_equal(nrow(rows), nrow(want), info = engine)
    expect_equal(
      rows$estimate[at],
      want$estimate,
      tolerance = 1e-4,
      info = engine
    )
    expect_equal(
      rows$std.error[at],
      want$std.error,
      tolerance = 1e-3,
      info = engine
    )
  }
})

test_that("the table writes the rank wherever it names the category", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- counts_data()
  engines <- count_engines()
  skip_if(length(engines) == 0L)
  for (engine in names(engines)) {
    fit <- fit_counts(engines[[engine]], "cbind(a, m - a - b, b)", d)
    rows <- count_rows(fit)
    expect_setequal(rows$outcome_level, c("a", "2", "b"))
    expect_true(all(startsWith(rows$term, paste0(rows$outcome_level, ": "))))
    # `keep` and `drop` name the predictor, `labels` too: the category stays.
    kept <- count_rows(fit, keep = "^x$", show_intercept = FALSE)
    expect_setequal(kept$term, c("2: x", "b: x", "a: x"))
    left <- count_rows(fit, drop = "^g", show_intercept = FALSE)
    expect_equal(left, kept, info = engine)
    # The columns, and the note.
    tab <- table_regression(
      fit,
      show_columns = c("b", "ame"),
      labels = c(x = "Dose")
    )
    expect_named(
      tab,
      c("Variable", paste0(rep(c("2", "b", "a"), each = 2L), c(": B", ": AME")))
    )
    expect_true("Dose" %in% trimws(tab$Variable))
    expect_match(attr(tab, "note"), "Reference outcome: a.", fixed = TRUE)
    named <- table_regression(fit, outcome_labels = c("Middle", "Last"))
    expect_true(all(c("Middle: B", "Last: B") %in% names(named)))
    # The rows of two models, and inline().
    alone <- fit_counts(engines[[engine]], "Y", d)
    both <- table_regression(list(fit, alone), show_columns = "b", digits = 4L)
    shown <- trimws(both$Variable)
    expect_setequal(shown[which(shown == "x:") + 1:3], c("2", "b", "3"))
    b <- rows$estimate[rows$term == "2: x" & rows$estimate_type == "B"]
    expect_equal(
      as.numeric(inline(both, x, "2", "b", model = 1L)),
      b,
      tolerance = 1e-3
    )
    # The first column without a name is the reference.
    note <- attr(table_regression(alone), "note")
    expect_match(note, "Reference outcome: 1.", fixed = TRUE)
  }
})

test_that("a level that is the empty string takes its rank", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- counts_data()
  # First, and the reference, then in its place among the others.
  d$first <- factor(d$f, labels = c("1", "no", "yes"))
  d$last <- factor(d$f, levels = c("no", "", "yes"))
  d$named <- factor(d$f, levels = c("no", "", "yes"), c("no", "2", "yes"))
  engines <- count_engines()
  for (engine in names(engines)) {
    rows <- function(y) count_rows(fit_counts(engines[[engine]], y, d))
    expect_equal(rows("f"), rows("first"), tolerance = 1e-8, info = engine)
    expect_equal(rows("last"), rows("named"), tolerance = 1e-8, info = engine)
  }
})

test_that("two categories of one name are refused", {
  skip_on_cran()
  d <- counts_data()
  engines <- count_engines()
  skip_if(length(engines) == 0L)
  outcomes <- c(
    "cbind(a = m - s, a = s)" = "a",
    "cbind(a = a, b = s, b = b)" = "b",
    # The name of the first is the rank of the second.
    "cbind(`2` = m - s, m - a - b)" = "2"
  )
  for (engine in engines) {
    for (y in names(outcomes)) {
      fit <- fit_counts(engine, y, d)
      err <- expect_error(table_regression(fit), class = "spicy_unsupported")
      expect_match(
        conditionMessage(err),
        sprintf(
          "Two categories of the outcome are named \"%s\".",
          outcomes[[y]]
        ),
        fixed = TRUE
      )
      expect_error(as_regression_frame(fit), class = "spicy_unsupported")
    }
  }
  fit <- fit_counts(engines[[1L]], names(outcomes)[1L], d)
  expect_snapshot(table_regression(fit), error = TRUE)
})

test_that("rebase() of mclogit gives the table of its reference", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mclogit")
  d <- counts_data()
  mblogit <- count_engines()[["mclogit"]]
  fit <- fit_counts(mblogit, "cbind(a, m - a - b, b)", d)
  got <- count_rows(mclogit::rebase(fit, to = "b"))
  # The categories of the same counts, that one first.
  want <- count_rows(
    fit_counts(mblogit, "cbind(b = b, a = a, `2` = m - a - b)", d)
  )
  key <- function(rows) paste(rows$estimate_type, rows$term)
  expect_setequal(key(got), key(want))
  got <- got[match(key(want), key(got)), ]
  expect_equal(got$estimate, want$estimate, tolerance = 1e-6)
  expect_equal(got$std.error, want$std.error, tolerance = 1e-5)
})
