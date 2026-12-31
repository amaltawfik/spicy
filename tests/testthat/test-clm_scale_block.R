# `scale = ~` clm fits: the scale (dispersion) coefficients render as
# their own "Scale effects" block. Before, the estimated scale part was
# silently absent from the table.

test_that("scale coefficients render as a block with the summary values", {
  skip_if_not_installed("ordinal")
  d <- sochealth
  fit <- ordinal::clm(
    self_rated_health ~ age + smoking,
    scale = ~smoking,
    data = d
  )
  out <- paste(capture.output(print(table_regression(fit))), collapse = "\n")
  expect_match(out, "Scale effects", fixed = TRUE)

  # Oracle: summary.clm stacks thresholds, location, then scale rows.
  sm <- summary(fit)$coefficients
  sc <- sm[nrow(sm), , drop = FALSE]
  td <- broom::tidy(table_regression(fit))
  row <- td[td$term == "scale_smokingYes", ]
  expect_identical(nrow(row), 1L)
  expect_equal(row$estimate, unname(sc[1, "Estimate"]), tolerance = 1e-10)
  expect_equal(row$std.error, unname(sc[1, "Std. Error"]), tolerance = 1e-10)
  expect_equal(row$p.value, unname(sc[1, "Pr(>|z|)"]), tolerance = 1e-10)
  expect_equal(row$estimate, unname(fit$zeta[1]), tolerance = 1e-12)
})


test_that("scale rows stay on the log scale under exponentiate", {
  skip_if_not_installed("ordinal")
  d <- sochealth
  fit <- ordinal::clm(
    self_rated_health ~ age + smoking,
    scale = ~smoking,
    data = d
  )
  td_raw <- broom::tidy(table_regression(fit))
  td_exp <- broom::tidy(table_regression(fit, exponentiate = TRUE))
  raw <- td_raw$estimate[td_raw$term == "scale_smokingYes"]
  exp_ <- td_exp$estimate[td_exp$term == "scale_smokingYes"]
  # Not exponentiated: exp(zeta) is a ratio of latent SDs, not an OR.
  expect_equal(raw, exp_, tolerance = 1e-12)
  # The location coefficient IS exponentiated.
  b_raw <- td_raw$estimate[td_raw$term == "smokingYes"]
  b_exp <- td_exp$estimate[td_exp$term == "smokingYes"]
  expect_equal(exp(b_raw), b_exp, tolerance = 1e-10)
  out <- paste(
    capture.output(print(
      table_regression(fit, exponentiate = TRUE)
    )),
    collapse = "\n"
  )
  expect_match(out, "not exponentiated", fixed = TRUE)
  expect_match(
    out,
    "log standard deviation of the latent response",
    fixed = TRUE
  )
})


test_that("location-only clm and polr carry no scale block", {
  skip_if_not_installed("ordinal")
  d <- sochealth
  fit <- ordinal::clm(self_rated_health ~ age + smoking, data = d)
  out <- paste(capture.output(print(table_regression(fit))), collapse = "\n")
  expect_false(grepl("Scale effects", out, fixed = TRUE))
  skip_if_not_installed("MASS")
  fp <- MASS::polr(self_rated_health ~ age, data = d, Hess = TRUE)
  out2 <- paste(capture.output(print(table_regression(fp))), collapse = "\n")
  expect_false(grepl("Scale effects", out2, fixed = TRUE))
  expect_null(spicy:::.clm_scale_rows(fp, 0.95))
})


test_that("scale rows are exempt from keep / drop like other blocks", {
  skip_if_not_installed("ordinal")
  d <- sochealth
  fit <- ordinal::clm(
    self_rated_health ~ age + smoking,
    scale = ~smoking,
    data = d
  )
  out <- paste(
    capture.output(print(
      table_regression(fit, keep = "^age$")
    )),
    collapse = "\n"
  )
  expect_match(out, "Scale effects", fixed = TRUE)
  expect_match(out, "Thresholds", fixed = TRUE)
})


test_that("tidy() names the response category of per-category AME rows", {
  skip_if_not_installed("MASS")
  d <- sochealth
  fit <- MASS::polr(self_rated_health ~ age + smoking, data = d, Hess = TRUE)
  td <- broom::tidy(table_regression(fit, show_columns = c("b", "ame")))
  expect_true("outcome_level" %in% names(td))
  ame_age <- td[td$estimate_type == "ame" & td$term == "age", ]
  expect_identical(nrow(ame_age), 4L)
  expect_identical(
    as.character(ame_age$outcome_level),
    levels(d$self_rated_health)
  )
  # Coefficient rows of a single-outcome model carry no category.
  expect_true(all(is.na(td$outcome_level[td$estimate_type == "B"])))
  # Single-outcome classes get the column, all NA.
  td_lm <- broom::tidy(table_regression(stats::lm(mpg ~ wt, mtcars)))
  expect_true("outcome_level" %in% names(td_lm))
  expect_true(all(is.na(td_lm$outcome_level)))
})


test_that("p_adjust counts and adjusts the location slopes, not the scale effects", {
  skip_if_not_installed("ordinal")
  fit <- ordinal::clm(
    self_rated_health ~ age + smoking,
    scale = ~smoking,
    data = sochealth
  )
  # summary.clm stacks the cut-points, the location, then the scale rows.
  sm <- summary(fit)$coefficients
  n_a <- length(fit$alpha)
  p_loc <- unname(sm[n_a + seq_along(fit$beta), "Pr(>|z|)"])
  p_scale <- unname(sm[nrow(sm), "Pr(>|z|)"])
  tab <- table_regression(fit, p_adjust = "holm")
  expect_match(
    attr(tab, "note"),
    "P-values adjusted for 2 tests (Holm method).",
    fixed = TRUE
  )
  td <- broom::tidy(tab)
  expect_equal(
    td$p.value[match(c("age", "smokingYes"), td$term)],
    stats::p.adjust(p_loc, "holm"),
    tolerance = 1e-8
  )
  expect_equal(
    td$p.value[td$term == "scale_smokingYes"],
    p_scale,
    tolerance = 1e-8
  )
})

test_that("a clm with scale or nominal refuses what a plain clm refuses", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  w <- ordinal::wine
  for (fit in list(
    ordinal::clm(rating ~ temp, scale = ~contact, data = w),
    ordinal::clm(rating ~ temp, nominal = ~contact, data = w)
  )) {
    said <- function(vcov) {
      err <- expect_error(
        table_regression(fit, vcov = vcov),
        class = "spicy_unsupported_vcov"
      )
      conditionMessage(err)
    }
    expect_match(said("HC3"), "by its leverage", fixed = TRUE)
    kr <- said("kenward-roger")
    expect_match(kr, "linear mixed models of `lme4::lmer()`", fixed = TRUE)
    expect_match(
      kr,
      "This class supports: classical, HC0, CR0, CR1.",
      fixed = TRUE
    )
    expect_no_match(kr, "sandwich", fixed = TRUE)
    expect_no_match(said("bootstrap"), "sandwich", fixed = TRUE)
  }
})

# ---- The reference of a factor on the scale --------------------------------

test_that("a factor of the scale part has its reference row", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  set.seed(8)
  d <- data.frame(x = rnorm(300), g = factor(rep(c("a", "b", "c"), 100)))
  d$y <- cut(
    d$x + rlogis(300),
    c(-Inf, -1, 1, Inf),
    c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  d$num <- as.integer(d$g)
  d$lg <- d$num > 1
  d$ch <- as.character(d$g)
  d$o <- factor(d$g, ordered = TRUE)
  fits <- lapply(
    list(~g, ~ factor(num), ~lg, ~ch, ~o, ~ x + g),
    function(s) ordinal::clm(y ~ x, scale = s, data = d)
  )
  rows <- function(fit, ...) {
    v <- table_regression(fit, ...)$Variable
    from <- match("Scale effects:", v)
    to <- match("Thresholds:", v)
    expect_false(anyNA(c(from, to)))
    trimws(v[seq(from + 1L, to - 1L)])
  }
  g_rows <- c("g: a (ref.)", "g: b", "g: c")
  expect_identical(rows(fits[[1L]]), g_rows)
  expect_identical(
    rows(fits[[2L]]),
    paste0("factor(num): ", c("1 (ref.)", "2", "3"))
  )
  expect_identical(rows(fits[[3L]]), c("lg: FALSE (ref.)", "lg: TRUE"))
  expect_identical(rows(fits[[4L]]), c("ch: a (ref.)", "ch: b", "ch: c"))
  # Polynomial contrasts have no reference.
  expect_identical(rows(fits[[5L]]), c("o: .L", "o: .Q"))
  # The rows of a factor stay together beside a model that lacks it.
  other <- ordinal::clm(y ~ x, scale = ~x, data = d)
  expect_identical(rows(list(fits[[1L]], other)), c(g_rows, "x"))

  expect_identical(
    rows(fits[[1L]], labels = c(g = "Group", ga = "Alpha", gb = "Beta")),
    c("Group: Alpha (ref.)", "Group: Beta", "Group: c")
  )
  expect_identical(
    table_regression(fits[[1L]], factor_layout = "flat")$Variable[2:3],
    c("Scale effects: ga (ref.)", "Scale effects: gb")
  )
  expect_identical(rows(fits[[1L]], reference_style = "footer"), g_rows[-1L])
  expect_match(
    attr(table_regression(fits[[1L]], reference_style = "footer"), "note"),
    "Scale effects: g",
    fixed = TRUE
  )

  # Each row keeps the numbers of its coefficient, the reference has none.
  fit <- fits[[6L]]
  td <- as.data.frame(table_regression(fit, output = "long"))
  i <- match(paste0("scale_", names(fit$zeta)), td$term)
  expect_false(anyNA(i))
  expect_equal(td$estimate[i], unname(fit$zeta), tolerance = 1e-10)
  sm <- utils::tail(summary(fit)$coefficients, 3L)
  expect_equal(td$std.error[i], unname(sm[, 2L]), tolerance = 1e-10)
  ref <- td[td$term %in% "scale_ga", ]
  expect_identical(nrow(ref), 1L)
  expect_true(all(is.na(ref[c("estimate", "std.error", "p.value")])))
})

test_that("an interaction of the scale part is composed as in a zero part", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  set.seed(8)
  n <- 600
  d <- data.frame(
    x = rnorm(n),
    w = rnorm(n),
    g = factor(sample(c("a", "b", "c"), n, TRUE))
  )
  d$o <- cut(d$x + rlogis(n), c(-Inf, -1, 1, Inf), ordered_result = TRUE)
  fit <- ordinal::clm(o ~ x, scale = ~ g * w, data = d)
  rows <- function(...) trimws(table_regression(fit, ...)$Variable)
  expect_true(all(c("g: b \u00d7 w", "g: c \u00d7 w") %in% rows()))
  labelled <- rows(labels = c(w = "Weight", g = "Group"))
  expect_true("Group: b \u00d7 Weight" %in% labelled)
  flat <- rows(factor_layout = "flat")
  expect_true("Scale effects: gb \u00d7 w" %in% flat)
  expect_false(any(grepl("gb:w", c(rows(), labelled, flat), fixed = TRUE)))
})
