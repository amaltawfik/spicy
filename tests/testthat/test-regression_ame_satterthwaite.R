# Tests for the AME-Satterthwaite path (Q14b – first in R for lm under
# CR* variance). Path A in regression_ame.R: builds the closed-form
# linear contrast representing each AME and inverts it through
# clubSandwich::linear_contrast() with Satterthwaite-corrected df.

skip_if_no_clubsandwich <- function() {
  testthat::skip_if_not_installed("clubSandwich")
}

# ---- Test fixtures -------------------------------------------------------

mk_clustered_data <- function(seed = 1L, n = 200L, n_clusters = 10L) {
  set.seed(seed)
  data.frame(
    y = rnorm(n),
    x = rnorm(n),
    g = factor(sample(letters[1:n_clusters], n, replace = TRUE)),
    cluster = factor(sample(seq_len(n_clusters), n, replace = TRUE))
  )
}


# ============================================================================
# Closed-form contrast builders
# ============================================================================

test_that("build_numeric_ame_contrast – colMeans(model.matrix at v+1 minus at v)", {
  fit <- lm(y ~ x + g, data = mk_clustered_data())
  cv <- spicy:::build_numeric_ame_contrast(fit, "x")
  # Length matches the design matrix
  expect_equal(length(cv), length(coef(fit)))
  # For an additive linear model, the AME of x is just its coefficient
  # → contrast vector has 1 in position "x" and 0 elsewhere.
  expect_equal(cv[["x"]], 1, tolerance = 1e-12)
  for (nm in setdiff(names(cv), "x")) {
    expect_equal(unname(cv[[nm]]), 0, tolerance = 1e-12)
  }
})

test_that("build_factor_ame_contrast – average of (lvl - ref) design rows", {
  fit <- lm(y ~ x + g, data = mk_clustered_data())
  cv <- spicy:::build_factor_ame_contrast(fit, "g", "b", "a")
  # For an additive linear model with reference coding, the AME of
  # level "b" vs "a" is the gb coefficient → 1 in gb, 0 elsewhere.
  expect_equal(unname(cv[["gb"]]), 1, tolerance = 1e-12)
  expect_equal(unname(cv[["x"]]), 0, tolerance = 1e-12)
})

test_that("build_ame_contrasts_for_predictor – numeric: 1 contrast", {
  fit <- lm(y ~ x + g, data = mk_clustered_data())
  out <- spicy:::build_ame_contrasts_for_predictor(fit, "x")
  expect_equal(length(out), 1L)
  expect_equal(out[[1]]$term_id, "x")
})

test_that("build_ame_contrasts_for_predictor – factor: k-1 contrasts", {
  fit <- lm(y ~ x + g, data = mk_clustered_data())
  out <- spicy:::build_ame_contrasts_for_predictor(fit, "g")
  # 10 levels → 9 non-reference contrasts
  expect_equal(length(out), 9L)
  term_ids <- vapply(out, `[[`, character(1), "term_id")
  expect_setequal(term_ids, paste0("g", letters[2:10]))
})


# ============================================================================
# extract_ame_satterthwaite – end-to-end
# ============================================================================

test_that("extract_ame_satterthwaite – produces one row per non-reference contrast", {
  skip_if_no_clubsandwich()
  df <- mk_clustered_data()
  fit <- lm(y ~ x + g, data = df)
  rows <- spicy:::extract_ame_satterthwaite(
    fit,
    vcov_type = "CR2",
    cluster = df$cluster,
    ci_level = 0.95,
    model_id = "M1",
    outcome = "y"
  )
  # 1 numeric AME (x) + 9 factor contrasts (gb..gj)
  expect_equal(nrow(rows), 10L)
  expect_true(all(rows$estimate_type == "ame"))
  expect_true(all(rows$test_type == "t"))
})

test_that("extract_ame_satterthwaite – t-stat = est/se, p from t-dist + df_Satt", {
  skip_if_no_clubsandwich()
  df <- mk_clustered_data()
  fit <- lm(y ~ x + g, data = df)
  rows <- spicy:::extract_ame_satterthwaite(
    fit,
    vcov_type = "CR2",
    cluster = df$cluster,
    ci_level = 0.95,
    model_id = "M1",
    outcome = "y"
  )
  # Recompute t and p locally and compare
  for (i in seq_len(nrow(rows))) {
    expect_equal(
      rows$statistic[i],
      rows$estimate[i] / rows$se[i],
      tolerance = 1e-12
    )
    expect_equal(
      rows$p_value[i],
      2 * pt(abs(rows$statistic[i]), df = rows$df[i], lower.tail = FALSE),
      tolerance = 1e-12
    )
  }
})

test_that("extract_ame_satterthwaite – matches direct clubSandwich call (oracle)", {
  skip_if_no_clubsandwich()
  df <- mk_clustered_data()
  fit <- lm(y ~ x + g, data = df)
  ours <- spicy:::extract_ame_satterthwaite(
    fit,
    vcov_type = "CR2",
    cluster = df$cluster,
    ci_level = 0.95,
    model_id = "M1",
    outcome = "y"
  )
  # Direct oracle: build contrasts the same way and call linear_contrast
  # ourselves. Estimates + SE + df + CI must match to machine epsilon
  # because Path A is a thin wrapper.
  contrasts <- list()
  for (v in c("x", "g")) {
    contrasts <- c(contrasts, spicy:::build_ame_contrasts_for_predictor(fit, v))
  }
  cmat <- do.call(rbind, lapply(contrasts, `[[`, "vector"))
  rownames(cmat) <- vapply(contrasts, `[[`, character(1), "term_id")
  oracle <- clubSandwich::linear_contrast(
    fit,
    vcov = "CR2",
    cluster = df$cluster,
    contrasts = cmat,
    test = "Satterthwaite",
    level = 0.95
  )
  expect_equal(ours$estimate, oracle$Est, tolerance = 1e-12)
  expect_equal(ours$se, oracle$SE, tolerance = 1e-12)
  expect_equal(ours$df, oracle$df, tolerance = 1e-12)
  expect_equal(ours$ci_low, oracle$CI_L, tolerance = 1e-12)
  expect_equal(ours$ci_high, oracle$CI_U, tolerance = 1e-12)
})

test_that("extract_ame_satterthwaite – a variable held only in an interaction has its rows", {
  skip_if_no_clubsandwich()
  df <- mk_clustered_data()
  # The values are checked in test-ame_lm_contrast.R.
  fit <- lm(y ~ x:g, data = df)
  rows <- spicy:::extract_ame_satterthwaite(
    fit,
    vcov_type = "CR2",
    cluster = df$cluster,
    ci_level = 0.95,
    model_id = "M1",
    outcome = "y"
  )
  expect_identical(rows$term, c("x", paste0("g", levels(df$g)[-1L])))
  expect_true(all(is.finite(rows$std_error)))
})

test_that("extract_ame_satterthwaite – a function-call predictor gets its contrast", {
  # poly() and the other transforms have their contrast too (the AME of
  # an lm is linear in the coefficients); see test-ame_lm_contrast.R.
  skip_if_no_clubsandwich()
  df <- mk_clustered_data()
  fit <- lm(y ~ poly(x, 2), data = df)
  rows <- spicy:::extract_ame_satterthwaite(
    fit,
    vcov_type = "CR2",
    cluster = df$cluster,
    ci_level = 0.95,
    model_id = "M1",
    outcome = "y"
  )
  expect_identical(rows$term, "x")
  expect_true(is.finite(rows$df))
})


# ============================================================================
# extract_ame_rows – Path A vs Path B dispatcher
# ============================================================================

test_that("extract_ame_rows – Path A taken when use_ame_satterthwaite = TRUE", {
  skip_if_no_clubsandwich()
  df <- mk_clustered_data()
  fit <- lm(y ~ x + g, data = df)
  vc <- clubSandwich::vcovCR(fit, type = "CR2", cluster = df$cluster)
  rows <- spicy:::extract_ame_rows(
    fit,
    vc = vc,
    vcov_type = "CR2",
    cluster = df$cluster,
    ci_level = 0.95,
    use_ame_satterthwaite = TRUE,
    model_id = "M1",
    outcome = "y"
  )
  expect_true(nrow(rows) > 0L)
  expect_true(all(rows$test_type == "t"))
  # Path A returns finite Satterthwaite df (typically not the integer
  # df.residual)
  expect_true(all(is.finite(rows$df)))
})

test_that("extract_ame_rows – Path A serves poly() without a fallback", {
  skip_if_no_clubsandwich()
  skip_if_not_installed("marginaleffects")
  df <- mk_clustered_data()
  fit <- lm(y ~ poly(x, 2), data = df)
  vc <- clubSandwich::vcovCR(fit, type = "CR2", cluster = df$cluster)
  expect_no_warning(
    rows <- spicy:::extract_ame_rows(
      fit,
      vc = vc,
      vcov_type = "CR2",
      cluster = df$cluster,
      ci_level = 0.95,
      use_ame_satterthwaite = TRUE,
      model_id = "M1",
      outcome = "y"
    )
  )
  expect_true(nrow(rows) > 0L)
  expect_true(isTRUE(attr(rows, "ame_satterthwaite")))
})

test_that("extract_ame_marginaleffects – bare factor variable matches model.frame name directly", {
  # Sanity: when the predictor IS already a factor in the data,
  # var_name from marginaleffects matches the model.frame column
  # name exactly and the grep fallback is not exercised.
  skip_if_not_installed("marginaleffects")
  mt <- mtcars
  mt$cyl <- factor(mt$cyl)
  fit <- lm(mpg ~ wt + cyl, data = mt)
  vc <- vcov(fit)
  rows <- spicy:::extract_ame_marginaleffects(
    fit,
    vc = vc,
    vcov_type = "classical",
    ci_level = 0.95,
    model_id = "M1",
    outcome = "mpg"
  )
  expect_true(any(rows$term == "cyl6"))
  expect_true(any(rows$term == "cyl8"))
  expect_true(any(rows$term == "wt"))
})

test_that("extract_ame_marginaleffects – handles inline factor(x) transform (Path B)", {
  # Edge case: when the formula uses an inline `factor()` transform,
  # marginaleffects strips the wrapper and reports the bare variable
  # name ("cyl") rather than "factor(cyl)". Path B must resolve the
  # bare name back to the model-frame column ("factor(cyl)") so the
  # AME row term_id matches the lm coefficient name
  # ("factor(cyl)6"); otherwise the AME row de-aligns with the B
  # coefficient row in the rendered table.
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  vc <- vcov(fit)
  rows <- suppressWarnings(spicy:::extract_ame_marginaleffects(
    fit,
    vc = vc,
    vcov_type = "classical",
    ci_level = 0.95,
    model_id = "M1",
    outcome = "mpg"
  ))
  expect_true(any(rows$term == "wt"))
  expect_true(any(grepl("^factor\\(cyl\\)", rows$term)))
})

test_that("extract_ame_rows – unexpected internal failure uses 'open an issue' wording", {
  # Every lm formula has its contrast, so any error of Path A is
  # unexpected and exits via this branch. We mock extract_ame_satterthwaite
  # to throw a plain error and verify the fallback message routes
  # through the second branch with the GitHub issue hint.
  skip_if_not_installed("marginaleffects")
  testthat::local_mocked_bindings(
    extract_ame_satterthwaite = function(...) {
      stop("synthetic failure for test")
    },
    .package = "spicy"
  )
  df <- mk_clustered_data()
  fit <- lm(y ~ x, data = df)
  vc <- vcov(fit)
  w <- tryCatch(
    withCallingHandlers(
      spicy:::extract_ame_rows(
        fit,
        vc = vc,
        vcov_type = "CR2",
        cluster = df$cluster,
        ci_level = 0.95,
        use_ame_satterthwaite = TRUE,
        model_id = "M1",
        outcome = "y"
      ),
      spicy_fallback = function(c) stop(conditionMessage(c))
    ),
    error = function(e) conditionMessage(e)
  )
  expect_match(w, "failed unexpectedly")
  expect_match(w, "open an issue")
})

test_that("extract_ame_marginaleffects – avg_slopes failure emits spicy_fallback warning", {
  # Force an avg_slopes failure by passing a malformed vcov matrix
  # (wrong dimensions / wrong row names). The function catches the
  # error, warns spicy_fallback, and returns empty_coefs_long().
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ wt, data = mtcars)
  bad_vc <- matrix(NA_real_, nrow = 3L, ncol = 3L)
  rownames(bad_vc) <- colnames(bad_vc) <- c("a", "b", "c")
  w <- tryCatch(
    withCallingHandlers(
      spicy:::extract_ame_marginaleffects(
        fit,
        vc = bad_vc,
        vcov_type = "classical",
        ci_level = 0.95,
        model_id = "M1",
        outcome = "mpg"
      ),
      spicy_fallback = function(c) stop(conditionMessage(c))
    ),
    error = function(e) conditionMessage(e)
  )
  expect_match(w, "AME computation via")
})


# ============================================================================
# Integration – table_regression() with the affirmative footer
# ============================================================================

test_that("table_regression – CR2 + AME triggers the Satterthwaite footer", {
  skip_if_no_clubsandwich()
  df <- mk_clustered_data()
  fit <- lm(y ~ x + g, data = df)
  # Include AME_p alongside AME + p to silence the spicy_caveat that
  # flags the ambiguity of "which p column belongs to what".
  out <- table_regression(
    fit,
    vcov = "CR2",
    cluster = df$cluster,
    show_columns = c("b", "se", "p", "ame", "ame_p")
  )
  note <- attr(out, "note")
  # Phase 7c22 (item e): footer trimmed -- "t distribution with
  # Satterthwaite df" (no Pustejovsky & Tipton ref, no clubSandwich
  # function name).
  expect_match(
    note,
    "AME inference: t distribution with Satterthwaite df",
    fixed = TRUE
  )
  expect_false(grepl("Pustejovsky", note, fixed = TRUE))
  expect_false(grepl("clubSandwich::linear_contrast", note, fixed = TRUE))
})

test_that("a constant kept outside the data leaves the Satterthwaite df", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  set.seed(20261225)
  d <- data.frame(x = rnorm(120), w = runif(120), id = rep(1:12, 10))
  d$y <- d$x + d$w + rnorm(12)[d$id] + rnorm(120)
  m <- 0.5
  ame <- function(fit) {
    out <- table_regression(
      fit,
      vcov = "CR2",
      cluster = d$id,
      show_columns = c("b", "ame"),
      output = "long"
    )
    out <- out[out$estimate_type == "ame", ]
    expect_gt(nrow(out), 0L)
    lapply(c(b = "estimate", se = "std.error", df = "df"), function(v) out[[v]])
  }
  expect_no_warning(got <- ame(lm(y ~ x + I((w - m)^2), data = d)))
  ref <- ame(lm(y ~ x + I((w - 0.5)^2), data = d))
  expect_equal(got, ref, tolerance = 1e-8)
  # The constant is all the model frame lacks.
  expect_no_warning(got <- ame(lm(y ~ x + w + I(w^2 * m), data = d)))
  ref <- ame(lm(y ~ x + w + I(w^2), data = d))
  expect_equal(got, ref, tolerance = 1e-8)
})

test_that("a character predictor held only in a comparison keeps its AME", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  set.seed(20261225)
  d <- data.frame(
    x = rnorm(120),
    g = rep(c("a", "b", "c"), 40),
    h = rep(c(TRUE, FALSE), each = 60),
    id = rep(1:12, 10)
  )
  d$y <- d$x + (d$g == "b") + d$h * d$x + rnorm(12)[d$id] + rnorm(120)
  one <- "b"
  fit <- lm(y ~ x + I(g == one) + I(h * x), data = d)
  expect_no_warning(
    out <- table_regression(
      fit,
      vcov = "CR2",
      cluster = d$id,
      show_columns = c("b", "ame"),
      output = "long"
    )
  )
  out <- out[out$estimate_type == "ame" & !out$is_reference, ]
  me <- as.data.frame(marginaleffects::avg_slopes(
    fit,
    variables = c("x", "g", "h"),
    vcov = as.matrix(clubSandwich::vcovCR(fit, d$id, "CR2"))
  ))
  key <- c("x", "gb", "gc", "h")
  expect_setequal(out$term, c("x", "gb", "gc", "hTRUE"))
  got <- out[match(c("x", "gb", "gc", "hTRUE"), out$term), ]
  level <- ifelse(me$term == "g", substr(me$contrast, 1L, 1L), "")
  ref <- me[match(key, paste0(me$term, level)), ]
  expect_equal(got$estimate, ref$estimate, tolerance = 1e-6)
  expect_equal(got$std.error[-3L], ref$std.error[-3L], tolerance = 1e-5)
})
