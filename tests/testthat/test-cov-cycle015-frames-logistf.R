# Coverage of the edge branches of the logistf methods: a fit made with
# `model = FALSE`, a factor response of FLIC, an intercept-only fit, and
# the refits of the partial chi-squared and of the FLIC variance when
# they fail or warn.

cov15_collect_warnings <- function(expr) {
  msgs <- character(0)
  value <- withCallingHandlers(expr, warning = function(w) {
    msgs <<- c(msgs, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = msgs)
}

cov15_partial_rows <- function(fr) {
  fr$coefs[fr$coefs$estimate_type == "partial_chi2", , drop = FALSE]
}

test_that("partial_chi2 of a logistf fit made with model = FALSE warns and stays empty", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  fit <- logistf::logistf(case ~ age + oc, data = logistf::sex2, model = FALSE)
  expect_warning(
    fr <- as_regression_frame(fit, show_columns = c("b", "partial_chi2")),
    "keeps no model frame",
    class = "spicy_undefined_stat"
  )
  expect_identical(nrow(cov15_partial_rows(fr)), 0L)
  # The coefficients themselves are still those of the fit.
  b <- fr$coefs[fr$coefs$estimate_type == "B", ]
  expect_equal(b$estimate, unname(stats::coef(fit)), tolerance = 1e-12)
})

test_that("an intercept-only logistf fit has no term to test, and no warning", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  fit <- logistf::logistf(case ~ 1, data = logistf::sex2)
  fr <- expect_no_warning(
    as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  )
  expect_identical(nrow(cov15_partial_rows(fr)), 0L)
  expect_identical(fr$coefs$term, "(Intercept)")
})

test_that("a flic fit made with model = FALSE is refused, with what to do", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  fit <- logistf::flic(case ~ age + oc, data = logistf::sex2, model = FALSE)
  expect_error(
    as_regression_frame(fit),
    "Refit with `model = TRUE`",
    class = "spicy_unsupported"
  )
})

test_that("Tjur's R2 of a flac fit made with model = FALSE is NA", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  fit <- logistf::flac(case ~ age + oc, data = logistf::sex2, model = FALSE)
  fr <- as_regression_frame(fit)
  expect_true(is.na(fr$info$fit_stats$pseudo_r2_tjur))
  # With its model frame, the same fit has one.
  fit2 <- logistf::flac(case ~ age + oc, data = logistf::sex2)
  expect_true(is.finite(
    as_regression_frame(fit2)$info$fit_stats$pseudo_r2_tjur
  ))
})

test_that("Tjur's R2 of a flic fit reads a factor response as its second level", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- logistf::sex2
  d$cf <- factor(d$case, levels = 0:1, labels = c("no", "yes"))
  # do.call() hands flic() the data themselves: it refits in a frame that
  # does not see the test's local variables.
  f_fac <- do.call(logistf::flic, list(cf ~ age + oc, data = d))
  f_num <- do.call(logistf::flic, list(case ~ age + oc, data = d))
  expect_true(is.factor(stats::model.response(f_fac$model)))
  t_fac <- as_regression_frame(f_fac)$info$fit_stats$pseudo_r2_tjur
  t_num <- as_regression_frame(f_num)$info$fit_stats$pseudo_r2_tjur
  expect_true(is.finite(t_num))
  expect_equal(t_fac, t_num, tolerance = 1e-10)
})

test_that("a reference refit that warns leaves the partial chi-squared empty, with the reason", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  # Two iterations: logistf warns at the fit, and the refit of its design
  # with the same control warns again.
  fit <- suppressWarnings(logistf::logistf(
    case ~ age * oc + vic,
    data = logistf::sex2,
    control = logistf::logistf.control(maxit = 2)
  ))
  expect_warning(
    fr <- as_regression_frame(fit, show_columns = c("b", "partial_chi2")),
    "its refit warned (logistf.fit: Maximum number of iterations",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(nrow(cov15_partial_rows(fr)), 0L)
})

test_that(".logistf_quiet() turns an error of the refit into a reason", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  r <- spicy:::.logistf_quiet(stop("singular design"))
  expect_identical(r, list(reason = "its refit failed (singular design)"))
  r <- spicy:::.logistf_quiet({
    warning("not converged")
    1
  })
  expect_identical(r, list(reason = "its refit warned (not converged)"))
  expect_identical(spicy:::.logistf_quiet(1 + 1), list(fit = 2))
})

test_that("a term test that fails leaves its cell empty, with a warning per term", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  fit <- logistf::logistf(case ~ age + oc, data = logistf::sex2)
  local_mocked_bindings(
    logistftest = function(...) stop("mock singular"),
    .package = "logistf"
  )
  res <- cov15_collect_warnings(
    as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  )
  expect_length(res$warnings, 2L)
  expect_match(
    res$warnings,
    "The partial chi-squared of `(age|oc)` in the model is not computed: its refit failed \\(mock singular\\)"
  )
  # No term has a test: the frame keeps its coefficients and no partial row.
  expect_identical(nrow(cov15_partial_rows(res$value)), 0L)
  expect_true(any(res$value$coefs$estimate_type == "B"))
})

test_that("Type II: a failed refit without the relatives empties the cells of the term only", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  fit <- logistf::logistf(case ~ age * oc + vic, data = logistf::sex2)
  real <- spicy:::.logistf_design_fit
  n_calls <- 0L
  # The first refit is the reference, which must give the fit back; the
  # refits without the interaction (for age and oc) fail.
  local_mocked_bindings(.logistf_design_fit = function(fit, X, firth) {
    n_calls <<- n_calls + 1L
    if (n_calls == 1L) {
      return(real(fit, X, firth))
    }
    list(reason = "its refit failed (mock)")
  })
  res <- cov15_collect_warnings(
    as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  )
  expect_length(res$warnings, 2L)
  expect_match(
    res$warnings,
    "`(age|oc)` in the model is not computed: its refit failed \\(mock\\)"
  )
  pc <- cov15_partial_rows(res$value)
  # vic and the interaction are tested in the fit itself.
  expect_true(all(is.finite(pc$estimate[pc$parent_var == "vic"])))
  expect_false(any(pc$parent_var %in% c("age", "oc") & is.finite(pc$estimate)))
})

test_that("Type III: a failed refit of the sum-to-zero design empties every cell", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  fit <- logistf::logistf(case ~ age * oc + vic, data = logistf::sex2)
  .partial_state$type <- "III"
  withr::defer(.partial_state$type <- NULL)
  real <- spicy:::.logistf_design_fit
  n_calls <- 0L
  local_mocked_bindings(.logistf_design_fit = function(fit, X, firth) {
    n_calls <<- n_calls + 1L
    if (n_calls == 1L) {
      return(real(fit, X, firth))
    }
    list(reason = "its refit failed (mock)")
  })
  res <- cov15_collect_warnings(
    as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  )
  # One warning per term: age, oc, vic, age:oc.
  expect_length(res$warnings, 4L)
  expect_true(all(grepl("its refit failed (mock)", res$warnings, fixed = TRUE)))
  expect_identical(nrow(cov15_partial_rows(res$value)), 0L)
})

test_that("the variance of a flic fit is refused when the Firth refit fails or differs", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  fit <- logistf::flic(case ~ age + oc, data = logistf::sex2)
  local({
    local_mocked_bindings(.logistf_design_fit = function(fit, X, firth) {
      list(reason = "its refit failed (mock)")
    })
    expect_error(
      as_regression_frame(fit),
      "Firth fit, refitted here on its design, which failed (mock).",
      fixed = TRUE,
      class = "spicy_unsupported"
    )
  })
  real <- spicy:::.logistf_design_fit
  local({
    local_mocked_bindings(.logistf_design_fit = function(fit, X, firth) {
      r <- real(fit, X, firth)
      r$fit$coefficients <- r$fit$coefficients + 0.5
      r
    })
    expect_error(
      as_regression_frame(fit),
      "which did not give them back.",
      fixed = TRUE,
      class = "spicy_unsupported"
    )
  })
})
