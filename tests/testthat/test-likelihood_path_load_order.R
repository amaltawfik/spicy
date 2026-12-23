# performance registers logLik() methods for ivreg and iv_robust, which
# their own packages do not define. Before the guard in
# has_usable_loglik(), a change token on these fits was refused with one
# message or another depending on whether performance had been loaded
# in the session.

test_that("2SLS fits never ride the likelihood path", {
  skip_if_not_installed("AER")
  skip_if_not_installed("performance")
  loadNamespace("performance")
  iv <- AER::ivreg(mpg ~ wt | qsec, data = mtcars)
  expect_false(has_usable_loglik(iv))
  expect_false(all_likelihood_path(list(iv)))
  err <- expect_error(
    table_regression(iv, show_fit_stats = "r2_change"),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "needs `nested = TRUE`", fixed = TRUE)
  skip_if_not_installed("estimatr")
  ir <- estimatr::iv_robust(mpg ~ wt | qsec, data = mtcars)
  expect_false(has_usable_loglik(ir))
})

# performance registers logLik.plm() too: plm defines no likelihood for
# its panel estimators, and the frame of a plm fit has no nested test.
test_that("a plm fit never rides the likelihood path", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("performance")
  loadNamespace("performance")
  e <- new.env()
  utils::data("Grunfeld", package = "plm", envir = e)
  fit <- plm::plm(inv ~ value + capital, data = e$Grunfeld, model = "pooling")
  # The method exists once performance is loaded, and is not consulted.
  expect_true(is.finite(as.numeric(stats::logLik(fit))))
  expect_false(has_usable_loglik(fit))
  expect_false(all_likelihood_path(list(fit)))
  err <- expect_error(
    table_regression(fit, show_fit_stats = "r2_change"),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "needs `nested = TRUE`", fixed = TRUE)
})

# And logLik.svycoxph(): the design-weighted partial likelihood.
test_that("a svycoxph fit never rides the likelihood path", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  skip_if_not_installed("performance")
  loadNamespace("performance")
  d <- survival::lung
  d$w <- rep(c(1, 2), length.out = nrow(d))
  fit <- survey::svycoxph(
    survival::Surv(time, status) ~ age + sex,
    design = survey::svydesign(ids = ~1, weights = ~w, data = d)
  )
  expect_true(is.finite(as.numeric(stats::logLik(fit))))
  expect_false(has_usable_loglik(fit))
  err <- expect_error(
    table_regression(fit, show_fit_stats = "r2_change"),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "needs `nested = TRUE`", fixed = TRUE)
})

test_that("the refusal is the same in a fresh session with and without performance", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("performance")
  src <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = FALSE)
  # A source tree has its R files. An installed package, where covr runs
  # the tests, has a DESCRIPTION too and no R sources: it is attached.
  is_source <- file.exists(file.path(src, "DESCRIPTION")) &&
    length(list.files(file.path(src, "R"), pattern = "\\.R$")) > 0L
  load_line <- if (is_source) {
    sprintf(
      "suppressMessages(pkgload::load_all(\"%s\", quiet = TRUE, helpers = FALSE))",
      src
    )
  } else {
    "suppressMessages(library(spicy))"
  }
  # The fresh session reads the libraries of this one, whichever way
  # they were set (R_LIBS, a check directory, the library covr installs
  # into).
  lib_line <- sprintf(
    ".libPaths(%s)",
    paste(deparse(.libPaths()), collapse = "")
  )
  run <- function(first) {
    script <- withr::local_tempfile(fileext = ".R")
    writeLines(
      c(
        lib_line,
        if (first) "loadNamespace(\"performance\")",
        load_line,
        "iv <- AER::ivreg(mpg ~ wt | qsec, data = mtcars)",
        "e <- tryCatch(table_regression(iv, show_fit_stats = \"r2_change\"),",
        "  error = function(e) e)",
        "cat(\"RESULT:\", class(e)[1L], strsplit(conditionMessage(e), \"\\n\")[[1L]][1L], \"\\n\")"
      ),
      script
    )
    out <- suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"),
      shQuote(script),
      stdout = TRUE,
      stderr = TRUE
    ))
    grep("^RESULT:", out, value = TRUE)
  }
  with_perf <- run(TRUE)
  without <- run(FALSE)
  expect_length(with_perf, 1L)
  expect_identical(with_perf, without)
  expect_match(without, "needs `nested = TRUE`", fixed = TRUE)
})
