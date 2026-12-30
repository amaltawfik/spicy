# A robust variance that could not be computed must never come back as the
# classical one (register n. 229).
#
# Until 0.13 both robust branches of compute_model_vcov() warned and
# returned stats::vcov(fit). Nothing downstream learned of the
# substitution: `vcov_kind` is set from the REQUESTED type where the frame
# is built and .robust_vcov_label() formats that same requested type, so
# the footer announced "heteroskedasticity-robust (HC3)" over classical
# standard errors. A console warning does not travel with a saved table,
# an exported Word file or a knitted report; the mislabeled numbers do.

test_that("a failed HC* computation aborts instead of returning classical", {
  skip_if_not_installed("survival")
  skip_if_not_installed("sandwich")
  fit <- survival::survreg(
    survival::Surv(time, status) ~ age,
    data = survival::lung
  )
  # Sanity: the engine really does fail on this fit.
  expect_error(sandwich::vcovHC(fit, type = "HC3"))

  expect_error(
    compute_model_vcov(fit, type = "HC3"),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    compute_model_vcov(fit, type = "HC3"),
    "could not be computed for this fit"
  )
  # No warning-and-carry-on: nothing is returned at all, so nothing can be
  # labeled. The old contract returned the classical matrix here.
  got <- tryCatch(
    compute_model_vcov(fit, type = "HC3"),
    error = function(e) e
  )
  expect_s3_class(got, "spicy_error")
  expect_false(is.matrix(got))
})

test_that("a failed CR* computation aborts instead of returning classical", {
  skip_if_not_installed("clubSandwich")
  fit <- stats::nls(
    mpg ~ a * exp(b * wt),
    data = mtcars,
    start = list(a = 40, b = -0.2)
  )
  expect_error(
    clubSandwich::vcovCR(fit, type = "CR1", cluster = mtcars$cyl)
  )
  expect_error(
    compute_model_vcov(fit, type = "CR1", cluster = mtcars$cyl),
    class = "spicy_unsupported_vcov"
  )
  got <- tryCatch(
    compute_model_vcov(fit, type = "CR1", cluster = mtcars$cyl),
    error = function(e) e
  )
  expect_false(is.matrix(got))
})

test_that("the refusal names the failing engine and the honest alternative", {
  skip_if_not_installed("survival")
  skip_if_not_installed("sandwich")
  fit <- survival::survreg(
    survival::Surv(time, status) ~ age,
    data = survival::lung
  )
  msg <- tryCatch(
    compute_model_vcov(fit, type = "HC3"),
    error = function(e) conditionMessage(e)
  )
  expect_match(msg, "sandwich::vcovHC()", fixed = TRUE)
  expect_match(
    msg,
    "classical standard errors under a robust label",
    fixed = TRUE
  )
  expect_match(msg, "vcov = \"classical\"", fixed = TRUE)
  # The word "robust" appears only in the explanation of what is REFUSED.
  expect_false(grepl("Falling back", msg, fixed = TRUE))
})

test_that("a polr whose weights do not sum to its rows takes the variance of the expanded data", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("sandwich")
  hs <- MASS::housing
  hs$cl <- factor(rep_len(seq_len(12L), nrow(hs)))
  fit <- MASS::polr(
    Sat ~ Infl + Type + Cont,
    data = hs,
    weights = Freq,
    Hess = TRUE
  )
  # The oracle: the frequency weights as rows, each copy in the cluster
  # of its row, and vcovCL()'s CR1 on that unweighted fit (Stata's rule
  # for fweights under vce(cluster), [P] _robust p. 23).
  ex <- hs[rep(seq_len(nrow(hs)), hs$Freq), ]
  fit_ex <- MASS::polr(Sat ~ Infl + Type + Cont, data = ex, Hess = TRUE)
  oracle <- sandwich::vcovCL(
    fit_ex,
    cluster = ex$cl,
    type = "HC0",
    cadjust = TRUE
  )
  vc <- compute_model_vcov(fit, type = "CR1", cluster = hs$cl)
  # The two fits stop at optimizer points 1e-6 apart.
  expect_equal(sqrt(diag(vc)), sqrt(diag(oracle)), tolerance = 1e-4)
  # A value per row and a column name give the same table; a value per
  # unit of weight is not one per row of the fit.
  se <- function(tab) attr(tab, "spicy_long")$se
  expect_equal(
    se(table_regression(fit, vcov = "CR1", cluster = hs$cl)),
    se(table_regression(fit, vcov = "CR1", cluster = "cl")),
    tolerance = 1e-12
  )
  expect_error(
    table_regression(fit, vcov = "CR1", cluster = rep(hs$cl, hs$Freq)),
    class = "spicy_invalid_input"
  )
  # Weights that sum to the number of rows: the formula is the sandwich of
  # vcovCL() around the information the table reads (.fit_vcov()). The
  # bread of vcovCL() itself is the numerical Hessian of MASS, 2e-6 from it
  # on this fit.
  # (Non-integer weights: the start of polr() warns through glm.)
  hs$w <- hs$Freq / mean(hs$Freq)
  f_n <- suppressWarnings(
    MASS::polr(Sat ~ Infl + Type + Cont, data = hs, weights = w, Hess = TRUE)
  )
  vc_n <- compute_model_vcov(f_n, type = "CR1", cluster = hs$cl)
  expect_equal(
    vc_n,
    sandwich::sandwich(
      f_n,
      bread. = spicy:::.fit_vcov(f_n) * f_n$n,
      meat. = sandwich::meatCL(
        f_n,
        cluster = hs$cl,
        type = "HC0",
        cadjust = TRUE
      )
    ),
    tolerance = 1e-10
  )
  expect_equal(
    sqrt(diag(vc_n)),
    sqrt(diag(
      sandwich::vcovCL(f_n, cluster = hs$cl, type = "HC0", cadjust = TRUE)
    )),
    tolerance = 1e-3
  )
  expect_null(spicy:::.weighted_cluster_vcov(stats::lm(mpg ~ wt, mtcars)))
})

test_that("the classical estimator still returns the model variance", {
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  expect_identical(
    compute_model_vcov(fit, type = "classical"),
    stats::vcov(fit)
  )
  # And a robust estimator that DOES work is untouched.
  skip_if_not_installed("sandwich")
  expect_identical(
    compute_model_vcov(fit, type = "HC3"),
    sandwich::vcovHC(fit, type = "HC3")
  )
})


# ---- the third engine site, and an invented cluster --------------------

# compute_model_vcov() reaches three cluster-robust backends, and until
# now they disagreed about a missing cluster id. sandwich::vcovCL and
# clubSandwich::vcovCR refuse it (their error arrived bare, unclassed);
# spicy's own Lin-Wei path for coxph sums dfbeta residuals with rowsum(),
# which makes NA its OWN GROUP and returns a variance -- silently, and
# the table rendered it under a "cluster-robust (Lin-Wei)" footer.
test_that("sandwich::vcovCL failures are classed, not bare", {
  skip_if_not_installed("sandwich")
  skip_if_not_installed("pscl")
  data("bioChemists", package = "pscl", envir = environment())
  fit <- pscl::zeroinfl(art ~ fem + mar | 1, data = bioChemists)
  cl <- bioChemists$fem
  # The good case still computes.
  expect_true(is.matrix(compute_model_vcov(fit, "CR1", cluster = cl)))
  cl_na <- cl
  cl_na[1:5] <- NA
  # Sanity: the engine itself refuses, and used to do so unclassed.
  expect_error(suppressWarnings(sandwich::vcovCL(fit, cluster = cl_na)))
  err <- tryCatch(
    compute_model_vcov(fit, "CR1", cluster = cl_na),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_error")
  expect_s3_class(err, "spicy_invalid_input")
})

test_that("coxph no longer invents a cluster out of the missing ids", {
  skip_if_not_installed("survival")
  d <- survival::lung
  d <- d[!is.na(d$ph.ecog) & !is.na(d$wt.loss), ]
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + ph.ecog,
    data = d
  )
  intact <- compute_model_vcov(fit, "CR0", cluster = d$sex)
  expect_equal(sqrt(intact[1L, 1L]), 0.008065996985, tolerance = 1e-9)

  cl_na <- d$sex
  cl_na[1:5] <- NA
  err <- tryCatch(
    compute_model_vcov(fit, "CR0", cluster = cl_na),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "5 missing value(s)", fixed = TRUE)
  expect_false(is.matrix(err))
})

test_that("the public path refuses rather than rendering an invented cluster", {
  skip_if_not_installed("survival")
  d <- survival::lung
  d <- d[!is.na(d$ph.ecog) & !is.na(d$wt.loss), ]
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + ph.ecog,
    data = d
  )
  cl_na <- d$sex
  cl_na[1:5] <- NA
  expect_error(
    table_regression(fit, vcov = "CR0", cluster = cl_na),
    class = "spicy_invalid_input"
  )
  # And the intact-cluster table still renders with its robust footer.
  out <- paste(
    capture.output(print(
      table_regression(fit, vcov = "CR0", cluster = d$sex)
    )),
    collapse = "\n"
  )
  expect_match(out, "cluster-robust", fixed = TRUE)
})

test_that(".check_cluster_no_na passes everything that is usable", {
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  expect_null(.check_cluster_no_na(fit, NULL))
  expect_null(.check_cluster_no_na(fit, mtcars$cyl))
  expect_null(.check_cluster_no_na(fit, list(1, 2))) # not atomic
  expect_error(
    .check_cluster_no_na(fit, c(1, NA, 3)),
    class = "spicy_invalid_input"
  )
})


# ---- The spicy vocabulary answers before any engine's (n. 244(h)) -------
#
# The HC* and CR* branches select on a PREFIX, so "HC7" / "CRunch"
# satisfied startsWith() and reached sandwich / clubSandwich, which
# answered in their own words about their own `type` argument. The
# closed vocabulary is now asserted at the top of compute_model_vcov().

test_that("an HC-prefixed unknown gets spicy's answer, not sandwich's", {
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  for (tok in c("HC7", "HC10", "hc3", "CR9", "CRunch", "Bootstrap")) {
    err <- tryCatch(compute_model_vcov(fit, tok), error = identity)
    expect_s3_class(err, "spicy_invalid_input")
    expect_match(conditionMessage(err), "Unknown `vcov` type", fixed = TRUE)
    expect_match(conditionMessage(err), tok, fixed = TRUE, info = tok)
    # The valid vocabulary is listed, and sandwich is never named.
    expect_match(conditionMessage(err), "\"HC3\"", fixed = TRUE)
    expect_false(grepl("sandwich", conditionMessage(err), fixed = TRUE))
    expect_false(grepl("'arg' should be one of", conditionMessage(err)))
  }
})

test_that("every token of the compute vocabulary passes the gate", {
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  for (tok in c("classical", paste0("HC", 0:5), "HC4m")) {
    expect_true(is.matrix(compute_model_vcov(fit, tok)), info = tok)
  }
  # HC4m is table_continuous_lm()'s token, absent from table_regression()'s
  # own vocabulary: the compute layer serves both and must admit it.
  expect_false("HC4m" %in% .VCOV_MODES)
  expect_true("HC4m" %in% .VCOV_COMPUTE_MODES)
})

test_that("a non-string vcov type is refused before dispatch", {
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  expect_error(compute_model_vcov(fit, NULL), class = "spicy_invalid_input")
  expect_error(
    compute_model_vcov(fit, c("HC1", "HC2")),
    class = "spicy_invalid_input"
  )
  expect_error(compute_model_vcov(fit, 3), class = "spicy_invalid_input")
})

# The branch that formats a non-string type had line coverage and no
# assertion on what it produced -- it could have said anything. Each
# shape is pinned to a sentence a reader can act on.
test_that("the non-string branch says what it received", {
  expect_match(
    conditionMessage(tryCatch(
      spicy:::.abort_unknown_vcov_type(NULL),
      error = identity
    )),
    "Unknown `vcov` type \"NULL\".",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(tryCatch(
      spicy:::.abort_unknown_vcov_type(c("HC1", "HC2")),
      error = identity
    )),
    "Unknown `vcov` type \"HC1, HC2\".",
    fixed = TRUE
  )
  # character(0) formats to nothing at all, which used to print the empty
  # sentence `Unknown \`vcov\` type "".` -- a message naming no token.
  msg0 <- conditionMessage(tryCatch(
    spicy:::.abort_unknown_vcov_type(character(0)),
    error = identity
  ))
  expect_false(grepl("type \"\".", msg0, fixed = TRUE))
  expect_match(msg0, "Unknown `vcov` type \"<none>\".", fixed = TRUE)
  # Every shape still lists the vocabulary.
  for (msg in c(
    msg0,
    conditionMessage(tryCatch(
      spicy:::.abort_unknown_vcov_type(NULL),
      error = identity
    ))
  )) {
    expect_match(msg, "Valid types:", fixed = TRUE)
    expect_match(msg, "\"HC3\"", fixed = TRUE)
  }
})

test_that("a quantile token on a non-rq fit names the estimator family", {
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  err <- tryCatch(compute_model_vcov(fit, "nid"), error = identity)
  expect_s3_class(err, "spicy_unsupported_vcov")
  expect_match(conditionMessage(err), "`lm`", fixed = TRUE)
  expect_match(conditionMessage(err), "quantile-regression", fixed = TRUE)
})

test_that("the rq family keeps its own class-level refusals", {
  skip_if_not_installed("quantreg")
  m <- quantreg::rq(mpg ~ wt, data = mtcars)
  # In the vocabulary, refused BY CLASS -- the gate does not swallow it.
  err <- tryCatch(compute_model_vcov(m, "HC3"), error = identity)
  expect_s3_class(err, "spicy_unsupported_vcov")
  expect_match(conditionMessage(err), "`rq` models", fixed = TRUE)
  # Out of the vocabulary -- the gate answers first.
  err2 <- tryCatch(compute_model_vcov(m, "HC7"), error = identity)
  expect_s3_class(err2, "spicy_invalid_input")
})

# sandwich::vcovHC() counts the rows of zero prior weight in n while the
# bread and the hat values of the fit leave them out: every HC* matrix of
# such an lm or glm is wrong (sandwich 3.1.3), so the request is refused.
.zw <- function() {
  w <- rep(1, 32)
  w[c(3L, 10L, 20L)] <- 0
  w
}

test_that("HC* is refused for an lm with zero prior weights", {
  skip_if_not_installed("sandwich")
  w <- .zw()
  fit <- lm(mpg ~ wt + hp, data = mtcars, weights = w)
  drop <- lm(mpg ~ wt + hp, data = mtcars[w > 0, ])
  # The defect: HC0 shrinks every SE by 29 / 32 against the fit without
  # those rows, the same estimates.
  expect_equal(
    sqrt(diag(sandwich::vcovHC(fit, type = "HC0"))),
    sqrt(diag(sandwich::vcovHC(drop, type = "HC0"))) * 29 / 32,
    tolerance = 1e-10
  )
  for (ty in c("HC0", "HC3")) {
    expect_error(
      table_regression(fit, vcov = ty),
      "zero weights",
      class = "spicy_unsupported_vcov"
    )
  }
  expect_no_error(table_regression(drop, vcov = "HC3"))
})

test_that("HC* is refused for a glm with zero prior weights", {
  skip_if_not_installed("sandwich")
  w <- .zw()
  fit <- glm(am ~ wt, data = mtcars, family = binomial, weights = w)
  drop <- glm(am ~ wt, data = mtcars[w > 0, ], family = binomial)
  for (ty in c("HC1", "HC3")) {
    expect_error(
      table_regression(fit, vcov = ty),
      "zero weights",
      class = "spicy_unsupported_vcov"
    )
  }
  expect_no_error(table_regression(drop, vcov = "HC3"))
})
