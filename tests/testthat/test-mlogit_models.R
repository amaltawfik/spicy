# The models of mlogit::mlogit() other than the multinomial logit: nested,
# paired combinatorial, heteroscedastic, mixed, multinomial probit. Their
# title, the block of their parameters that are no coefficient of a predictor,
# and `exponentiate`, refused where exp(B) is no odds ratio.

# One situation in `every` of the 1182 of the data.
.mlm_long <- function(every = 4L) {
  data("Fishing", package = "mlogit", envir = environment())
  long <- mlogit::dfidx(
    get("Fishing", envir = environment()),
    varying = 2:9,
    shape = "wide",
    choice = "mode"
  )
  long$g <- cut(long$income, c(-1, 2000, 4000, Inf), c("lo", "mid", "hi"))
  long[as.integer(mlogit::idx(long, 1)) %% every == 0L, ]
}

.mlm_nests <- list(shore = c("beach", "pier"), sea = c("boat", "charter"))

# The fit with the return code and the gradient of convergence: the table does
# not warn of a fit stopped early, which is wanted here.
.mlm_as_converged <- function(fit) {
  fit$est.stat$code <- 1L
  fit$gradient <- scale(fit$gradient, scale = FALSE)
  fit
}

# A fit by simulation left at its starting values: what the table reads is in
# the fit, whatever its estimates.
.mlm_at_start <- function(formula, data, ...) {
  args <- list(formula, data = data, ..., R = 5, iterlim = 0)
  .mlm_as_converged(do.call(mlogit::mlogit, args))
}

# The pairs of alternatives as nests, one coefficient for them all.
.mlm_paired <- function(data) {
  .mlm_as_converged(mlogit::mlogit(
    mode ~ price | 0,
    data = data,
    nests = "pcl",
    un.nest.el = TRUE
  ))
}

.mlm_note <- function(...) attr(table_regression(...), "note")

.mlm_refused <- function(fit) {
  conditionMessage(expect_error(
    table_regression(fit, exponentiate = TRUE),
    class = "spicy_invalid_input"
  ))
}


test_that("the title names the model mlogit() fitted", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  long <- .mlm_long()
  title <- function(fit) as_regression_frame(fit)$info$extras$title_prefix
  ml <- mlogit::mlogit(mode ~ price + catch, data = long)
  expect_identical(title(ml), "Discrete-choice multinomial logit")
  nested <- mlogit::mlogit(
    mode ~ price + catch | 0,
    data = long,
    nests = .mlm_nests
  )
  expect_identical(title(nested), "Discrete-choice nested logit")
  paired <- .mlm_paired(long)
  expect_identical(title(paired), "Discrete-choice paired combinatorial logit")
  heterosc <- mlogit::mlogit(mode ~ price | 0, data = long, heterosc = TRUE)
  expect_identical(title(heterosc), "Discrete-choice heteroscedastic logit")
  # The scale of the errors by a variable of the chooser.
  scaled <- mlogit::mlogit(mode ~ price + catch | -1 | 0 | g, data = long)
  expect_identical(title(scaled), "Discrete-choice heteroscedastic logit")
  few <- .mlm_long(20L)
  mixed <- .mlm_at_start(mode ~ price + catch | 0, few, rpar = c(catch = "zbu"))
  expect_identical(title(mixed), "Discrete-choice mixed logit")
  probit <- .mlm_at_start(mode ~ price | 0, few, probit = TRUE)
  expect_identical(title(probit), "Discrete-choice multinomial probit")
  expect_identical(as_regression_frame(probit)$info$family$link, "probit")
})


test_that("the parameters after the covariates have a block, without a test", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  long <- .mlm_long()
  m <- mlogit::mlogit(
    mode ~ price + catch | 0,
    data = long,
    nests = .mlm_nests
  )
  lg <- as.data.frame(table_regression(m, output = "long"))
  iv <- lg[lg$factor_term %in% "Error terms", ]
  expect_identical(iv$term, c("Error terms::iv:shore", "Error terms::iv:sea"))
  b <- stats::coef(m)
  se <- sqrt(diag(stats::vcov(m)))
  aux <- c("iv:shore", "iv:sea")
  expect_equal(iv$estimate, unname(b[aux]), tolerance = 1e-10)
  expect_equal(iv$std.error, unname(se[aux]), tolerance = 1e-10)
  z <- stats::qnorm(0.975)
  expect_equal(iv$conf.low, unname(b[aux] - z * se[aux]), tolerance = 1e-10)
  expect_equal(iv$conf.high, unname(b[aux] + z * se[aux]), tolerance = 1e-10)
  expect_true(all(is.na(c(iv$statistic, iv$p.value, iv$df))))
  # The section of the coefficients shared by the alternatives lost them.
  shared <- lg$term[lg$factor_term %in% "All alternatives"]
  expect_identical(shared, c("price", "catch"))
  # They follow the variance of the table.
  cl <- rep_len(1:100, nrow(m$probabilities))
  robust <- as.data.frame(
    table_regression(m, vcov = "CR0", cluster = cl, output = "long")
  )
  V <- sandwich::vcovCL(m, cluster = cl, type = "HC0", cadjust = FALSE)
  expect_equal(
    robust$std.error[robust$factor_term %in% "Error terms"],
    unname(sqrt(diag(V))[aux]),
    tolerance = 1e-8
  )
  # `keep` and `drop` read the names of mlogit, `show_components` the block.
  terms_of <- function(...) {
    as.data.frame(table_regression(m, ..., output = "long"))$term
  }
  expect_identical(terms_of(keep = "^iv:sea$"), "Error terms::iv:sea")
  expect_false(any(grepl("iv", terms_of(drop = "^iv"))))
  expect_false(any(grepl("iv", terms_of(show_components = FALSE))))
  # Out of the family of `p_adjust`: price, catch and nothing else.
  expect_match(
    .mlm_note(m, p_adjust = "holm"),
    "adjusted for 2 tests",
    fixed = TRUE
  )
})


test_that("the odds ratio of a nested logit is not exp(B)", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  long <- .mlm_long()
  m <- mlogit::mlogit(
    mode ~ price + catch | 0,
    data = long,
    nests = .mlm_nests,
    constPar = c("iv:shore" = 0.6, "iv:sea" = 0.4)
  )
  b <- m$coefficients
  iv <- b[c("iv:shore", "iv:sea")]
  # Its probabilities by hand: P(j) = P(j | nest) P(nest).
  prob <- function(v) {
    inside <- lapply(names(.mlm_nests), function(k) {
      exp(v[, .mlm_nests[[k]]] / iv[[paste0("iv:", k)]])
    })
    upper <- mapply(function(e, l) rowSums(e)^l, inside, iv)
    p <- mapply(
      function(e, k) e / rowSums(e) * upper[, k] / rowSums(upper),
      inside,
      1:2,
      SIMPLIFY = FALSE
    )
    do.call(cbind, p)[, colnames(v)]
  }
  v <- m$linpred
  p0 <- prob(v)
  expect_equal(p0, m$probabilities, tolerance = 1e-8, ignore_attr = TRUE)
  # One unit more of the catch by boat.
  v[, "boat"] <- v[, "boat"] + b[["catch"]]
  p1 <- prob(v)
  odds <- function(p, against) p[, "boat"] / p[, against]
  or <- function(against) odds(p1, against) / odds(p0, against)
  expect_equal(range(or("charter")), rep(exp(b[["catch"]] / 0.4), 2L))
  # Against another nest, it changes with the predictors.
  between <- range(or("beach"))
  expect_gt(between[2L] / between[1L], 1.2)

  txt <- .mlm_refused(m)
  expect_match(txt, "is not meaningful for a nested logit", fixed = TRUE)
  expect_match(txt, "a coefficient has no single odds ratio", fixed = TRUE)
  # mlogit has no AME for it, and the refusal does not send there.
  expect_no_match(txt, "AME", fixed = TRUE)
  # The note gives the parameters without a row.
  expect_no_match(.mlm_note(m), "Error terms", fixed = TRUE)
  half <- mlogit::mlogit(
    mode ~ price + catch | 0,
    data = long,
    nests = .mlm_nests,
    constPar = c("iv:shore" = 1)
  )
  expect_match(.mlm_note(half), "; iv:shore fixed at 1.00.", fixed = TRUE)
})


test_that("the odds ratio of a heteroscedastic logit is not exp(B)", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  # Errors of scale 1 for the beach and 3 for the boat, 0.5 for the others.
  long <- .mlm_long()
  m <- mlogit::mlogit(
    mode ~ price + catch | 0,
    data = long,
    heterosc = TRUE,
    constPar = c(sp.boat = 3, sp.charter = 0.5, sp.pier = 0.5)
  )
  alts <- names(m$freq)
  scale <- c(1, m$coefficients[paste0("sp.", alts[-1L])])
  v <- m$linpred[1:20, ]
  prob <- function(v, j) {
    vapply(
      seq_len(nrow(v)),
      function(i) {
        # The error of j, Gumbel of scale[j], then the others below it.
        f <- function(e) {
          below <- vapply(
            seq_along(alts)[-j],
            function(k) {
              exp(-exp(-(v[i, j] - v[i, k] + scale[j] * e) / scale[k]))
            },
            numeric(length(e))
          )
          exp(-e - exp(-e)) * apply(matrix(below, length(e)), 1L, prod)
        }
        stats::integrate(f, -5, 40, rel.tol = 1e-8, subdivisions = 500L)$value
      },
      numeric(1)
    )
  }
  odds <- function(v) prob(v, 2L) / prob(v, 1L)
  moved <- v
  moved[, 2L] <- moved[, 2L] + m$coefficients[["catch"]]
  or <- range(odds(moved) / odds(v))
  expect_gt(or[2L] / or[1L], 1.05)
  expect_match(.mlm_refused(m), "for a heteroscedastic logit", fixed = TRUE)
  # The scale of a chooser: exp(B) for the group "lo" alone.
  scaled <- mlogit::mlogit(mode ~ price + catch | -1 | 0 | g, data = long)
  txt <- .mlm_refused(scaled)
  expect_match(txt, "depends on the choice situation", fixed = TRUE)
  expect_match(
    .mlm_note(scaled),
    "Error terms: sig, change in the scale of the errors for one unit of",
    fixed = TRUE
  )
})


test_that("the probit and the paired logit refuse exponentiate", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  few <- .mlm_long(20L)
  probit <- .mlm_at_start(mode ~ price | 0, few, probit = TRUE)
  txt <- .mlm_refused(probit)
  # The refusal of a probit glm, but for its AME.
  glm_txt <- .mlm_refused(glm(am ~ wt, binomial("probit"), mtcars))
  glm_txt <- sub(" (Model 1)", "", glm_txt, fixed = TRUE)
  lines <- function(x) strsplit(x, "\n", fixed = TRUE)[[1L]]
  expect_identical(lines(txt)[1:3], lines(glm_txt)[1:3])
  expect_match(glm_txt, "via the AME column", fixed = TRUE)
  expect_no_match(txt, "AME", fixed = TRUE)
  expect_match(
    .mlm_refused(.mlm_paired(.mlm_long())),
    "a paired combinatorial logit",
    fixed = TRUE
  )
  # In a table of several, one value per model.
  ml <- mlogit::mlogit(mode ~ price | 0, data = few)
  expect_match(
    .mlm_note(list(ml, probit), exponentiate = c(TRUE, FALSE)),
    paste(
      "Model 2: error terms: elements of the Cholesky factor of the",
      "covariance matrix of the errors, in differences from beach;",
      "boat.boat fixed at 1.00."
    ),
    fixed = TRUE
  )
})


test_that("a mixed logit exponentiates its coefficients, not their spread", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  few <- .mlm_long(20L)
  long_of <- function(fit, ...) {
    as.data.frame(table_regression(fit, output = "long", ...))
  }
  # The B of each law is the mean of the coefficient, that of "ln" and "cn"
  # excepted. The sign mlogit gives a standard deviation is arbitrary.
  for (law in c("n", "u", "t")) {
    m <- .mlm_at_start(
      mode ~ price + catch | 0,
      few,
      rpar = c(catch = law),
      start = c(price = -0.02, catch = 0.5, sd.catch = -0.3)
    )
    raw <- long_of(m)
    or <- long_of(m, exponentiate = TRUE)
    aux <- raw$factor_term %in% "Random coefficients"
    expect_identical(raw$term[aux], "Random coefficients::sd.catch")
    expect_equal(raw$estimate[aux], -0.3)
    expect_equal(or$estimate[aux], -0.3)
    expect_equal(or$estimate[!aux], exp(c(-0.02, 0.5)))
    expect_identical(or$exponentiated, !aux)
    expect_true(is.na(raw$p.value[aux]))
  }
  note <- .mlm_note(m, exponentiate = TRUE)
  expect_match(
    note,
    paste(
      "Random coefficients: catch (triangular, sd: half-range); sd, standard",
      "deviation, of arbitrary sign. For a random coefficient, the OR column",
      "gives the exponential of its mean."
    ),
    fixed = TRUE
  )
  # Without its row, the spread is not defined, and the law stays.
  expect_match(
    .mlm_note(m, show_components = FALSE),
    "Random coefficients: catch (triangular, sd: half-range).",
    fixed = TRUE
  )
  for (law in c("ln", "cn")) {
    m <- .mlm_at_start(
      mode ~ price + catch | 0,
      few,
      rpar = c(catch = law)
    )
    txt <- .mlm_refused(m)
    expect_match(
      txt,
      if (law == "ln") {
        "The coefficient of `catch` is log-normal: B is the mean of its"
      } else {
        "The coefficient of `catch` is normal, censored at 0: B is its mean"
      },
      fixed = TRUE
    )
    expect_match(
      .mlm_note(m),
      if (law == "ln") {
        "catch (log-normal, parameters of its logarithm)"
      } else {
        "catch (normal censored at 0, parameters before censoring)"
      },
      fixed = TRUE
    )
  }
  # The scale of the errors by a fourth part of the formula, too.
  m <- .mlm_at_start(
    mode ~ price + catch | -1 | 0 | g,
    few,
    rpar = c(catch = "n")
  )
  expect_match(
    .mlm_refused(m),
    "a mixed logit with a scale of the errors",
    fixed = TRUE
  )
  expect_identical(
    setdiff(long_of(m)$term, c("price", "catch")),
    c(
      "Error terms::sig.gmid",
      "Error terms::sig.ghi",
      "Random coefficients::sd.catch"
    )
  )
})


test_that("correlated random coefficients show the Cholesky factor", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  few <- .mlm_long(20L)
  fit <- function(laws) {
    .mlm_at_start(
      mode ~ price + catch | 0,
      few,
      rpar = laws,
      correlation = TRUE
    )
  }
  m <- fit(c(price = "n", catch = "u"))
  # mlogit() draws them all from a normal law: "u" changes nothing.
  expect_equal(
    m$probabilities,
    fit(c(price = "n", catch = "n"))$probabilities,
    tolerance = 1e-10
  )
  note <- .mlm_note(m)
  expect_match(
    note,
    paste(
      "Random coefficients: price (normal), catch (normal); chol, elements of",
      "the Cholesky factor of their covariance matrix."
    ),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    .mlm_note(m),
    paste0(
      "Coefficients al\u00E9atoires\u00A0: price (loi normale), catch (loi ",
      "normale)\u00A0; chol, \u00E9l\u00E9ments du facteur de Cholesky de leur ",
      "matrice de covariance."
    ),
    fixed = TRUE
  )
})


test_that("a class without AME is not sent to the AME column", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  data("wine", package = "ordinal", envir = environment())
  fit <- ordinal::clmm(
    rating ~ temp + (1 | judge),
    data = wine,
    link = "probit"
  )
  expect_no_match(.mlm_refused(fit), "AME", fixed = TRUE)
})
