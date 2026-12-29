# ---------------------------------------------------------------------------
# VGAM::vglm() and vgam() fits (R/regression_frame_vgam.R).
#
# The oracle of every family is the summary() of the fit, at 1e-10. The
# families whose model another engine fits are also compared with that
# engine: the coefficients at the tolerance of the optimizers, the standard
# errors at the gap between the expected information (VGAM) and the observed
# one (the others).
# ---------------------------------------------------------------------------

vg_data <- function(n = 400L) {
  set.seed(16)
  d <- data.frame(
    x = rnorm(n),
    z = rnorm(n),
    g = factor(sample(c("a", "b", "c"), n, TRUE))
  )
  eta <- 0.4 * d$x + 0.3 * (d$g == "b")
  mu <- exp(eta)
  d$pois <- rpois(n, mu)
  d$nb <- rnbinom(n, mu = mu, size = 2)
  d$ppos <- pmax(rpois(n, mu + 1), 1)
  d$bin <- rbinom(n, 1, plogis(eta))
  d$b1 <- rbinom(n, 1, 0.5)
  d$b2 <- rbinom(n, 1, plogis(d$x))
  d$o <- cut(
    eta + rlogis(n),
    c(-Inf, -1, 0.5, Inf),
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  d$norm <- 1 + eta + rnorm(n)
  d$tob <- pmax(0, d$norm)
  d$gam <- rgamma(n, shape = 2, rate = 2 / mu)
  d$be <- pmin(pmax(rbeta(n, 5 * plogis(eta), 5 * plogis(-eta)), 0.01), 0.99)
  d$ex <- rexp(n, 1 / mu)
  d$wei <- rweibull(n, 1.5, mu)
  d$lno <- rlnorm(n, eta, 0.6)
  d$tt <- eta + rt(n, 5)
  d$lap <- eta + rexp(n) - rexp(n)
  d$zip <- ifelse(runif(n) < 0.3, 0, rpois(n, mu + 1))
  d$s <- rbinom(n, 10, rbeta(n, 4 * plogis(eta), 4 * plogis(-eta)))
  d$f <- 10 - d$s
  d$w <- sample(1:3, n, TRUE)
  d
}
vg_d <- vg_data()

# The frame of a fit.
vg_frame <- function(fit, ...) as_regression_frame(.as_vglm_view(fit), ...)

# The rows of a frame that carry an estimate, thresholds included.
vg_rows <- function(fr) {
  co <- fr$coefs[!fr$coefs$is_ref, ]
  cols <- c("term", "estimate", "std_error", "statistic", "p_value")
  th <- fr$info$extras$thresholds
  out <- co[cols]
  if (!is.null(th)) {
    out <- rbind(th[cols], out)
  }
  out
}

vg_note <- function(tbl) {
  gsub("\u00A0", " ", paste(attr(tbl, "note"), collapse = " "))
}

# The families of the sweep: the response and the predictors, the family.
vg_families <- list(
  acat = o ~ x + g,
  betabinomial = cbind(s, f) ~ x + g,
  betaR = be ~ x + g,
  betaff = be ~ x + g,
  binom2.or = cbind(b1, b2) ~ x + g,
  binomialff = bin ~ x + g,
  binormal = cbind(norm, z) ~ x + g,
  cratio = o ~ x + g,
  cumulative = o ~ x + g,
  exponential = ex ~ x + g,
  gamma2 = gam ~ x + g,
  gammaR = gam ~ x + g,
  genpoisson2 = pois ~ x,
  geometric = pois ~ x + g,
  gumbel = lap ~ x,
  inv.gaussianff = wei ~ x,
  laplace = lap ~ x,
  logistic = tt ~ x + g,
  lognormal = lno ~ x + g,
  multinomial = g ~ x + norm,
  negbinomial = nb ~ x + g,
  poissonff = pois ~ x + g,
  posnegbinomial = ppos ~ x + g,
  pospoisson = ppos ~ x + g,
  propodds = o ~ x + g,
  rayleigh = wei ~ x + g,
  simplex = be ~ x,
  sratio = o ~ x + g,
  studentt3 = tt ~ x + g,
  tobit = tob ~ x + g,
  uninormal = norm ~ x + g,
  weibullR = wei ~ x + g,
  zapoisson = zip ~ x + g,
  zipoisson = zip ~ x + g,
  zipoissonff = zip ~ x + g
)

vg_fit <- function(family, formula = vg_families[[family]], ...) {
  fam <- getExportedValue("VGAM", family)
  suppressWarnings(
    do.call(VGAM::vglm, list(formula, fam(...), data = quote(vg_d)))
  )
}

# The first column of a printed table, block headers included.
vg_stub <- function(tbl) {
  trimws(sub("\u2502.*", "", capture.output(print(tbl))))
}

test_that("every family gives the numbers of summary()", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  expect_gt(length(vg_families), 25L)
  # The second parameter of these is a fit statistic, not a row.
  aux <- c("betabinomial", "negbinomial", "posnegbinomial", "tobit")
  for (fam in names(vg_families)) {
    fit <- vg_fit(fam)
    want <- VGAM::summaryvglm(fit)@coef3
    if (fam %in% aux) {
      want <- want[rownames(want) != "(Intercept):2", ]
    }
    fr <- suppressWarnings(vg_frame(fit))
    got <- vg_rows(fr)
    expect_identical(nrow(got), nrow(want), label = fam)
    # The rows come by block: they are matched on the estimate.
    at <- vapply(
      want[, "Estimate"],
      function(b) which.min(abs(got$estimate - b)),
      integer(1)
    )
    expect_identical(sort(unname(at)), seq_len(nrow(want)), label = fam)
    got <- got[at, ]
    expect_equal(
      got$estimate,
      unname(want[, "Estimate"]),
      tolerance = 1e-10,
      label = fam
    )
    expect_equal(
      got$std_error,
      unname(want[, "Std. Error"]),
      tolerance = 1e-10,
      label = fam
    )
    expect_equal(
      got$statistic,
      unname(want[, "z value"]),
      tolerance = 1e-10,
      label = fam
    )
    if (fam == "laplace") {
      expect_true(all(is.na(got$p_value)))
    } else {
      expect_equal(
        got$p_value,
        unname(want[, "Pr(>|z|)"]),
        tolerance = 1e-10,
        label = fam
      )
    }
    # Wald intervals on z, and the information criteria of VGAM.
    co <- fr$coefs[!fr$coefs$is_ref, ]
    expect_true(all(is.infinite(co$df)), label = fam)
    expect_equal(
      co$ci_upper - co$estimate,
      stats::qnorm(0.975) * co$std_error,
      tolerance = 1e-10,
      label = fam
    )
    fs <- fr$info$fit_stats
    expect_identical(fs$nobs, 400L, label = fam)
    expect_equal(fs$log_lik, VGAM::logLik(fit), tolerance = 1e-10, label = fam)
    expect_equal(fs$aic, VGAM::AIC(fit), tolerance = 1e-10, label = fam)
    expect_equal(fs$bic, VGAM::BIC(fit), tolerance = 1e-10, label = fam)
  }
})

test_that("each linear predictor has its rows, under the name VGAM gives it", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  fit <- vg_fit("uninormal", zero = NULL)
  tbl <- table_regression(fit)
  td <- broom::tidy(tbl)
  expect_setequal(
    td$term,
    c(
      outer(
        c("(Intercept)", "x", "gb", "gc"),
        c("mean::", "loglink(sd)::"),
        function(a, b) paste0(b, a)
      )
    )
  )
  shown <- vg_stub(tbl)
  expect_true(all(c("mean:", "loglink(sd):") %in% shown))
  expect_lt(match("mean:", shown), match("loglink(sd):", shown))
  expect_match(vg_note(tbl), "Family: uninormal.", fixed = TRUE)
  expect_match(
    vg_note(tbl),
    "Std. errors: classical (Fisher information).",
    fixed = TRUE
  )
  expect_match(vg_note(tbl), "grouped by linear predictor", fixed = TRUE)

  # One linear predictor: no group, and the note names it.
  one <- table_regression(vg_fit("exponential"))
  expect_match(
    vg_note(one),
    "Linear predictor: loglink(rate).",
    fixed = TRUE
  )
  expect_true("x" %in% broom::tidy(one)$term)

  # An intercept alone in its group is a parameter: it stays without the
  # intercepts.
  td <- broom::tidy(table_regression(
    vg_fit("uninormal"),
    show_intercept = FALSE
  ))
  expect_true("loglink(sd)::(Intercept)" %in% td$term)
  expect_false("mean::(Intercept)" %in% td$term)
})

test_that("an effect common to all or to some predictors is on one row", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  # Common to the two marginal probabilities, absent from the odds ratio.
  fit <- vg_fit("binom2.or", exchangeable = TRUE)
  td <- broom::tidy(table_regression(fit))
  row <- "logitlink(mu1), logitlink(mu2)::x"
  expect_identical(sum(td$term == row), 1L)
  expect_equal(
    td$estimate[td$term == row],
    VGAM::coef(fit)[["x"]],
    tolerance = 1e-10
  )
  # Common to all: outside the groups. The multinomial takes the generic
  # layout then, its categories no longer being columns.
  fit <- vg_fit("multinomial", parallel = TRUE ~ x - 1)
  tbl <- table_regression(fit)
  td <- broom::tidy(tbl)
  expect_identical(sum(td$term == "x"), 1L)
  expect_true("log(mu[,1]/mu[,3])::norm" %in% td$term)
  # A constraint with other multipliers names them.
  fit <- suppressWarnings(VGAM::vglm(
    o ~ x,
    VGAM::cumulative,
    vg_d,
    constraints = list(`(Intercept)` = diag(2), x = matrix(1:2, 2, 1))
  ))
  td <- broom::tidy(table_regression(fit))
  expect_true(
    "logitlink(P[Y<=1]), 2 \u00D7 logitlink(P[Y<=2])::x" %in% td$term
  )
})

test_that("exponentiate: the log and logit predictors, the others named", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  fit <- vg_fit("uninormal", zero = NULL)
  tbl <- table_regression(fit, exponentiate = TRUE)
  td <- broom::tidy(tbl)
  b <- VGAM::coef(fit)
  expect_equal(
    td$estimate[td$term == "loglink(sd)::x"],
    exp(b[["x:2"]]),
    tolerance = 1e-10
  )
  expect_equal(
    td$estimate[td$term == "mean::x"],
    b[["x:1"]],
    tolerance = 1e-10
  )
  expect_true(any(grepl("exp(B)", names(as.data.frame(tbl)), fixed = TRUE)))
  expect_match(
    vg_note(tbl),
    "The coefficients of mean stay on the scale of their linear predictor.",
    fixed = TRUE
  )
  # `df` as a number keeps each row on its scale.
  t20 <- broom::tidy(table_regression(fit, exponentiate = TRUE, df = 20))
  at <- t20$term == "mean::x"
  expect_equal(
    t20$conf.high[at] - t20$estimate[at],
    stats::qt(0.975, 20) * t20$std.error[at],
    tolerance = 1e-10
  )
  at <- t20$term == "loglink(sd)::x"
  expect_equal(
    log(t20$conf.high[at]) - b[["x:2"]],
    stats::qt(0.975, 20) * sqrt(VGAM::vcov(fit)["x:2", "x:2"]),
    tolerance = 1e-8
  )
  # No predictor on a log scale: nothing to exponentiate, no note.
  expect_warning(
    tbl <- table_regression(
      vg_fit("poissonff", link = "identitylink", formula = ppos ~ g),
      exponentiate = TRUE
    ),
    "no effect on identity-link fits",
    fixed = TRUE
  )
  expect_false(any(grepl("exp", names(as.data.frame(tbl)), fixed = TRUE)))
  expect_warning(
    tbl <- table_regression(
      vg_fit("logistic", lscale = "identitylink"),
      exponentiate = TRUE
    ),
    "no effect on identity-link fits",
    fixed = TRUE
  )
  expect_false(any(grepl("exp", names(as.data.frame(tbl)), fixed = TRUE)))
  # A probit cumulative model has no ratio, as polr's.
  expect_error(
    table_regression(
      vg_fit("cumulative", link = "probitlink", parallel = TRUE),
      exponentiate = TRUE
    ),
    class = "spicy_invalid_input"
  )
})

# ---- The ordinal families -------------------------------------------------

test_that("cumulative(): the coefficients of clm(), with the sign of VGAM", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  skip_if_not_installed("ordinal")
  for (link in c("logit", "probit", "cloglog", "cauchit")) {
    fit <- vg_fit("cumulative", link = paste0(link, "link"), parallel = TRUE)
    ref <- ordinal::clm(o ~ x + g, data = vg_d, link = link)
    fr <- vg_frame(fit)
    co <- fr$coefs[!fr$coefs$is_ref, ]
    want <- coef(summary(ref))
    # clm models link P(Y <= j) = threshold - xB, VGAM threshold + xB.
    expect_equal(
      co$estimate,
      -unname(want[3:5, 1]),
      tolerance = 1e-3,
      label = link
    )
    expect_equal(
      co$std_error,
      unname(want[3:5, 2]),
      tolerance = 0.05,
      label = link
    )
    th <- fr$info$extras$thresholds
    expect_identical(th$term, c("lo|mid", "mid|hi"))
    expect_equal(
      th$estimate,
      unname(want[1:2, 1]),
      tolerance = 1e-3,
      label = link
    )
    # A positive coefficient raises P(Y <= j).
    expect_match(
      fr$info$extras$vglm_note,
      "of P(Y \u2264 j), which makes the lower categories more likely",
      fixed = TRUE
    )
  }
  # clm's log-likelihood at its cauchit fit is approximate; the three others.
  expect_equal(
    vg_frame(vg_fit("cumulative", parallel = TRUE))$info$fit_stats$log_lik,
    as.numeric(stats::logLik(ordinal::clm(o ~ x + g, data = vg_d))),
    tolerance = 1e-7
  )
})

test_that("cumulative(cloglog): the hazard ratio of clm()", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  skip_if_not_installed("ordinal")
  hr <- function(fit) {
    tbl <- table_regression(fit, exponentiate = TRUE)
    expect_true(any(grepl("HR", names(as.data.frame(tbl)), fixed = TRUE)))
    td <- broom::tidy(tbl)
    td[td$term == "x", c("estimate", "conf.low", "conf.high")]
  }
  # clm shows exp(-B), VGAM's B has the sign of the hazard: exp(B).
  expect_equal(
    hr(vg_fit("cumulative", link = "clogloglink", parallel = TRUE)),
    hr(ordinal::clm(o ~ x + g, data = vg_d, link = "cloglog")),
    tolerance = 0.02
  )
  # On the probability turned round, no hazard and no ratio.
  for (fam in c("cumulative", "sratio")) {
    expect_error(
      table_regression(
        vg_fit(fam, link = "clogloglink", parallel = TRUE, reverse = TRUE),
        exponentiate = TRUE
      ),
      class = "spicy_invalid_input",
      label = fam
    )
  }
  # A family that does not name its links is read all the same, and none of
  # its predictors is exponentiated.
  view <- .as_vglm_view(vg_fit("uninormal"))
  view$s4@misc$link <- NULL
  expect_true(all(is.na(.vglm_model(view)$link)))
})

test_that("the note gives the direction of each ordinal family", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  up <- "makes the higher categories more likely"
  down <- "makes the lower categories more likely"
  cases <- list(
    list("cumulative", FALSE, "P(Y \u2264 j)", down),
    list("cumulative", TRUE, "P(Y \u2265 j)", up),
    list("acat", FALSE, "P(Y = j + 1) / P(Y = j)", up),
    list("acat", TRUE, "P(Y = j) / P(Y = j + 1)", down),
    list("cratio", FALSE, "P(Y > j | Y \u2265 j)", up),
    list("cratio", TRUE, "P(Y < j | Y \u2264 j)", down),
    list("sratio", FALSE, "P(Y = j | Y \u2265 j)", down),
    list("sratio", TRUE, "P(Y = j | Y \u2264 j)", up)
  )
  mean_level <- function(fit) {
    p <- VGAM::predictvglm(fit, data.frame(x = c(0, 1)), type = "response")
    as.numeric(p %*% 1:3)
  }
  for (k in cases) {
    fit <- vg_fit(k[[1]], o ~ x, reverse = k[[2]], parallel = TRUE)
    note <- vg_frame(fit)$info$extras$vglm_note
    expect_match(note, k[[3]], fixed = TRUE, label = k[[1]])
    expect_match(note, k[[4]], fixed = TRUE, label = k[[1]])
    # The direction is that of the fitted probabilities.
    b <- VGAM::coef(fit)[["x"]]
    rises <- diff(mean_level(fit)) > 0
    expect_identical(rises, (b > 0) == identical(k[[4]], up), label = k[[1]])
  }
  # The scale is that of the link.
  note <- function(link) {
    vg_frame(vg_fit(
      "cumulative",
      o ~ x,
      link = link,
      parallel = TRUE
    ))$info$extras$vglm_note
  }
  expect_match(note("probitlink"), "raises the probit of", fixed = TRUE)
  expect_match(
    note("clogloglink"),
    "raises the complementary log-log of",
    fixed = TRUE
  )
  expect_match(note("cauchitlink"), "raises the cauchit of", fixed = TRUE)
  expect_match(
    vg_frame(vg_fit("acat", o ~ x, parallel = TRUE))$info$extras$vglm_note,
    "raises the log of",
    fixed = TRUE
  )
})

test_that("propodds() gives the coefficients of polr()", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  skip_if_not_installed("MASS")
  fit <- vg_fit("propodds")
  ref <- MASS::polr(o ~ x + g, vg_d, Hess = TRUE)
  co <- vg_frame(fit)$coefs
  co <- co[!co$is_ref, ]
  expect_equal(co$estimate, unname(stats::coef(ref)), tolerance = 1e-3)
  # Beside a polr, the note names the model whose direction it gives.
  tbl <- table_regression(list(A = fit, B = ref), exponentiate = TRUE)
  expect_match(vg_note(tbl), "A: a positive coefficient raises", fixed = TRUE)
  expect_true(any(grepl("OR", names(as.data.frame(tbl)), fixed = TRUE)))
})

test_that("partial and non-parallel models: clm's nominal effects", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  skip_if_not_installed("ordinal")
  fit <- vg_fit("cumulative", parallel = FALSE ~ x)
  ref <- ordinal::clm(o ~ g, nominal = ~x, data = vg_d)
  tbl <- table_regression(fit)
  td <- broom::tidy(tbl)
  want <- coef(ref)
  expect_equal(
    td$estimate[td$term %in% c("lo|mid.x", "mid|hi.x")],
    unname(want[c("lo|mid.x", "mid|hi.x")]),
    tolerance = 1e-3
  )
  expect_equal(
    td$estimate[td$term == "gb"],
    -want[["gb"]],
    tolerance = 1e-3
  )
  expect_true("Non-proportional effects:" %in% vg_stub(tbl))
  expect_match(vg_note(tbl), "partial proportional odds", fixed = TRUE)
  # Every effect of its own: the block alone.
  tbl <- table_regression(vg_fit("cumulative"))
  expect_match(attr(tbl, "title"), "(non-proportional odds)", fixed = TRUE)
  td <- broom::tidy(tbl)
  expect_identical(sum(td$term %in% c("lo|mid.gb", "mid|hi.gb")), 2L)
  expect_false("gb" %in% td$term)
  # No predictor at all: the thresholds.
  td <- broom::tidy(table_regression(vg_fit("cumulative", o ~ 1)))
  expect_identical(td$term, c("lo|mid", "mid|hi"))
})

test_that("acat() is bracl() with the opposite sign", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  skip_if_not_installed("brglm2")
  fr <- vg_frame(vg_fit("acat", parallel = TRUE))
  co <- fr$coefs[!fr$coefs$is_ref, ]
  ref <- brglm2::bracl(o ~ x + g, data = vg_d, parallel = TRUE, type = "ML")
  want <- coef(summary(ref))[c("x", "gb", "gc"), ]
  expect_equal(co$estimate, -unname(want[, 1]), tolerance = 1e-4)
  expect_equal(co$std_error, unname(want[, 2]), tolerance = 1e-3)
  # The odds of a category against the next: an OR.
  tbl <- table_regression(vg_fit("acat", parallel = TRUE), exponentiate = TRUE)
  expect_true(any(grepl("OR", names(as.data.frame(tbl)), fixed = TRUE)))
  expect_match(
    vg_note(tbl),
    "one per pair of adjacent categories",
    fixed = TRUE
  )
  expect_match(
    attr(tbl, "title"),
    "Adjacent-category logit regression",
    fixed = TRUE
  )
})

test_that("sratio() and cratio() are a glm() on the expanded data", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  first <- cbind(vg_d, k = "1", y = as.integer(vg_d$o == "lo"))
  second <- cbind(vg_d, k = "2", y = as.integer(vg_d$o == "mid"))
  long <- rbind(first, second[vg_d$o != "lo", ])
  ref <- stats::glm(y ~ 0 + k + x + g, stats::binomial, long)
  want <- coef(summary(ref))[c("x", "gb", "gc"), ]
  for (fam in c("sratio", "cratio")) {
    fr <- vg_frame(vg_fit(fam, parallel = TRUE))
    co <- fr$coefs[!fr$coefs$is_ref, ]
    sign <- if (fam == "sratio") 1 else -1
    expect_equal(
      co$estimate,
      sign * unname(want[, 1]),
      tolerance = 1e-3,
      label = fam
    )
    expect_equal(co$std_error, unname(want[, 2]), tolerance = 0.03, label = fam)
    expect_equal(
      fr$info$fit_stats$log_lik,
      as.numeric(stats::logLik(ref)),
      tolerance = 1e-7,
      label = fam
    )
  }
})

test_that("two models with other intercepts share the gloss of the cut-points", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  tbl <- table_regression(list(
    vg_fit("cumulative", parallel = TRUE),
    vg_fit("acat", parallel = TRUE)
  ))
  expect_match(vg_note(tbl), "latent-scale category cut-points", fixed = TRUE)
  # The note says which model each direction belongs to.
  expect_match(vg_note(tbl), "Model 1: a positive coefficient", fixed = TRUE)
  expect_match(vg_note(tbl), "Model 2: a positive coefficient", fixed = TRUE)
})

# ---- Multinomial, counts, binomial, tobit ---------------------------------

test_that("multinomial(): the reference is the last category, or refLevel", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  skip_if_not_installed("nnet")
  tbl <- table_regression(vg_fit("multinomial"))
  expect_match(vg_note(tbl), "Reference outcome: c.", fixed = TRUE)
  expect_identical(unique(broom::tidy(tbl)$outcome_level), c("a", "b"))

  fit <- vg_fit("multinomial", refLevel = 1)
  ref <- nnet::multinom(
    g ~ x + norm,
    vg_d,
    trace = FALSE,
    reltol = 1e-14,
    maxit = 1000
  )
  td <- broom::tidy(table_regression(fit))
  expect_match(
    vg_note(table_regression(fit)),
    "Reference outcome: a.",
    fixed = TRUE
  )
  for (lev in c("b", "c")) {
    at <- td$outcome_level == lev
    expect_equal(
      td$estimate[at],
      unname(coef(ref)[lev, ]),
      tolerance = 1e-4,
      label = lev
    )
    expect_equal(
      td$std.error[at],
      unname(summary(ref)$standard.errors[lev, ]),
      tolerance = 1e-3,
      label = lev
    )
  }
  tbl <- table_regression(fit, exponentiate = TRUE)
  expect_true(any(grepl("OR", names(as.data.frame(tbl)), fixed = TRUE)))
})

test_that("poissonff() and binomialff() are glm()", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  pairs <- list(
    list("poissonff", pois ~ x + g, stats::poisson),
    list("binomialff", bin ~ x + g, stats::binomial),
    list("binomialff", cbind(s, f) ~ x + g, stats::binomial)
  )
  for (p in pairs) {
    fit <- vg_fit(p[[1]], p[[2]])
    ref <- stats::glm(p[[2]], p[[3]], vg_d)
    fr <- vg_frame(fit)
    co <- fr$coefs[!fr$coefs$is_ref, ]
    want <- coef(summary(ref))
    expect_equal(co$estimate, unname(want[, 1]), tolerance = 1e-6)
    expect_equal(co$std_error, unname(want[, 2]), tolerance = 1e-4)
    expect_equal(fr$info$fit_stats$deviance, ref$deviance, tolerance = 1e-6)
    r2 <- function(fit) {
      tbl <- table_regression(fit, show_fit_stats = "pseudo_r2_mcfadden")
      broom::glance(tbl)$pseudo.r.squared.mcfadden
    }
    expect_equal(r2(fit), r2(ref), tolerance = 1e-6)
  }
})

test_that("negbinomial() is glm.nb(), its size the theta row", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  skip_if_not_installed("MASS")
  fr <- vg_frame(vg_fit("negbinomial"))
  ref <- MASS::glm.nb(nb ~ x + g, vg_d)
  co <- fr$coefs[!fr$coefs$is_ref, ]
  want <- coef(summary(ref))
  expect_equal(co$estimate, unname(want[, 1]), tolerance = 1e-4)
  expect_equal(co$std_error, unname(want[, 2]), tolerance = 1e-3)
  expect_equal(fr$info$fit_stats$theta, ref$theta, tolerance = 1e-3)
  expect_equal(fr$info$fit_stats$alpha, 1 / ref$theta, tolerance = 1e-3)
  gl <- broom::glance(table_regression(vg_fit("negbinomial")))
  expect_equal(gl$theta, ref$theta, tolerance = 1e-3)
  # The size modelled by the predictors is no longer one number.
  tbl <- table_regression(vg_fit("negbinomial", zero = NULL))
  expect_true("loglink(size)::x" %in% broom::tidy(tbl)$term)
})

test_that("the truncated and beta-binomial families are glmmTMB's", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  skip_if_not_installed("glmmTMB")
  cases <- list(
    list("pospoisson", glmmTMB::truncated_poisson(), NULL),
    list("posnegbinomial", glmmTMB::truncated_nbinom2(), "theta"),
    list("betabinomial", glmmTMB::betabinomial(), "phi")
  )
  for (k in cases) {
    fit <- vg_fit(k[[1]])
    ref <- glmmTMB::glmmTMB(vg_families[[k[[1]]]], vg_d, family = k[[2]])
    fr <- vg_frame(fit)
    co <- fr$coefs[!fr$coefs$is_ref, ]
    want <- coef(summary(ref))$cond
    expect_equal(
      co$estimate,
      unname(want[, 1]),
      tolerance = 1e-3,
      label = k[[1]]
    )
    expect_equal(
      co$std_error,
      unname(want[, 2]),
      tolerance = 0.03,
      label = k[[1]]
    )
    if (!is.null(k[[3]])) {
      expect_equal(
        fr$info$fit_stats[[k[[3]]]],
        stats::sigma(ref),
        tolerance = 1e-2,
        label = k[[1]]
      )
    }
  }
  tbl <- table_regression(vg_fit("betabinomial"))
  expect_gt(broom::glance(tbl)$phi, 0)
})

test_that("tobit() is AER::tobit()", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  skip_if_not_installed("AER")
  fr <- vg_frame(vg_fit("tobit"))
  ref <- AER::tobit(tob ~ x + g, data = vg_d)
  co <- fr$coefs[!fr$coefs$is_ref, ]
  want <- coef(summary(ref))[1:4, ]
  expect_equal(co$estimate, unname(want[, 1]), tolerance = 1e-3)
  expect_equal(co$std_error, unname(want[, 2]), tolerance = 0.03)
  expect_equal(fr$info$fit_stats$sigma, ref$scale, tolerance = 1e-3)
  # Its fit statistics: n, sigma and AIC, no pseudo-R-squared.
  fit_rows <- function(fit) {
    rows <- vg_stub(table_regression(fit))
    rows[seq(match("n", rows), match("AIC", rows))]
  }
  expect_length(fit_rows(ref), 3L)
  expect_identical(fit_rows(vg_fit("tobit")), fit_rows(ref))
  for (tk in c("pseudo_r2_mcfadden", "pseudo_r2_nagelkerke")) {
    for (fit in list(ref, vg_fit("tobit"))) {
      expect_error(
        table_regression(fit, show_fit_stats = c("nobs", tk)),
        "has no value for any model in the table",
        class = "spicy_invalid_input"
      )
    }
  }
  # The coefficients of the mean have no ratio.
  expect_warning(
    tbl <- table_regression(vg_fit("tobit"), exponentiate = TRUE),
    "no effect on identity-link fits",
    fixed = TRUE
  )
  expect_false(any(grepl("exp", names(as.data.frame(tbl)), fixed = TRUE)))
})

test_that("labels reach the rows of every linear predictor", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  fit <- VGAM::vglm(norm ~ x + g + x:g, VGAM::uninormal(zero = NULL), vg_d)
  labs <- c(
    x = "Age",
    g = "Group",
    gb = "Beta",
    "(Intercept)" = "Constant",
    "loglink(sd)::gc" = "Third"
  )
  expect_no_warning(tbl <- table_regression(fit, labels = labs))
  shown <- vg_stub(tbl)
  at <- match(c("mean:", "loglink(sd):", "n"), shown)
  rows <- c(
    "Constant",
    "Age",
    "Group: a (ref.)",
    "Group: Beta",
    "Group: c",
    "Age \u00d7 Group: Beta",
    "Age \u00d7 Group: c"
  )
  expect_identical(shown[seq(at[1] + 1L, at[2] - 1L)], rows)
  rows[5L] <- "Third"
  expect_identical(shown[seq(at[2] + 1L, at[2] + 7L)], rows)
  # The names of the rows are those of the model.
  expect_true("loglink(sd)::gb" %in% broom::tidy(tbl)$term)
  # Without headers, each row names its linear predictor.
  flat <- vg_stub(table_regression(fit, labels = labs, factor_layout = "flat"))
  expect_true(all(
    c(
      "mean::Age",
      "loglink(sd)::Age",
      "mean::Group: Beta",
      "loglink(sd)::Age \u00d7 Group: c"
    ) %in%
      flat
  ))
  # A name of no row warns, with the names of the rows.
  expect_warning(
    table_regression(fit, labels = c(nope = "X")),
    '"loglink(sd)::x"',
    fixed = TRUE,
    class = "spicy_unknown_name"
  )
})

# ---- Weights, offset, missing rows, the data of the fit --------------------

test_that("weights, offset and missing rows", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  d <- vg_d
  d$x[1:20] <- NA
  fit <- VGAM::vglm(
    pois ~ x + offset(log(w)),
    VGAM::poissonff,
    d,
    weights = w
  )
  ref <- stats::glm(
    pois ~ x + offset(log(w)),
    stats::poisson,
    d,
    weights = w
  )
  tbl <- table_regression(
    fit,
    show_fit_stats = c("nobs", "weighted_nobs", "bic", "pseudo_r2_mcfadden")
  )
  gl <- broom::glance(tbl)
  expect_equal(broom::tidy(tbl)$estimate, unname(coef(ref)), tolerance = 1e-6)
  expect_equal(gl$nobs, 380)
  expect_equal(gl$weighted_nobs, sum(d$w[-(1:20)]))
  # VGAM counts the rows, not the sum of the weights.
  expect_equal(gl$BIC, VGAM::BIC(fit), tolerance = 1e-10)
  expect_equal(gl$BIC, -2 * gl$logLik + 2 * log(380), tolerance = 1e-10)
  # The null model keeps the offset and the weights.
  null <- stats::glm(
    pois ~ 1 + offset(log(w)),
    stats::poisson,
    d[-(1:20), ],
    weights = w
  )
  expect_equal(
    gl$pseudo.r.squared.mcfadden,
    1 - as.numeric(stats::logLik(ref)) / as.numeric(stats::logLik(null)),
    tolerance = 1e-6
  )
  expect_match(vg_note(tbl), "Weights: w.", fixed = TRUE)
  expect_match(vg_note(tbl), "Offset: log(w).", fixed = TRUE)
  expect_match(
    vg_note(tbl),
    "Rows with missing values removed: 20.",
    fixed = TRUE
  )
})

test_that("stats::AIC(), VGAM's residual df and the empty deviance are not read", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  fit <- vg_fit("negbinomial")
  # What the frame must not rely on.
  expect_identical(VGAM::df.residual(fit), 2L * 400L - 5L)
  view <- .as_vglm_view(fit)
  expect_null(stats::deviance(view))
  expect_equal(stats::AIC(view), VGAM::AIC(fit), tolerance = 1e-10)
  expect_equal(stats::vcov(view), VGAM::vcov(fit), tolerance = 1e-10)
  expect_true(is.na(vg_frame(fit)$info$fit_stats$deviance))
  expect_error(
    table_regression(fit, show_fit_stats = "deviance"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, df = "residual"),
    "this model class (`vglm`)",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
})

test_that("a fit read by readRDS(), VGAM loaded and not attached", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  skip_if("package:VGAM" %in% search())
  f <- withr::local_tempfile(fileext = ".rds")
  make <- function() {
    local_data <- vg_d
    VGAM::vglm(o ~ x + g, VGAM::cumulative(parallel = TRUE), local_data)
  }
  fit <- make()
  want <- broom::tidy(table_regression(fit))
  saveRDS(fit, f)
  expect_equal(broom::tidy(table_regression(readRDS(f))), want)
  # The data are gone: neither the table nor the profile needs them.
  gone <- readRDS(f)
  environment(gone@terms$terms) <- globalenv()
  expect_null(.as_vglm_view(gone)$model)
  expect_equal(
    broom::tidy(table_regression(gone))$estimate,
    want$estimate,
    tolerance = 1e-10
  )
  expect_error(
    stats::model.frame(.as_vglm_view(gone)),
    "the data of the fit cannot be found",
    fixed = TRUE
  )
  expect_equal(
    broom::tidy(table_regression(gone, ci_method = "profile"))$conf.low,
    broom::tidy(table_regression(fit, ci_method = "profile"))$conf.low,
    tolerance = 1e-8
  )
})

# ---- Intervals, comparison, convergence -----------------------------------

test_that("profile intervals are those of confint() on the glm()", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  fit <- vg_fit("poissonff", pois ~ x)
  ref <- stats::glm(pois ~ x, stats::poisson, vg_d)
  td <- broom::tidy(table_regression(fit, ci_method = "profile"))
  ci <- suppressMessages(stats::confint(ref))
  expect_equal(
    unname(as.matrix(td[c("conf.low", "conf.high")])),
    unname(ci),
    tolerance = 1e-4
  )
  # On trials with weights and an offset, and on an ordinal response.
  fit <- VGAM::vglm(
    cbind(s, f) ~ x + offset(z),
    VGAM::binomialff,
    vg_d,
    weights = w
  )
  ref <- stats::glm(
    cbind(s, f) ~ x + offset(z),
    stats::binomial,
    vg_d,
    weights = w
  )
  td <- broom::tidy(table_regression(fit, ci_method = "profile"))
  expect_equal(
    unname(as.matrix(td[c("conf.low", "conf.high")])),
    unname(suppressMessages(stats::confint(ref))),
    tolerance = 1e-4
  )
  skip_if_not_installed("ordinal")
  td <- broom::tidy(table_regression(
    vg_fit("cumulative", o ~ x, parallel = TRUE),
    ci_method = "profile"
  ))
  ci <- stats::confint(ordinal::clm(o ~ x, data = vg_d))
  expect_equal(
    c(td$conf.low[td$term == "x"], td$conf.high[td$term == "x"]),
    -rev(as.numeric(ci["x", ])),
    tolerance = 1e-3
  )
  # A failed profile is refused with its reason.
  view <- .as_vglm_view(vg_fit("poissonff", pois ~ x))
  view$s4@y[] <- NA
  expect_error(
    .vglm_profile_ci(view, 0.95),
    "VGAM: ",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression(vg_fit("amlpoisson", pois ~ x), ci_method = "profile"),
    "VGAM has no usable log-likelihood for its family.",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
  # The fit may hold its own model frame.
  fit <- VGAM::vglm(pois ~ x, VGAM::poissonff, vg_d, model = TRUE)
  expect_identical(nrow(.as_vglm_view(fit)$model), 400L)
})

test_that("a profile interval without a bound is left empty with a warning", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  fit <- vg_fit("poissonff", pois ~ x)
  local_mocked_bindings(
    .vglm_profile_ci = function(fit, ci_level) {
      matrix(c(NA, 0.1, 0.2, 0.5), 2)
    }
  )
  expect_warning(
    fr <- vg_frame(fit, ci_method = "profile"),
    "The profile interval of `(Intercept)` has no bound on one side.",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(fr$coefs$ci_lower[1]))
})

test_that("nested models: the likelihood-ratio test of the glm()s", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  fits <- list(vg_fit("poissonff", pois ~ x), vg_fit("poissonff"))
  refs <- list(
    stats::glm(pois ~ x, stats::poisson, vg_d),
    stats::glm(pois ~ x + g, stats::poisson, vg_d)
  )
  want <- stats::anova(refs[[1]], refs[[2]], test = "LRT")
  tokens <- c("nobs", "lrt_change", "p_change", "deviance_change")
  frames <- attach_nested_stats_to_frames(
    lapply(fits, vg_frame),
    lapply(fits, .as_vglm_view)
  )
  fs <- frames[[2]]$info$fit_stats
  expect_equal(fs$lrt_change, want$Deviance[2], tolerance = 1e-6)
  expect_equal(fs$p_change, want[["Pr(>Chi)"]][2], tolerance = 1e-6)
  expect_equal(fs$change_df1, 2)
  expect_equal(fs$deviance_change, want$Deviance[2], tolerance = 1e-6)
  expect_no_warning(
    table_regression(fits, nested = TRUE, show_fit_stats = tokens)
  )
  # A family without a log-likelihood is refused, another class told.
  expect_error(
    table_regression(
      list(
        vg_fit("amlpoisson", pois ~ x),
        vg_fit("amlpoisson", pois ~ x + g)
      ),
      nested = TRUE
    ),
    "`nested = TRUE` is not available for `vglm`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_warning(
    table_regression(list(fits[[1]], refs[[2]]), nested = TRUE),
    "a `vglm` fit is compared with another `vglm` fit, not with a `glm`",
    fixed = TRUE
  )
})

test_that("a fit stopped at maxit is told", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  bad <- suppressWarnings(VGAM::vglm(
    nb ~ x + g,
    VGAM::negbinomial,
    vg_d,
    maxit = 3
  ))
  expect_warning(
    tbl <- table_regression(bad),
    "Raise `maxit` in `vglm()`.",
    fixed = TRUE
  )
  expect_match(vg_note(tbl), "convergence", fixed = TRUE)
  # The rule on the coefficients, and a fit that ends at its last iteration.
  view <- .as_vglm_view(vg_fit("poissonff"))
  expect_false(.vglm_out_of_iterations(view))
  view$s4@control$maxit <- view$s4@iter
  expect_false(.vglm_out_of_iterations(view))
  view$s4@control$criterion <- "coefficients"
  view$s4@misc$history <- rbind(c(1, 1), c(1, 2))
  expect_true(.vglm_out_of_iterations(view))
})

test_that("a family without p-values leaves them empty and says so", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  expect_warning(
    tbl <- table_regression(vg_fit("laplace")),
    "The p-values of the `laplace` family are left empty.",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_true(all(is.na(broom::tidy(tbl)$p.value)))
})

# ---- vgam() ---------------------------------------------------------------

test_that("vgam() with sm.os(): the smooth terms of its summary()", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  sm.os <- VGAM::sm.os
  fit <- VGAM::vgam(
    pois ~ sm.os(x) + g,
    VGAM::poissonff,
    vg_d
  )
  s <- VGAM::summarypvgam(fit)
  tbl <- table_regression(fit)
  td <- broom::tidy(tbl)
  expect_equal(
    td$estimate[td$term == "gb"],
    s@coef3["gb", "Estimate"],
    tolerance = 1e-10
  )
  # The standard errors are those of the penalized information, the
  # posterior covariance under which mgcv names them.
  expect_match(
    vg_note(tbl),
    "Std. errors: Bayesian (posterior covariance).",
    fixed = TRUE
  )
  st <- vg_frame(fit)$info$extras$smooth_terms
  expect_equal(st$edf, unname(s@post$s.table[, "edf"]), tolerance = 1e-10)
  expect_true("sm.os(x)" %in% vg_stub(tbl))
  # No number of parameters, no information criterion, no pseudo-R2.
  gl <- broom::glance(tbl)
  expect_true(is.na(gl$AIC))
  expect_true(is.na(gl$pseudo.r.squared.mcfadden))
  expect_equal(gl$logLik, VGAM::logLik(fit), tolerance = 1e-10)
  expect_error(
    table_regression(list(vg_fit("poissonff", pois ~ g), fit), nested = TRUE),
    "`nested = TRUE` is not available for `pvgam`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, ci_method = "profile"),
    "not available for `pvgam` fits",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

# ---- Refusals -------------------------------------------------------------

test_that("the classes that inherit from vglm are refused by name", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  refused <- function(fit, what) {
    expect_error(
      table_regression(fit),
      what,
      fixed = TRUE,
      class = "spicy_unsupported_class"
    )
  }
  s <- VGAM::s
  refused(
    VGAM::vgam(pois ~ s(x) + g, VGAM::poissonff, vg_d),
    "Use `sm.os()` or `sm.ps()` in place of `s()`"
  )
  refused(
    VGAM::vgam(pois ~ s(x) + g, VGAM::poissonff, vg_d),
    "of the linear part of a `vgam()` fit with `s()` terms only, not that"
  )
  # Without a smooth term vgam() reads, prefix included: the vglm() fit.
  for (f in list(pois ~ x + g, pois ~ VGAM::sm.ps(x) + g, pois ~ VGAM::s(x))) {
    fit <- VGAM::vgam(f, VGAM::poissonff, vg_d)
    refused(fit, "it is the fit `vglm()` gives.")
    refused(fit, "without the `VGAM::` prefix, which `vgam()` does not read.")
    # At the tolerance of the iterations, whose criterion differs.
    expect_equal(
      VGAM::coef(fit),
      VGAM::coef(VGAM::vglm(f, VGAM::poissonff, vg_d)),
      tolerance = 1e-4
    )
  }
  refused(
    suppressWarnings(VGAM::rrvglm(g ~ x + norm + z, VGAM::multinomial, vg_d)),
    "Fit the full-rank model with `VGAM::vglm()`"
  )
  set.seed(4)
  tab <- as.data.frame(matrix(rpois(40, 5), 8))
  dimnames(tab) <- list(letters[1:8], LETTERS[1:5])
  refused(VGAM::rcim(tab), "`vglm(count ~ row + column, poissonff)`")
  # The classes without a light fit: the reason alone.
  reason <- function(cl) {
    fit <- methods::new(cl)
    .vglm_other_reason(fit)
  }
  ord <- reason(methods::getClass("qrrvglm", where = asNamespace("VGAM")))
  expect_match(ord[["is"]], "An ordination", fixed = TRUE)
  expect_true(is.na(ord[["do"]]))
  expect_null(.vglm_other_reason(vg_fit("poissonff")))
})

test_that("a subclass of vglm unknown to spicy is refused", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  where <- new.env()
  assign(".packageName", ".GlobalEnv", envir = where)
  cls <- methods::getClass("vglm", where = asNamespace("VGAM"))
  methods::setClass("vgOther", contains = cls, where = where)
  withr::defer(methods::removeClass("vgOther", where = where))
  fit <- methods::new(methods::getClass("vgOther", where = where))
  expect_identical(.as_vglm_view(fit), fit)
  expect_match(
    .vglm_other_reason(fit)[["is"]],
    "The class `vgOther` inherits from `vglm`",
    fixed = TRUE
  )
})

test_that("what a vglm fit has no value for is refused", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  fit <- vg_fit("cumulative", parallel = TRUE)
  for (v in c("HC3", "CR2")) {
    expect_error(
      table_regression(
        fit,
        vcov = v,
        cluster = if (v == "CR2") rep(1:100, 4)
      ),
      "This estimator corrects each residual by its leverage",
      fixed = TRUE,
      class = "spicy_unsupported_vcov",
      label = v
    )
  }
  expect_error(vg_frame(fit, vcov = "HC3"), class = "spicy_unsupported_vcov")
  expect_error(table_regression(fit, standardized = "refit"))
  expect_error(table_regression(fit, show_columns = c("b", "partial_chi2")))
  mira <- structure(
    list(call = NULL, call1 = NULL, nmis = NULL, analyses = list(fit, fit)),
    class = c("mira", "matrix")
  )
  expect_error(
    table_regression(mira),
    "`vglm` fits on imputed data are not pooled yet",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
  # `cluster` alone changes nothing, and says so.
  expect_warning(
    table_regression(fit, cluster = rep(1:100, 4)),
    "the cluster vector is ignored",
    fixed = TRUE
  )
})

test_that("the refusal without VGAM names the package", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  fit <- vg_fit("poissonff")
  local_mocked_bindings(
    .check_vgam_available = function() {
      spicy_abort("needs VGAM", class = "spicy_missing_pkg")
    }
  )
  expect_error(table_regression(fit), class = "spicy_missing_pkg")
})

# ---- In French ------------------------------------------------------------

test_that("the titles and the notes in French", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  withr::local_options(spicy.language = "fr")
  tbl <- table_regression(vg_fit("sratio", parallel = TRUE))
  expect_match(
    attr(tbl, "title"),
    "R\u00E9gression \u00E0 rapports d",
    fixed = TRUE
  )
  expect_match(
    vg_note(tbl),
    "rend les cat\u00E9gories inf\u00E9rieures plus probables",
    fixed = TRUE
  )
  tbl <- table_regression(vg_fit("uninormal"), exponentiate = TRUE)
  expect_match(
    attr(tbl, "title"),
    "Mod\u00E8le lin\u00E9aire g\u00E9n\u00E9ralis\u00E9 vectoriel",
    fixed = TRUE
  )
  expect_match(vg_note(tbl), "Famille uninormal.", fixed = TRUE)
  expect_match(vg_note(tbl), "restent sur l", fixed = TRUE)
})

test_that("a level under a linear predictor takes the French colon", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  withr::local_options(spicy.language = "fr")
  fit <- VGAM::vglm(norm ~ x + g + x:g, VGAM::uninormal(zero = NULL), vg_d)
  rows <- vg_stub(table_regression(fit))
  want <- c("g\u00a0: a (r\u00e9f.)", "g\u00a0: b", "x \u00d7 g\u00a0: b")
  expect_identical(sum(rows == want[1L]), 2L)
  expect_true(all(want %in% rows))
  # A label is shown as typed, its own colon included.
  rows <- vg_stub(table_regression(fit, labels = c(g = "Group", x = "a: b")))
  expect_true(all(c("Group\u00a0: b", "a: b \u00d7 Group\u00a0: b") %in% rows))
  # The reference level in the header and in the note.
  tbl <- table_regression(fit, reference_style = "annotation")
  expect_true(any(grepl("g\u00a0: a]", vg_stub(tbl), fixed = TRUE)))
  tbl <- table_regression(fit, reference_style = "footer")
  expect_match(vg_note(tbl), "r\u00e9f\u00e9rence : g = a.", fixed = TRUE)
})

test_that("a dirichlet fit shows no statistic of VGAM's log-likelihood", {
  skip_on_cran()
  skip_if_not_installed("VGAM")
  set.seed(1)
  d <- data.frame(x = rnorm(300), z = rnorm(300))
  shapes <- exp(cbind(1, 2 + 0.3 * d$x, 3 + 0.6 * d$x))
  g <- matrix(rgamma(900, shapes), 300)
  d$Y <- g / rowSums(g)
  # With the default criterion, the wrong log-likelihood, VGAM stops the
  # iterations early on this sample, with a warning.
  fit <- VGAM::vglm(Y ~ x, VGAM::dirichlet, d, criterion = "coefficients")
  fs <- vg_frame(fit)$info$fit_stats
  expect_identical(fs$nobs, 300L)
  expect_true(all(is.na(c(fs$log_lik, fs$aic, fs$bic))))
  # The estimates are those of the maximum likelihood.
  ll <- function(b) {
    a <- exp(cbind(1, d$x) %*% matrix(b, 2, byrow = TRUE))
    sum(lgamma(rowSums(a)) - rowSums(lgamma(a)) + rowSums((a - 1) * log(d$Y)))
  }
  b <- VGAM::coef(fit)
  slope <- vapply(
    seq_along(b),
    function(j) {
      h <- replace(numeric(length(b)), j, 1e-4)
      (ll(b + h) - ll(b - h)) / 2e-4
    },
    numeric(1)
  )
  expect_length(slope, 6L)
  expect_true(all(abs(slope) < 1e-2))
  expect_error(
    table_regression(fit, show_fit_stats = c("nobs", "aic")),
    "Token `\"aic\"` in `show_fit_stats` has no value",
    fixed = TRUE
  )
  expect_error(
    table_regression(fit, ci_method = "profile"),
    "VGAM has no usable log-likelihood for its family.",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
  larger <- VGAM::vglm(
    Y ~ x + z,
    VGAM::dirichlet,
    d,
    criterion = "coefficients"
  )
  err <- expect_error(
    table_regression(list(fit, larger), nested = TRUE),
    "`nested = TRUE` is not available for `vglm` fits of the `dirichlet` family.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_match(
    conditionMessage(err),
    "VGAM has no usable log-likelihood for this family.",
    fixed = TRUE
  )
  expect_no_match(conditionMessage(err), "this class", fixed = TRUE)
})

# ---- The note on references and on the intercepts --------------------------

.vg_note_data <- function() {
  set.seed(6)
  d <- data.frame(x = rnorm(300), g = factor(rep(c("a", "b", "c"), 100)))
  z <- d$x + rlogis(300)
  d$cat <- cut(z, c(-Inf, -1, 1, Inf), c("lo", "mid", "hi"))
  d$ord <- factor(d$cat, ordered = TRUE)
  d$num <- z
  d
}

vg_said <- function(...) {
  gsub("\u00a0", " ", attr(table_regression(...), "note"))
}

test_that("the note gives the reference of a factor once per vglm fit", {
  skip_on_cran()
  skip_if_not_installed("VGAM")
  d <- .vg_note_data()
  part <- VGAM::vglm(
    cat ~ x + g,
    VGAM::multinomial(parallel = TRUE ~ x - 1, refLevel = 1),
    data = d
  )
  said <- function(...) vg_said(..., reference_style = "footer")
  expect_match(said(part), "Reference categories: g = a.", fixed = TRUE)
  expect_match(
    said(part, labels = c(g = "Group", ga = "Alpha")),
    "Reference categories: Group = Alpha.",
    fixed = TRUE
  )
  norm <- VGAM::vglm(num ~ x + g, VGAM::uninormal(zero = NULL), data = d)
  expect_match(said(norm), "Reference categories: g = a.", fixed = TRUE)
  # A factor of a component stays named with it: the component is a model of
  # its own.
  skip_if_not_installed("glmmTMB")
  disp <- glmmTMB::glmmTMB(num ~ x + g, dispformula = ~g, data = d)
  expect_match(said(disp), "Dispersion", fixed = TRUE)
})

test_that("the note says when the intercepts are the opposite of cut-points", {
  skip_on_cran()
  skip_if_not_installed("VGAM")
  d <- .vg_note_data()
  up <- VGAM::vglm(
    ord ~ x,
    VGAM::cumulative(parallel = TRUE, reverse = TRUE),
    data = d
  )
  down <- VGAM::vglm(ord ~ x, VGAM::cumulative(parallel = TRUE), data = d)
  po <- MASS::polr(ord ~ x, data = d, Hess = TRUE)
  # VGAM and MASS maximise the same likelihood, to their own tolerance.
  cut <- function(fit) {
    td <- broom::tidy(table_regression(fit))
    out <- td$estimate[match(c("lo|mid", "mid|hi"), td$term)]
    expect_false(anyNA(out))
    out
  }
  expect_equal(cut(up), -unname(po$zeta), tolerance = 1e-3)
  expect_equal(cut(down), unname(po$zeta), tolerance = 1e-3)

  plain <- "latent-scale category cut-points"
  opposite <- paste0("Thresholds: ", plain, ", with the opposite sign")
  expect_match(vg_said(up), paste0(opposite, "."), fixed = TRUE)
  expect_match(
    vg_said(VGAM::vglm(ord ~ x, VGAM::propodds, data = d)),
    paste0(opposite, "."),
    fixed = TRUE
  )
  expect_match(
    vg_said(down),
    paste0("Thresholds: ", plain, "."),
    fixed = TRUE
  )
  expect_match(
    vg_said(up, exponentiate = TRUE),
    paste0(opposite, " (log-odds scale, not exponentiated)."),
    fixed = TRUE
  )
  # One gloss for the models that share it, else one per model.
  same <- vg_said(list(down, po))
  expect_match(same, paste0("Thresholds: ", plain, "."), fixed = TRUE)
  expect_no_match(same, "thresholds: ", fixed = TRUE)
  two <- vg_said(list(up, po))
  expect_match(
    two,
    paste0(
      "Model 1: thresholds: ",
      plain,
      ", with the opposite sign. Model 2: thresholds: ",
      plain,
      "."
    ),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    vg_said(up),
    "sur l'\u00e9chelle latente, de signe oppos\u00e9.",
    fixed = TRUE
  )
})

test_that("the gloss of the thresholds names the scale of the link", {
  skip_on_cran()
  frame <- function(link) {
    list(
      info = list(
        family = list(link = link),
        extras = list(exp_applied = TRUE)
      )
    )
  }
  scale <- function(...) {
    out <- spicy:::.thresholds_gloss(
      "note_thresholds_rows_gloss",
      lapply(c(...), frame)
    )
    sub("^.*\\((.*), not exponentiated\\)\\.$", "\\1", out)
  }
  expect_identical(scale("logit"), "log-odds scale")
  expect_identical(scale("cloglog"), "log-cumulative-hazard scale")
  expect_identical(scale("logit", "cloglog"), "link scale")
})

test_that("the thresholds in the note say when they are no cut-points", {
  skip_on_cran()
  skip_if_not_installed("VGAM")
  d <- .vg_note_data()
  fit <- function(fam) VGAM::vglm(ord ~ x, fam, data = d)
  up <- fit(VGAM::cumulative(parallel = TRUE, reverse = TRUE))
  down <- fit(VGAM::cumulative(parallel = TRUE))
  said <- function(...) vg_said(..., show_thresholds = FALSE)
  plain <- "latent-scale category cut-points, with the opposite sign"
  expect_match(
    said(up),
    paste0("Thresholds: lo\\|mid = [^:]*[0-9]\\. Thresholds: ", plain, "\\.")
  )
  expect_match(
    said(up, exponentiate = TRUE),
    paste0(plain, " (log-odds scale, not exponentiated)."),
    fixed = TRUE
  )
  expect_no_match(said(down), "opposite", fixed = TRUE)
  expect_match(
    said(fit(VGAM::sratio(parallel = TRUE))),
    "Thresholds: the intercepts, one per pair of adjacent categories.",
    fixed = TRUE
  )
  # Several models: each sentence names its model.
  two <- said(list(up, down))
  expect_match(two, paste0("Model 1: thresholds: ", plain, "."), fixed = TRUE)
  expect_match(two, "Model 2: thresholds: lo|mid = ", fixed = TRUE)
  expect_no_match(two, paste0("Model 2: thresholds: ", plain), fixed = TRUE)
})

# ---- The offset of a model with several linear predictors --------------------

vo_data <- function(n = 300L) {
  set.seed(3)
  d <- data.frame(x = rnorm(n), o = runif(n, -0.5, 0.5), w = 1:3)
  lin <- 0.3 * d$x + d$o
  d$nb <- rnbinom(n, size = 2, mu = exp(0.5 + lin))
  d$s <- rbinom(n, 5, plogis(lin))
  d$f <- 5 - d$s
  d$ord <- cut(
    lin + rlogis(n),
    c(-Inf, -0.5, 0.8, Inf),
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  d$nom <- factor(d$ord, ordered = FALSE)
  d
}
vo_d <- vo_data()

# The note on one line, its no-break spaces as spaces.
vo_note <- function(fit, ...) {
  tbl <- table_regression(fit, ...)
  gsub("[\u00a0\u202f\n]", " ", paste(attr(tbl, "note"), collapse = " "))
}

test_that("a vector offset enters every linear predictor of a fit", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  skip_if_not_installed("MASS")
  ctrl <- VGAM::vglm.control(epsilon = 1e-10)
  vec <- VGAM::vglm(nb ~ x, VGAM::negbinomial, vo_d, offset = o, control = ctrl)
  ll <- function(fit, on) {
    b <- VGAM::coef(fit)
    sum(dnbinom(
      vo_d$nb,
      size = exp(b[2L] + on * vo_d$o),
      mu = exp(b[1L] + b[3L] * vo_d$x + vo_d$o),
      log = TRUE
    ))
  }
  expect_equal(ll(vec, 1), as.numeric(VGAM::logLik(vec)), tolerance = 1e-8)
  # The model of glm.nb(): a second column of 0.
  mat <- VGAM::vglm(
    nb ~ x,
    VGAM::negbinomial,
    vo_d,
    offset = cbind(o, 0),
    control = ctrl
  )
  expect_equal(ll(mat, 0), as.numeric(VGAM::logLik(mat)), tolerance = 1e-8)
  ref <- MASS::glm.nb(nb ~ x + offset(o), vo_d)
  expect_equal(
    as.numeric(VGAM::logLik(mat)),
    as.numeric(stats::logLik(ref)),
    tolerance = 1e-6
  )
  expect_match(
    vo_note(vec),
    paste(
      "Offset: o, in the linear predictors loglink(mu) and loglink(size).",
      "The value of \u03b8 (dispersion) is for an offset of 0. Std."
    ),
    fixed = TRUE
  )
  expect_match(
    vo_note(mat),
    "Offset: cbind(o, 0), in the linear predictor loglink(mu). Std.",
    fixed = TRUE
  )
  # The value of the row, and the sentence only when the row is shown.
  gl <- broom::glance(table_regression(
    vec,
    show_fit_stats = c("nobs", "theta", "alpha")
  ))
  expect_equal(gl$theta, exp(VGAM::coef(vec)[[2L]]))
  expect_match(
    vo_note(vec, show_fit_stats = c("theta", "alpha")),
    "The value of \u03b8 (dispersion) and \u03b1 (= 1/\u03b8) is for an offset of 0.",
    fixed = TRUE
  )
  expect_no_match(
    vo_note(vec, show_fit_stats = "nobs"),
    "The value of",
    fixed = TRUE
  )
  # Several models: each sentence names its own.
  note <- vo_note(list(a = vec, b = mat, c = ref))
  expect_match(note, "a: offset: o, in the linear predictors", fixed = TRUE)
  expect_match(note, "c: offset: o. a: the value of \u03b8", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(
    vo_note(vec),
    paste(
      "D\u00e9calage (offset) : o, dans les pr\u00e9dicteurs lin\u00e9aires",
      "loglink(mu) et loglink(size). La valeur de \u03b8 (dispersion) est",
      "donn\u00e9e pour un d\u00e9calage (offset) de 0."
    ),
    fixed = TRUE
  )
  expect_match(
    vo_note(mat),
    "dans le pr\u00e9dicteur lin\u00e9aire loglink(mu).",
    fixed = TRUE
  )
})

test_that("the predictors are named by what the fit holds, family by family", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  part <- function(...) {
    cl <- match.call()
    cl[[1L]] <- quote(VGAM::vglm)
    cl$data <- quote(vo_d)
    note <- vo_note(suppressWarnings(eval(cl, parent.frame())))
    regmatches(note, regexpr("Offset.*?[.](?= )", note, perl = TRUE))
  }
  both <- function(a, b) {
    sprintf("Offset: o, in the linear predictors %s and %s.", a, b)
  }
  expect_identical(
    part(nb ~ x, VGAM::uninormal, offset = o),
    both("mean", "loglink(sd)")
  )
  expect_identical(
    part(nb ~ x + offset(o), VGAM::zipoisson),
    both("logitlink(pstr0)", "loglink(lambda)")
  )
  # The second predictor alone.
  expect_identical(
    part(nb ~ x, VGAM::zipoisson, offset = cbind(0 * o, o)),
    "Offset: cbind(0 * o, o), in the linear predictor loglink(lambda)."
  )
  # The categories of one outcome, which all receive it: as polr() has it.
  for (par in c(TRUE, FALSE)) {
    fam <- VGAM::cumulative(parallel = par)
    expect_identical(part(ord ~ x, fam, offset = o), "Offset: o.")
  }
  expect_identical(part(nom ~ x, VGAM::multinomial, offset = o), "Offset: o.")
  expect_identical(
    part(ord ~ x, VGAM::cumulative, offset = cbind(o, 0)),
    "Offset: cbind(o, 0), in the linear predictor logitlink(P[Y<=1])."
  )
  # One predictor; an offset of 0; none.
  expect_identical(part(nb ~ x, VGAM::poissonff, offset = o), "Offset: o.")
  expect_identical(
    part(nb ~ x, VGAM::negbinomial, offset = 0 * o),
    "Offset: 0 * o."
  )
  expect_length(part(nb ~ x, VGAM::negbinomial), 0L)
  # The values in the call: no expression to name.
  fit <- do.call(
    VGAM::vglm,
    list(nb ~ x, VGAM::negbinomial, vo_d, offset = vo_d$o)
  )
  said <- paste(
    "Fit with an offset in the linear predictors loglink(mu) and",
    "loglink(size)."
  )
  expect_match(vo_note(fit), said, fixed = TRUE)
  withr::with_options(
    list(spicy.language = "fr"),
    expect_match(
      vo_note(fit),
      "Ajustement avec d\u00e9calage (offset) dans les pr\u00e9dicteurs",
      fixed = TRUE
    )
  )
  # A table of outcomes, model by model.
  tbl <- table_regression_outcomes(
    outcomes = list(
      a = VGAM::vglm(s ~ x, VGAM::poissonff, vo_d, offset = o),
      b = VGAM::vglm(nb ~ x, VGAM::negbinomial, vo_d, offset = o)
    ),
    exposure = "x"
  )
  expect_match(
    paste(attr(tbl, "note"), collapse = " "),
    "b: offset: o, in the linear predictors loglink(mu)",
    fixed = TRUE
  )
})

# ---- The null model of McFadden's R-squared ----------------------------------

vo_r2 <- function(fit) {
  gl <- broom::glance(table_regression(
    fit,
    show_fit_stats = c("nobs", "pseudo_r2_mcfadden")
  ))
  gl$pseudo.r.squared.mcfadden
}
vo_ratio <- function(fit, null) {
  1 - as.numeric(VGAM::logLik(fit)) / as.numeric(VGAM::logLik(null))
}

test_that("McFadden's R-squared with an offset in several predictors", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  cases <- list(
    list(nb ~ x, nb ~ 1, VGAM::negbinomial()),
    list(ord ~ x, ord ~ 1, VGAM::cumulative(parallel = TRUE)),
    list(nom ~ x, nom ~ 1, VGAM::multinomial())
  )
  for (k in cases) {
    fit <- VGAM::vglm(k[[1L]], k[[3L]], vo_d, offset = o)
    null <- VGAM::vglm(k[[2L]], k[[3L]], vo_d, offset = o)
    expect_equal(vo_r2(fit), vo_ratio(fit, null), tolerance = 1e-8)
  }
})

test_that("McFadden's R-squared of grouped outcomes with weights", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  # A grouped binomial has the R-squared of its trials, as a glm().
  bin <- VGAM::vglm(cbind(s, f) ~ x, VGAM::binomialff(), vo_d, weights = w)
  ref <- stats::glm(cbind(s, f) ~ x, stats::binomial(), vo_d, weights = w)
  want <- vo_r2(ref)
  expect_gt(want, 0)
  expect_equal(vo_r2(bin), want, tolerance = 1e-6)
  # A beta-binomial too: the likelihood of a sequence of trials.
  fits <- lapply(list(cbind(s, f) ~ x, cbind(s, f) ~ 1), function(f) {
    suppressWarnings(VGAM::vglm(f, VGAM::betabinomial(), vo_d, weights = w))
  })
  ll <- vapply(
    fits,
    function(fit) {
      p <- fit@fitted.values[, 1L]
      k <- exp(-fit@coefficients[["(Intercept):2"]])
      sum(
        vo_d$w *
          (lbeta(vo_d$s + p * k, vo_d$f + (1 - p) * k) -
            lbeta(p * k, (1 - p) * k))
      )
    },
    numeric(1)
  )
  expect_equal(vo_r2(fits[[1L]]), 1 - ll[[1L]] / ll[[2L]], tolerance = 1e-6)
})

test_that("the pseudo-R-squared of a grouped outcome are those of its units", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  set.seed(8)
  d <- data.frame(x = rep(0:4, each = 40L))
  d$y <- ordered(
    1L +
      (stats::rlogis(200L) + 0.5 * d$x > 0) +
      (stats::rlogis(200L) + 0.4 * d$x > 2)
  )
  d$u <- factor(d$y, ordered = FALSE)
  d$b <- as.integer(d$y != "1")
  long <- as.data.frame(cbind(x = 0:4, unclass(table(d$x, d$y))))
  names(long)[-1L] <- c("a", "b", "c")
  r2 <- function(fit) {
    tokens <- c("pseudo_r2_mcfadden", "pseudo_r2_nagelkerke")
    lo <- table_regression(fit, show_fit_stats = tokens, output = "data.frame")
    fr <- as_regression_frame(fit, model_id = "M1")$info$fit_stats
    expect_true(all(tokens %in% lo$variable))
    c(fr$pseudo_r2_mcfadden, fr$pseudo_r2_nagelkerke)
  }
  fams <- list(
    VGAM::cumulative(parallel = TRUE),
    VGAM::acat(parallel = TRUE),
    VGAM::multinomial()
  )
  for (i in 1:3) {
    fam <- fams[[i]]
    f <- if (i == 3L) u ~ x else y ~ x
    rows <- r2(VGAM::vglm(f, fam, d))
    expect_true(all(rows > 0.01))
    grouped <- VGAM::vglm(cbind(a, b, c) ~ x, fam, long)
    expect_equal(r2(grouped), rows, tolerance = 1e-6)
    # With weights, each row as many times.
    twice <- VGAM::vglm(cbind(a, b, c) ~ x, fam, long, weights = 1:5)
    many <- VGAM::vglm(f, fam, d[rep(seq_len(200L), 1L + d$x), ])
    expect_equal(r2(twice), r2(many), tolerance = 1e-6)
  }
  # The refits of the profile intervals read the same counts.
  ci <- function(fit) {
    td <- broom::tidy(table_regression(fit, ci_method = "profile"))
    td <- td[td$term == "x", ]
    c(td$conf.low, td$conf.high)
  }
  fam <- VGAM::cumulative(parallel = TRUE)
  rows <- ci(VGAM::vglm(y ~ x, fam, d))
  expect_length(rows, 2L)
  grouped <- VGAM::vglm(cbind(a, b, c) ~ x, fam, long)
  expect_equal(ci(grouped), rows, tolerance = 1e-3)
  rows <- r2(VGAM::vglm(b ~ x, VGAM::binomialff, d))
  expect_equal(
    rows,
    r2(stats::glm(b ~ x, stats::binomial(), d)),
    tolerance = 1e-6
  )
  grouped <- VGAM::vglm(cbind(b + c, a) ~ x, VGAM::binomialff, long)
  expect_equal(r2(grouped), rows, tolerance = 1e-6)
})

test_that("a fit without its response takes McFadden's R-squared in its data", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  d <- vo_d
  d$x[c(4L, 9L)] <- NA
  cases <- list(
    list(nb ~ x + offset(o), VGAM::negbinomial()),
    list(cbind(s, f) ~ x, VGAM::binomialff()),
    list(ord ~ x, VGAM::cumulative(parallel = TRUE)),
    list(nom ~ x, VGAM::multinomial())
  )
  for (k in cases) {
    kept <- VGAM::vglm(k[[1L]], k[[2L]], d, weights = w, subset = o > -0.4)
    lean <- VGAM::vglm(
      k[[1L]],
      k[[2L]],
      d,
      weights = w,
      subset = o > -0.4,
      y.arg = FALSE
    )
    expect_length(lean@y, 0L)
    expect_equal(vo_r2(lean), vo_r2(kept), tolerance = 1e-8)
  }
  # Without weights.
  lean <- VGAM::vglm(nb ~ x, VGAM::poissonff, d, y.arg = FALSE)
  kept <- VGAM::vglm(nb ~ x, VGAM::poissonff, d)
  expect_equal(vo_r2(lean), vo_r2(kept), tolerance = 1e-8)
  row <- "pseudo_r2_mcfadden"
  shown <- function() {
    table_regression(lean, output = "data.frame")$variable
  }
  expect_true(row %in% shown())
  # The outcome has changed since, then the data are gone: as any default
  # statistic without a value, the row is left out, and refused by name.
  d$nb <- rev(d$nb)
  expect_false(row %in% shown())
  expect_error(vo_r2(lean), "has no value", class = "spicy_invalid_input")
  d <- NULL
  expect_false(row %in% shown())
})
