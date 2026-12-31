# mclogit::mblogit() without random effects (decision of 2026-12-18,
# point 9; dev/decisions/2026-12-18-mblogit-mlogit-pondere.md). The model
# is the baseline-category logit of nnet::multinom(): every number of its
# table is checked against the same model fitted by nnet (an optimizer:
# coefficients to 1e-6, inference to 1e-3), against values computed by
# hand, or against the same fit on cleaned data. Real data: carData::Womenlf
# (3 categories, a factor predictor) and MASS::housing (counts as weights,
# or as a matrix response).

.mb_women <- function(formula = partic ~ hincome + children + region, ...) {
  skip_on_cran()
  skip_if_not_installed("mclogit")
  skip_if_not_installed("carData")
  data("Womenlf", package = "carData", envir = environment())
  do.call(
    mclogit::mblogit,
    list(formula, data = Womenlf, trace = FALSE, ...)
  )
}

.mn_women <- function(formula = partic ~ hincome + children + region) {
  skip_if_not_installed("nnet")
  data("Womenlf", package = "carData", envir = environment())
  do.call(
    nnet::multinom,
    list(
      formula,
      data = Womenlf,
      trace = FALSE,
      reltol = 1e-12,
      maxit = 1000
    )
  )
}

.mb_frame_cols <- c(
  "term",
  "parent_var",
  "label",
  "is_ref",
  "estimate_type",
  "outcome_level",
  "is_intercept"
)

test_that("an mblogit table is the multinom table of the same model", {
  skip_on_cran()
  f1 <- .mb_women()
  m1 <- .mn_women()
  fr <- as_regression_frame(f1)
  fm <- as_regression_frame(m1)
  expect_identical(
    as.list(fr$coefs[.mb_frame_cols]),
    as.list(fm$coefs[.mb_frame_cols])
  )
  # Two optimizers: estimates 6.2e-7 apart at most (relative, Windows),
  # inference columns 6.1e-7.
  expect_equal(fr$coefs$estimate, fm$coefs$estimate, tolerance = 1e-4)
  for (col in c("std_error", "statistic", "p_value", "ci_lower", "ci_upper")) {
    expect_equal(fr$coefs[[col]], fm$coefs[[col]], tolerance = 1e-3)
  }
  expect_identical(fr$info$extras$reference_outcome, "fulltime")
  expect_identical(fr$info$extras$title_prefix, fm$info$extras$title_prefix)
  # The fit statistics. Pinned: mblogit and nnet agree on the
  # log-likelihood (-207.732796084; intercept-only fit -250.246280399), and
  # the pseudo-R-squared by hand: McFadden 1 - ll / ll0, Nagelkerke
  # (1 - exp(2 (ll0 - ll) / n)) / (1 - exp(2 ll0 / n)), n = 263.
  fs <- fr$info$fit_stats
  expect_identical(fs$nobs, 263L)
  expect_equal(fs$log_lik, -207.732796084, tolerance = 1e-6)
  expect_equal(fs$pseudo_r2_mcfadden, 0.169886578323, tolerance = 1e-6)
  expect_equal(fs$pseudo_r2_nagelkerke, 0.324652450232, tolerance = 1e-6)
  for (s in c("aic", "bic", "deviance", "log_lik")) {
    expect_equal(fs[[s]], fm$info$fit_stats[[s]], tolerance = 1e-6)
  }
  expect_equal(fs$aic, stats::AIC(f1), tolerance = 1e-10)
  # The pinned coefficient and standard error of mblogit's own summary().
  b <- fr$coefs[fr$coefs$term == "parttime: childrenpresent", ]
  expect_equal(b$estimate, 2.84400754813, tolerance = 1e-6)
  expect_equal(b$std_error, 0.5476683729011, tolerance = 1e-3)
})

test_that("the categories are columns, as for multinom", {
  skip_on_cran()
  f1 <- .mb_women()
  m1 <- .mn_women()
  tb <- table_regression(f1)
  tm <- table_regression(m1)
  expect_identical(names(tb), names(tm))
  expect_identical(tb$Variable, tm$Variable)
  expect_true(all(c("not.work: B", "parttime: B") %in% names(tb)))
  # n, McFadden's R-squared and the AIC by default, as for multinom.
  expect_true(all(c("n", "R\u00B2 (McFadden)", "AIC") %in% tb$Variable))
  note <- attr(tb, "note")
  expect_match(note, "Reference outcome: fulltime.", fixed = TRUE)
  expect_match(note, "Multinomial logistic regression.", fixed = TRUE)
})

test_that("counts as weights or as a matrix give the multinom table", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("mclogit")
  skip_if_not_installed("nnet")
  h <- MASS::housing
  fw <- mclogit::mblogit(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = h,
    trace = FALSE
  )
  mw <- nnet::multinom(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = h,
    trace = FALSE,
    reltol = 1e-12,
    maxit = 1000
  )
  fr <- as_regression_frame(fw)
  fm <- as_regression_frame(mw)
  # Two optimizers: estimates 8.9e-7 apart at most (relative), standard
  # errors 8.7e-9, fit statistics 5e-15.
  expect_equal(fr$coefs$estimate, fm$coefs$estimate, tolerance = 1e-4)
  expect_equal(fr$coefs$std_error, fm$coefs$std_error, tolerance = 1e-3)
  stats_all <- c(
    "pseudo_r2_mcfadden",
    "pseudo_r2_nagelkerke",
    "aic",
    "bic",
    "deviance",
    "log_lik"
  )
  for (s in stats_all) {
    expect_equal(
      fr$info$fit_stats[[s]],
      fm$info$fit_stats[[s]],
      tolerance = 1e-6
    )
  }
  # n counts the rows, as for multinom; McFadden by hand from mblogit's
  # log-likelihoods: 1 - (-1735.04193317) / (-1824.43881052).
  expect_identical(fr$info$fit_stats$nobs, 72L)
  expect_equal(
    fr$info$fit_stats$pseudo_r2_mcfadden,
    0.0489996577779,
    tolerance = 1e-6
  )
  # The same counts as a matrix response: one row per covariate pattern.
  # mclogit's AIC() of such a fit is taken on the deviance against the
  # saturated model; the table keeps -2 logLik + 2k, as for the factor fit.
  hw <- stats::reshape(
    h,
    idvar = c("Infl", "Type", "Cont"),
    timevar = "Sat",
    direction = "wide"
  )
  fm2 <- suppressWarnings(mclogit::mblogit(
    cbind(Freq.Low, Freq.Medium, Freq.High) ~ Infl + Type + Cont,
    data = hw,
    trace = FALSE
  ))
  fr2 <- as_regression_frame(fm2)
  # Two fits of the same model: estimates 7.5e-8 apart (relative).
  expect_equal(fr2$coefs$estimate, fr$coefs$estimate, tolerance = 1e-5)
  for (s in stats_all) {
    expect_equal(
      fr2$info$fit_stats[[s]],
      fr$info$fit_stats[[s]],
      tolerance = 1e-6
    )
  }
  expect_identical(fr2$info$fit_stats$nobs, 24L)
  expect_identical(fr2$info$extras$reference_outcome, "Freq.Low")
  # 66.66 against 3498.08.
  expect_gt(abs(stats::AIC(fm2) - fr2$info$fit_stats$aic), 1000)
})

test_that("the AME of an mblogit fit are those of multinom", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  f1 <- .mb_women(partic ~ hincome + children)
  m1 <- .mn_women(partic ~ hincome + children)
  fr <- as_regression_frame(f1, show_columns = c("b", "ame"))
  fm <- as_regression_frame(m1, show_columns = c("b", "ame"))
  a <- fr$coefs[fr$coefs$estimate_type == "ame", ]
  am <- fm$coefs[fm$coefs$estimate_type == "ame", ]
  expect_gt(nrow(a), 0L)
  expect_identical(
    as.list(a[c("term", "outcome_level")]),
    as.list(am[c("term", "outcome_level")])
  )
  # The estimates against the nnet fit (an independent implementation):
  # 1.4e-6 apart at most (relative; 1.4e-7 absolute).
  expect_equal(a$estimate, am$estimate, tolerance = 1e-4)
  ms <- marginaleffects::avg_slopes(m1, type = "probs")
  hit <- ms$term == "hincome" & ms$group == "fulltime"
  expect_equal(
    a$estimate[a$term == "fulltime: hincome"],
    ms$estimate[hit],
    tolerance = 1e-4
  )
  # The standard errors come from a numerical Jacobian: compared with the
  # same call made here, never with a value written on one platform.
  data("Womenlf", package = "carData", envir = environment())
  me <- marginaleffects::avg_slopes(
    marginaleffects::set_modeldata(f1, Womenlf),
    newdata = Womenlf
  )
  # A factor contrast is named by its level, as the coefficient rows are.
  lev <- ifelse(me$term == "children", "childrenpresent", me$term)
  key <- paste0(me$group, ": ", lev)
  i <- match(key, a$term)
  expect_false(anyNA(i))
  expect_equal(a$estimate[i], me$estimate, tolerance = 1e-8)
  expect_equal(a$std_error[i], me$std.error, tolerance = 1e-8)
})

test_that("the AME of a matrix of counts is averaged over the observations", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mclogit")
  skip_if_not_installed("nnet")
  # Groups of 1 to 60 observations.
  withr::local_seed(1)
  d <- data.frame(x = rnorm(40), n = rep(c(1, 5, 20, 60), 10))
  p <- exp(cbind(A = 0, B = 0.8 * d$x, C = -0.4 * d$x - 0.5))
  d$Y <- t(vapply(
    seq_len(40),
    function(i) stats::rmultinom(1, d$n[i], p[i, ])[, 1L],
    c(A = 0, B = 0, C = 0)
  ))
  mn <- nnet::multinom(Y ~ x, d, trace = FALSE, reltol = 1e-12, maxit = 1000)
  ame <- function(fit) {
    rows <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs
    rows <- rows[rows$estimate_type == "ame", ]
    rows[match(c("A", "B", "C"), rows$outcome_level), ]
  }
  got <- ame(mclogit::mblogit(Y ~ x, data = d, trace = FALSE))
  want <- ame(mn)
  expect_equal(got$estimate, want$estimate, tolerance = 1e-4)
  expect_equal(got$std_error, want$std_error, tolerance = 1e-3)
  # The slope of each probability at each row, p (b - sum p b), by hand.
  b <- c(0, stats::coef(mn)[, "x"])
  P <- stats::fitted(mn)
  slope <- P * (rep(b, each = 40) - drop(P %*% b))
  by_hand <- colSums(d$n * slope) / sum(d$n)
  expect_equal(got$estimate, unname(by_hand), tolerance = 1e-4)
  expect_gt(max(abs(colMeans(slope) / by_hand - 1)), 0.01)
})

# mblogit inherits "lm": every argument goes through the orchestrator,
# whose lm branches must leave it to the multinom path. Each argument that
# multinom accepts gives the multinom table; each it refuses is refused
# with the same class. Two optimizers and a numerical Jacobian for the AME:
# estimates 1.3e-6 apart at most (relative), standard errors, statistics
# and intervals 2.8e-4, p-values 4.5e-4 (Windows).
test_that("every argument gives the multinom table or the multinom refusal", {
  skip_on_cran()
  skip_if_not_installed("broom")
  f1 <- .mb_women()
  m1 <- .mn_women()
  f0 <- .mb_women(partic ~ hincome)
  m0 <- .mn_women(partic ~ hincome)
  # No call below raises a warning, for either class (measured
  # 2026-12-19). Warnings are not muffled: their classes are recorded,
  # R's deprecation warnings left out, and compared with multinom's.
  run <- function(fit, args) {
    cls <- character()
    value <- tryCatch(
      withCallingHandlers(
        do.call(table_regression, c(list(fit), args)),
        warning = function(w) {
          if (!inherits(w, "deprecatedWarning")) {
            cls <<- c(cls, class(w)[1L])
          }
        }
      ),
      error = function(e) e
    )
    list(value = value, warnings = cls)
  }
  ok <- list(
    list(),
    list(ci_level = 0.9, show_columns = c("b", "ci", "p")),
    list(exponentiate = TRUE),
    list(show_columns = c("b", "ame")),
    list(show_columns = "all_ame"),
    list(df = 50),
    list(p_adjust = "holm"),
    list(keep = "hincome"),
    list(show_intercept = FALSE),
    list(reference_style = "none"),
    list(stars = TRUE),
    list(layout = "stacked"),
    list(
      show_fit_stats = c(
        "nobs",
        "log_lik",
        "aic",
        "aicc",
        "bic",
        "deviance",
        "pseudo_r2_mcfadden",
        "pseudo_r2_nagelkerke"
      )
    )
  )
  pairs <- c(
    lapply(ok, function(a) list(args = a, b = f1, m = m1)),
    list(
      list(args = list(), b = list(f0, f1), m = list(m0, m1)),
      list(
        args = list(
          nested = TRUE,
          show_fit_stats = c("nobs", "lrt_change", "p_change", "aic_change")
        ),
        b = list(f0, f1),
        m = list(m0, m1)
      ),
      list(args = list(), b = list(m0, f1), m = list(m0, m1))
    )
  )
  for (pr in pairs) {
    rb <- run(pr$b, pr$args)
    rn <- run(pr$m, pr$args)
    tb <- rb$value
    tm <- rn$value
    lab <- paste(deparse(pr$args), collapse = "")
    expect_identical(rb$warnings, rn$warnings, label = lab)
    expect_s3_class(tb, "spicy_table")
    expect_s3_class(tm, "spicy_table")
    db <- broom::tidy(tb)
    dm <- broom::tidy(tm)
    expect_identical(db$term, dm$term, label = lab)
    expect_identical(db$estimate_type, dm$estimate_type, label = lab)
    expect_equal(db$estimate, dm$estimate, tolerance = 1e-4, label = lab)
    for (col in c("std.error", "statistic", "conf.low", "conf.high")) {
      expect_equal(db[[col]], dm[[col]], tolerance = 1e-2, label = lab)
    }
    expect_equal(db$p.value, dm$p.value, tolerance = 5e-2, label = lab)
    expect_identical(attr(tb, "note"), attr(tm, "note"), label = lab)
  }
  refused <- list(
    list(standardized = "refit"),
    list(standardized = "basic"),
    list(standardized = "pseudo"),
    list(vcov = "HC1"),
    list(vcov = "HC3"),
    list(vcov = "bootstrap"),
    list(vcov = "jackknife"),
    list(ci_method = "profile"),
    list(show_columns = c("b", "partial_chi2")),
    list(show_columns = c("b", "partial_f")),
    list(show_columns = c("b", "partial_eta2")),
    list(show_columns = c("b", "r2")),
    list(show_columns = c("b", "adj_r2")),
    list(show_columns = c("b", "n_events")),
    list(show_fit_stats = "r2"),
    list(show_fit_stats = "sigma"),
    list(show_fit_stats = "pseudo_r2_tjur"),
    list(show_fit_stats = "r2_deviance"),
    list(show_fit_stats = "f_change")
  )
  for (a in refused) {
    rb <- run(f1, a)
    rn <- run(m1, a)
    eb <- rb$value
    em <- rn$value
    lab <- paste(deparse(a), collapse = "")
    expect_identical(rb$warnings, rn$warnings, label = lab)
    expect_s3_class(em, "spicy_error")
    expect_identical(class(eb), class(em), label = lab)
  }
  # inline() reads the table as it reads that of multinom.
  expect_identical(
    tryCatch(inline(table_regression(f1), "hincome"), error = conditionMessage),
    tryCatch(inline(table_regression(m1), "hincome"), error = conditionMessage)
  )
})

# The scores of the fit against those of the log-likelihood of `Y` (a matrix
# of weighted counts) written here, and HC0, CR0 and CR1 with vcov(fit) as
# bread.
.mb_expect_robust <- function(fit, Y, X, id, offset = 0) {
  b <- coef(fit)
  key <- do.call(rbind, strsplit(names(b), "~", fixed = TRUE))
  at <- match(key[, 1L], colnames(Y))
  ll <- function(t) {
    eta <- matrix(0, nrow(Y), ncol(Y)) + offset
    for (j in seq_along(t)) {
      eta[, at[j]] <- eta[, at[j]] + t[j] * X[, key[j, 2L]]
    }
    rowSums(Y * (eta - log(rowSums(exp(eta)))))
  }
  J <- numDeriv::jacobian(ll, unname(b))
  ef <- .mblogit_estfun(fit)
  expect_identical(colnames(ef), names(b))
  expect_lt(max(abs(colSums(ef))), 1e-6)
  expect_lt(max(abs(unname(ef) - J)), 1e-3)
  D <- vcov(fit)
  se <- function(M) unname(sqrt(diag(as.matrix(M))))
  hc <- compute_model_vcov(fit, "HC0")
  expect_identical(rownames(hc), names(b))
  expect_lt(max(abs(se(hc) / se(D %*% crossprod(J) %*% D) - 1)), 1e-3)
  g <- length(unique(id[rowSums(Y) > 0]))
  ref <- D %*% crossprod(rowsum(J, id)) %*% D
  cr <- compute_model_vcov(fit, "CR0", id)
  expect_identical(rownames(cr), names(b))
  expect_lt(max(abs(se(cr) / se(ref) - 1)), 1e-3)
  expect_equal(
    compute_model_vcov(fit, "CR1", id),
    cr * g / (g - 1),
    tolerance = 1e-12
  )
}

.mb_sim <- function(n = 240L) {
  withr::with_seed(5L, {
    d <- data.frame(
      x = stats::rnorm(n),
      g = factor(sample(c("a", "b"), n, TRUE)),
      id = sample(30L, n, TRUE),
      w = sample(0:3, n, TRUE),
      o = stats::runif(n)
    )
    p <- exp(cbind(0, 0.5 * d$x, -0.4 + 0.6 * (d$g == "b")))
    d$y <- factor(apply(p, 1L, function(q) {
      sample(c("p", "q", "r"), 1L, prob = q)
    }))
    d$M <- t(apply(p, 1L, function(q) stats::rmultinom(1L, sample(5L, 1L), q)))
    colnames(d$M) <- c("p", "q", "r")
    d
  })
}

test_that("HC0, CR0 and CR1 of an mblogit are the sandwich of its scores", {
  skip_on_cran()
  skip_if_not_installed("mclogit")
  skip_if_not_installed("numDeriv")
  d <- .mb_sim()
  X <- stats::model.matrix(~ x + g, d)
  Y <- stats::model.matrix(~ y - 1, d)
  colnames(Y) <- levels(d$y)
  mb <- function(...) {
    do.call(mclogit::mblogit, list(..., data = d, trace = FALSE))
  }
  fit <- mb(y ~ x + g)
  .mb_expect_robust(fit, Y, X, d$id)
  .mb_expect_robust(mclogit::rebase(fit, to = "q"), Y, X, d$id)
  # Weights, some of them zero, and a matrix of counts.
  .mb_expect_robust(mb(y ~ x + g, weights = d$w), Y * d$w, X, d$id)
  .mb_expect_robust(mb(M ~ x + g), d$M, X, d$id)
  O <- cbind(0, d$o, 0)
  .mb_expect_robust(mb(y ~ x + g, offset = O), Y, X, d$id, offset = O)
  Xs <- stats::model.matrix(~ x + g, d, contrasts = list(g = "contr.sum"))
  .mb_expect_robust(
    mb(y ~ x + g, contrasts = list(g = "contr.sum")),
    Y,
    Xs,
    d$id
  )
  # An offset kept by group of identical rows does not go with the scores.
  bad <- mb(y ~ x + g, offset = O)
  bad$offset <- O[1:10, ]
  expect_error(
    compute_model_vcov(bad, "HC0"),
    "the offset has one row per group of identical rows",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
})

test_that("the robust mblogit table is the multinom table", {
  skip_on_cran()
  skip_if_not_installed("mclogit")
  skip_if_not_installed("nnet")
  skip_if_not_installed("sandwich", "3.1-2")
  skip_if_not_installed("marginaleffects")
  d <- .mb_sim()
  d$w <- d$w + 1
  f0 <- mclogit::mblogit(y ~ x, data = d, weights = w, trace = FALSE)
  f1 <- mclogit::mblogit(y ~ x + g, data = d, weights = w, trace = FALSE)
  m1 <- nnet::multinom(
    y ~ x + g,
    data = d,
    weights = w,
    trace = FALSE,
    reltol = 1e-14,
    maxit = 1000
  )
  for (v in c("HC0", "CR0", "CR1")) {
    tab <- function(fit) {
      table_regression(
        fit,
        vcov = v,
        cluster = if (v != "HC0") d$id,
        show_columns = c("b", "se", "ame", "ame_se")
      )
    }
    tb <- tab(f1)
    tm <- tab(m1)
    db <- broom::tidy(tb)
    dm <- broom::tidy(tm)
    expect_identical(db$term, dm$term)
    expect_identical(db$estimate_type, dm$estimate_type)
    expect_identical(attr(tb, "note"), attr(tm, "note"))
    # Two optimizers and, for the AME, numerical derivatives.
    for (type in c("B", "ame")) {
      at <- db$estimate_type == type & is.finite(db$std.error)
      expect_gte(sum(at), 6L)
      expect_lt(max(abs(db$std.error[at] / dm$std.error[at] - 1)), 3e-3)
    }
    # The variance is not the classical one.
    expect_gt(
      max(
        abs(
          db$std.error /
            broom::tidy(table_regression(
              f1,
              show_columns = c("b", "se", "ame", "ame_se")
            ))$std.error -
            1
        ),
        na.rm = TRUE
      ),
      0.01
    )
  }
  # A nested sequence: the Wald test of the added coefficients.
  run <- function(a, b) {
    capture.output(print(table_regression(
      list(a, b),
      vcov = "HC0",
      nested = TRUE
    )))
  }
  out <- run(f0, f1)
  V <- compute_model_vcov(f1, "HC0")
  k <- grep("~gb$", names(coef(f1)))
  chi <- drop(coef(f1)[k] %*% solve(V[k, k], coef(f1)[k]))
  expect_match(
    paste(out, collapse = "\n"),
    sprintf("%.2f (2)", chi),
    fixed = TRUE
  )
})

test_that("exponentiate, a binary response and a rebased fit", {
  skip_on_cran()
  f1 <- .mb_women()
  fr <- as_regression_frame(f1)
  tb <- table_regression(f1, exponentiate = TRUE, output = "long")
  b <- fr$coefs[!fr$coefs$is_ref & fr$coefs$estimate_type == "B", ]
  e <- tb[match(b$term, tb$term), ]
  expect_equal(e$estimate, exp(b$estimate), tolerance = 1e-10)
  expect_equal(e$std.error, exp(b$estimate) * b$std_error, tolerance = 1e-10)
  # Two categories: the logistic regression of glm().
  data("Womenlf", package = "carData", envir = environment())
  Womenlf$work <- factor(Womenlf$partic != "not.work", labels = c("no", "yes"))
  fb <- mclogit::mblogit(
    work ~ hincome + children,
    data = Womenlf,
    trace = FALSE
  )
  gb <- stats::glm(work ~ hincome + children, data = Womenlf, family = binomial)
  frb <- as_regression_frame(fb)
  bb <- frb$coefs[!frb$coefs$is_ref, ]
  expect_identical(unique(bb$outcome_level), "yes")
  # Estimates 2e-15 apart, standard errors 4.4e-7 (relative).
  expect_equal(bb$estimate, unname(stats::coef(gb)), tolerance = 1e-6)
  expect_equal(
    bb$std_error,
    unname(sqrt(diag(stats::vcov(gb)))),
    tolerance = 1e-3
  )
  # mclogit::rebase() changes the reference without a refit: the table
  # names the new one, and equals the fit to the releveled response.
  fr2 <- as_regression_frame(mclogit::rebase(f1, to = "not.work"))
  Womenlf$partic <- stats::relevel(Womenlf$partic, "not.work")
  f4 <- mclogit::mblogit(
    partic ~ hincome + children + region,
    data = Womenlf,
    trace = FALSE
  )
  fr4 <- as_regression_frame(f4)
  expect_identical(fr2$info$extras$reference_outcome, "not.work")
  expect_identical(fr2$coefs$term, fr4$coefs$term)
  # 7.6e-14 apart (estimates), 2.3e-14 (standard errors).
  expect_equal(fr2$coefs$estimate, fr4$coefs$estimate, tolerance = 1e-6)
  expect_equal(fr2$coefs$std_error, fr4$coefs$std_error, tolerance = 1e-3)
})

test_that("NA, subset, na.exclude, zero weights: the fit on the rows used", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("mclogit")
  skip_if_not_installed("carData")
  data("Womenlf", package = "carData", envir = environment())
  d <- Womenlf
  d$hincome[c(3, 7, 11)] <- NA
  # Fitted inside a function, on data local to it.
  fit_in <- function(dd) {
    mclogit::mblogit(
      partic ~ hincome + children,
      data = dd,
      trace = FALSE,
      subset = region != "Atlantic",
      na.action = stats::na.exclude
    )
  }
  dirty <- fit_in(d)
  clean_d <- d[!is.na(d$hincome) & d$region != "Atlantic", ]
  clean <- mclogit::mblogit(
    partic ~ hincome + children,
    data = clean_d,
    trace = FALSE
  )
  show <- c("b", "se", "ame")
  fd <- as_regression_frame(dirty, show_columns = show)
  fc <- as_regression_frame(clean, show_columns = show)
  expect_identical(fd$coefs$term, fc$coefs$term)
  expect_equal(fd$coefs$estimate, fc$coefs$estimate, tolerance = 1e-6)
  # AME rows included. Two fits: measured 0 apart (Windows), inference
  # columns at 1e-3.
  expect_equal(fd$coefs$std_error, fc$coefs$std_error, tolerance = 1e-3)
  expect_identical(fd$info$fit_stats$nobs, 230L)
  expect_equal(fd$info$fit_stats$aic, fc$info$fit_stats$aic, tolerance = 1e-6)
  # Rows of weight 0 are not observations.
  h <- MASS::housing
  h$Freq[c(5, 40)] <- 0
  fz <- mclogit::mblogit(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = h,
    trace = FALSE
  )
  fp <- mclogit::mblogit(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = h[h$Freq > 0, ],
    trace = FALSE
  )
  frz <- as_regression_frame(fz)
  frp <- as_regression_frame(fp)
  expect_equal(frz$coefs$estimate, frp$coefs$estimate, tolerance = 1e-6)
  # Two fits: standard errors measured 0 apart (Windows).
  expect_equal(frz$coefs$std_error, frp$coefs$std_error, tolerance = 1e-3)
  # The same rows: equal on Windows to the last digit.
  for (s in c(
    "nobs",
    "pseudo_r2_mcfadden",
    "pseudo_r2_nagelkerke",
    "aic",
    "bic",
    "log_lik"
  )) {
    expect_equal(
      frz$info$fit_stats[[s]],
      frp$info$fit_stats[[s]],
      tolerance = 1e-6
    )
  }
  expect_identical(frz$info$fit_stats$nobs, 70L)
})

test_that("nested mblogit fits: the likelihood-ratio test of multinom", {
  skip_on_cran()
  f0 <- .mb_women(partic ~ hincome)
  f1 <- .mb_women()
  comp <- spicy:::compute_nested_comparisons(list(f0, f1))
  # 2 (ll1 - ll0) from mblogit's log-likelihoods, 10 extra parameters.
  expect_equal(comp$lrt_change, 70.974953253161, tolerance = 1e-6)
  # A p-value of two optimizer fits: measured 1e-13 apart (Windows).
  expect_equal(
    comp$p_change,
    stats::pchisq(70.974953253161, 10, lower.tail = FALSE),
    tolerance = 1e-3
  )
  m0 <- .mn_women(partic ~ hincome)
  m1 <- .mn_women()
  cm <- spicy:::compute_nested_comparisons(list(m0, m1))
  expect_equal(comp$change_df1, 10)
  expect_equal(comp$lrt_change, cm$lrt_change, tolerance = 1e-6)
  out <- paste(
    capture.output(print(table_regression(list(f0, f1), nested = TRUE))),
    collapse = "\n"
  )
  expect_match(out, "\u0394\u03C7\u00B2", fixed = TRUE)
  expect_match(out, "70.97 (10)", fixed = TRUE)
})

test_that("what an mblogit table does not offer is refused", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  f1 <- .mb_women(partic ~ hincome + children)
  data("Womenlf", package = "carData", envir = environment())
  # HC0, CR0 and CR1 are the robust variances of the class.
  expect_error(
    table_regression(f1, vcov = "CR2", cluster = ~region),
    "`vcov = \"CR2\"` is not available for `mblogit` models",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(f1, vcov = "HC1"),
    "a factor defined for a model with one equation",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(f1, standardized = "refit"),
    class = "spicy_unsupported_standardized"
  )
  # An estimated dispersion: a quasi-likelihood fit. The remedy, a fit
  # without `dispersion`, gives a table.
  h <- MASS::housing
  hw <- stats::reshape(
    h,
    idvar = c("Infl", "Type", "Cont"),
    timevar = "Sat",
    direction = "wide"
  )
  fd <- suppressWarnings(mclogit::mblogit(
    cbind(Freq.Low, Freq.Medium, Freq.High) ~ Infl + Type + Cont,
    data = hw,
    trace = FALSE,
    dispersion = TRUE
  ))
  expect_error(
    table_regression(fd),
    "estimated dispersion is not supported",
    class = "spicy_unsupported"
  )
  fd$call$dispersion <- NULL
  expect_s3_class(
    table_regression(suppressWarnings(eval(fd$call))),
    "spicy_regression_table"
  )
  # Random effects: refused by name, by the table and by the frame.
  set.seed(1)
  Womenlf$g <- factor(sample(1:20, nrow(Womenlf), TRUE))
  fre <- suppressWarnings(mclogit::mblogit(
    partic ~ hincome,
    random = ~ 1 | g,
    data = Womenlf,
    trace = FALSE
  ))
  expect_error(
    table_regression(fre),
    "penalized quasi-likelihood",
    class = "spicy_unsupported_class"
  )
  expect_error(as_regression_frame(fre), class = "spicy_unsupported_class")
})

test_that("a non-converged mblogit fit says so", {
  skip_on_cran()
  fc <- suppressWarnings(.mb_women(
    partic ~ hincome + children,
    control = mclogit::mclogit.control(maxit = 1)
  ))
  expect_false(fc$converged)
  w <- NULL
  tb <- withCallingHandlers(
    table_regression(fc),
    spicy_nonconvergence = function(cnd) {
      w <<- cnd
      invokeRestart("muffleWarning")
    }
  )
  expect_s3_class(w, "spicy_nonconvergence")
  expect_match(conditionMessage(w), "mclogit.control()", fixed = TRUE)
  expect_match(attr(tb, "note"), "iteration limit reached", fixed = TRUE)
  # The remedy: a higher `maxit` converges, without the warning.
  fc2 <- .mb_women(
    partic ~ hincome + children,
    control = mclogit::mclogit.control(maxit = 25)
  )
  expect_no_warning_except_deprecated(table_regression(fc2))
})

# ---- Offset ----------------------------------------------------------------

test_that("the offset() mblogit() leaves out of the fit is said, and not noted", {
  skip_on_cran()
  skip_if_not_installed("mclogit")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- .mb_sim()
  mb <- function(f, ...) {
    do.call(mclogit::mblogit, list(f, data = d, trace = FALSE, ...))
  }
  fit <- mb(y ~ x + g + offset(3 * o))
  bare <- mb(y ~ x + g)
  expect_equal(coef(fit), coef(bare), tolerance = 1e-10)
  show <- c("b", "se", "ame", "ame_se")
  expect_warning(
    tab <- table_regression(fit, show_columns = show),
    "`mblogit()` left the `offset()` of its formula out of the fit.",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  expect_no_match(attr(tab, "note"), "Offset", fixed = TRUE)
  # The table of the model as it is fitted: `o` has no effect.
  want <- broom::tidy(table_regression(bare, show_columns = show))
  expect_equal(sum(want$estimate_type == "ame"), 6L)
  expect_equal(broom::tidy(tab), want, tolerance = 1e-8)
  # A predictor the offset reads keeps the effect of its coefficient.
  both <- mb(y ~ x + g + offset(3 * x))
  expect_warning(
    tab <- table_regression(both, show_columns = show),
    class = "spicy_caveat"
  )
  expect_equal(broom::tidy(tab), want, tolerance = 1e-8)
})

test_that("the `offset` argument of mblogit() is in the table, as for multinom", {
  skip_on_cran()
  skip_if_not_installed("mclogit")
  skip_if_not_installed("nnet")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- .mb_sim()
  O <- cbind(0, 3 * d$o, -2 * d$o)
  d$O <- O
  for (y in c("y", "M")) {
    f <- stats::reformulate(c("x", "g"), y)
    fit <- do.call(
      mclogit::mblogit,
      list(f, data = d, offset = O[, -1L], trace = FALSE)
    )
    ref <- do.call(
      nnet::multinom,
      list(
        stats::update(f, . ~ . + offset(O)),
        data = d,
        trace = FALSE,
        reltol = 1e-12,
        maxit = 1000
      )
    )
    fr <- as_regression_frame(fit)
    want <- as_regression_frame(ref)
    expect_equal(fr$coefs$estimate, want$coefs$estimate, tolerance = 1e-4)
    # The null model keeps the offset.
    r2 <- "pseudo_r2_mcfadden"
    expect_equal(
      fr$info$fit_stats[[r2]],
      want$info$fit_stats[[r2]],
      tolerance = 1e-4
    )
    expect_gt(fr$info$fit_stats[[r2]], 0)
  }
  # An offset of 0 is none.
  for (y in c("y", "M")) {
    f <- stats::reformulate(c("x", "g"), y)
    none <- lapply(list(NULL, 0 * O), function(o) {
      fit <- do.call(
        mclogit::mblogit,
        list(f, data = d, offset = o, trace = FALSE)
      )
      as_regression_frame(fit)$info$fit_stats$pseudo_r2_mcfadden
    })
    expect_equal(none[[2L]], none[[1L]], tolerance = 1e-6)
  }
  fit <- do.call(
    mclogit::mblogit,
    list(y ~ x + g, data = d, offset = quote(O), trace = FALSE)
  )
  tab <- table_regression(fit, show_columns = c("b", "ame"))
  expect_match(attr(tab, "note"), "Offset: O.", fixed = TRUE)
  # The slope of `x` in the probabilities, the offset held.
  prob <- function(x) {
    X <- cbind(1, x, d$g == "b")
    eta <- cbind(0, X %*% t(fit$coefmat)) + O
    exp(eta) / rowSums(exp(eta))
  }
  slope <- unname(colMeans(prob(d$x + 1e-5) - prob(d$x - 1e-5))) / 2e-5
  got <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs
  got <- got[got$estimate_type == "ame" & got$parent_var == "x", ]
  expect_setequal(got$outcome_level, c("p", "q", "r"))
  expect_equal(
    got$estimate[match(c("p", "q", "r"), got$outcome_level)],
    slope,
    tolerance = 1e-5
  )
  # Kept by group of identical rows, it gives no null model.
  fit$offset <- O[1:10, ]
  expect_true(is.na(.mblogit_null_loglik(.mblogit_counts(fit), fit$offset)))
})
