# ---------------------------------------------------------------------------
# The rows of a random-effect block with a structured covariance, one per
# parameter, for glmmTMB and for lme4: their number, labels and keys, their
# values against VarCorr() and the TMB object of the fit, their SE against
# the delta method, the sentence of the note.
# ---------------------------------------------------------------------------

# `ng` groups, `at`: the times, three observations of each. The effects have
# different standard deviations and a correlation that falls with the
# distance.
.rs_data <- function(ng = 40L, at = c(1, 2, 4, 5)) {
  n <- length(at)
  d <- expand.grid(rep = 1:3, k = seq_len(n), g = factor(seq_len(ng)))
  withr::with_seed(38, {
    sds <- rep_len(c(0.8, 1, 1.2, 1), n)
    V <- 0.6^abs(outer(at, at, `-`)) * (sds %o% sds)
    u <- matrix(stats::rnorm(n * ng), ng) %*% chol(V)
    d$x <- stats::rnorm(nrow(d))
    d$y <- 1 +
      0.5 * d$x +
      u[cbind(as.integer(d$g), d$k)] +
      stats::rnorm(nrow(d))
  })
  d$ft <- factor(d$k)
  d$at <- at[d$k]
  d
}

# `M`: the matrix a formula with propto() or equalto() names.
.rs_tmb <- function(rhs, d = .rs_data(), ..., M = NULL) {
  d$pos <- glmmTMB::numFactor(d$at)
  f <- stats::as.formula(paste("y ~ x +", rhs))
  glmmTMB::glmmTMB(f, data = d, ...)
}

.rs_lmer <- function(rhs, d = .rs_data(), REML = FALSE) {
  f <- stats::as.formula(paste("y ~ x +", rhs))
  lme4::lmer(f, data = d, REML = REML)
}

# A covariance matrix for the four levels of `ft`, `sds` its standard
# deviations.
.rs_matrix <- function(sds = rep(1, 4L)) {
  M <- 0.6^abs(outer(1:4, 1:4, `-`)) * (sds %o% sds)
  dimnames(M) <- rep(list(paste0("ft", 1:4)), 2L)
  M
}

.rs_table <- function(fit, ...) {
  suppressMessages(table_regression(
    fit,
    show_columns = c("b", "se", "ci"),
    show_fit_stats = FALSE,
    ...
  ))
}

# The labels the console shows for the random effects, the residual last.
.rs_labels <- function(tab) {
  # One panel, whatever the number of models.
  withr::local_options(width = 500L)
  out <- utils::capture.output(print(tab))
  label <- trimws(sub("\u2502.*$", "", out))
  heads <- c(
    "\u03c3",
    "\u03c3\u00b2",
    "\u03c1",
    "Range",
    "Smoothness",
    "Port\u00e9e"
  )
  label[sub(" .*$", "", label) %in% heads]
}

# The rows of the random effects without the residual, and their labels.
.rs_rows <- function(tab) {
  rows <- as.data.frame(broom::tidy(tab))
  rows <- rows[rows$estimate_type == "vc", ]
  rows$label <- .rs_labels(tab)
  rows[rows$term != "re::Residual::", ]
}

.rs_note <- function(tab) gsub("\\s+", " ", attr(tab, "note"))

# The covariance of the random-effect parameters of a glmmTMB fit.
.rs_vcov <- function(fit) {
  V <- fit$sdr$cov.fixed
  own <- rownames(V) == "theta"
  unname(V[own, own, drop = FALSE])
}

# The standard deviations and the first column of the correlations that the
# TMB object of a fit reports, `n_sd` of the former, and the standard errors
# the covariance of its parameters gives them, by numerical derivatives.
.rs_report <- function(fit, n_sd) {
  par <- fit$obj$env$last.par.best
  theta <- names(par) == "theta"
  f <- function(v) {
    par[theta] <- v
    r <- fit$obj$report(par)
    rho <- as.matrix(r$corr[[1L]])
    # A structure without a correlation reports none.
    c(r$sd[[1L]][seq_len(n_sd)], if (nrow(rho) > 1L) rho[-1L, 1L])
  }
  J <- numDeriv::jacobian(f, par[theta])
  list(
    est = f(par[theta]),
    se = sqrt(diag(J %*% .rs_vcov(fit) %*% t(J)))
  )
}

test_that("a glmmTMB block has one row per parameter of its structure", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  skip_if_not_installed("numDeriv")
  d <- .rs_data()
  one <- "\u03c3 g ft"
  each <- paste0(one, 1:4)
  ar1 <- "\u03c1 g ft (AR(1))"
  lags <- sprintf("\u03c1 g ft (lag %d)", 1:3)
  # The scale glmmTMB estimates each correlation on.
  to_cs <- function(r) stats::qlogis((r + 1 / 3) / (4 / 3))
  to_ar <- function(r) r / sqrt(1 - r^2)
  cases <- list(
    diag = list(each, NULL, "heterogeneous diagonal"),
    homdiag = list(one, NULL, "homogeneous diagonal"),
    cs = list(each, "\u03c1 g ft", "heterogeneous compound symmetry", to_cs),
    homcs = list(one, "\u03c1 g ft", "compound symmetry", to_cs),
    ar1 = list(one, ar1, "first-order autoregressive", to_ar),
    hetar1 = list(
      each,
      ar1,
      "heterogeneous first-order autoregressive",
      to_ar
    ),
    toep = list(each, lags, "heterogeneous Toeplitz", to_ar),
    homtoep = list(one, lags, "Toeplitz", to_ar)
  )
  for (s in names(cases)) {
    want <- cases[[s]]
    fit <- .rs_tmb(sprintf("%s(0 + ft | g)", s), d)
    tab <- .rs_table(fit)
    rows <- .rs_rows(tab)
    expect_identical(rows$label, c(want[[1L]], want[[2L]]), info = s)
    n_sd <- length(want[[1L]])
    # The values VarCorr() prints.
    v <- glmmTMB::VarCorr(fit)$cond$g
    sds <- unname(attr(v, "stddev"))
    rho <- unname(attr(v, "correlation")[-1L, 1L])[seq_along(want[[2L]])]
    expect_equal(rows$estimate, c(sds[seq_len(n_sd)], rho), info = s)
    if (n_sd == 1L) {
      expect_equal(sds, rep(rows$estimate[1L], 4L), info = s)
    }
    k <- seq_len(nrow(rows))
    oracle <- .rs_report(fit, n_sd)
    expect_equal(rows$std.error, oracle$se[k], tolerance = 1e-5, info = s)
    # Wald on the scale of the parameter.
    for (i in k) {
      g <- if (i <= n_sd) log else want[[4L]]
      half <- stats::qnorm(0.975) *
        rows$std.error[i] *
        numDeriv::grad(g, rows$estimate[i])
      expect_equal(
        g(c(rows$conf.low[i], rows$conf.high[i])),
        g(rows$estimate[i]) + c(-half, half),
        tolerance = 1e-5,
        info = paste(s, i)
      )
    }
    # That of a standard deviation is the interval of confint().
    ci <- stats::confint(fit)
    ci <- ci[startsWith(rownames(ci), "Std.Dev."), 1:2][seq_len(n_sd), ]
    own <- rows[seq_len(n_sd), c("conf.low", "conf.high")]
    expect_equal(unlist(own), c(ci), ignore_attr = "names", info = s)
    expect_match(
      .rs_note(tab),
      sprintf("Random-effect covariance (g ft): %s.", want[[3L]]),
      fixed = TRUE
    )
  }
})

test_that("a spatial or continuous-time block shows its range", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  d <- .rs_data()
  far <- c(1, 3, 4)
  cases <- list(
    ou = list(
      function(r) exp(-far / r),
      paste0(
        "continuous-time first-order autoregressive, ",
        "correlation exp(\u2212distance/range)."
      )
    ),
    exp = list(
      function(r) exp(-far / r),
      "spatial exponential, correlation exp(\u2212distance/range)."
    ),
    gau = list(
      function(r) exp(-(far / r)^2),
      "spatial Gaussian, correlation exp(\u2212(distance/range)\u00b2)."
    )
  )
  for (s in names(cases)) {
    fit <- .rs_tmb(sprintf("%s(0 + pos | g)", s), d)
    tab <- .rs_table(fit)
    rows <- .rs_rows(tab)
    expect_identical(rows$label, c("\u03c3 g pos", "Range g pos"), info = s)
    expect_identical(rows$term, c("re::g::pos", "re::g::pos::range"))
    v <- glmmTMB::VarCorr(fit)$cond$g
    expect_equal(rows$estimate[1L], unname(attr(v, "stddev"))[1L], info = s)
    # The correlations the range gives, at the distances from the first time.
    expect_equal(
      cases[[s]][[1L]](rows$estimate[2L]),
      unname(attr(v, "correlation")[-1L, 1L]),
      info = s
    )
    # The parameters are log(sd) and log(range), minus the latter for ou().
    se <- sqrt(diag(.rs_vcov(fit)))
    expect_equal(rows$std.error, rows$estimate * se, info = s)
    half <- stats::qnorm(0.975) * se
    expect_equal(rows$conf.low, rows$estimate * exp(-half), info = s)
    expect_equal(rows$conf.high, rows$estimate * exp(half), info = s)
    note <- .rs_note(tab)
    expect_match(
      note,
      paste("Random-effect covariance (g pos):", cases[[s]][[2L]]),
      fixed = TRUE
    )
    # No row holds a correlation, and the note defines no symbol for one.
    expect_no_match(note, "\u03c1", fixed = TRUE)
  }
  # The range keeps its unit on the variance scale.
  wide <- .rs_rows(.rs_table(fit, re_scale = "variance"))
  expect_identical(wide$label, c("\u03c3\u00b2 g pos", "Range g pos"))
  expect_equal(wide$estimate, c(rows$estimate[1L]^2, rows$estimate[2L]))
  expect_equal(wide$conf.low, c(rows$conf.low[1L]^2, rows$conf.low[2L]))
})

test_that("a Matern block shows its range and its smoothness", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  at <- c(1, 2, 4, 5, 8)
  fit <- .rs_tmb("mat(0 + pos | g)", .rs_data(80L, at))
  tab <- .rs_table(fit)
  rows <- .rs_rows(tab)
  expect_identical(
    rows$label,
    c("\u03c3 g pos", "Range g pos", "Smoothness g pos")
  )
  expect_identical(rows$term[3L], "re::g::pos::smoothness")
  # The correlations the formula of the note gives.
  d <- (at[-1L] - 1) / rows$estimate[2L]
  nu <- rows$estimate[3L]
  v <- glmmTMB::VarCorr(fit)$cond$g
  expect_equal(
    2^(1 - nu) / gamma(nu) * d^nu * besselK(d, nu),
    unname(attr(v, "correlation")[-1L, 1L]),
    tolerance = 1e-6
  )
  expect_equal(rows$std.error, rows$estimate * sqrt(diag(.rs_vcov(fit))))
  expect_match(
    .rs_note(tab),
    paste0(
      "Random-effect covariance (g pos): spatial Mat\u00e9rn, correlation ",
      "proportional to (d/r)^\u03bd K_\u03bd(d/r) ",
      "(d distance, r range, \u03bd smoothness)."
    ),
    fixed = TRUE
  )
})

test_that("a reduced-rank block has one standard deviation per effect", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  skip_if_not_installed("numDeriv")
  fit <- .rs_tmb("rr(0 + ft | g, d = 2)")
  tab <- .rs_table(fit)
  rows <- .rs_rows(tab)
  expect_identical(rows$label, paste0("\u03c3 g ft", 1:4))
  oracle <- .rs_report(fit, 4L)
  expect_equal(rows$estimate, oracle$est[1:4])
  expect_equal(rows$std.error, oracle$se[1:4], tolerance = 1e-5)
  half <- stats::qnorm(0.975) * rows$std.error / rows$estimate
  expect_equal(rows$conf.low, rows$estimate * exp(-half))
  expect_equal(rows$conf.high, rows$estimate * exp(half))
  expect_match(
    .rs_note(tab),
    "Random-effect covariance (g ft): reduced-rank (rank 2).",
    fixed = TRUE
  )
})

test_that("a block with a given matrix shows what it leaves to estimate", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  d <- .rs_data()
  # One standard deviation when the matrix has a constant diagonal, its
  # scale otherwise.
  own <- c(0.8, 1, 1.2, 1)
  cases <- list(
    list(rep(2, 4L), "proportional to a given matrix."),
    list(own, "a given matrix multiplied by \u03c3\u00b2.")
  )
  for (case in cases) {
    M <- .rs_matrix(case[[1L]])
    fit <- .rs_tmb("propto(0 + ft | g, M)", d, M = M)
    tab <- .rs_table(fit)
    rows <- .rs_rows(tab)
    expect_identical(rows$label, "\u03c3 g ft")
    sds <- unname(attr(glmmTMB::VarCorr(fit)$cond$g, "stddev"))
    unit <- if (identical(case[[1L]], own)) own else 1
    expect_equal(rep(rows$estimate, 4L) * unit, sds, tolerance = 1e-6)
    expect_equal(rows$std.error, rows$estimate * sqrt(.rs_vcov(fit)[1L]) / 2)
    expect_match(
      .rs_note(tab),
      paste("Random-effect covariance (g ft):", case[[2L]]),
      fixed = TRUE
    )
  }
})

test_that("a block with a matrix held as given has no row", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  d <- .rs_data()
  M <- .rs_matrix()
  fit <- .rs_tmb("equalto(0 + ft | g, M)", d, M = M)
  tab <- .rs_table(fit)
  given <- paste(
    "Random-effect covariance (g ft):",
    "equal to a given matrix (not estimated)."
  )
  # The residual keeps its SE.
  rows <- as.data.frame(broom::tidy(tab))
  rows <- rows[rows$estimate_type == "vc", ]
  expect_identical(rows$term, "re::Residual::")
  se <- sqrt(fit$sdr$cov.fixed["betadisp", "betadisp"])
  expect_equal(rows$std.error, stats::sigma(fit) * se)
  expect_match(.rs_note(tab), given, fixed = TRUE)
  # A model without a row keeps the sentence, and a table of outcomes the
  # name of the group.
  d$n <- withr::with_seed(1, stats::rpois(nrow(d), exp(0.2 * d$x)))
  counts <- suppressWarnings(glmmTMB::glmmTMB(
    n ~ x + equalto(0 + ft | g, M),
    data = d,
    family = stats::poisson()
  ))
  tab <- .rs_table(counts)
  expect_false("vc" %in% broom::tidy(tab)$estimate_type)
  expect_match(.rs_note(tab), given, fixed = TRUE)
  # It has random effects, and no row of them.
  expect_warning(
    .rs_table(counts, re_scale = "variance"),
    "no model in the table has random-effects rows.",
    fixed = TRUE,
    class = "spicy_ignored_arg"
  )
  many <- table_regression_outcomes(
    outcomes = list(A = counts, B = fit),
    exposure = x
  )
  expect_match(.rs_note(many), "random effects: g", ignore.case = TRUE)
})

test_that("lme4 shows the rows glmmTMB shows for the same model", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  skip_if_not_installed("glmmTMB", "1.1.15")
  d <- .rs_data()
  cases <- c(
    diag = "diag(0 + ft | g)",
    homdiag = "diag(0 + ft | g, hom = TRUE)",
    cs = "cs(0 + ft | g)",
    homcs = "cs(0 + ft | g, hom = TRUE)",
    ar1 = "ar1(0 + ft | g)",
    hetar1 = "ar1(0 + ft | g, hom = FALSE)"
  )
  sentence <- function(tab) {
    note <- .rs_note(tab)
    regmatches(note, regexpr("Random-effect covariance [^.]*\\.", note))
  }
  for (s in names(cases)) {
    tmb <- .rs_table(.rs_tmb(sprintf("%s(0 + ft | g)", s), d))
    fit <- .rs_lmer(cases[[s]], d)
    tab <- .rs_table(fit)
    x <- .rs_rows(tmb)
    y <- .rs_rows(tab)
    expect_identical(y$term, x$term, info = s)
    expect_identical(y$label, x$label, info = s)
    expect_equal(y$estimate, x$estimate, tolerance = 1e-3, info = s)
    expect_length(sentence(tab), 1L)
    expect_identical(sentence(tab), sentence(tmb), info = s)
    # No SE for these structures, and the note says so.
    expect_true(all(is.na(y$std.error)), info = s)
    expect_match(.rs_note(tab), "not computed for this covariance structure")
    # What VarCorr() of lme4 prints.
    v <- lme4::VarCorr(fit)$g
    is_cor <- endsWith(y$term, "::cor")
    n_sd <- sum(!is_cor)
    sds <- unname(attr(v, "stddev"))[seq_len(n_sd)]
    rho <- unname(attr(v, "correlation")[2L, 1L])
    expect_equal(y$estimate, c(sds, rep(rho, sum(is_cor))), info = s)
  }
})

test_that("a cs() block of lme4 has its rows at the bound of its correlation", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  # No variance between the groups: the correlation is at its lower bound,
  # -1/3 for four effects, where VarCorr() of lme4 2.1.0 has NaN for the
  # last one.
  d <- .rs_data()
  d$y <- d$y - stats::ave(d$y, d$g)
  fit <- suppressMessages(.rs_lmer("cs(0 + ft | g)", d))
  expect_warning(tab <- .rs_table(fit), "Singular fit")
  rows <- .rs_rows(tab)
  expect_identical(
    rows$label,
    c(paste0("\u03c3 g ft", 1:4), "\u03c1 g ft")
  )
  par <- unname(lme4::getME(fit, "par"))
  expect_equal(rows$estimate, par * c(rep(stats::sigma(fit), 4L), 1))
  expect_equal(rows$estimate[5L], -1 / 3, tolerance = 1e-3)
  expect_match(.rs_note(tab), "or a correlation at its limit", fixed = TRUE)
})

test_that("the standard deviations of a glmer() block are not relative", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  # A family with a scale: lme4 multiplies by it for an lmer() alone.
  d <- .rs_data()
  d$y <- exp(d$y / 4)
  fit <- suppressMessages(lme4::glmer(
    y ~ x + cs(0 + ft | g),
    data = d,
    family = stats::Gamma("log"),
    nAGQ = 0L
  ))
  rows <- .rs_rows(.rs_table(fit))
  v <- lme4::VarCorr(fit)$g
  expect_equal(
    rows$estimate,
    c(unname(attr(v, "stddev")), attr(v, "correlation")[2L, 1L])
  )
})

test_that("ten times under ar1() have two rows", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  skip_if_not_installed("glmmTMB", "1.1.15")
  s <- lme4::sleepstudy
  s$day <- factor(s$Days)
  # 0.14.1 repeats the standard deviation on ten rows, gives a standard
  # error to two of them and leaves the correlation out.
  f <- Reaction ~ Days + ar1(0 + day | Subject)
  rows <- .rs_rows(.rs_table(glmmTMB::glmmTMB(f, data = s)))
  expect_identical(
    rows$label,
    c("\u03c3 Subject day", "\u03c1 Subject day (AR(1))")
  )
  expect_identical(
    rows$term,
    c("re::Subject::day", "re::Subject::day::AR(1)::cor")
  )
  expect_false(anyNA(rows[c("estimate", "std.error", "conf.low", "conf.high")]))
  same <- .rs_table(lme4::lmer(f, data = s, REML = FALSE))
  expect_identical(.rs_rows(same)$label, rows$label)
})

test_that("a structure on two effects keeps the rows of an unstructured one", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  skip_if_not_installed("glmmTMB", "1.1.15")
  s <- lme4::sleepstudy
  tmb <- function(rhs) {
    f <- stats::as.formula(paste("Reaction ~ Days +", rhs))
    .rs_table(glmmTMB::glmmTMB(f, data = s))
  }
  # One model in two forms: two standard deviations and one correlation.
  tab <- tmb("cs(Days | Subject)")
  plain <- tmb("(Days | Subject)")
  x <- .rs_rows(tab)
  y <- .rs_rows(plain)
  expect_identical(x[c("term", "label")], y[c("term", "label")])
  expect_equal(x$estimate, y$estimate, tolerance = 1e-3)
  expect_equal(x$std.error, y$std.error, tolerance = 1e-2)
  named <- "Random-effect covariance (Subject (Intercept), Days): "
  expect_match(
    .rs_note(tab),
    paste0(named, "heterogeneous compound symmetry."),
    fixed = TRUE
  )
  expect_match(
    .rs_note(tmb("diag(Days | Subject)")),
    paste0(named, "heterogeneous diagonal."),
    fixed = TRUE
  )
  # The note names a structure the formula asks for. `(x || g)` is a
  # diagonal block in glmmTMB and two bars in lme4, and a block of one
  # effect has no structure: the second parameter of its cs() is not
  # identified, and the engine says so.
  bars <- lme4::lmer(Reaction ~ Days + (Days || Subject), s, REML = FALSE)
  one <- suppressWarnings(glmmTMB::glmmTMB(
    Reaction ~ Days + cs(1 | Subject),
    data = s
  ))
  others <- list(
    plain,
    tmb("(Days || Subject)"),
    suppressWarnings(.rs_table(one), classes = "spicy_nonconvergence"),
    .rs_table(bars)
  )
  for (other in others) {
    expect_no_match(.rs_note(other), "Random-effect covariance")
  }
})

test_that("the models of a table share the rows of a random-effect block", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  d <- .rs_data()
  d$h <- factor(rep_len(1:7, nrow(d)))
  fits <- suppressMessages(lapply(
    c(
      "cs(0 + ft | g, hom = TRUE)",
      "cs(0 + ft | g)",
      "(1 | g)",
      "ar1(0 + ft | g)"
    ),
    .rs_lmer,
    d = d
  ))
  one <- "\u03c3 g ft"
  each <- paste0(one, 1:4)
  int <- "\u03c3 g (Intercept)"
  rho <- c("\u03c1 g ft", "\u03c1 g ft (AR(1))")
  resid <- "\u03c3 (Residual)"
  # The standard deviations of a group, its correlations, the residual.
  shown <- function(fits) .rs_labels(.rs_table(fits))
  expect_identical(shown(fits), c(one, each, int, rho, resid))
  expect_identical(shown(fits[2:1]), c(each, one, rho[1L], resid))
  # The note names a structure once for the models that share it.
  note <- .rs_note(.rs_table(fits[c(1L, 3L, 1L)]))
  expect_match(
    note,
    "Model 1, Model 3: random-effect covariance (g ft): compound symmetry.",
    fixed = TRUE
  )
  note <- .rs_note(.rs_table(fits[c(4L, 4L)]))
  expect_match(
    note,
    ". Random-effect covariance (g ft): first-order autoregressive.",
    fixed = TRUE
  )
  # The rows of a group stay together beside a model that has fewer.
  u <- withr::with_seed(4, stats::rnorm(47L))
  d$y <- d$y + u[1:40][d$g] * d$x + u[41:47][d$h]
  fits <- suppressMessages(lapply(
    c("(1 | g) + (1 | h)", "(x | g) + (1 | h)"),
    .rs_lmer,
    d = d
  ))
  expect_identical(
    shown(fits),
    c(
      int,
      "\u03c3 g x",
      "\u03c1 g ((Intercept), x)",
      "\u03c3 h (Intercept)",
      resid
    )
  )
})

test_that("the rows and the note of a structured block follow `labels`", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  d <- .rs_data()
  labels <- c(g = "Class", ft = "Visit")
  tab <- .rs_table(.rs_tmb("ar1(0 + ft | g)", d), labels = labels)
  expect_identical(
    .rs_rows(tab)$label,
    c("\u03c3 Class Visit", "\u03c1 Class Visit (AR(1))")
  )
  expect_match(
    .rs_note(tab),
    "Random-effect covariance (Class Visit): first-order autoregressive.",
    fixed = TRUE
  )
  tab <- .rs_table(.rs_tmb("cs(0 + ft | g)", d), labels = labels)
  expect_identical(
    .rs_rows(tab)$label,
    c(paste0("\u03c3 Class Visit: ", 1:4), "\u03c1 Class Visit")
  )
  labels <- c(g = "Class", pos = "Time")
  tab <- .rs_table(.rs_tmb("exp(0 + pos | g)", d), labels = labels)
  expect_identical(
    .rs_rows(tab)$label,
    c("\u03c3 Class Time", "Range Class Time")
  )
  # The labels the variables carry.
  attr(d$g, "label") <- "Class"
  attr(d$ft, "label") <- "Visit"
  tab <- .rs_table(.rs_tmb("homtoep(0 + ft | g)", d), labels = TRUE)
  expect_identical(
    .rs_rows(tab)$label,
    c("\u03c3 Class Visit", sprintf("\u03c1 Class Visit (lag %d)", 1:3))
  )
})

test_that("a slope on a variable named as a parameter keeps its label", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .rs_data()
  d$range <- d$x
  d$cor <- d$at
  u <- withr::with_seed(4, matrix(stats::rnorm(80), 40))[d$g, ]
  d$y <- d$y + u[, 1] * d$range + u[, 2] * d$cor
  fit <- suppressMessages(lme4::lmer(
    y ~ range + (0 + range | g) + (0 + cor | g),
    data = d
  ))
  labels <- c(g = "Class", range = "Reach", cor = "Time")
  tab <- .rs_table(fit, labels = labels)
  expect_setequal(
    .rs_rows(tab)$label,
    c("\u03c3 Class Reach", "\u03c3 Class Time")
  )
})

test_that("the rows and the note of a structured block are in French", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  withr::local_options(spicy.language = "fr")
  tab <- .rs_table(.rs_tmb("homtoep(0 + ft | g)"))
  expect_identical(
    .rs_rows(tab)$label,
    c("\u03c3 g ft", sprintf("\u03c1 g ft (retard %d)", 1:3))
  )
  expect_match(
    .rs_note(tab),
    "Covariance des effets al\u00e9atoires (g ft)\u00a0: de Toeplitz.",
    fixed = TRUE
  )
  tab <- .rs_table(.rs_tmb("exp(0 + pos | g)"))
  expect_identical(.rs_rows(tab)$label, c("\u03c3 g pos", "Port\u00e9e g pos"))
  expect_match(
    .rs_note(tab),
    "exponentielle spatiale, corr\u00e9lation exp(\u2212distance/port\u00e9e).",
    fixed = TRUE
  )
})

test_that("a parameter `map` ties or holds is read as such", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  d <- .rs_data()
  # cs() with one standard deviation is homcs().
  tied <- list(theta = factor(c(1, 1, 1, 1, 2)))
  tab <- .rs_table(.rs_tmb("cs(0 + ft | g)", d, map = tied))
  x <- .rs_rows(tab)
  y <- .rs_rows(.rs_table(.rs_tmb("homcs(0 + ft | g)", d)))
  expect_identical(x[c("term", "label")], y[c("term", "label")])
  expect_equal(x$estimate, y$estimate, tolerance = 1e-4)
  expect_equal(x$std.error, y$std.error, tolerance = 1e-3)
  expect_match(.rs_note(tab), "(g ft): compound symmetry.", fixed = TRUE)
  # A parameter that is held has no SE, the others keep theirs.
  fit <- .rs_tmb(
    "homcs(0 + ft | g)",
    d,
    map = list(theta = factor(c(1, NA))),
    start = list(theta = c(0, 0))
  )
  x <- .rs_rows(.rs_table(fit))
  expect_equal(x$estimate[2L], (1 + 1 / 3) * 0.5 - 1 / 3)
  expect_identical(is.na(x$std.error), c(FALSE, TRUE))
  expect_equal(x$std.error[1L], x$estimate[1L] * sqrt(.rs_vcov(fit)[1L]))
  # Levels in another order move the parameters in the fit, not in the table.
  moved <- list(theta = factor(c(3, 1, 2, 5, 4)))
  fits <- list(
    .rs_tmb("cs(0 + ft | g)", d, map = moved),
    .rs_tmb("cs(0 + ft | g)", d)
  )
  num <- c("estimate", "std.error", "conf.low", "conf.high")
  rows <- lapply(fits, function(fit) .rs_rows(.rs_table(fit))[num])
  expect_equal(rows[[1L]], rows[[2L]], tolerance = 1e-5)
})

test_that("a block beside a structured one keeps its own interval", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  d <- .rs_data()
  d$h <- factor(rep_len(1:9, nrow(d)))
  d$y <- d$y + withr::with_seed(2, stats::rnorm(9L))[d$h]
  # confint(parm = "theta_") counts one row per parameter: the row it gives
  # for `h` is that of a time.
  fit <- .rs_tmb("homdiag(0 + ft | g) + (1 | h)", d)
  rows <- .rs_rows(.rs_table(fit))
  expect_identical(rows$label, c("\u03c3 g ft", "\u03c3 h (Intercept)"))
  se <- sqrt(diag(.rs_vcov(fit)))
  half <- stats::qnorm(0.975) * se
  expect_equal(rows$std.error, rows$estimate * se, tolerance = 1e-6)
  expect_equal(rows$conf.low, rows$estimate * exp(-half), tolerance = 1e-6)
  expect_equal(rows$conf.high, rows$estimate * exp(half), tolerance = 1e-6)
})

test_that("two terms on one factor keep its name when their rows differ", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  d <- .rs_data()
  d$y <- d$y + withr::with_seed(4, stats::rnorm(40, sd = 2))[d$g]
  fit <- suppressMessages(.rs_lmer("(1 | g) + ar1(0 + ft | g)", d))
  expect_identical(
    .rs_rows(.rs_table(fit))$term,
    c("re::g::(Intercept)", "re::g::ft", "re::g::ft::AR(1)::cor")
  )
})

test_that("a structured block has no SE without a covariance of its parameters", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  d <- .rs_data()
  # Without `se`, glmmTMB says that it computes the covariance of the fixed
  # effects again.
  rows_of <- function(rhs, ...) {
    .rs_rows(suppressWarnings(.rs_table(.rs_tmb(rhs, d, ...))))
  }
  bare <- rows_of("cs(0 + ft | g)", se = FALSE)
  expect_equal(bare$estimate, rows_of("cs(0 + ft | g)")$estimate)
  expect_true(all(is.na(bare$std.error)))
  expect_true(is.na(rows_of("(1 | g)", se = FALSE)$std.error))
  # At the boundary: a term that has no variance.
  fit <- .rs_tmb("(1 | g) + ar1(0 + ft | g)", d)
  skip_if_not(.glmmTMB_is_singular(fit))
  expect_warning(tab <- .rs_table(fit), "Singular fit")
  rows <- .rs_rows(tab)
  expect_length(rows$term, 3L)
  expect_true(all(is.na(rows$std.error)))
  expect_match(.rs_note(tab), "Singular fit")
})

test_that("a structure the table does not know keeps its standard deviations", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  fit <- .rs_tmb("hetar1(0 + ft | g)")
  names(fit$modelInfo$reStruc$condReStruc[[1L]]$blockCode) <- "another"
  tab <- .rs_table(fit)
  rows <- .rs_rows(tab)
  expect_identical(rows$label, paste0("\u03c3 g ft", 1:4))
  sds <- attr(glmmTMB::VarCorr(fit)$cond$g, "stddev")
  expect_equal(rows$estimate, unname(sds))
  expect_true(all(is.na(rows$std.error)))
  another <- "Random-effect covariance (g ft): another."
  expect_match(.rs_note(tab), another, fixed = TRUE)
  skip_if_not_installed("lme4", "2.0-0")
  fit <- .rs_lmer("ar1(0 + ft | g, hom = FALSE)")
  local_mocked_bindings(.merMod_re_types = function(fit) "another")
  tab <- .rs_table(fit)
  sds <- attr(lme4::VarCorr(fit)$g, "stddev")
  expect_equal(.rs_rows(tab)$estimate, unname(sds))
  expect_match(.rs_note(tab), another, fixed = TRUE)
})

test_that("a structured block of an lme4 fit is found under other contrasts", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  fit <- suppressMessages(.rs_lmer("diag(1 + ft | g, hom = TRUE)"))
  terms_of <- function() .rs_rows(.rs_table(fit))$term
  before <- terms_of()
  expect_identical(before, "re::g::(Intercept), ft")
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  expect_identical(terms_of(), before)
})

test_that("the parameters of a structured block are pooled over imputations", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  skip_if_not_installed("mice")
  sets <- lapply(1:3, function(k) {
    d <- .rs_data(25L)
    d$x[1:40] <- withr::with_seed(k, stats::rnorm(40L))
    d
  })
  fits <- lapply(sets, function(d) .rs_lmer("ar1(0 + ft | g)", d))
  tab <- .rs_table(mice::as.mira(fits))
  rows <- .rs_rows(tab)
  expect_identical(rows$term, c("re::g::ft", "re::g::ft::AR(1)::cor"))
  each <- vapply(
    fits,
    function(f) {
      v <- lme4::VarCorr(f)$g
      c(attr(v, "stddev")[[1L]]^2, attr(v, "correlation")[2L, 1L])
    },
    numeric(2L)
  )
  # The mean of the variances and that of the correlations.
  expect_equal(rows$estimate, c(sqrt(mean(each[1L, ])), mean(each[2L, ])))
  expect_match(
    .rs_note(tab),
    "(g ft): first-order autoregressive.",
    fixed = TRUE
  )
  # A model without an ICC has none when it is pooled.
  icc_of <- function(fits) {
    .mi_random_effects(lapply(fits, as_regression_frame), fits)$icc
  }
  expect_true(is.na(suppressMessages(icc_of(fits))))
  # Two structures are two models in a nested pair.
  cs <- .rs_lmer("cs(0 + ft | g)", sets[[3L]])
  expect_match(
    .mi_pair_reason(fits[3L], list(cs)),
    "differ by their random effects",
    fixed = TRUE
  )
})

test_that("the fits of an imputed-data object have one random part", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  skip_if_not_installed("mice")
  d <- .rs_data(25L)
  for (rhs in list(
    c("ar1(0 + ft | g)", "cs(0 + ft | g)"),
    c("(1 | g)", "(x | g)")
  )) {
    fits <- suppressMessages(lapply(rhs, .rs_lmer, d = d))
    err <- expect_error(
      table_regression(mice::as.mira(fits)),
      class = "spicy_invalid_input"
    )
    expect_match(
      conditionMessage(err),
      "Their random-effect structure differs.",
      fixed = TRUE
    )
  }
})

test_that("profile intervals reach the rows of a structured lme4 block", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  d <- .rs_data()
  d$h <- factor(rep_len(1:9, nrow(d)))
  d$y <- d$y + withr::with_seed(2, stats::rnorm(9L))[d$h]
  low <- function(fit) {
    rows <- broom::tidy(.rs_table(fit, re_ci = "profile"))
    rows$conf.low[rows$estimate_type == "vc"]
  }
  # The rank of each parameter as its bound, under the names lme4 2.1.0
  # gives, without the time of a profile. `named = FALSE`: confint() stops,
  # as it does for an ar1() when these names are asked for.
  rank_of <- function(rhs, parameters, named = TRUE) {
    fit <- suppressMessages(.rs_lmer(rhs, d))
    k <- seq_along(parameters) / 10
    testthat::local_mocked_bindings(
      confint = function(object, ..., oldNames = TRUE, signames = TRUE) {
        described <- !oldNames || !signames
        if (described && !named) {
          stop("'names' attribute [7] must be the same length as the vector")
        }
        id <- if (described) parameters else sprintf(".sig%02d", seq_along(k))
        matrix(c(k, k + 0.1), ncol = 2L, dimnames = list(id, NULL))
      },
      .package = "stats"
    )
    round(low(fit) * 10)
  }
  each <- c(paste0("sd_ft", 1:4, "|g"), "cor_rho|g", "sigma")
  expect_equal(rank_of("cs(0 + ft | g)", each), 1:6)
  # The two bars of `(x || g)` are named after their factor. The second is
  # "g.1" in VarCorr(): 0.14.1 left its interval out.
  bars <- c("sd_(Intercept)|g", "sd_at|g", "sigma")
  expect_equal(rank_of("(at || g)", bars), 1:3)
  # Two blocks on one factor share their names.
  two <- c("sd_*|g", "sd_*|g", "sigma")
  rhs <- "diag(0 + ft | g, hom = TRUE) + diag(0 + x + at | g, hom = TRUE)"
  expect_equal(rank_of(rhs, two), 1:3)
  # The parameters of a block, then those of the next one.
  one <- c("sd_*|g", "cor_rho|g", "sd_(Intercept)|h", "sigma")
  rhs <- "(1 | h) + ar1(0 + ft | g)"
  expect_equal(rank_of(rhs, one, named = FALSE), 1:4)
})

test_that("a model without a residual variance has no statistic of it", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  # The usual form of a structured covariance with one observation per
  # time. The model without the random effects has no variance at all: the
  # LR statistic against it was 2e10.
  d <- .rs_data()
  fit <- .rs_tmb("ar1(0 + ft | g)", d[d$rep == 1L, ], dispformula = ~0)
  tab <- .rs_table(fit)
  expect_identical(.rs_labels(tab), c("\u03c3 g ft", "\u03c1 g ft (AR(1))"))
  expect_no_match(.rs_note(tab), "LR test")
  expect_null(.compute_null_model_lrt(fit))
  # glmmTMB holds sigma at 1e-4.
  expect_lt(stats::sigma(fit), 2e-4)
  expect_identical(as_regression_frame(fit)$info$fit_stats$sigma, NA_real_)
  # The random effects hold what the fixed effects leave of the variance.
  r2 <- .nakagawa_r2(fit)
  expect_true(is.na(r2$conditional))
  v <- unlist(.nakagawa_components(fit))
  expect_equal(r2$marginal, v[["var_f"]] / sum(v))
  expect_gt(v[["var_g"]], 0)
})

test_that("a glmmTMB fit without its covariance matrices is refused", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  skip_if_not("full_cor" %in% names(formals(glmmTMB::glmmTMBControl)))
  d <- .rs_data()
  bare <- glmmTMB::glmmTMBControl(full_cor = FALSE)
  terms <- c("(1 | g)", "(0 + ft | g)", "ar1(0 + ft | g)", "hetar1(0 + ft | g)")
  for (rhs in terms) {
    err <- expect_error(
      .rs_table(.rs_tmb(rhs, d, control = bare)),
      class = "spicy_unsupported"
    )
    expect_match(conditionMessage(err), "full_cor = FALSE", fixed = TRUE)
  }
  # The matrix of a diagonal or a spatial block is kept.
  for (rhs in c("homdiag(0 + ft | g)", "exp(0 + pos | g)")) {
    expect_equal(
      .rs_rows(.rs_table(.rs_tmb(rhs, d, control = bare))),
      .rs_rows(.rs_table(.rs_tmb(rhs, d)))
    )
  }
})
