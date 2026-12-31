# Corrections to the rms family (ols, lrm, Glm, cph) found on 2026-11-19
# while preparing the article on rms fits.

rmsfx_data <- function(seed = 1, n = 300) {
  set.seed(seed)
  d <- data.frame(
    x1 = rnorm(n),
    x2 = rnorm(n),
    w = runif(n, 0.5, 3),
    g = factor(sample(15, n, TRUE)),
    sex = factor(sample(c("f", "m"), n, TRUE))
  )
  d$y <- 1 + 0.5 * d$x1 - 0.3 * d$x2^2 + rnorm(n)
  d$yb <- rbinom(n, 1, plogis(0.4 * d$x1 + 0.3 * log(d$w)))
  d$time <- rexp(n, exp(0.3 * d$x1 + 0.4 * log(d$w)))
  d$status <- rbinom(n, 1, 0.8)
  d
}

rmsfx_se <- function(tbl, term) {
  as.numeric(tbl$SE[tbl$variable == term & tbl$.row_role == "coef"])
}


# ---- F1: a robcov() or bootcov() fit names its own variance -----------------

test_that("a fit passed through robcov() or bootcov() names that variance in the note", {
  skip_if_not_installed("rms")
  d <- rmsfx_data()
  m <- rms::lrm(yb ~ x1 + x2, data = d, x = TRUE, y = TRUE)
  g <- d$g
  set.seed(3)
  b <- rms::bootcov(m, B = 20)
  set.seed(3)
  bc <- rms::bootcov(m, cluster = g, B = 20)
  out <- capture.output(print(table_regression(
    list(
      m = m,
      r = rms::robcov(m),
      rc = rms::robcov(m, cluster = g),
      b = b,
      bc = bc
    ),
    show_columns = "se"
  )))
  note <- paste(out, collapse = " ")
  expect_match(note, "m: classical (Fisher information)", fixed = TRUE)
  expect_match(note, "r: robust (Huber)", fixed = TRUE)
  expect_match(note, "rc: cluster-robust (Huber), clusters by g", fixed = TRUE)
  expect_match(note, "b: nonparametric bootstrap (20 replicates)", fixed = TRUE)
  expect_match(
    note,
    "bc: cluster bootstrap (20 replicates), clusters by g",
    fixed = TRUE
  )

  o <- rms::ols(y ~ x1, data = d, x = TRUE, y = TRUE)
  out <- capture.output(print(table_regression(rms::robcov(o))))
  expect_match(
    paste(out, collapse = " "),
    "Std. errors: robust (sandwich).",
    fixed = TRUE
  )
  ph <- rms::cph(
    survival::Surv(time, status) ~ x1,
    data = d,
    x = TRUE,
    y = TRUE
  )
  out <- capture.output(print(table_regression(rms::robcov(ph, cluster = g))))
  expect_match(
    paste(out, collapse = " "),
    "cluster-robust (Lin-Wei), clusters by g",
    fixed = TRUE
  )
})

test_that("the bootstrap variance of an lrm marks its nested test as a Wald test", {
  skip_if_not_installed("rms")
  d <- rmsfx_data()
  m <- rms::lrm(yb ~ x1 + x2, data = d, x = TRUE, y = TRUE)
  set.seed(3)
  b <- rms::bootcov(m, B = 20)
  expect_true(nested_own_robust_vcov(b))
})


# ---- F2: vcov = "CR0" on such a fit starts from the model's variance --------

test_that("vcov = 'CR0' on a robcov() fit equals robcov() on the fit itself", {
  skip_if_not_installed("rms")
  d <- rmsfx_data()
  g <- d$g
  m <- rms::lrm(yb ~ x1 + x2, data = d, x = TRUE, y = TRUE)
  o <- rms::ols(y ~ x1 + x2, data = d, x = TRUE, y = TRUE)
  gl <- rms::Glm(yb ~ x1 + x2, family = binomial, data = d, x = TRUE, y = TRUE)
  ph <- rms::cph(
    survival::Surv(time, status) ~ x1 + x2,
    data = d,
    x = TRUE,
    y = TRUE
  )
  for (fit in list(m, o, gl, ph)) {
    want <- sqrt(diag(stats::vcov(rms::robcov(fit, cluster = g))))[["x1"]]
    for (fit_in in list(rms::robcov(fit), rms::robcov(fit, cluster = g))) {
      tbl <- table_regression(
        fit_in,
        vcov = "CR0",
        cluster = g,
        show_columns = "se",
        digits = 12,
        output = "data.frame"
      )
      expect_equal(rmsfx_se(tbl, "x1"), want, tolerance = 1e-10)
    }
  }
  # An ols bootstrap fit keeps the model's variance in orig.var.
  set.seed(3)
  ob <- rms::bootcov(o, B = 10)
  tbl <- table_regression(
    ob,
    vcov = "CR0",
    cluster = g,
    show_columns = "se",
    digits = 12,
    output = "data.frame"
  )
  want <- sqrt(diag(stats::vcov(rms::robcov(o, cluster = g))))[["x1"]]
  expect_equal(rmsfx_se(tbl, "x1"), want, tolerance = 1e-10)
})

test_that("vcov = 'CR0' on an lrm bootstrap fit, which lost the model's variance, is refused", {
  skip_if_not_installed("rms")
  d <- rmsfx_data()
  m <- rms::lrm(yb ~ x1, data = d, x = TRUE, y = TRUE)
  set.seed(3)
  b <- rms::bootcov(m, B = 10)
  expect_error(
    table_regression(b, vcov = "CR0", cluster = d$g),
    "did not keep",
    class = "spicy_unsupported_vcov"
  )
})


# ---- F3: a cph() with a cluster() term carries the sandwich of that term ----

rmsfx_cph_cluster <- function() {
  Surv <- survival::Surv
  cluster <- rms::cluster
  d <- rmsfx_data()
  d$w <- rep(c(0.5, 2, 1.5), length.out = nrow(d))
  cph <- rms::cph
  # Each call written out: the note reads the cluster in it.
  list(
    d = d,
    plain = cph(Surv(time, status) ~ x1 + x2, d, x = TRUE, y = TRUE),
    small = cph(Surv(time, status) ~ x1 + cluster(g), d, x = TRUE, y = TRUE),
    term = cph(
      Surv(time, status) ~ x1 + x2 + cluster(g),
      d,
      x = TRUE,
      y = TRUE,
      eps = 1e-8
    ),
    weighted = cph(
      Surv(time, status) ~ x1 + x2 + cluster(g),
      d,
      weights = w,
      x = TRUE,
      y = TRUE,
      eps = 1e-8
    )
  )
}

test_that("the note of a cph() with cluster() names the sandwich it carries", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  m <- rmsfx_cph_cluster()
  Surv <- survival::Surv
  twins <- list(
    term = survival::coxph(Surv(time, status) ~ x1 + x2, m$d, cluster = g),
    weighted = survival::coxph(
      Surv(time, status) ~ x1 + x2,
      m$d,
      weights = w,
      cluster = g
    )
  )
  for (nm in names(twins)) {
    fr <- expect_no_warning(as_regression_frame(m[[nm]]))
    expect_equal(
      fr$coefs$std_error,
      unname(sqrt(diag(stats::vcov(twins[[nm]])))),
      tolerance = 1e-5,
      info = nm
    )
    # Not the variance of the model.
    expect_false(isTRUE(all.equal(
      fr$coefs$std_error,
      unname(sqrt(diag(twins[[nm]]$naive.var))),
      tolerance = 1e-3
    )))
  }
  label <- "cluster-robust (Lin-Wei), clusters by g"
  expect_match(attr(table_regression(m$term), "note"), label, fixed = TRUE)
  expect_match(attr(table_regression(m$weighted), "note"), label, fixed = TRUE)
  # The formula given by a name: read, unless the name now holds another
  # formula, whose clusters are not those of the fit.
  f <- Surv(time, status) ~ x1 + cluster(g)
  environment(f) <- list2env(list(cluster = rms::cluster), environment())
  by_name <- rms::cph(f, m$d)
  said <- function() as_regression_frame(by_name)$info$vcov_label
  expect_identical(said(), label)
  f <- Surv(time, status) ~ x2 + cluster(sex)
  expect_identical(said(), "cluster-robust (Lin-Wei), cluster vector supplied")
  f <- NULL
  expect_identical(said(), "cluster-robust (Lin-Wei), cluster vector supplied")
  expect_match(
    as_regression_frame(m$plain)$info$vcov_label,
    "classical",
    fixed = TRUE
  )
})

test_that("vcov = 'CR0' on a cph() with cluster() starts from the model's variance", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  m <- rmsfx_cph_cluster()
  g <- m$d$g
  se <- function(fit, ...) as_regression_frame(fit, ...)$coefs$std_error
  cr0 <- function(fit) se(fit, vcov = "CR0", cluster = g)
  own <- se(m$term)
  expect_equal(cr0(m$term), own, tolerance = 1e-8)
  expect_equal(cr0(m$weighted), se(m$weighted), tolerance = 1e-8)
  # robcov() starts from the sandwich of the term: another variance, which
  # the table shows with a warning.
  twice <- rms::robcov(m$term, g)
  expect_equal(cr0(twice), own, tolerance = 1e-8)
  expect_warning(
    shown <- se(twice),
    "starts from the robust variance of its `cluster()` term.",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  expect_equal(shown, unname(sqrt(diag(twice$var))), tolerance = 1e-10)
  expect_false(isTRUE(all.equal(shown, own, tolerance = 0.01)))
  # bootcov() refits the model: nothing to warn of.
  set.seed(3)
  boot <- rms::bootcov(m$term, g, B = 10)
  fr <- expect_no_warning(as_regression_frame(boot))
  expect_match(fr$info$vcov_label, "bootstrap", fixed = TRUE)
  expect_equal(cr0(boot), own, tolerance = 1e-8)
})

test_that("the VIF and the nested test of a cph() with cluster()", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  m <- rmsfx_cph_cluster()
  # The variance the VIF are computed from is the model's.
  bread <- function(fit) unname(diag(.vif_mean_model(fit)$V))
  want <- bread(m$plain)
  expect_length(want, 2L)
  expect_false(anyNA(want))
  expect_equal(bread(m$term), want, tolerance = 1e-3)
  expect_equal(bread(rms::robcov(m$term, m$d$g)), want, tolerance = 1e-3)
  # Its hierarchy is tested with the variance of its rows.
  expect_true(nested_own_robust_vcov(m$term))
  expect_false(nested_own_robust_vcov(m$plain))
  out <- capture.output(print(table_regression(
    list(m$small, m$term),
    nested = TRUE
  )))
  expect_match(paste(out, collapse = "\n"), "Wald", fixed = TRUE)
})


test_that("a cluster() term that rms does not read as clusters is said", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  d <- rmsfx_data()
  d$id <- as.integer(d$g)
  Surv <- survival::Surv
  cluster <- rms::cluster
  taken <- list(
    "rms::cluster(id)" = rms::cph(
      Surv(time, status) ~ x1 + rms::cluster(id),
      d
    ),
    "survival::cluster(id)" = rms::cph(
      Surv(time, status) ~ x1 + survival::cluster(id),
      d
    )
  )
  for (term in names(taken)) {
    # A numeric covariate, and the variance of the model.
    expect_length(stats::coef(taken[[term]]), 2L)
    expect_null(taken[[term]]$naive.var)
    expect_warning(
      table_regression(taken[[term]]),
      sprintf("`cph()` took `%s` for a covariate", term),
      fixed = TRUE,
      class = "spicy_caveat"
    )
  }
  expect_warning(
    table_regression(rms::ols(y ~ x1 + rms::cluster(id), d)),
    "`ols()` took `rms::cluster(id)` for a covariate",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  # An ols and an lrm drop the term, whoever writes it.
  o <- rms::ols(y ~ x1 + cluster(g), d, x = TRUE, y = TRUE)
  expect_equal(
    stats::vcov(o),
    stats::vcov(rms::ols(y ~ x1, d)),
    tolerance = 1e-8
  )
  expect_warning(
    table_regression(o),
    "`ols()` left `cluster(g)` out of the fit",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  expect_warning(
    table_regression(rms::lrm(yb ~ x1 + cluster(g), d)),
    "`lrm()` left `cluster(g)` out of the fit",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  # Nothing to say of a variance grouped otherwise, nor of a cph's term.
  expect_no_warning(table_regression(o, vcov = "CR0", cluster = d$g))
  expect_no_warning(table_regression(rms::robcov(o, d$g)))
  expect_no_warning(
    table_regression(rms::cph(Surv(time, status) ~ x1 + cluster(g), d))
  )
})

test_that("clusters written as an expression are named by it in the note", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- rmsfx_data()
  Surv <- survival::Surv
  cluster <- survival::cluster
  fits <- list(
    survival::coxph(Surv(time, status) ~ x1 + cluster(paste(g)), d),
    survival::coxph(Surv(time, status) ~ x1, d, cluster = paste(g)),
    survival::survreg(Surv(time, status) ~ x1 + cluster(paste(g)), d)
  )
  if (requireNamespace("rms", quietly = TRUE)) {
    fits$cph <- rms::cph(Surv(time, status) ~ x1 + cluster(paste(g)), d)
  }
  for (fit in fits) {
    expect_match(
      as_regression_frame(fit)$info$vcov_label,
      "clusters by paste(g)",
      fixed = TRUE
    )
  }
})


# ---- F4: an ols hierarchy is compared as its lm twin ------------------------

test_that("nested ols fits give the change rows of their lm twin", {
  skip_if_not_installed("rms")
  d <- rmsfx_data()
  o0 <- rms::ols(y ~ x1, data = d)
  o1 <- rms::ols(y ~ x1 + x2 + w, data = d)
  l0 <- lm(y ~ x1, data = d)
  l1 <- lm(y ~ x1 + x2 + w, data = d)
  toks <- c(
    "r2_change",
    "adj_r2_change",
    "f_change",
    "f2_change",
    "lrt_change",
    "aic_change",
    "bic_change",
    "deviance_change",
    "p_change"
  )
  fs <- function(m) {
    fr <- table_regression(
      m,
      nested = TRUE,
      show_fit_stats = toks,
      digits = 10,
      output = "data.frame"
    )
    fr <- fr[fr$.row_role == "fit_stat", ]
    attr(fr, "note") <- NULL
    fr
  }
  expect_identical(fs(list(o0, o1)), fs(list(l0, l1)))
  av <- anova(l0, l1)
  def <- table_regression(list(o0, o1), nested = TRUE, output = "data.frame")
  expect_setequal(
    def$variable[def$.row_role == "fit_stat"],
    c("nobs", "r2", "r2_change", "f_change", "p_change")
  )
  expect_true(any(grepl(
    format(round(av$F[2], 2), nsmall = 2),
    capture.output(print(table_regression(list(o0, o1), nested = TRUE))),
    fixed = TRUE
  )))
})

test_that("a hierarchy holding a penalized ols or lrm fit has no change rows and says why", {
  skip_if_not_installed("rms")
  d <- rmsfx_data()
  pairs <- list(
    ols = list(
      rms::ols(y ~ x1, data = d),
      rms::ols(y ~ x1 + x2, data = d, penalty = 5)
    ),
    lrm = list(
      rms::lrm(yb ~ x1, data = d),
      rms::lrm(yb ~ x1 + x2, data = d, penalty = 5)
    )
  )
  for (m in pairs) {
    expect_warning(
      tbl <- table_regression(m, nested = TRUE, output = "data.frame"),
      "`nested = TRUE` cannot compare penalized fits",
      class = "spicy_ignored_arg"
    )
    expect_false(any(grepl("_change$", tbl$variable)))
    # A change token named in the call leaves with the comparison.
    expect_warning(
      tbl <- table_regression(
        m,
        nested = TRUE,
        show_fit_stats = c("nobs", "lrt_change", "p_change"),
        output = "data.frame"
      ),
      "Model 2",
      class = "spicy_ignored_arg"
    )
    expect_identical(tbl$variable[tbl$.row_role == "fit_stat"], "nobs")
  }
})

test_that("the stacked layout drops the comparison of a penalized hierarchy too", {
  skip_if_not_installed("rms")
  d <- rmsfx_data()
  pairs <- list(
    ols = list(
      rms::ols(y ~ x1, data = d),
      rms::ols(y ~ x1 + x2, data = d, penalty = 5)
    ),
    lrm = list(
      rms::lrm(yb ~ x1, data = d),
      rms::lrm(yb ~ x1 + x2, data = d, penalty = 5)
    )
  )
  for (m in pairs) {
    expect_warning(
      tbl <- table_regression(
        m,
        nested = TRUE,
        layout = "stacked",
        show_fit_stats = c("nobs", "lrt_change", "p_change"),
        output = "data.frame"
      ),
      "`nested = TRUE` cannot compare penalized fits",
      class = "spicy_ignored_arg"
    )
    expect_false(any(grepl("_change$", tbl$variable)))
    expect_true("nobs" %in% tbl$variable)
  }
})


# ---- F6: a transformed term reads as in the formula -------------------------

test_that("log(), sqrt() and I() terms of rms fits take the name of their lm twin", {
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  d <- rmsfx_data()
  d$a <- runif(nrow(d), 20, 70)
  # The rows that carry an estimate: a coefficient, or a level under the
  # header of its factor or of its interaction.
  rows <- function(models, ...) {
    tbl <- table_regression(models, ..., output = "data.frame")
    tbl[tbl$.row_role %in% c("coef", "level"), ]
  }
  f <- yb ~ log(w) * sex + x1 + I(a^2)
  tbl <- rows(
    list(
      glm = glm(f, data = d, family = binomial),
      lrm = rms::lrm(f, data = d),
      Glm = rms::Glm(f, data = d, family = binomial)
    ),
    show_columns = c("b", "ame")
  )
  expect_identical(
    tbl$variable[tbl$level %in% NA],
    c("(Intercept)", "log(w)", "x1", "I(a^2)")
  )
  # The interaction with a factor is a level row under its own header.
  expect_identical(tbl$level[tbl$variable %in% "log(w):sex"], "log(w):sexm")
  # The three columns fill the same rows: the AME of w on the log(w) row,
  # the AME of a on the I(a^2) row.
  for (col in c("lrm: B", "Glm: B", "lrm: AME", "Glm: AME")) {
    expect_equal(tbl[[col]], tbl[[sub("^[^:]+", "glm", col)]], tolerance = 1e-6)
  }
  on <- tbl$variable %in% c("log(w)", "I(a^2)")
  ame <- tbl[on, c("glm: AME", "lrm: AME", "Glm: AME")]
  expect_false(anyNA(unlist(ame)))

  tbl <- rows(
    list(
      lm = lm(y ~ sqrt(w) + sex, data = d),
      ols = rms::ols(y ~ sqrt(w) + rms::rcs(a, 3) + sex, data = d)
    ),
    show_columns = "b"
  )
  expect_identical(
    tbl$variable[tbl$level %in% NA],
    c("(Intercept)", "sqrt(w)")
  )
  full <- table_regression(
    list(
      lm = lm(y ~ sqrt(w) + sex, data = d),
      ols = rms::ols(y ~ sqrt(w) + rms::rcs(a, 3) + sex, data = d)
    ),
    show_columns = "b",
    output = "data.frame"
  )
  expect_identical(
    full$level[full$variable %in% "rms::rcs(a, 3)" & full$.row_role == "level"],
    c("a", "a'")
  )

  fs <- survival::Surv(time, status) ~ log(w) + sex + log(w):sex
  tbl <- rows(
    list(
      coxph = survival::coxph(fs, data = d),
      cph = rms::cph(fs, data = d)
    ),
    exponentiate = TRUE,
    show_columns = "b"
  )
  expect_identical(tbl$variable[tbl$level %in% NA], "log(w)")
  expect_identical(tbl$level[tbl$variable %in% "log(w):sex"], "log(w):sexm")
  expect_equal(tbl[["cph: HR"]], tbl[["coxph: HR"]], tolerance = 1e-4)
})

test_that("keep, drop and labels take the formula's spelling of a transformed rms term", {
  skip_if_not_installed("rms")
  d <- rmsfx_data()
  m <- rms::lrm(yb ~ log(w) * sex + x1, data = d)
  # The names of the rows that carry an estimate: a coefficient by its
  # variable, a level (of a factor, of an interaction) by its level.
  kept <- function(...) {
    tbl <- table_regression(m, ..., show_columns = "b", output = "data.frame")
    c(
      tbl$variable[tbl$.row_role == "coef"],
      tbl$level[tbl$.row_role == "level"]
    )
  }
  expect_true("log(w):sexm" %in% kept())
  expect_identical(
    setdiff(kept(keep = "^log\\(w\\)$"), "(Intercept)"),
    "log(w)"
  )
  expect_false("log(w):sexm" %in% kept(drop = "^log\\(w\\):"))
  tbl <- table_regression(
    m,
    labels = c("log(w)" = "Weight (log)"),
    show_columns = "b",
    output = "data.frame"
  )
  expect_true("Weight (log)" %in% tbl$label)
})


# ---- F9: the rms fitters outside the registry are refused by spicy ----------

test_that("orm, bj, npsurv and orm.fit fits are refused with a spicy condition", {
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  d <- rmsfx_data()
  fits <- list(
    rms::orm(y ~ x1, data = d),
    rms::orm.fit(d$x1, d$y),
    rms::bj(survival::Surv(time, status) ~ x1, data = d, x = TRUE, y = TRUE),
    rms::npsurv(survival::Surv(time, status) ~ 1, data = d)
  )
  for (fit in fits) {
    expect_error(
      table_regression(fit),
      "not a supported model class",
      class = "spicy_unsupported"
    )
  }
})


# ---- F10: a penalized fit says so ------------------------------------------

test_that("an lrm or ols fitted with a penalty says so in the note", {
  skip_if_not_installed("rms")
  d <- rmsfx_data()
  note <- function(x) paste(capture.output(print(x)), collapse = " ")
  m0 <- rms::lrm(yb ~ x1 + x2, data = d)
  m1 <- rms::lrm(yb ~ x1 + x2, data = d, penalty = 2)
  m2 <- rms::lrm(
    yb ~ x1 + rms::rcs(x2, 4),
    data = d,
    penalty = list(simple = 0.5, nonlinear = 4)
  )
  expect_match(
    note(table_regression(m1)),
    "Logistic regression. Penalized estimates (penalty: 2).",
    fixed = TRUE
  )
  expect_false(grepl("Penalized", note(table_regression(m0))))
  # A penalty of 0 is a fit by maximum likelihood.
  m00 <- rms::lrm(yb ~ x1 + x2, data = d, penalty = 0)
  expect_false(grepl("Penalized", note(table_regression(m00))))
  txt <- note(table_regression(list(MLE = m0, pen = m1, pen2 = m2)))
  expect_match(txt, "pen: penalized estimates (penalty: 2).", fixed = TRUE)
  expect_match(
    txt,
    "pen2: penalized estimates (penalty: simple 0.5, nonlinear 4).",
    fixed = TRUE
  )
  expect_false(grepl("MLE: penalized", txt, fixed = TRUE))
  o <- rms::ols(y ~ x1 + x2, data = d, penalty = 2)
  expect_match(
    note(table_regression(o)),
    "Penalized estimates (penalty: 2).",
    fixed = TRUE
  )

  withr::local_options(spicy.language = "fr")
  txt <- note(table_regression(m2))
  expect_match(
    txt,
    "Estimations p\u00E9nalis\u00E9es (p\u00E9nalit\u00E9\u00A0: simple 0,5\u00A0; non lin\u00E9aire 4).",
    fixed = TRUE
  )
})


# ---- The concordance note names its model in a table of several ------------

test_that("the concordance of a coxph fit beside a cph fit names its model", {
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  d <- rmsfx_data()
  f <- survival::Surv(time, status) ~ x1
  note <- function(x) paste(capture.output(print(x)), collapse = " ")
  txt <- note(table_regression(list(
    coxph = survival::coxph(f, data = d),
    cph = rms::cph(f, data = d)
  )))
  expect_match(txt, nb("coxph: concordance C = "), fixed = TRUE)
  # One model: the line stays bare.
  txt <- note(table_regression(survival::coxph(f, data = d)))
  expect_match(txt, nb("regression. Concordance C = "), fixed = TRUE)
})


# ---- A predictor that is a combination of the others -----------------------

test_that("a Glm shows the coefficient it drops, and the AME of the others", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rmsfx_data()
  d$twice <- 2 * d$x1
  shown <- function(fit, ...) {
    rows <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "se", "ame", "ame_se"),
      output = "long",
      ...
    ))
    rows[c("term", "estimate_type", "estimate", "std.error")]
  }
  as_Glm <- function(f) rms::Glm(f, binomial(), d, x = TRUE, y = TRUE)
  f <- yb ~ x1 + twice + sex
  fit <- as_Glm(f)
  a <- shown(fit)
  expect_identical(sum(a$term == "twice" & is.na(a$estimate)), 2L)
  expect_equal(a, shown(glm(f, binomial(), d)), tolerance = 1e-3)
  expect_match(
    attr(table_regression(fit), "note"),
    "Rank-deficient model",
    fixed = TRUE
  )
  # So under a cluster-robust variance.
  robust <- function(fit) shown(fit, vcov = "CR0", cluster = d$g)
  b <- robust(fit)
  gone <- b$term == "twice"
  expect_identical(sum(gone), 2L)
  expect_true(all(is.na(b[gone, c("estimate", "std.error")])))
  own <- robust(as_Glm(yb ~ x1 + sex))
  expect_equal(b[!gone, ], own, ignore_attr = TRUE, tolerance = 1e-6)
})

test_that("an ols, a lrm or a cph on collinear predictors is refused with the reason", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  d <- rmsfx_data()
  d$twice <- 2 * d$x1
  refused <- function(fit, said) {
    expect_error(
      table_regression(fit),
      said,
      class = "spicy_unsupported",
      fixed = TRUE
    )
  }
  # ols() drops the column or not, as the rounding goes. Its variance is that
  # of the whole design in both cases.
  f <- y ~ x1 + twice + sex
  dropped <- rms::ols(f, data = d, tol = 1e-7)
  expect_identical(names(which(is.na(coef(dropped)))), "twice")
  expect_gt(max(diag(vcov(dropped))), 1e6)
  refused(dropped, "Leave `twice` out of the formula")
  either <- rms::ols(f, data = d, x = TRUE, y = TRUE)
  refused(either, "`rms::ols()` computes them with it.")
  # Predictors that are close, and the singular variance of three clusters.
  d$near <- d$x1 + 1e-5 * d$x2
  sound <- rms::ols(y ~ x1 + near + sex, data = d, x = TRUE, y = TRUE)
  rows <- as.data.frame(table_regression(sound, output = "long"))
  expect_equal(
    rows$estimate[rows$term %in% c("x1", "near")],
    unname(coef(lm(y ~ x1 + near + sex, d))[2:3]),
    tolerance = 1e-4
  )
  few <- rms::robcov(sound, cluster = rep(1:3, length.out = nrow(d)))
  expect_s3_class(table_regression(few), "spicy_regression_table")
  expect_warning(
    lrm <- rms::lrm(yb ~ x1 + twice + sex, data = d),
    "Unable to fit model"
  )
  refused(lrm, "`rms::lrm()` could not fit the model.")
  f <- survival::Surv(time, status) ~ x1 + twice + sex
  capture.output(cph <- rms::cph(f, data = d))
  refused(cph, "`rms::cph()` could not fit the model.")
  # A penalty leaves no predictor out.
  pen <- rms::ols(y ~ x1 + twice + sex, data = d, penalty = 1)
  rows <- as.data.frame(table_regression(pen, output = "long"))
  expect_false(anyNA(rows$estimate[!(rows$is_reference %in% TRUE)]))
})

test_that("an lrm that rms returns on collinear predictors is refused too", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- rmsfx_data()
  d$three <- findInterval(d$y, quantile(d$y, 1:2 / 3))
  d$large <- 1e6 * d$x1
  d$total <- d$large + d$x2
  refused <- function(f, ...) {
    expect_error(
      table_regression(rms::lrm(f, data = d, ...)),
      "combination of the others",
      class = "spicy_unsupported",
      fixed = TRUE
    )
  }
  refused(three ~ large + x2 + total)
  # `tol` is the check of rms. The variance cannot be computed.
  refused(yb ~ large + x2 + total, tol = 0)
  # A sound model keeps its table, with few resamples of a bootstrap too.
  fit <- rms::lrm(three ~ large + x2 + sex, data = d, x = TRUE, y = TRUE)
  set.seed(1)
  for (m in list(fit, rms::bootcov(fit, B = 3))) {
    expect_s3_class(table_regression(m), "spicy_regression_table")
  }
  # The variance of a fit without residuals, or without residual df.
  expect_false(.is_singular_vcov(matrix(0, 2, 2)))
  expect_false(.is_singular_vcov(matrix(NaN, 2, 2)))
})

test_that("an ols or an lrm on a constant predictor is refused too", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- rmsfx_data()
  d$wave <- 2020
  refused <- function(fit, said) {
    expect_error(
      table_regression(fit),
      said,
      class = "spicy_unsupported",
      fixed = TRUE
    )
  }
  # ols() keeps it beside the intercept, with estimates of 1e12, or drops it.
  for (f in list(y ~ x1 + wave + sex, y ~ wave)) {
    for (tol in c(.Machine$double.eps, 1e-7)) {
      fit <- rms::ols(f, data = d, x = TRUE, y = TRUE, tol = tol)
      refused(fit, "Leave `wave` out of the formula")
      refused(rms::robcov(fit), " is constant or ")
    }
  }
  # An indicator per category: each is one with the intercept too.
  d$m <- as.numeric(d$sex == "m")
  d$f <- 1 - d$m
  refused(rms::ols(y ~ m + f + x1, d), "a combination of the others")
  # lrm() fails, returns a negative variance or a large one, as the rounding
  # goes.
  d$five <- findInterval(d$y, quantile(d$y, 1:4 / 5))
  for (value in c(1, 18, 2020)) {
    d$wave <- value
    capture.output(fit <- suppressWarnings(rms::lrm(five ~ x1 + wave, d)))
    refused(fit, "constant")
  }
  expect_true(.is_singular_vcov(diag(c(-1, 1)), c(FALSE, TRUE)))
  expect_identical(
    .constant_slopes(matrix(c(4, -2, 0, -2, 1, 0, 0, 0, 1), 3), 1:3 > 1, 1e-15),
    1L
  )
  # A predictor far from zero has its table.
  slope <- function(fit) {
    rows <- as.data.frame(table_regression(fit, output = "long"))
    unlist(rows[rows$term == "v", c("estimate", "std.error")])
  }
  own <- function(v, fun, f) slope(fun(f, cbind(d, v = v)))
  f <- y ~ v + sex
  expect_equal(
    own(d$x1 + 1e6, rms::ols, f),
    own(d$x1, rms::ols, f),
    tolerance = 1e-6
  )
  f <- five ~ v + sex
  expect_equal(
    own(d$x1 + 1e4, rms::lrm, f),
    own(d$x1, rms::lrm, f),
    tolerance = 1e-4
  )
})
