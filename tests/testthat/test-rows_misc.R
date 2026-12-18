# Outputs lost when a model dropped rows (lot of 2026-12-17): the change
# rows of two nested mixed models whose calls name different `subset`
# expressions, the RMST and risk-difference columns of a coxph with a
# missing `cluster()`, the interaction labels of a cph that lost rows, and
# the title of a two-step selection model whose formulas are objects.
# Each correction is checked metamorphically: the table of the "dirty"
# fit equals the table of the same model fitted on the clean rows.

# The numeric columns of a table rendered as a data frame, without its
# attributes (the note counts the rows the dirty fit removed).
.rm_numeric <- function(x) {
  cols <- as.list(x)
  as.data.frame(cols[vapply(cols, is.numeric, logical(1))], optional = TRUE)
}

# Orthodont with two missing Sex values and two missing distances: the
# smaller model aligns its sample on the larger one through its `subset`.
.rm_orthodont <- function() {
  d <- as.data.frame(nlme::Orthodont)
  d$Sex[c(20, 40)] <- NA
  d$distance[c(7, 66)] <- NA
  d
}

.rm_orthodont_clean <- function() {
  d <- .rm_orthodont()
  d[d$age > 8 & stats::complete.cases(d[c("distance", "Sex")]), ]
}


# ---- 1. Nested mixed models: the change rows of two subsets ---------------

test_that("nested lmer fits on the same rows through different subsets compare", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  e <- new.env()
  e$d <- .rm_orthodont()
  m1 <- eval(
    quote(lme4::lmer(
      distance ~ age + (1 | Subject),
      data = d,
      subset = age > 8 & !is.na(Sex)
    )),
    e
  )
  m2 <- eval(
    quote(lme4::lmer(
      distance ~ age * Sex + (1 | Subject),
      data = d,
      subset = age > 8
    )),
    e
  )
  # anova() refuses the pair on the text of the calls.
  expect_error(suppressMessages(stats::anova(m1, m2)), "same subset")
  # The data is gone: the comparison reads the fits only (refitML()).
  rm("d", envir = e)
  dc <- .rm_orthodont_clean()
  c1 <- lme4::lmer(distance ~ age + (1 | Subject), data = dc)
  c2 <- lme4::lmer(distance ~ age * Sex + (1 | Subject), data = dc)
  dirty <- expect_no_warning(
    table_regression(list(m1, m2), nested = TRUE, output = "data.frame")
  )
  clean <- table_regression(list(c1, c2), nested = TRUE, output = "data.frame")
  expect_equal(.rm_numeric(dirty), .rm_numeric(clean), tolerance = 1e-8)
  # anova(c1, c2) on the 77 clean rows, refitted by ML:
  # AIC 332.063424 and 320.630295, BIC 341.4386456 and 334.6931276,
  # Chisq 15.43312893 on 2 df, p 0.0004453881.
  cell <- function(v) dirty[["Model 2: B"]][dirty$variable == v]
  expect_equal(cell("aic_change"), 320.630295 - 332.063424, tolerance = 1e-6)
  expect_equal(cell("bic_change"), 334.6931276 - 341.4386456, tolerance = 1e-6)
  expect_equal(cell("lrt_change"), 15.43312893, tolerance = 1e-6)
  expect_equal(cell("p_change"), 0.0004453881, tolerance = 1e-6)
})

test_that("under CR1 the information criteria of the pair stay", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  skip_if_not_installed("clubSandwich")
  d <- .rm_orthodont()
  m1 <- lme4::lmer(
    distance ~ age + (1 | Subject),
    data = d,
    subset = age > 8 & !is.na(Sex)
  )
  m2 <- lme4::lmer(
    distance ~ age * Sex + (1 | Subject),
    data = d,
    subset = age > 8
  )
  dc <- .rm_orthodont_clean()
  c1 <- lme4::lmer(distance ~ age + (1 | Subject), data = dc)
  c2 <- lme4::lmer(distance ~ age * Sex + (1 | Subject), data = dc)
  tab <- function(a, b) {
    table_regression(
      list(a, b),
      nested = TRUE,
      vcov = "CR1",
      cluster = ~Subject,
      output = "data.frame"
    )
  }
  dirty <- tab(m1, m2)
  clean <- tab(c1, c2)
  expect_equal(.rm_numeric(dirty), .rm_numeric(clean), tolerance = 1e-8)
  expect_true(is.finite(dirty[["Model 2: B"]][dirty$variable == "aic_change"]))
})

test_that("nested glmmTMB fits on the same rows through different subsets compare", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("nlme")
  d <- .rm_orthodont()
  t1 <- glmmTMB::glmmTMB(
    distance ~ age + (1 | Subject),
    data = d,
    subset = age > 8 & !is.na(Sex)
  )
  t2 <- glmmTMB::glmmTMB(
    distance ~ age * Sex + (1 | Subject),
    data = d,
    subset = age > 8
  )
  expect_error(stats::anova(t1, t2), "same subset")
  dc <- .rm_orthodont_clean()
  c1 <- glmmTMB::glmmTMB(distance ~ age + (1 | Subject), data = dc)
  c2 <- glmmTMB::glmmTMB(distance ~ age * Sex + (1 | Subject), data = dc)
  dirty <- table_regression(list(t1, t2), nested = TRUE, output = "data.frame")
  clean <- table_regression(list(c1, c2), nested = TRUE, output = "data.frame")
  expect_equal(.rm_numeric(dirty), .rm_numeric(clean), tolerance = 1e-6)
  # anova(c1, c2), computed apart.
  av <- stats::anova(c1, c2)
  expect_equal(
    dirty[["Model 2: B"]][dirty$variable == "lrt_change"],
    av$Chisq[2L],
    tolerance = 1e-6
  )
})

test_that("a pair on different rows keeps no change rows, with a warning", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  d <- .rm_orthodont()
  d <- d[stats::complete.cases(d), ]
  n <- nrow(d)
  r1 <- lme4::lmer(
    distance ~ age + (1 | Subject),
    data = d,
    subset = seq_len(n) <= 70
  )
  r2 <- lme4::lmer(
    distance ~ age * Sex + (1 | Subject),
    data = d,
    subset = seq_len(n) > n - 70
  )
  expect_warning(
    x <- table_regression(list(r1, r2), nested = TRUE, output = "data.frame"),
    "could not compare Model 2 with Model 1",
    class = "spicy_fallback"
  )
  expect_false("lrt_change" %in% x$variable)
})

test_that("a pair whose responses differ keeps no change rows, with a warning", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  d1 <- .rm_orthodont()
  d1 <- d1[stats::complete.cases(d1), ]
  d2 <- d1
  d2$distance <- d2$distance + rep(c(-1, 1), length.out = nrow(d2))
  s1 <- lme4::lmer(distance ~ age + (1 | Subject), data = d1)
  s2 <- lme4::lmer(distance ~ age * Sex + (1 | Subject), data = d2)
  expect_warning(
    x <- table_regression(list(s1, s2), nested = TRUE, output = "data.frame"),
    "values of the response differ",
    class = "spicy_fallback"
  )
  expect_false("lrt_change" %in% x$variable)
  # A copy of the same data compares: the rows and the response are the
  # same.
  d3 <- d1
  s3 <- lme4::lmer(distance ~ age * Sex + (1 | Subject), data = d3)
  y <- expect_no_warning(
    table_regression(list(s1, s3), nested = TRUE, output = "data.frame")
  )
  expect_true(is.finite(y[["Model 2: B"]][y$variable == "lrt_change"]))
})

test_that("a least-squares pair whose anova() fails says so", {
  skip_on_cran()
  m_a <- lm(mpg ~ wt, data = mtcars[1:20, ])
  m_b <- lm(mpg ~ wt + hp, data = mtcars)
  expect_warning(
    spicy:::compute_one_pair_lm(m_a, m_b, k = 3L),
    "could not compare Model 4 with Model 3",
    class = "spicy_fallback"
  )
})


# ---- 2. coxph with cluster(g) and a missing g: RMST and risk difference ---

.rm_lung_cluster <- function() {
  set.seed(1)
  d <- survival::lung
  rownames(d) <- NULL
  d$sex <- factor(d$sex, 1:2, c("m", "f"))
  d$g <- factor(sample(1:25, nrow(d), TRUE))
  d$g[which(d$age > 55)[1:4]] <- NA
  d
}

.rm_estimands <- function(fit) {
  set.seed(1)
  table_regression(
    fit,
    show_columns = c("b", "rmst", "rmst_se", "risk_diff", "risk_diff_se"),
    tau = 500,
    at_time = 365,
    boot_n = 30,
    output = "data.frame"
  )
}

test_that("RMST and risk difference of a coxph with a missing cluster() read the fit's rows", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .rm_lung_cluster()
  f <- survival::Surv(time, status) ~ age + sex + survival::cluster(g)
  fS <- survival::coxph(f, data = d, subset = age > 55)
  fN <- survival::coxph(f, data = d)
  cS <- survival::coxph(f, data = d[which(d$age > 55 & !is.na(d$g)), ])
  cN <- survival::coxph(f, data = d[!is.na(d$g), ])
  expect_identical(nrow(spicy:::.coxph_estimand_data(fS)), 175L)
  expect_identical(nrow(spicy:::.coxph_estimand_data(fN)), 224L)
  expect_equal(
    .rm_numeric(.rm_estimands(fS)),
    .rm_numeric(.rm_estimands(cS)),
    tolerance = 1e-8
  )
  expect_equal(
    .rm_numeric(.rm_estimands(fN)),
    .rm_numeric(.rm_estimands(cN)),
    tolerance = 1e-8
  )
  # The point estimates, computed apart by g-computation on the clean
  # rows: the mean over subjects of exp(-H0(t) exp(lp)) with sex set to
  # each level, from basehaz(centered = FALSE).
  dc <- d[!is.na(d$g), ]
  bh <- survival::basehaz(cN, centered = FALSE)
  H <- stats::stepfun(bh$time, c(0, bh$hazard))
  surv_at <- function(lev, t) {
    nd <- dc
    nd$sex <- factor(lev, levels(dc$sex))
    lp <- stats::predict(cN, newdata = nd, type = "lp", reference = "zero")
    mean(exp(-H(t) * exp(lp)))
  }
  rd <- (1 - surv_at("f", 365)) - (1 - surv_at("m", 365))
  got <- .rm_estimands(fN)
  expect_equal(
    got[["dRisk (365)"]][got$level %in% "f"],
    rd,
    tolerance = 1e-8
  )
})

test_that("a survreg with a missing cluster() reads the fit's rows", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .rm_lung_cluster()
  f <- survival::Surv(time, status) ~ age + sex + survival::cluster(g)
  fN <- survival::survreg(f, data = d)
  cN <- survival::survreg(f, data = d[!is.na(d$g), ])
  # survreg's model.frame() keeps the four rows its na.action names.
  expect_identical(nrow(stats::model.frame(fN)), 228L)
  expect_identical(nrow(spicy:::.survreg_estimand_data(fN)), 224L)
  expect_equal(
    .rm_numeric(.rm_estimands(fN)),
    .rm_numeric(.rm_estimands(cN)),
    tolerance = 1e-6
  )
})

test_that("recovered data that lost rows of the fit is refused for that reason", {
  skip_on_cran()
  skip_if_not_installed("survival")
  e <- new.env()
  e$dd <- .rm_lung_cluster()
  fit <- eval(
    quote(survival::coxph(
      survival::Surv(time, status) ~ age + sex + survival::cluster(g),
      data = dd,
      model = TRUE
    )),
    e
  )
  e$dd <- e$dd[-(10:12), ]
  expect_error(
    spicy:::.coxph_estimand_data(fit),
    "Recovered 221 rows; the fit used 224",
    class = "spicy_invalid_input"
  )
})


# ---- 3. cph: interaction labels with a missing value ----------------------

test_that("the interaction of an rms fit that lost rows keeps its labels", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- survival::lung
  rownames(d) <- NULL
  d$sex <- factor(d$sex, 1:2, c("m", "f"))
  d$dead <- as.integer(d$status == 2)
  dNA <- d
  dNA$ph.karno[which(d$age > 55 & !is.na(d$ph.karno))[1:5]] <- NA
  dB <- dNA[
    stats::complete.cases(dNA[c("time", "status", "age", "ph.karno")]),
  ]
  # With survival 3.8-12 and later, cph's model.frame() fails once a row
  # is dropped. It does not with survival 3.8-6, which R 4.5 ships.
  fit_na <- rms::cph(
    survival::Surv(time, status) ~ age * sex + ph.karno,
    data = dNA,
    x = TRUE,
    y = TRUE
  )
  fit_cl <- rms::cph(
    survival::Surv(time, status) ~ age * sex + ph.karno,
    data = dB,
    x = TRUE,
    y = TRUE
  )
  # The text of the table, but for its note (which counts the rows the
  # fit removed).
  txt <- function(fit) {
    out <- capture.output(print(table_regression(
      fit,
      show_columns = c("b", "se")
    )))
    out[!startsWith(out, "Note.")]
  }
  expect_identical(txt(fit_na), txt(fit_cl))
  expect_true(any(grepl("age \u00d7 f", txt(fit_na), fixed = TRUE)))
  # ols, lrm and Glm read their levels through model.frame(), which
  # works on them: same text with and without the missing rows.
  for (fun in c("ols", "lrm", "Glm")) {
    f <- switch(
      fun,
      ols = function(dd) rms::ols(meal.cal ~ age * sex + ph.karno, data = dd),
      lrm = function(dd) rms::lrm(dead ~ age * sex + ph.karno, data = dd),
      Glm = function(dd) {
        rms::Glm(dead ~ age * sex + ph.karno, family = binomial, data = dd)
      }
    )
    dd_cl <- dNA[
      stats::complete.cases(dNA[c(
        "dead",
        "age",
        "ph.karno",
        if (fun == "ols") "meal.cal"
      )]),
    ]
    expect_identical(txt(f(dNA)), txt(f(dd_cl)), info = fun)
  }
})


# ---- 4. Two-step selection: the title names the outcome -------------------

test_that("a two-step selection model is titled by its outcome, formulas as objects or not", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  data("Mroz87", package = "sampleSelection", envir = environment())
  fsel <- lfp ~ age + I(age^2) + faminc + kids5 + educ
  fout <- wage ~ exper + I(exper^2) + educ + city
  title <- function(fit) capture.output(print(table_regression(fit)))[1L]
  for (m in c("2step", "ml")) {
    a1 <- sampleSelection::selection(fsel, fout, data = Mroz87, method = m)
    a2 <- sampleSelection::selection(
      lfp ~ age + I(age^2) + faminc + kids5 + educ,
      wage ~ exper + I(exper^2) + educ + city,
      data = Mroz87,
      method = m
    )
    expect_identical(title(a1), title(a2), info = m)
    expect_match(title(a1), "wage$", info = m)
    # The selection equation is read the same way.
    expect_identical(
      deparse(spicy:::.selection_equation_terms(a1, "selection")[[2L]]),
      "lfp",
      info = m
    )
  }
})

test_that("the pieces of the mixed comparison fail closed", {
  skip_on_cran()
  # A fit without a model frame is not shown to use the same data.
  m <- lm(mpg ~ wt, data = mtcars)
  expect_false(spicy:::nested_same_data(structure(list(), class = "foo"), m))
  # Without a frame or a kept response, nothing is said against the pair.
  expect_null(spicy:::nested_data_mismatch(structure(list(), class = "foo"), m))
  # anova() that returns no table is named as such.
  expect_warning(
    spicy:::warn_nested_pair_skipped(NULL),
    "could not compare the two models.*no model-comparison table",
    class = "spicy_fallback"
  )
})

test_that("an rms fit without a categorical predictor keeps its levels", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- survival::lung
  fit <- rms::cph(survival::Surv(time, status) ~ age * ph.karno, data = d)
  expect_null(spicy:::.reg_rms_xlevels(fit, NULL))
})

test_that("a two-step fit read without its internal fit falls back on the call", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  data("Mroz87", package = "sampleSelection", envir = environment())
  fsel <- lfp ~ age + faminc + kids5 + educ
  a <- sampleSelection::selection(
    lfp ~ age + faminc + kids5 + educ,
    wage ~ exper + educ,
    data = Mroz87,
    method = "2step"
  )
  a$lm <- NULL
  expect_identical(
    deparse(spicy:::.selection_equation_terms(a, "outcome")[[2L]]),
    "wage"
  )
  # A symbol of the call is never evaluated.
  b <- sampleSelection::selection(
    fsel,
    wage ~ exper + educ,
    data = Mroz87,
    method = "2step"
  )
  b$lm <- NULL
  expect_null(spicy:::.selection_equation_terms(b, "selection"))
})


# ---- 5. Recovered rows checked against the fit (reprise of 2026-12-17) ----

# The warnings of an expression, every class kept: a test filters the one
# it expects and checks that none is left.
.rm_warnings <- function(expr) {
  w <- list()
  value <- withCallingHandlers(expr, warning = function(cnd) {
    w[[length(w) + 1L]] <<- cnd
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = w)
}

# diabetic with 14 missing clusters and two weights, the draws in this
# order (the pinned values below depend on it).
.rm_diabetic <- function() {
  d <- survival::diabetic
  d$laser <- factor(d$laser, levels = c("xenon", "argon"))
  set.seed(5)
  d$g <- d$id
  d$g[sample(nrow(d), 14)] <- NA
  d$wi <- rep(c(1L, 2L, 3L), length.out = nrow(d))
  d$wn <- round(stats::runif(nrow(d), 0.5, 2), 3)
  d
}

.rm_estimands_dia <- function(fit) {
  set.seed(11)
  table_regression(
    fit,
    show_columns = c("b", "rmst", "rmst_se", "risk_diff", "risk_diff_se"),
    tau = 40,
    at_time = 36,
    boot_n = 20,
    output = "data.frame"
  )
}

# The g-computation done apart: the (weighted) mean over subjects of the
# per-subject curves survfit() gives with `laser` set to each level, then
# the risk at 36 and the area under the curve up to 40.
.rm_gcomp_cox <- function(fit, data, w = rep(1, nrow(data))) {
  lv <- levels(data$laser)
  curves <- lapply(lv, function(l) {
    nd <- data
    nd$laser <- factor(l, levels = lv)
    s <- survival::survfit(fit, newdata = nd)
    list(time = s$time, surv = as.vector(s$surv %*% w) / sum(w))
  })
  at <- function(cv, t) {
    i <- findInterval(t, cv$time)
    if (i == 0L) 1 else cv$surv[[i]]
  }
  area <- function(cv) {
    k <- cv$time < 40
    sum(diff(c(0, cv$time[k], 40)) * c(1, cv$surv[k]))
  }
  c(
    rmst = area(curves[[2L]]) - area(curves[[1L]]),
    risk = (1 - at(curves[[2L]], 36)) - (1 - at(curves[[1L]], 36))
  )
}

test_that("weighted estimands with a missing cluster equal the clean fit", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .rm_diabetic()
  dc <- d[!is.na(d$g), ]
  f <- survival::Surv(time, status) ~ laser + age + survival::cluster(g)
  z <- survival::coxph(f, data = d, weights = wi)
  cl <- survival::coxph(f, data = dc, weights = wi)
  dirty <- .rm_estimands_dia(z)
  expect_equal(
    .rm_numeric(dirty),
    .rm_numeric(.rm_estimands_dia(cl)),
    tolerance = 1e-8
  )
  apart <- .rm_gcomp_cox(cl, dc, dc$wi)
  # Pinned from the computation apart (survfit(), 2026-12-17).
  expect_equal(unname(apart), c(-0.469732005, 0.017112104), tolerance = 1e-7)
  expect_equal(
    dirty[["dRMST (40)"]][dirty$level %in% "argon"],
    apart[["rmst"]],
    tolerance = 1e-8
  )
  expect_equal(
    dirty[["dRisk (36)"]][dirty$level %in% "argon"],
    apart[["risk"]],
    tolerance = 1e-8
  )
  # Non-integer weights and a subset.
  zs <- survival::coxph(f, data = d, weights = wn, subset = age > 10)
  ds <- d[!is.na(d$g) & d$age > 10, ]
  cs <- survival::coxph(f, data = ds, weights = wn)
  expect_equal(
    .rm_numeric(.rm_estimands_dia(zs)),
    .rm_numeric(.rm_estimands_dia(cs)),
    tolerance = 1e-8
  )
  expect_equal(
    unname(.rm_gcomp_cox(cs, ds, ds$wn)),
    c(1.200044589, -0.043736605),
    tolerance = 1e-7
  )
})

test_that("strata() and offset() keep the rows of a fit with a missing cluster", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .rm_diabetic()
  d$off <- d$risk / 10
  dc <- d[!is.na(d$g), ]
  for (f in list(
    survival::Surv(time, status) ~
      laser + age + survival::strata(eye) + survival::cluster(g),
    survival::Surv(time, status) ~
      laser + age + offset(off) + survival::cluster(g)
  )) {
    z <- survival::coxph(f, data = d)
    cl <- survival::coxph(f, data = dc)
    expect_equal(
      .rm_numeric(.rm_estimands_dia(z)),
      .rm_numeric(.rm_estimands_dia(cl)),
      tolerance = 1e-8
    )
  }
  # The offset fit, computed apart.
  cl <- survival::coxph(
    survival::Surv(time, status) ~
      laser + age + offset(off) + survival::cluster(g),
    data = dc
  )
  got <- .rm_estimands_dia(survival::coxph(
    survival::Surv(time, status) ~
      laser + age + offset(off) + survival::cluster(g),
    data = d
  ))
  expect_equal(
    got[["dRisk (36)"]][got$level %in% "argon"],
    .rm_gcomp_cox(cl, dc)[["risk"]],
    tolerance = 1e-8
  )
})

test_that("data reordered or changed since the fit are refused, not computed", {
  skip_on_cran()
  skip_if_not_installed("survival")
  e <- new.env()
  e$d0 <- .rm_diabetic()
  e$dd <- e$d0
  fits <- list(
    cluster = quote(survival::coxph(
      survival::Surv(time, status) ~ laser + age + survival::cluster(g),
      data = dd
    )),
    model = quote(survival::coxph(
      survival::Surv(time, status) ~ laser + age + survival::cluster(g),
      data = dd,
      model = TRUE
    )),
    weights = quote(survival::coxph(
      survival::Surv(time, status) ~ laser + age + survival::cluster(g),
      data = dd,
      weights = wn
    )),
    no_na = quote(survival::coxph(
      survival::Surv(time, status) ~ laser + age,
      data = dd
    )),
    survreg = quote(survival::survreg(
      survival::Surv(time, status) ~ laser + age + survival::cluster(g),
      data = dd
    ))
  )
  fits <- lapply(fits, eval, envir = e)
  data_of <- function(fit) {
    if (inherits(fit, "survreg")) {
      spicy:::.survreg_estimand_data(fit)
    } else {
      spicy:::.coxph_estimand_data(fit)
    }
  }
  # Unchanged data: the rows come back.
  for (nm in names(fits)) {
    expect_no_error(data_of(fits[[nm]]))
  }
  # Reordered, the row names made again: the names of the fit fall on
  # other rows, which used to be computed without a word.
  set.seed(99)
  e$dd <- e$d0[sample(nrow(e$d0)), ]
  rownames(e$dd) <- NULL
  # A fit that dropped rows for a missing cluster() is refused on the
  # response with survival 3.8-12 and later, and on the number of rows
  # with survival 3.8-6, whose model.frame() drops these rows itself.
  for (nm in names(fits)) {
    expect_error(
      data_of(fits[[nm]]),
      "does not match the fitted sample",
      class = "spicy_invalid_input",
      info = nm
    )
  }
  for (nm in c("model", "no_na")) {
    expect_error(
      data_of(fits[[nm]]),
      "response of the recovered rows",
      class = "spicy_invalid_input",
      info = nm
    )
  }
  # A predictor changed since the fit.
  e$dd <- e$d0
  e$dd$age <- e$dd$age + (e$dd$laser == "argon")
  expect_error(
    data_of(fits$model),
    "do not give the linear predictor",
    class = "spicy_invalid_input"
  )
  expect_error(
    data_of(fits$survreg),
    "do not give the linear predictor",
    class = "spicy_invalid_input"
  )
  # The weights changed since the fit.
  e$dd <- e$d0
  e$dd$wn <- e$dd$wn * 1.5
  expect_error(
    data_of(fits$weights),
    "weights of the recovered rows",
    class = "spicy_invalid_input"
  )
})

test_that("a numeric subset that repeats rows keeps them", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .rm_diabetic()
  ix <- c(1:300, 1:40)
  f <- survival::Surv(time, status) ~ laser + age
  z <- survival::coxph(f, data = d, subset = ix)
  dr <- d[ix, ]
  cl <- survival::coxph(f, data = dr)
  dirty <- .rm_estimands_dia(z)
  expect_equal(
    .rm_numeric(dirty),
    .rm_numeric(.rm_estimands_dia(cl)),
    tolerance = 1e-8
  )
  apart <- .rm_gcomp_cox(cl, dr)
  # Pinned from the computation apart (survfit(), 2026-12-17).
  expect_equal(unname(apart), c(0.2113139195, -0.0076613938), tolerance = 1e-7)
  expect_equal(
    dirty[["dRisk (36)"]][dirty$level %in% "argon"],
    apart[["risk"]],
    tolerance = 1e-8
  )
  # With a missing cluster as well.
  fg <- survival::Surv(time, status) ~ laser + age + survival::cluster(g)
  zg <- survival::coxph(fg, data = d, subset = ix)
  cg <- survival::coxph(fg, data = dr[!is.na(dr$g), ])
  expect_equal(
    .rm_numeric(.rm_estimands_dia(zg)),
    .rm_numeric(.rm_estimands_dia(cg)),
    tolerance = 1e-8
  )
})

test_that("a model frame that cannot be rebuilt is refused for its cause", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .rm_diabetic()
  f <- survival::Surv(time, status) ~ laser + age
  local_fit <- function(dd, subset) {
    loc <- dd
    fit <- if (subset) {
      survival::coxph(f, data = loc, subset = age > 10)
    } else {
      survival::coxph(f, data = loc)
    }
    rm(loc)
    fit
  }
  for (s in c(TRUE, FALSE)) {
    expect_error(
      .rm_estimands_dia(local_fit(d, s)),
      "`data = loc` is no longer available",
      class = "spicy_invalid_input"
    )
  }
  e <- new.env()
  environment(f) <- e
  e$f <- f
  e$dd <- d
  e$dd$keep <- e$dd$age > 10
  fit <- eval(quote(survival::coxph(f, data = dd, subset = keep)), e)
  e$dd$keep <- NULL
  expect_error(
    .rm_estimands_dia(fit),
    "`subset = keep` cannot be evaluated here",
    class = "spicy_invalid_input"
  )
  e$dd <- d
  e$wv <- d$wn
  fit <- eval(quote(survival::coxph(f, data = dd, weights = wv)), e)
  rm("wv", envir = e)
  expect_error(
    .rm_estimands_dia(fit),
    "model frame cannot be rebuilt",
    class = "spicy_invalid_input"
  )
})


# ---- 6. Nested pairs: the same data, or a warning that says what differs --

# MathAchieve, 1700 rows, with 40 missing SES values (SESm).
.rm_math <- function() {
  d <- as.data.frame(nlme::MathAchieve)[1:1700, ]
  d$School <- factor(as.character(d$School))
  d$row <- seq_len(nrow(d))
  set.seed(42)
  d$SESm <- d$SES
  d$SESm[sample(nrow(d), 40)] <- NA
  d
}

.rm_change <- function(x, v) x[["Model 2: B"]][x$variable == v]

test_that("a pair fitted on different data says what differs", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  d <- .rm_math()
  one_fallback <- function(fits, pattern) {
    r <- .rm_warnings(table_regression(
      fits,
      nested = TRUE,
      output = "data.frame"
    ))
    cls <- vapply(
      r$warnings,
      function(w) inherits(w, "spicy_fallback"),
      logical(1)
    )
    expect_identical(sum(cls), 1L)
    expect_length(r$warnings[!cls], 0L)
    expect_match(conditionMessage(r$warnings[[which(cls)]]), pattern)
    expect_false("lrt_change" %in% r$value$variable)
    expect_false("f_change" %in% r$value$variable)
  }
  # Two lm, two lme on different rows of the same size: anova() compares
  # them alone (F = 172.28 for the lm pair).
  a <- lm(MathAch ~ Minority, data = d, subset = row <= 1500)
  b <- lm(MathAch ~ Minority + SES, data = d, subset = row > 10 & row <= 1510)
  expect_equal(stats::anova(a, b)$F[2L], 172.28, tolerance = 1e-4)
  one_fallback(list(a, b), "values of the response differ")
  a <- nlme::lme(
    MathAch ~ Minority,
    random = ~ 1 | School,
    data = d,
    subset = row <= 1500,
    method = "ML"
  )
  b <- nlme::lme(
    MathAch ~ Minority + SES,
    random = ~ 1 | School,
    data = d,
    subset = row > 10 & row <= 1510,
    method = "ML"
  )
  one_fallback(list(a, b), "values of the response differ")
  # A predictor of both models changed in a copy of the data.
  d2 <- d
  d2$SES <- round(d2$SES, 1)
  a <- lme4::lmer(MathAch ~ SES + (1 | School), data = d, subset = !is.na(SESm))
  b <- lme4::lmer(MathAch ~ SES + SESm + (1 | School), data = d2)
  one_fallback(list(a, b), "values of `SES` differ")
  # Different weights.
  d$w1 <- rep(c(1, 2, 3), length.out = nrow(d))
  d$w2 <- rep(c(2, 1, 1), length.out = nrow(d))
  a <- lme4::lmer(
    MathAch ~ Minority + (1 | School),
    data = d,
    weights = w1,
    subset = !is.na(SESm)
  )
  b <- lme4::lmer(
    MathAch ~ Minority + SESm + (1 | School),
    data = d,
    weights = w2
  )
  one_fallback(list(a, b), "the weights differ")
})

test_that("a pair that differs by rows of zero weight alone says so", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  bw <- MASS::birthwt
  set.seed(1)
  bw$w <- round(stats::runif(nrow(bw), 0.5, 2), 2)
  bw$w[c(3, 17, 28, 40, 55, 71, 88, 101, 120, 140, 160, 180)] <- 0
  clean <- bw[bw$w > 0, ]
  expect_identical(c(nrow(bw), nrow(clean)), c(189L, 177L))
  # The one warning of a pair left without change rows.
  fallback <- function(m1, m2) {
    r <- .rm_warnings(table_regression(
      list(m1, m2),
      nested = TRUE,
      output = "data.frame"
    ))
    cls <- vapply(
      r$warnings,
      function(w) inherits(w, "spicy_fallback"),
      logical(1)
    )
    expect_identical(sum(cls), 1L)
    expect_length(r$warnings[!cls], 0L)
    expect_false(any(grepl("_change$", r$value$variable)))
    conditionMessage(r$warnings[[which(cls)]])
  }
  says <- function(n_prev, n_curr) {
    sprintf(
      paste0(
        "rows of zero weight that the other was fitted without: ",
        "%d such row\\(s\\), then %d\\..*Drop the rows of zero weight"
      ),
      n_prev,
      n_curr
    )
  }
  # Twelve rows of zero weight in the data of one model, none in those of
  # the other: the rows of positive weight are the same, and "189 rows,
  # then 177" would name two sets of data.
  msg <- fallback(
    lm(bwt ~ age, data = bw, weights = w),
    lm(bwt ~ age + lwt, data = clean, weights = w)
  )
  expect_match(msg, says(12L, 0L))
  expect_no_match(msg, "fitted on different data")
  msg <- fallback(
    lm(bwt ~ age, data = clean, weights = w),
    lm(bwt ~ age + lwt, data = bw, weights = w)
  )
  expect_match(msg, says(0L, 12L))
  # Seven of them left in the data of the second model.
  msg <- fallback(
    lm(bwt ~ age, data = bw, weights = w),
    lm(bwt ~ age + lwt, data = bw[-c(3, 17, 28, 40, 55), ], weights = w)
  )
  expect_match(msg, says(12L, 7L))
  # A glm, and a glm that kept no frame: its response and its weights
  # are read.
  for (keep_frame in c(TRUE, FALSE)) {
    msg <- fallback(
      glm(
        ftv ~ age,
        family = poisson,
        data = bw,
        weights = w,
        model = keep_frame
      ),
      glm(
        ftv ~ age + lwt,
        family = poisson,
        data = clean,
        weights = w,
        model = keep_frame
      )
    )
    expect_match(msg, says(12L, 0L))
  }
  # A response of two columns, successes and failures, is a matrix in the
  # model frame: its rows of positive weight are compared as well.
  bw$wi <- ceiling(bw$w)
  bw$ok <- pmin(bw$ftv, 3L)
  bw$ko <- 3L - bw$ok
  msg <- fallback(
    glm(cbind(ok, ko) ~ age, family = binomial, data = bw, weights = wi),
    glm(
      cbind(ok, ko) ~ age + lwt,
      family = binomial,
      data = bw[bw$wi > 0, ],
      weights = wi
    )
  )
  expect_match(msg, says(12L, 0L))
  # Weights that cannot be read say nothing of these rows: the sentence
  # on the number of rows is kept.
  expect_null(
    spicy:::nested_mismatch_zero_weights(
      list(1:3),
      list(1:2),
      NULL,
      c(1, 1),
      identical
    )
  )
  # Counter-test: the second model also drops the weights, so the data
  # differ by more than the rows of zero weight.
  msg <- fallback(
    lm(bwt ~ age, data = bw, weights = w),
    lm(bwt ~ age + lwt, data = clean)
  )
  expect_match(msg, "fitted on different data: 189 rows, then 177")
  expect_no_match(msg, "zero weight")
  # The remedy the warning gives: on the data without these rows the pair
  # has its change test, the F of anova() (10.1933, p = 0.001673).
  c1 <- lm(bwt ~ age, data = clean, weights = w)
  c2 <- lm(bwt ~ age + lwt, data = clean, weights = w)
  out <- table_regression(list(c1, c2), nested = TRUE, output = "data.frame")
  av <- stats::anova(c1, c2)
  expect_equal(av$F[2L], 10.1933, tolerance = 1e-5)
  expect_equal(.rm_change(out, "f_change"), av$F[2L], tolerance = 1e-8)
  expect_equal(.rm_change(out, "p_change"), av$`Pr(>F)`[2L], tolerance = 1e-8)
  # Two models that hold the same rows of zero weight are compared.
  out <- table_regression(
    list(
      lm(bwt ~ age, data = bw, weights = w),
      lm(bwt ~ age + lwt, data = bw, weights = w)
    ),
    nested = TRUE,
    output = "data.frame"
  )
  expect_equal(.rm_change(out, "f_change"), av$F[2L], tolerance = 1e-8)
})

test_that("a pair fitted on the same data compares, however the data are written", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  skip_if_not_installed("tibble")
  d <- .rm_math()
  dc <- d[!is.na(d$SESm), ]
  c1 <- lme4::lmer(MathAch ~ Minority + (1 | School), data = dc)
  c2 <- lme4::lmer(MathAch ~ Minority + SESm + (1 | School), data = dc)
  clean <- table_regression(list(c1, c2), nested = TRUE, output = "data.frame")
  # anova() of the clean pair, refitted by ML; pinned on 2026-12-17.
  av <- suppressMessages(stats::anova(c1, c2))
  expect_equal(av$Chisq[2L], 76.73933772, tolerance = 1e-8)
  expect_equal(.rm_change(clean, "lrt_change"), av$Chisq[2L], tolerance = 1e-8)
  same_as_clean <- function(fits) {
    dirty <- expect_no_warning(table_regression(
      fits,
      nested = TRUE,
      output = "data.frame"
    ))
    expect_equal(.rm_numeric(dirty), .rm_numeric(clean), tolerance = 1e-8)
  }
  a <- lme4::lmer(
    MathAch ~ Minority + (1 | School),
    data = d,
    subset = !is.na(SESm)
  )
  # The data under another name, a tibble of data with named rows, the
  # data already filtered.
  d_copy <- d
  same_as_clean(list(
    a,
    lme4::lmer(MathAch ~ Minority + SESm + (1 | School), data = d_copy)
  ))
  dn <- d
  rownames(dn) <- paste0("s", seq_len(nrow(dn)))
  tn <- tibble::as_tibble(dn)
  an <- lme4::lmer(
    MathAch ~ Minority + (1 | School),
    data = dn,
    subset = !is.na(SESm)
  )
  same_as_clean(list(
    an,
    lme4::lmer(MathAch ~ Minority + SESm + (1 | School), data = tn)
  ))
  same_as_clean(list(a, c2))
  # Fitted in a function whose data are gone.
  fit_local <- function(dd) {
    loc <- dd
    out <- list(
      lme4::lmer(
        MathAch ~ Minority + (1 | School),
        data = loc,
        subset = !is.na(SESm)
      ),
      lme4::lmer(MathAch ~ Minority + SESm + (1 | School), data = loc)
    )
    rm(loc)
    out
  }
  same_as_clean(fit_local(d))
})

test_that("three models, glmer and lme compare on the same data", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  d <- .rm_math()
  set.seed(3)
  d$MSm <- d$MEANSES + stats::rnorm(nrow(d), 0, 0.1)
  d$MSm[sample(nrow(d), 30)] <- NA
  dc <- d[!is.na(d$SESm) & !is.na(d$MSm), ]
  f1 <- MathAch ~ Minority + (1 | School)
  f2 <- MathAch ~ Minority + SESm + (1 | School)
  f3 <- MathAch ~ Minority + SESm + MSm + (1 | School)
  z <- list(
    lme4::lmer(f1, data = d, subset = !is.na(SESm) & !is.na(MSm)),
    lme4::lmer(f2, data = d, subset = !is.na(MSm)),
    lme4::lmer(f3, data = d)
  )
  cl <- list(
    lme4::lmer(f1, data = dc),
    lme4::lmer(f2, data = dc),
    lme4::lmer(f3, data = dc)
  )
  dirty <- expect_no_warning(table_regression(
    z,
    nested = TRUE,
    output = "data.frame"
  ))
  clean <- table_regression(cl, nested = TRUE, output = "data.frame")
  expect_equal(.rm_numeric(dirty), .rm_numeric(clean), tolerance = 1e-8)
  av <- suppressMessages(stats::anova(cl[[1L]], cl[[2L]], cl[[3L]]))
  expect_equal(
    dirty[["Model 3: B"]][dirty$variable == "lrt_change"],
    av$Chisq[3L],
    tolerance = 1e-8
  )
  # glmer.
  d$hi <- as.integer(d$MathAch > 13)
  dc <- d[!is.na(d$SESm), ]
  g1 <- lme4::glmer(
    hi ~ Minority + (1 | School),
    family = binomial,
    data = d,
    subset = !is.na(SESm)
  )
  g2 <- lme4::glmer(
    hi ~ Minority + SESm + (1 | School),
    family = binomial,
    data = d
  )
  h1 <- lme4::glmer(hi ~ Minority + (1 | School), family = binomial, data = dc)
  h2 <- lme4::glmer(
    hi ~ Minority + SESm + (1 | School),
    family = binomial,
    data = dc
  )
  dirty <- expect_no_warning(table_regression(
    list(g1, g2),
    nested = TRUE,
    output = "data.frame"
  ))
  clean <- table_regression(list(h1, h2), nested = TRUE, output = "data.frame")
  expect_equal(.rm_numeric(dirty), .rm_numeric(clean), tolerance = 1e-8)
  expect_equal(
    .rm_change(dirty, "lrt_change"),
    stats::anova(h1, h2)$Chisq[2L],
    tolerance = 1e-8
  )
  # lme by ML: nlme compares the two calls without reading their text.
  l1 <- nlme::lme(
    MathAch ~ Minority,
    random = ~ 1 | School,
    data = d,
    subset = !is.na(SESm),
    method = "ML"
  )
  l2 <- nlme::lme(
    MathAch ~ Minority + SESm,
    random = ~ 1 | School,
    data = d,
    method = "ML",
    na.action = stats::na.omit
  )
  m1 <- nlme::lme(
    MathAch ~ Minority,
    random = ~ 1 | School,
    data = dc,
    method = "ML"
  )
  m2 <- nlme::lme(
    MathAch ~ Minority + SESm,
    random = ~ 1 | School,
    data = dc,
    method = "ML"
  )
  dirty <- expect_no_warning(table_regression(
    list(l1, l2),
    nested = TRUE,
    output = "data.frame"
  ))
  expect_equal(
    .rm_change(dirty, "lrt_change"),
    stats::anova(m1, m2)$L.Ratio[2L],
    tolerance = 1e-8
  )
})


# ---- 7. cph: a logical predictor after dropped rows -----------------------

test_that("a logical predictor of a cph that lost rows keeps its header", {
  skip_on_cran()
  skip_if_not_installed("rms")
  p <- survival::pbc[1:312, ]
  p$lg <- p$edema > 0
  p$death <- as.integer(p$status == 2)
  pc <- p[!is.na(p$chol), ]
  txt <- function(fit) {
    out <- capture.output(print(table_regression(
      fit,
      show_columns = c("b", "se")
    )))
    out[!startsWith(out, "Note.")]
  }
  for (f in list(
    survival::Surv(time, death) ~ lg + age + chol,
    survival::Surv(time, death) ~ lg * age + chol
  )) {
    z <- rms::cph(f, data = p)
    expect_identical(txt(z), txt(rms::cph(f, data = pc)))
    expect_true(any(grepl("^ lg:", txt(z))))
  }
  expect_true(any(grepl(
    "TRUE \u00d7 age",
    txt(rms::cph(survival::Surv(time, death) ~ lg * age + chol, data = p)),
    fixed = TRUE
  )))
})


# ---- 8. heckit(): the title names the outcome -----------------------------

test_that("heckit() with its formulas as objects is titled by its outcome", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  data("RandHIE", package = "sampleSelection", envir = environment())
  rh <- RandHIE[RandHIE$year == 2, ]
  fs <- binexp ~ logc + idp + lpi + fmde + physlm + disea
  fo <- lnmeddol ~ logc + idp + lpi + fmde + physlm + disea
  title <- function(fit) capture.output(print(table_regression(fit)))[1L]
  expect_match(title(sampleSelection::heckit(fs, fo, data = rh)), "lnmeddol$")
})


# ---- 9. The guards, branch by branch --------------------------------------

test_that("a character column and the factor made of it are the same data", {
  skip_on_cran()
  d <- mtcars
  d$gear_c <- as.character(d$gear)
  d2 <- d
  d2$gear_c <- factor(d2$gear_c)
  a <- lm(mpg ~ gear_c, data = d)
  b <- lm(mpg ~ gear_c + wt, data = d2)
  expect_null(spicy:::nested_data_mismatch(a, b))
  x <- expect_no_warning(table_regression(
    list(a, b),
    nested = TRUE,
    output = "data.frame"
  ))
  expect_equal(
    .rm_change(x, "f_change"),
    stats::anova(a, lm(mpg ~ gear_c + wt, data = d))$F[2L],
    tolerance = 1e-8
  )
  # Other values of the column are told apart, whatever its type.
  d3 <- d2
  levels(d3$gear_c) <- c("3", "5", "4")
  expect_match(
    spicy:::nested_data_mismatch(a, lm(mpg ~ gear_c + wt, data = d3)),
    "values of `gear_c` differ"
  )
  # The same rows in another order are not the same rows, and the warning
  # names that cause among the three.
  expect_warning(
    table_regression(
      list(a, lm(mpg ~ gear_c + wt, data = d[rev(seq_len(nrow(d))), ])),
      nested = TRUE,
      output = "data.frame"
    ),
    "rows in another order",
    class = "spicy_fallback"
  )
})

test_that("the offsets, a gls frame and a frame read again are compared", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- .rm_math()
  a <- lm(MathAch ~ Minority, data = d, offset = SES)
  expect_match(
    spicy:::nested_data_mismatch(
      a,
      lm(MathAch ~ Minority + Sex, data = d, offset = SES * 2)
    ),
    "the offsets differ"
  )
  expect_null(spicy:::nested_data_mismatch(
    a,
    lm(MathAch ~ Minority + Sex, data = d, offset = SES)
  ))
  # gls: the variables of its formula, read in the rows nlme kept.
  g1 <- nlme::gls(
    MathAch ~ Minority,
    data = d,
    subset = row <= 1500,
    method = "ML"
  )
  g2 <- nlme::gls(
    MathAch ~ Minority + SES,
    data = d,
    subset = row > 10 & row <= 1510,
    method = "ML"
  )
  g3 <- nlme::gls(
    MathAch ~ Minority + SES,
    data = d,
    subset = row <= 1500,
    method = "ML"
  )
  expect_identical(nrow(spicy:::nested_fit_frame(g1)), 1500L)
  expect_match(
    spicy:::nested_data_mismatch(g1, g2),
    "values of the response differ"
  )
  expect_null(spicy:::nested_data_mismatch(g1, g3))
  # A fit that kept no frame has it read again from its call.
  l1 <- lm(MathAch ~ Minority, data = d, subset = row <= 1500, model = FALSE)
  l2 <- lm(
    MathAch ~ Minority + SES,
    data = d,
    subset = row > 10 & row <= 1510,
    model = FALSE
  )
  expect_null(l1$model)
  expect_identical(nrow(spicy:::nested_fit_frame(l1)), 1500L)
  expect_match(
    spicy:::nested_data_mismatch(l1, l2),
    "values of the response differ"
  )
  # Read again from data that lost rows since, it is not the fit's.
  e <- new.env()
  e$dd <- d[1:200, ]
  lost <- eval(quote(lm(MathAch ~ Minority, data = dd, model = FALSE)), e)
  e$dd <- d[1:150, ]
  expect_null(spicy:::nested_fit_frame(lost))
})

test_that("without a frame, the response and the weights the fits kept are compared", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- .rm_math()
  # Fitted in a function whose data are gone: no frame can be read.
  gone <- function(rows, w = rep(1, length(rows)), y = TRUE) {
    loc <- d[rows, ]
    loc$w <- w
    fit <- lm(MathAch ~ Minority, data = loc, weights = w, model = FALSE, y = y)
    rm(loc)
    fit
  }
  a <- gone(1:300)
  expect_null(spicy:::nested_fit_frame(a))
  expect_null(spicy:::nested_data_mismatch(a, gone(1:300)))
  expect_match(
    spicy:::nested_data_mismatch(a, gone(11:310)),
    "values of the response differ"
  )
  expect_match(
    spicy:::nested_data_mismatch(a, gone(1:250)),
    "300 rows, then 250"
  )
  w1 <- rep(c(1, 2), 150)
  expect_match(
    spicy:::nested_data_mismatch(gone(1:300, w1), gone(1:300, rev(w1))),
    "the weights differ"
  )
  expect_null(spicy:::nested_data_mismatch(gone(1:300, w1), gone(1:300, w1)))
  # A fit that kept no response either has nothing to compare.
  expect_null(spicy:::nested_data_mismatch(a, gone(11:310, y = FALSE)))
  # weights() pads the weights of an na.exclude fit with the rows it
  # dropped: they do not count one value per row used, and are not read.
  pad <- local({
    loc <- d[1:300, ]
    loc$MathAch[1L] <- NA
    loc$w <- 2
    lm(
      MathAch ~ Minority,
      data = loc,
      weights = w,
      na.action = stats::na.exclude
    )
  })
  expect_length(stats::weights(pad), 300L)
  expect_null(spicy:::nested_fit_weights(pad, 299L))
  expect_identical(spicy:::nested_fit_weights(a, 300L), rep(1, 300))
})

test_that("the columns of a frame that hold data", {
  skip_on_cran()
  mf <- stats::model.frame(
    mpg ~ wt + offset(log(hp)),
    data = mtcars,
    weights = qsec
  )
  mf$computed <- 1
  expect_identical(
    spicy:::nested_frame_columns(mf),
    c("mpg", "wt", "offset(log(hp))", "(weights)")
  )
  expect_identical(spicy:::nested_frame_columns(mtcars), names(mtcars))
})

test_that("a fixest pair is compared on the response and the weights it kept", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("nlme")
  d <- .rm_math()
  d$cnt <- as.integer(round(abs(d$MathAch)))
  d$w1 <- rep(c(1, 2, 3), length.out = nrow(d))
  d$w2 <- rep(c(2, 1, 1), length.out = nrow(d))
  lo <- d[d$row <= 1500, ]
  hi <- d[d$row > 10 & d$row <= 1510, ]
  # What a fixest fit keeps gives its response back.
  expect_equal(
    spicy:::nested_fit_response(fixest::feols(MathAch ~ Minority | School, lo)),
    lo$MathAch,
    tolerance = 1e-10
  )
  expect_equal(
    spicy:::nested_fit_response(fixest::fepois(cnt ~ Minority, lo)),
    lo$cnt,
    tolerance = 1e-10
  )
  expect_equal(
    spicy:::nested_fit_response(
      fixest::feols(MathAch ~ Minority | SES ~ MEANSES, lo)
    ),
    lo$MathAch,
    tolerance = 1e-10
  )
  expect_null(spicy:::nested_fit_response(
    fixest::feols(MathAch ~ Minority, lo, lean = TRUE)
  ))
  # Two fits on different rows of the same size were compared without a
  # word.
  a <- fixest::feols(MathAch ~ Minority, lo)
  b <- fixest::feols(MathAch ~ Minority + SES, hi)
  expect_warning(
    x <- table_regression(list(a, b), nested = TRUE, output = "data.frame"),
    "values of the response differ",
    class = "spicy_fallback"
  )
  expect_false("lrt_change" %in% x$variable)
  same <- expect_no_warning(table_regression(
    list(a, fixest::feols(MathAch ~ Minority + SES, lo)),
    nested = TRUE,
    output = "data.frame"
  ))
  expect_true(is.finite(.rm_change(same, "lrt_change")))
  # The weights of the two fits.
  wa <- fixest::feols(MathAch ~ Minority, lo, weights = ~w1)
  expect_identical(spicy:::nested_fit_weights(wa, 1500L), lo$w1)
  expect_match(
    spicy:::nested_data_mismatch(
      wa,
      fixest::feols(MathAch ~ Minority + SES, lo, weights = ~w2)
    ),
    "the weights differ"
  )
  expect_null(spicy:::nested_data_mismatch(
    wa,
    fixest::feols(MathAch ~ Minority + SES, lo, weights = ~w1)
  ))
})

# lung without the row of a missing ph.ecog, and an offset of it.
.rm_lung_offset <- function() {
  d <- survival::lung
  d$sex <- factor(d$sex, 1:2, c("m", "f"))
  d <- d[!is.na(d$ph.ecog), ]
  d$off <- d$ph.ecog * 0.4
  rownames(d) <- NULL
  d
}

.rm_estimands_long <- function(fit) {
  set.seed(11)
  x <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "rmst", "rmst_se", "risk_diff", "risk_diff_se"),
    tau = 500,
    at_time = 365,
    boot_n = 10,
    output = "long"
  ))
  function(term, type) x$estimate[x$term == term & x$estimate_type == type]
}

test_that("the curves of a survreg count its offset", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .rm_lung_offset()
  fit <- survival::survreg(
    survival::Surv(time, status) ~ sex + age + offset(off),
    data = d
  )
  # The g-computation done apart, the linear predictor from the model
  # matrix: X b plus the offset, the linear predictor of the fit.
  lp <- function(l) {
    dd <- d
    dd$sex <- factor(l, levels = levels(d$sex))
    unname(
      drop(stats::model.matrix(~ sex + age, dd) %*% stats::coef(fit)) + dd$off
    )
  }
  expect_equal(
    lp("m")[d$sex == "m"],
    unname(fit$linear.predictors)[d$sex == "m"],
    tolerance = 1e-10
  )
  sbar <- function(t, p) {
    mean(1 - survival::psurvreg(t, p, fit$scale, fit$dist))
  }
  rmst <- function(p) {
    stats::integrate(
      function(u) vapply(u, sbar, numeric(1), p = p),
      0,
      500,
      rel.tol = 1e-10
    )$value
  }
  apart <- c(
    rmst = rmst(lp("f")) - rmst(lp("m")),
    risk = (1 - sbar(365, lp("f"))) - (1 - sbar(365, lp("m")))
  )
  # Pinned from the computation apart (2026-12-18). Without the offset in
  # the curves the table read 60.0454730831 and -0.1518401767.
  expect_equal(unname(apart), c(53.3303647503, -0.1441232358), tolerance = 1e-8)
  got <- .rm_estimands_long(fit)
  expect_equal(got("sexf", "rmst"), apart[["rmst"]], tolerance = 1e-6)
  expect_equal(got("sexf", "risk_diff"), apart[["risk"]], tolerance = 1e-6)
  # A survival whose predict() counts the offset is not given it twice.
  expect_false(with_mocked_bindings(
    spicy:::.survreg_predict_drops_offset(fit, d),
    .survreg_lp = function(fit, newdata, add_offset) fit$linear.predictors
  ))
  # No offset, nothing to add.
  plain <- survival::survreg(survival::Surv(time, status) ~ sex + age, data = d)
  expect_false(spicy:::.survreg_predict_drops_offset(plain, d))
  expect_identical(spicy:::.survreg_offset(plain, d), 0)
  expect_equal(spicy:::.survreg_offset(fit, d), d$off)
  # With a missing cluster as well, the table is that of the clean fit.
  dd <- .rm_diabetic()
  dd$off <- dd$risk / 10
  f <- survival::Surv(time, status) ~
    laser + age + offset(off) + survival::cluster(g)
  expect_equal(
    .rm_numeric(.rm_estimands_dia(survival::survreg(f, data = dd))),
    .rm_numeric(.rm_estimands_dia(
      survival::survreg(f, data = dd[!is.na(dd$g), ])
    )),
    tolerance = 1e-8
  )
})

test_that("a fit that kept no response is checked on its linear predictor", {
  skip_on_cran()
  skip_if_not_installed("survival")
  e <- new.env()
  e$dd <- .rm_diabetic()
  f <- survival::Surv(time, status) ~ laser + age
  environment(f) <- e
  e$f <- f
  for (fun in c("coxph", "survreg")) {
    e$fun <- getExportedValue("survival", fun)
    kept <- eval(quote(fun(f, data = dd)), e)
    bare <- eval(quote(fun(f, data = dd, y = FALSE)), e)
    expect_null(bare$y, info = fun)
    expect_equal(
      .rm_numeric(.rm_estimands_dia(bare)),
      .rm_numeric(.rm_estimands_dia(kept)),
      tolerance = 1e-8,
      info = fun
    )
  }
  # A predictor changed since the fit is still refused.
  e$dd$age <- e$dd$age + (e$dd$laser == "argon")
  expect_error(
    .rm_estimands_dia(bare),
    "do not give the linear predictor",
    class = "spicy_invalid_input"
  )
})

test_that("a response or a predictor that cannot be computed is refused with its error", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .rm_diabetic()
  fit <- survival::coxph(survival::Surv(time, status) ~ laser + age, data = d)
  rows <- spicy:::.coxph_estimand_data(fit)
  broken <- fit
  broken$formula[[2L]] <- quote(survival::Surv(not_a_column, status))
  expect_error(
    spicy:::.estimand_check_rows(broken, rows),
    "response of the recovered rows cannot be computed",
    class = "spicy_invalid_input"
  )
  expect_error(
    with_mocked_bindings(
      spicy:::.estimand_check_rows(fit, rows),
      predict = function(...) stop("no prediction here"),
      .package = "stats"
    ),
    "linear predictor of the recovered rows cannot be computed: no prediction here",
    class = "spicy_invalid_input"
  )
  # A model fitted without `data`, one of its variables gone since.
  e <- new.env()
  e$tm <- d$time
  e$st <- d$status
  e$laser <- d$laser
  e$yrs <- d$age
  local_fit <- eval(
    quote(survival::coxph(survival::Surv(tm, st) ~ laser + yrs)),
    e
  )
  rm("yrs", envir = e)
  expect_error(
    spicy:::.coxph_estimand_gates(local_fit, "m1"),
    "model frame cannot be rebuilt",
    class = "spicy_invalid_input"
  )
})
