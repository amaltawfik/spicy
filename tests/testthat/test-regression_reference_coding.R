# A factor under an indicator coding whose reference is not its first
# level: the reference is read off the contrast matrix of the fit, not
# off the coefficient names. The table names the levels (A, C), not the
# columns of the matrix ("1", "3"), and its reference row sits on the
# true reference.

.coding_data <- function() {
  set.seed(2)
  data.frame(
    y = rnorm(240),
    yb = rbinom(240, 1, 0.4),
    x = rnorm(240),
    id = factor(rep(seq_len(24), each = 10)),
    g = factor(sample(c("A", "B", "C"), 240, TRUE))
  )
}

.coding_unnamed <- function(d) {
  stats::contrasts(d$g) <- stats::contr.treatment(3, base = 2)
  d
}

.coding_named <- function(d) {
  stats::contrasts(d$g) <- stats::contr.treatment(levels(d$g), base = 2)
  d
}

# The rows of factor g in the typed body: level, role.
.coding_rows <- function(fit) {
  s <- as_structured(table_regression(fit))
  b <- s$body[s$body$.variable %in% "g" & !is.na(s$body$.level), ]
  list(level = b$.level, role = b$.row_role)
}

.expect_coding <- function(fit, ref, others) {
  r <- .coding_rows(fit)
  expect_setequal(r$level, c(ref, others))
  expect_identical(r$level[r$role == "reference"], ref)
  expect_setequal(r$level[r$role == "level"], others)
  expect_false(any(r$level %in% c("1", "2", "3")))
}

test_that("contr.treatment(3, base = 2), unnamed: reference B, levels A and C", {
  d <- .coding_unnamed(.coding_data())
  fit <- lm(y ~ g + x, d)
  expect_identical(names(coef(fit))[2:3], c("g1", "g3"))
  .expect_coding(fit, "B", c("A", "C"))
  # The rows follow the levels, the reference at its place.
  expect_identical(.coding_rows(fit)$level, c("A", "B", "C"))
  expect_identical(
    .coding_rows(fit)$role,
    c("level", "reference", "level")
  )
  td <- broom::tidy(table_regression(fit))
  expect_identical(td$factor_level[match(c("g1", "g3"), td$term)], c("A", "C"))
  .expect_coding(glm(yb ~ g + x, binomial, d), "B", c("A", "C"))
})

test_that("contr.treatment(levels, base = 2): reference B", {
  d <- .coding_named(.coding_data())
  fit <- lm(y ~ g + x, d)
  expect_identical(names(coef(fit))[2:3], c("gA", "gC"))
  .expect_coding(fit, "B", c("A", "C"))
  .expect_coding(glm(yb ~ g + x, binomial, d), "B", c("A", "C"))
})

test_that("contr.SAS: the last level is the reference", {
  d <- .coding_data()
  withr::local_options(contrasts = c("contr.SAS", "contr.poly"))
  fit <- lm(y ~ g + x, d)
  expect_identical(names(coef(fit))[2:3], c("gA", "gB"))
  .expect_coding(fit, "C", c("A", "B"))
  expect_identical(.coding_rows(fit)$level, c("A", "B", "C"))
  expect_identical(
    .coding_rows(fit)$role,
    c("level", "level", "reference")
  )
  .expect_coding(glm(yb ~ g + x, binomial, d), "C", c("A", "B"))
})

test_that("the default coding and a fit without an intercept are unchanged", {
  d <- .coding_data()
  .expect_coding(lm(y ~ g + x, d), "A", c("B", "C"))
  expect_identical(.coding_rows(lm(y ~ g + x, d))$level, c("A", "B", "C"))
  # relevel(): the reference is the first level, and leads.
  d2 <- transform(d, g = stats::relevel(g, ref = "B"))
  expect_identical(.coding_rows(lm(y ~ g + x, d2))$level, c("B", "A", "C"))
  r <- .coding_rows(lm(y ~ 0 + g + x, d))
  expect_false(any(r$role == "reference"))
  d <- .coding_unnamed(d)
  r <- .coding_rows(lm(y ~ 0 + g + x, d))
  expect_false(any(r$role == "reference"))
})

test_that("a mixed model reads the matrix from its design (lmer)", {
  skip_if_not_installed("lme4")
  d <- .coding_unnamed(.coding_data())
  # A real between-cluster variance, so that the fit is not singular.
  d$y <- d$y + rep(stats::rnorm(24L), each = 10L)
  fit <- lme4::lmer(y ~ g + x + (1 | id), d)
  .expect_coding(fit, "B", c("A", "C"))
})

test_that("the reference and the levels of a coding are read off its matrix", {
  skip_on_cran()
  lv <- c("A", "B", "C")
  specs <- list(
    a = stats::contr.treatment(3, base = 2),
    b = "contr.SAS",
    c = "contr.sum",
    d = "contr.helmert",
    e = "contr.poly",
    f = "contr.treatment"
  )
  xl <- stats::setNames(rep(list(lv), 6L), names(specs))
  cf <- c("a1", "a3", "bA", "bB", "c1", "c2", "d1", "d2", "e.L", "e.Q")
  got <- .spicy_factor_codings(xl, specs, c(cf, "fB", "fC"))
  expect_equal(names(got), names(specs))
  expect_equal(
    vapply(got, function(x) x$reference, ""),
    c(a = "B", b = "C", c = NA, d = NA, e = NA, f = "A")
  )
  expect_equal(got$a$suffix, c("1", "3"))
  expect_equal(got$a$level, c("A", "C"))
  expect_equal(got$f$suffix, c("B", "C"))
  expect_equal(got$c$level, c("A", "B"))
  expect_equal(got$c$left_out, "C")
  expect_equal(got$d$level, c("1", "2"))
})

test_that("B and AME share the reference of the coding, one row per level", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  withr::local_options(spicy.language = "en")
  for (d in list(
    .coding_unnamed(.coding_data()),
    .coding_named(.coding_data())
  )) {
    for (fit in list(lm(y ~ g + x, d), glm(yb ~ g + x, binomial, d))) {
      s <- as_structured(table_regression(fit, show_columns = c("b", "ame")))
      tok <- vapply(s$col_meta, function(m) m$token %||% "", character(1))
      rows <- which(s$body$.variable %in% "g" & !is.na(s$body$.level))
      expect_identical(s$body$.level[rows], c("A", "B", "C"))
      expect_identical(
        s$body$.row_role[rows],
        c("level", "reference", "level")
      )
      for (col in names(tok)[tok %in% c("b", "ame")]) {
        expect_identical(is.na(s$body[[col]][rows]), c(FALSE, TRUE, FALSE))
        expect_identical(.struct_cell_status(s, col)[rows[2]], "reference")
      }
    }
  }
})

# The AME of a table by level (and outcome): estimates and standard errors.
.coding_ame <- function(fit, ...) {
  said <- character()
  long <- withCallingHandlers(
    as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame", "ame_se"),
      output = "long",
      ...
    )),
    warning = function(w) {
      said <<- c(said, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  block <- unique(grep("\\bg\\b", long$factor_term, value = TRUE))
  long <- long[long$estimate_type == "ame" & !is.na(long$estimate), ]
  key <- paste(long$outcome_level, long$factor_level)
  long <- long[order(key), c("estimate", "std.error")]
  rownames(long) <- sort(key)
  list(ame = as.matrix(long), said = said, block = block)
}

# `call`, a fit of the term G on `d`, has the AME of its treatment coding
# with the reference of the coding of `g`, set on the variable or by `C()`:
# the first level for `contr.sum`, that of `base` for a treatment coding.
.expect_coding_ame <- function(call, by_c = TRUE, ...) {
  whole <- releveled_like()
  d <- whole
  fit <- function(term = quote(g)) {
    call <- do.call(substitute, list(call, list(G = term)))
    suppressMessages(eval(call))
  }
  plain <- .coding_ame(fit(), ...)
  levels <- sub("^.*[ ]", "", rownames(plain$ame))
  expect_true(all(c("B", "C") %in% levels))
  expect_false("A" %in% levels)
  d$g <- stats::relevel(d$g, "B")
  second <- .coding_ame(fit(), ...)
  same <- function(got, want, what) {
    expect_equal(got$ame, want$ame, tolerance = 1e-3, info = what)
    expect_equal(got$said, want$said, info = what)
    expect_length(got$block, 1L)
  }
  d <- whole
  stats::contrasts(d$g) <- "contr.sum"
  same(.coding_ame(fit(), ...), plain, deparse1(call[[1L]]))
  stats::contrasts(d$g) <- stats::contr.treatment(3, base = 2)
  same(.coding_ame(fit(), ...), second, deparse1(call[[1L]]))
  d <- whole
  if (by_c) {
    what <- deparse1(call[[1L]])
    same(.coding_ame(fit(quote(C(g, contr.sum))), ...), plain, what)
    same(.coding_ame(fit(quote(C(g, base = 2))), ...), second, what)
  }
}

releveled_like <- function() {
  d <- .coding_data()
  eta <- 0.5 * d$x + (d$g == "B") - 0.3 * (d$g == "C")
  d$y <- eta + d$y + rep(stats::rnorm(24L), each = 10L)
  d$yb <- as.integer(eta + stats::rlogis(240L) > 0)
  d$n <- stats::rpois(240L, exp(0.3 * eta))
  d$t <- factor(rep(1:10, 24L))
  d$level <- cut(
    eta + stats::rlogis(240L),
    c(-Inf, -0.5, 1, Inf),
    labels = c("low", "mid", "high"),
    ordered_result = TRUE
  )
  d
}

test_that("the coding of a factor leaves its AME: lm, glm", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  .expect_coding_ame(quote(lm(y ~ x + G, data = d)))
  .expect_coding_ame(
    quote(lm(y ~ x + G, data = d)),
    vcov = "CR2",
    cluster = ~id
  )
  .expect_coding_ame(quote(glm(yb ~ x + G, family = binomial, data = d)))
})

test_that("the coding of a factor leaves its AME: plm, logistf", {
  skip_on_cran()
  for (pkg in c("marginaleffects", "plm", "logistf")) {
    skip_if_not_installed(pkg)
  }
  .expect_coding_ame(
    quote(plm::plm(y ~ x + G, data = d, index = c("id", "t")))
  )
  .expect_coding_ame(quote(logistf::logistf(yb ~ x + G, data = d)))
})

test_that("the coding of a factor leaves its AME: gam, glmmTMB, mmrm, nlme", {
  skip_on_cran()
  for (pkg in c("marginaleffects", "mgcv", "glmmTMB", "mmrm", "nlme")) {
    skip_if_not_installed(pkg)
  }
  .expect_coding_ame(
    quote(mgcv::gam(yb ~ x + G, family = binomial, data = d)),
    by_c = FALSE
  )
  # mgcv drops the environment of the formula: the data are attached, or
  # `g` is read back from its term in the model frame.
  d <- releveled_like()
  gam_ame <- function(formula, data = d) {
    fit <- mgcv::gam(formula, family = binomial, data = d)
    if (!is.null(data)) {
      fit <- marginaleffects::set_modeldata(fit, data)
    }
    .coding_ame(fit)$ame
  }
  plain <- gam_ame(yb ~ x + g)
  expect_length(plain, 6L)
  expect_equal(gam_ame(yb ~ x + C(g, contr.sum)), plain, tolerance = 1e-3)
  releveled <- gam_ame(yb ~ x + relevel(g, "B"), NULL)
  expect_equal(releveled["NA A", 1], -plain["NA B", 1], tolerance = 1e-3)
  based <- gam_ame(yb ~ x + C(g, base = 2))
  expect_equal(based, releveled, tolerance = 1e-3)
  .expect_coding_ame(quote(glmmTMB::glmmTMB(
    n ~ x + G + (1 | id),
    family = poisson,
    data = d
  )))
  .expect_coding_ame(quote(mmrm::mmrm(y ~ x + G + ar1(t | id), data = d)))
  # nlme does not fit `C(g, contr.sum)`.
  .expect_coding_ame(quote(nlme::gls(y ~ x + G, data = d)), by_c = FALSE)
  random <- ~ 1 | id
  same <- function(fit, twin) {
    got <- .coding_ame(fit)
    expect_length(got$block, 1L)
    parts <- c("ame", "said")
    expect_equal(got[parts], .coding_ame(twin)[parts], tolerance = 1e-3)
  }
  same(
    nlme::lme(y ~ x + C(g, base = 2), random = random, data = d),
    nlme::lme(y ~ x + relevel(g, "B"), random = random, data = d)
  )
  # `C(g, sum)` names the coding, `sum` is no variable.
  same(
    glmmTMB::glmmTMB(y ~ x + C(g, sum) + (1 | id), data = d),
    glmmTMB::glmmTMB(y ~ x + g + (1 | id), data = d)
  )
})

test_that("the coding of a factor leaves its AME: polr, vglm, svyglm", {
  skip_on_cran()
  for (pkg in c("marginaleffects", "MASS", "VGAM", "survey")) {
    skip_if_not_installed(pkg)
  }
  .expect_coding_ame(quote(MASS::polr(
    level ~ x + G + offset(x / 9),
    data = d,
    Hess = TRUE
  )))
  if (requireNamespace("mclogit", quietly = TRUE)) {
    .expect_coding_ame(
      quote(mclogit::mblogit(level ~ x + G, data = d, trace = FALSE)),
      by_c = FALSE
    )
  }
  .expect_coding_ame(quote(VGAM::vglm(n ~ x + G, VGAM::poissonff, data = d)))
  .expect_coding_ame(
    quote(survey::svyglm(
      yb ~ x + G,
      design = survey::svydesign(~1, data = d, weights = ~1),
      family = quasibinomial
    )),
    by_c = FALSE
  )
})

test_that("a logistf, hurdle or betareg fit marks its own reference", {
  skip_on_cran()
  for (pkg in c("logistf", "pscl", "betareg")) {
    skip_if_not_installed(pkg)
  }
  d <- .coding_unnamed(releveled_like())
  d$prop <- stats::plogis(d$y)
  .expect_coding(logistf::logistf(yb ~ g + x, data = d), "B", c("A", "C"))
  .expect_coding(pscl::hurdle(n ~ g + x | 1, data = d), "B", c("A", "C"))
  .expect_coding(betareg::betareg(prop ~ g + x, data = d), "B", c("A", "C"))
})

test_that("a coded factor has one row per level for every outcome", {
  skip_on_cran()
  for (pkg in c("marginaleffects", "MASS", "nnet")) {
    skip_if_not_installed(pkg)
  }
  withr::local_options(spicy.language = "en")
  d <- .coding_unnamed(releveled_like())
  shown <- function(fit) {
    s <- as_structured(table_regression(fit, show_columns = c("b", "ame")))
    rows <- which(s$body$.variable %in% "g" & !is.na(s$body$.level))
    tok <- vapply(s$col_meta, function(m) m$token %||% "", character(1))
    list(
      level = s$body$.level[rows],
      status = vapply(
        names(tok)[tok %in% c("b", "ame")],
        function(col) .struct_cell_status(s, col)[rows] %in% "reference",
        logical(length(rows))
      )
    )
  }
  # Columns: B of the one equation, the AME of three outcomes.
  polr <- shown(MASS::polr(level ~ x + g, data = d, Hess = TRUE))
  expect_equal(polr$level, c("A", "B", "C"))
  expect_equal(unname(polr$status[1L, ]), c(FALSE, FALSE, FALSE, FALSE))
  expect_equal(unname(polr$status[2L, ]), c(TRUE, TRUE, TRUE, TRUE))
  # B and AME of "mid", of "high", and of "low", which has no B.
  multi <- shown(nnet::multinom(level ~ x + g, data = d, trace = FALSE))
  expect_equal(multi$level, c("A", "B", "C"))
  expect_equal(unname(multi$status[1L, 1:4]), c(FALSE, FALSE, FALSE, FALSE))
  expect_equal(
    unname(multi$status[2L, ]),
    rep(c(TRUE, FALSE, TRUE), c(4, 1, 1))
  )
})

test_that("the names of the coding of a `C()` term are read", {
  expect_equal(.ame_coding_names(quote(y ~ x + C(g, contr.sum))), "contr.sum")
  expect_equal(.ame_coding_names(quote(stats::C(g, how, 1))), "how")
  expect_length(.ame_coding_names(quote(y ~ C(g, base = 2) + log(x))), 0L)
})

local_global_data <- function(d, env = parent.frame()) {
  assign("d", d, envir = globalenv())
  withr::defer(rm(list = "d", envir = globalenv()), envir = env)
}

test_that("a fixest fit of a factor with its own contrasts", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("fixest")
  d <- releveled_like()
  stats::contrasts(d$g) <- stats::contr.treatment(3, base = 2)
  # The design of a fit with fixed effects does not say its coding.
  fit <- fixest::feols(y ~ x + g | id, data = d)
  b <- as.data.frame(table_regression(fit, show_columns = "b", output = "long"))
  expect_equal(b$factor_level[b$is_reference], "B")
  expect_equal(b$factor_level[!is.na(b$factor_level)], c("A", "B", "C"))
  # predict() of fixest codes the factor without them. A lean fit has its
  # data in the global environment.
  local_global_data(d)
  for (lean in c(FALSE, TRUE)) {
    fit <- fixest::feols(y ~ x + g, data = d, lean = lean)
    expect_warning(
      table_regression(fit, show_columns = c("b", "ame")),
      "leave out the contrasts set on `g`"
    )
  }
})
