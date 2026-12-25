# table_regression(fallback = ): the rows of a class without a table of
# its own, read from broom::tidy() or parameters::model_parameters().

# An invented class, its tidy(), model_parameters() and nobs() methods
# registered for the duration of the test: `rows` is what the tidiers
# return, `n` what nobs() returns.
.fake_fit <- function(rows = NULL, n = 20) {
  rows <- rows %||%
    data.frame(
      term = c("(Intercept)", "x"),
      estimate = c(1, 0.5),
      std.error = c(0.2, 0.1),
      conf.low = c(0.6, 0.3),
      conf.high = c(1.4, 0.7),
      statistic = c(5, 5),
      p.value = c(0.001, 0.002)
    )
  structure(list(rows = rows, n = n), class = "spicy_fake_fit")
}

# A method of the invented class, registered in the namespace of its
# generic and removed when `frame` exits.
.local_fake_method <- function(generic, ns, fn, frame = parent.frame()) {
  env <- asNamespace(ns)
  registerS3method(generic, "spicy_fake_fit", fn, envir = env)
  withr::defer(
    rm(
      list = paste0(generic, ".spicy_fake_fit"),
      envir = get(".__S3MethodsTable__.", envir = env)
    ),
    envir = frame
  )
}

.local_fake_methods <- function(frame = parent.frame()) {
  skip_if_not_installed("broom")
  skip_if_not_installed("parameters")
  .local_fake_method(
    "tidy",
    "generics",
    function(x, ...) {
      if (is.character(x$rows)) {
        stop(x$rows)
      }
      x$rows
    },
    frame
  )
  .local_fake_method(
    "model_parameters",
    "parameters",
    function(model, ...) model$rows,
    frame
  )
  .local_fake_method("nobs", "stats", function(object, ...) object$n, frame)
}

test_that("an unknown class is refused by default, with a line naming fallback", {
  .local_fake_methods()
  expect_error(
    table_regression(.fake_fit()),
    class = "spicy_unsupported"
  )
  expect_snapshot(table_regression(.fake_fit()), error = TRUE)
})

test_that("`fallback` takes NULL, \"broom\" or \"parameters\"", {
  .local_fake_methods()
  for (bad in list("tidy", c("broom", "parameters"), NA_character_, TRUE)) {
    expect_error(
      table_regression(.fake_fit(), fallback = bad),
      class = "spicy_invalid_input"
    )
  }
})

test_that("the rows are the tidier's, under its term names", {
  .local_fake_methods()
  tb <- table_regression(
    .fake_fit(),
    fallback = "broom",
    show_columns = c("b", "se", "ci", "t", "p")
  )
  td <- broom::tidy(tb)
  expect_identical(td$term, c("(Intercept)", "x"))
  expect_equal(td$estimate, c(1, 0.5))
  expect_equal(td$std.error, c(0.2, 0.1))
  expect_equal(td$conf.low, c(0.6, 0.3))
  expect_equal(td$conf.high, c(1.4, 0.7))
  expect_equal(td$statistic, c(5, 5))
  expect_equal(td$p.value, c(0.001, 0.002))
  expect_identical(attr(tb, "title"), "Regression")
  expect_snapshot(print(tb))
})

test_that("a column the tidier does not return gives missing cells", {
  .local_fake_methods()
  fit <- .fake_fit(data.frame(term = c("a", "b"), estimate = c(1, 2)))
  td <- broom::tidy(table_regression(fit, fallback = "broom"))
  expect_equal(td$estimate, c(1, 2))
  expect_true(all(is.na(td$std.error)))
  expect_true(all(is.na(td$p.value)))
})

test_that("components prefix the terms; random-effect rows are dropped", {
  .local_fake_methods()
  rows <- data.frame(
    term = c("(Intercept)", "x", "(Intercept)", "x", "sd__(Intercept)"),
    component = c("count", "count", "zero", "zero", "count"),
    effect = c("fixed", "fixed", "fixed", "fixed", "ran_pars"),
    estimate = c(1, 2, 3, 4, 5)
  )
  tb <- table_regression(.fake_fit(rows), fallback = "broom")
  td <- broom::tidy(tb)
  expect_identical(
    td$term,
    c("count: (Intercept)", "count: x", "zero: (Intercept)", "zero: x")
  )
  expect_match(attr(tb, "note"), "random-effect rows are not shown")
  # A split column with one value says nothing: no prefix.
  rows$component <- "count"
  rows$term[3:4] <- c("z1", "z2")
  td <- broom::tidy(table_regression(.fake_fit(rows), fallback = "broom"))
  expect_identical(td$term, c("(Intercept)", "x", "z1", "z2"))
})

test_that("parameters columns are read under their own names", {
  .local_fake_methods()
  rows <- data.frame(
    Parameter = c("a", "b", "a"),
    Response = c("y1", "y1", "y2"),
    Effects = "fixed",
    Coefficient = c(1, 2, 3),
    SE = c(0.1, 0.2, 0.3),
    CI_low = c(0.8, 1.6, 2.4),
    CI_high = c(1.2, 2.4, 3.6),
    t = c(10, 10, 10),
    df_error = 30,
    p = c(0.01, 0.02, 0.03)
  )
  tb <- table_regression(
    .fake_fit(rows),
    fallback = "parameters",
    show_columns = c("b", "se", "t", "df", "p")
  )
  td <- broom::tidy(tb)
  expect_identical(td$term, c("y1: a", "y1: b", "y2: a"))
  expect_equal(td$df, c(30, 30, 30))
  expect_identical(unique(td$test_type), "t")
  expect_match(attr(tb, "note"), "parameters::model_parameters()", fixed = TRUE)
})

test_that("a tidier that fails, duplicates a term or has no term is refused", {
  .local_fake_methods()
  expect_error(
    table_regression(.fake_fit("no method here"), fallback = "broom"),
    "no method here",
    class = "spicy_unsupported"
  )
  dup <- data.frame(term = c("x", "x"), estimate = 1:2)
  expect_error(
    table_regression(.fake_fit(dup), fallback = "broom"),
    "more than once",
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression(.fake_fit(data.frame(est = 1)), fallback = "broom"),
    "no `term` and `estimate` columns",
    class = "spicy_unsupported"
  )
})

test_that("a fit whose number of observations cannot be read is refused", {
  .local_fake_methods()
  expect_error(
    table_regression(.fake_fit(n = NA), fallback = "broom"),
    "number of observations",
    class = "spicy_unsupported"
  )
})

test_that("the requests that need to know the model are refused", {
  .local_fake_methods()
  fit <- .fake_fit()
  # The variance gate and the standardization gate refuse with their own
  # classes; the others are the refusals of the fallback.
  refused <- list(
    list(list(vcov = "HC3"), "spicy_unsupported_vcov"),
    list(list(standardized = "refit"), "spicy_unsupported_standardized"),
    list(list(cluster = ~g), "spicy_unsupported"),
    list(list(show_columns = c("b", "ame")), "spicy_unsupported"),
    list(list(exponentiate = TRUE), "spicy_unsupported"),
    list(list(show_fit_stats = c("nobs", "r2")), "spicy_unsupported")
  )
  for (a in refused) {
    expect_error(
      do.call(table_regression, c(list(fit, fallback = "broom"), a[[1L]])),
      class = a[[2L]]
    )
  }
  # Beside an lm, the cluster of the lm alone is not refused.
  m <- lm(mpg ~ wt, data = mtcars)
  expect_no_error(table_regression(
    list(m, fit),
    fallback = "broom",
    vcov = list("CR1", "classical"),
    cluster = list(~cyl, NULL)
  ))
  expect_error(
    table_regression(list(fit, fit), fallback = "broom", nested = TRUE),
    class = "spicy_unsupported"
  )
  # `df` needs to know how the intervals were computed; beside an lm, the
  # lm alone takes it.
  expect_error(
    table_regression(fit, fallback = "broom", df = 30),
    "read by `fallback`",
    class = "spicy_unsupported"
  )
  both <- as.data.frame(table_regression(
    list(m, fit),
    fallback = "broom",
    df = list(30, NULL),
    output = "long"
  ))
  lm_rows <- both$model_id == unique(both$model_id)[1L] &
    both$estimate_type %in% "B"
  expect_equal(both$df[lm_rows], rep(30, 2L))
  expect_snapshot(
    table_regression(fit, fallback = "broom", exponentiate = TRUE),
    error = TRUE
  )
})

test_that("broom's statistic is headed as broom gives it, without t or z", {
  skip_on_cran()
  .local_fake_methods()
  fit <- .fake_fit()
  # broom::tidy() returns `statistic` without its test: neither glyph.
  tb <- table_regression(fit, fallback = "broom", show_columns = c("b", "t"))
  out <- capture.output(print(tb))
  expect_true(any(grepl("Statistic", out, fixed = TRUE)))
  expect_false(any(grepl("\\bt\\b", out[grepl("Variable", out)])))
  withr::with_options(list(spicy.language = "fr"), {
    out_fr <- capture.output(print(table_regression(
      fit,
      fallback = "broom",
      show_columns = c("b", "t")
    )))
  })
  expect_true(any(grepl("Statistique", out_fr, fixed = TRUE)))
  # The numbers are broom's, not recomputed under another distribution.
  td <- broom::tidy(tb)
  expect_equal(td$statistic, c(5, 5))
  expect_equal(td$p.value, c(0.001, 0.002))
  # Without degrees of freedom from broom, the df column is refused with
  # that reason, not as a table of z tests.
  err <- expect_error(
    table_regression(fit, fallback = "broom", show_columns = c("b", "df")),
    class = "spicy_invalid_input"
  )
  expect_match(
    conditionMessage(err),
    "`broom::tidy()` returns no degrees of freedom.",
    fixed = TRUE
  )
  expect_no_match(conditionMessage(err), "z tests", fixed = TRUE)
  # parameters names its test: its "z" heads the column, as it says.
  rows <- data.frame(
    Parameter = c("a", "b"),
    Coefficient = c(1, 2),
    SE = c(0.5, 0.5),
    z = c(2, 4),
    p = c(0.0455, 0.0001)
  )
  tp <- table_regression(
    .fake_fit(rows),
    fallback = "parameters",
    show_columns = c("b", "t", "p")
  )
  head_line <- grep("Variable", capture.output(print(tp)), value = TRUE)
  expect_match(head_line, " z ", fixed = TRUE)
  expect_no_match(head_line, "Statistic", fixed = TRUE)
})

test_that("a class outside the registry that insight calls mixed is read", {
  skip_on_cran()
  skip_if_not_installed("insight")
  .local_fake_methods()
  # mmrm fits: insight::is_mixed_model() is TRUE, and .ame_re_resolve()
  # indexed the AME registry by the class it does not hold ("subscript
  # out of bounds").
  local_mocked_bindings(is_mixed_model = function(x) TRUE, .package = "insight")
  expect_true(spicy:::.ame_re_has_re(.fake_fit()))
  expect_identical(spicy:::.ame_re_resolve(.fake_fit(), NULL), NA_character_)
  tb <- table_regression(.fake_fit(), fallback = "broom")
  expect_equal(broom::tidy(tb)$estimate, c(1, 0.5))
  tp <- table_regression(.fake_fit(), fallback = "parameters")
  expect_s3_class(tp, "spicy_table")
})

test_that("a supported class ignores fallback, and warns when no model needs it", {
  fit <- lm(mpg ~ wt, data = mtcars)
  expect_warning(
    tb <- table_regression(fit, fallback = "broom"),
    "`fallback` is ignored",
    class = "spicy_ignored_arg"
  )
  expect_identical(
    attr(tb, "note"),
    attr(table_regression(fit), "note")
  )
})

# ---- Subclasses refused without `fallback` --------------------------------

# The coefficient rows of a tidied subclass against the matrix of its
# summary(): estimate, standard error, p-value, and the interval of the test
# (`df`, Inf for a z test).
.expect_tidied_as_summary <- function(fit, fallback, sm, df = Inf, n) {
  refused <- expect_error(
    table_regression(fit),
    class = "spicy_unsupported_class"
  )
  expect_match(
    conditionMessage(refused),
    sprintf('`fallback = "%s"`', fallback),
    fixed = TRUE
  )
  tab <- table_regression(fit, fallback = fallback)
  long <- broom::tidy(tab)
  row <- match(rownames(sm), long$term)
  expect_false(anyNA(row))
  long <- long[row, ]
  expect_equal(long$estimate, unname(sm[, 1L]), tolerance = 1e-8)
  expect_equal(long$std.error, unname(sm[, 2L]), tolerance = 1e-8)
  expect_equal(long$p.value, unname(sm[, ncol(sm)]), tolerance = 1e-6)
  half <- stats::qt(0.975, df) * unname(sm[, 2L])
  expect_equal(long$conf.low, unname(sm[, 1L]) - half, tolerance = 1e-6)
  expect_equal(long$conf.high, unname(sm[, 1L]) + half, tolerance = 1e-6)
  expect_equal(broom::glance(tab)$nobs, n)
  invisible(tab)
}

test_that("a conditional logit is built by both tidiers, with its rows as n", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("broom")
  skip_if_not_installed("parameters")
  # clogit() calls coxph() and strata() by their bare names.
  coxph <- survival::coxph
  strata <- survival::strata
  fit <- survival::clogit(
    case ~ spontaneous + induced + strata(stratum),
    data = infert
  )
  sm <- summary(fit)$coefficients[, c("coef", "se(coef)", "Pr(>|z|)")]
  for (fb in c("broom", "parameters")) {
    # nobs() of a Cox fit is its 83 events.
    tab <- .expect_tidied_as_summary(fit, fb, sm, n = nrow(infert))
    expect_equal(attr(tab, "title"), "Regression: case")
  }
  # As for any fit read by its tidier.
  expect_error(
    table_regression(fit, fallback = "broom", exponentiate = TRUE),
    "`exponentiate = TRUE` is not available",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
})

test_that("a clustered conditional logit shows its robust standard errors", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("broom")
  skip_if_not_installed("parameters")
  coxph <- survival::coxph
  strata <- survival::strata
  cluster <- survival::cluster
  fit <- survival::clogit(
    case ~ spontaneous + induced + strata(stratum) + cluster(education),
    data = infert,
    method = "efron"
  )
  # broom keeps the model-based error in `std.error`, beside the test and
  # the interval of the robust one.
  sm <- summary(fit)$coefficients[, c("coef", "robust se", "Pr(>|z|)")]
  for (fb in c("broom", "parameters")) {
    long <- broom::tidy(table_regression(fit, fallback = fb))
    expect_equal(long$std.error, unname(sm[, 2L]), tolerance = 1e-8)
    half <- stats::qnorm(0.975) * unname(sm[, 2L])
    expect_equal(long$conf.low, unname(sm[, 1L]) - half, tolerance = 1e-8)
  }
})

test_that("a class read by its tidier keeps its name in messages, labels and comparisons", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("broom")
  coxph <- survival::coxph
  strata <- survival::strata
  fit <- survival::clogit(
    case ~ spontaneous + induced + strata(stratum),
    data = infert
  )
  asked <- list(
    list(vcov = "HC1"),
    list(ci_method = "profile"),
    list(standardized = "refit"),
    list(nested = TRUE),
    list(df = 5),
    list(cluster = ~stratum),
    list(show_columns = c("b", "ame")),
    list(show_fit_stats = "r2"),
    list(show_fit_stats = "n_events")
  )
  for (args in asked) {
    err <- expect_error(do.call(
      table_regression,
      c(list(fit, fallback = "broom"), args)
    ))
    expect_match(conditionMessage(err), "`clogit`", info = names(args))
    expect_no_match(conditionMessage(err), "spicy_tidied", info = names(args))
  }
  tab <- table_regression(
    fit,
    fallback = "broom",
    labels = c(spontaneous = "Spontaneous abortions"),
    output = "data.frame"
  )
  expect_identical(tab$label[1L], "Spontaneous abortions")
  # Beside a glm of the same rows: one n, and no warning that the AIC are
  # not comparable.
  logit <- stats::glm(case ~ age, data = infert, family = stats::binomial())
  expect_no_warning(
    both <- table_regression(list(fit, logit), fallback = "broom")
  )
  expect_match(attr(both, "title"), "case", fixed = TRUE)
})

test_that("a table of outcomes refuses `fallback`", {
  skip_on_cran()
  skip_if_not_installed("survival")
  coxph <- survival::coxph
  strata <- survival::strata
  fit <- survival::clogit(
    case ~ spontaneous + strata(stratum),
    data = infert
  )
  err <- expect_error(
    table_regression_outcomes(
      outcomes = list(a = fit),
      exposure = spontaneous,
      fallback = "broom"
    ),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "`fallback` is not available")
  # Without it, the refusal does not send to an argument that is refused.
  err <- expect_error(
    table_regression_outcomes(
      outcomes = list(a = fit, b = fit),
      exposure = spontaneous
    ),
    class = "spicy_unsupported_class"
  )
  expect_match(conditionMessage(err), "clogit", fixed = TRUE)
  expect_no_match(conditionMessage(err), "fallback", fixed = TRUE)
})

test_that("a coxph with a pspline() term is built by broom only", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("broom")
  skip_if_not_installed("parameters")
  # The test of a pspline() term calls an internal function of survival by
  # its bare name.
  withr::local_package("survival")
  fit <- survival::coxph(Surv(time, status) ~ pspline(age) + sex, data = lung)
  long <- broom::tidy(table_regression(fit, fallback = "broom"))
  sm <- summary(fit)$coefficients
  expect_equal(
    long$p.value[match(rownames(sm), long$term)],
    unname(sm[, "p"]),
    tolerance = 1e-8
  )
  expect_error(
    table_regression(fit, fallback = "parameters"),
    '`fallback = "broom"` builds the rows',
    fixed = TRUE,
    class = "spicy_unsupported_class"
  )
})

test_that("nonlinear nlme fits are built by parameters", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("broom")
  skip_if_not_installed("parameters")
  d <- as.data.frame(datasets::Loblolly)
  fit <- nlme::gnls(
    height ~ SSasymp(age, Asym, R0, lrc),
    data = d,
    start = c(Asym = 103, R0 = -8.5, lrc = -3.3)
  )
  .expect_tidied_as_summary(
    fit,
    "parameters",
    summary(fit)$tTable,
    df = nrow(d) - 3,
    n = nrow(d)
  )
})

test_that("a survey instrumental-variable fit is built by parameters", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("AER")
  skip_if_not_installed("broom")
  skip_if_not_installed("parameters")
  data(api, package = "survey", envir = environment())
  des <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    fpc = ~fpc,
    data = apiclus1
  )
  fit <- survey::svyivreg(api00 ~ ell + meals | ell + emer, design = des)
  utils::capture.output(sm <- summary(fit)$coefficients)
  .expect_tidied_as_summary(
    fit,
    "parameters",
    sm,
    df = fit$df.residual,
    n = nrow(stats::model.frame(fit))
  )
})

test_that("brglm2 multinomial fits count observations, not categories", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  skip_if_not_installed("MASS")
  skip_if_not_installed("broom")
  skip_if_not_installed("parameters")
  d <- MASS::birthwt
  d$race <- factor(d$race)
  fit <- brglm2::brmultinom(race ~ age + lwt, data = d)
  tab <- table_regression(
    fit,
    fallback = "parameters",
    show_fit_stats = c("nobs", "aic")
  )
  expect_equal(broom::glance(tab)$nobs, nrow(d))
  expect_equal(
    sort(stats::na.omit(broom::tidy(tab)$estimate)),
    sort(as.numeric(stats::coef(fit))),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
})

test_that("a weighted brmultinom() fit has the rows of its data as n", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  skip_if_not_installed("MASS")
  skip_if_not_installed("parameters")
  h <- MASS::housing
  h$Sat <- factor(h$Sat, ordered = FALSE)
  # nobs() counts the rows of the Poisson fit behind the model, 216, and
  # the likelihood the sum of the weights.
  h$w <- h$Freq / sum(h$Freq) * 50
  fit <- suppressWarnings(
    brglm2::brmultinom(Sat ~ Infl, weights = w, data = h, ref = 1)
  )
  tab <- suppressWarnings(table_regression(
    fit,
    fallback = "parameters",
    show_fit_stats = "nobs"
  ))
  expect_equal(broom::glance(tab)$nobs, nrow(h))
})

test_that("the rows of bracl() are named once by their category", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  skip_if_not_installed("broom")
  skip_if_not_installed("parameters")
  withr::local_options(rlib_warning_verbosity = "quiet")
  e <- new.env()
  utils::data("stemcell", package = "brglm2", envir = e)
  fit <- brglm2::bracl(
    research ~ as.numeric(religion) + gender,
    weights = frequency,
    data = e$stemcell
  )
  for (fb in c("broom", "parameters")) {
    tab <- table_regression(fit, fallback = fb, output = "data.frame")
    rows <- tab$label[tab$.row_role == "coef"]
    expect_setequal(rows, names(stats::coef(fit)))
  }
})

test_that("nlrob() shows no likelihood statistic", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  skip_if_not_installed("broom")
  skip_if_not_installed("parameters")
  fit <- robustbase::nlrob(
    height ~ A + (R0 - A) * exp(-exp(l) * age),
    data = as.data.frame(datasets::Loblolly),
    start = list(A = 103, R0 = -8.5, l = -3.3)
  )
  .expect_tidied_as_summary(
    fit,
    "parameters",
    summary(fit)$coefficients,
    df = stats::df.residual(fit),
    n = 84
  )
  # logLik() is inherited from nls, the Gaussian likelihood of least squares.
  stats <- .fallback_frame(fit, "parameters")$info$fit_stats
  expect_true(all(is.na(unlist(stats[c("aic", "bic", "log_lik")]))))
})

test_that("a subclass spicy does not know is built by the tidier asked for", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("parameters")
  # broom warns once per session that it reads the class as an lm.
  withr::local_options(rlib_warning_verbosity = "quiet")
  fit <- stats::lm(mpg ~ wt + hp, data = datasets::mtcars)
  class(fit) <- c("spicyunchecked", class(fit))
  sm <- summary(fit)$coefficients
  for (fb in c("broom", "parameters")) {
    .expect_tidied_as_summary(fit, fb, sm, df = 29, n = 32)
  }
  # Next to a model with a table of its own.
  both <- table_regression(
    list(stats::lm(mpg ~ wt, data = datasets::mtcars), fit),
    fallback = "broom"
  )
  expect_match(attr(both, "note"), "Model 2", fixed = TRUE)
})

test_that("a class whose tidier is wrong stays refused under fallback", {
  skip_on_cran()
  # lm.beta::lm.beta(): its tidiers test the standardized coefficient
  # against the raw standard error. arm::bayesglm(): they profile the
  # likelihood without the prior.
  for (cls in list(
    c("lm.beta", "lm"),
    c("lmp", "lm"),
    c("segmented", "lm"),
    c("bayesglm", "glm", "lm")
  )) {
    fit <- structure(list(), class = cls)
    for (fb in c("broom", "parameters")) {
      err <- expect_error(
        table_regression(fit, fallback = fb),
        class = "spicy_unsupported_class"
      )
      expect_no_match(conditionMessage(err), "fallback", fixed = TRUE)
    }
  }
})

test_that("arima read by broom and by parameters: the numbers are the tidier's", {
  skip_if_not_installed("broom")
  skip_if_not_installed("parameters")
  fit <- stats::arima(datasets::lh, order = c(1, 0, 0))
  tb <- table_regression(fit, fallback = "broom")
  td <- broom::tidy(tb)
  ref <- broom::tidy(fit, conf.int = TRUE)
  expect_identical(td$term, ref$term)
  expect_equal(td$estimate, ref$estimate)
  expect_equal(td$std.error, ref$std.error)
  expect_equal(td$conf.low, ref$conf.low)
  expect_equal(td$conf.high, ref$conf.high)
  expect_equal(attr(tb, "nobs") %||% stats::nobs(fit), 48)

  tp <- table_regression(fit, fallback = "parameters", ci_level = 0.9)
  td <- broom::tidy(tp)
  ref <- as.data.frame(parameters::model_parameters(fit, ci = 0.9))
  expect_identical(td$term, ref$Parameter)
  expect_equal(td$estimate, ref$Coefficient)
  expect_equal(td$std.error, ref$SE)
  expect_equal(td$conf.low, ref$CI_low)
  expect_equal(td$p.value, ref$p)
  expect_snapshot({
    print(tb)
    print(tp)
  })
})

test_that("beside an lm: one note per model, in English and in French", {
  skip_if_not_installed("broom")
  fit <- stats::arima(datasets::lh, order = c(1, 0, 0))
  models <- list(OLS = lm(mpg ~ wt, data = mtcars), AR = fit)
  tb <- table_regression(models, fallback = "broom")
  expect_identical(attr(tb, "title"), "Regression comparison")
  expect_match(
    attr(tb, "note"),
    "Std. errors: OLS: classical (OLS). AR: estimates, standard errors",
    fixed = TRUE
  )
  expect_identical(inline(tb, "ar1", model = "AR"), "0.57")
  withr::local_options(spicy.language = "fr")
  tf <- table_regression(models, fallback = "broom")
  expect_match(
    attr(tf, "note"),
    "tels que rendus par broom::tidy()",
    fixed = TRUE
  )
  expect_snapshot({
    print(tb)
    print(tf)
  })
})

test_that("rich outputs carry the rows and the note", {
  skip_if_not_installed("broom")
  skip_if_not_installed("tinytable")
  skip_if_not_installed("openxlsx2")
  fit <- stats::arima(datasets::lh, order = c(1, 0, 0))
  tt <- table_regression(fit, fallback = "broom", output = "tinytable")
  expect_s4_class(tt, "tinytable")
  path <- withr::local_tempfile(fileext = ".xlsx")
  table_regression(fit, fallback = "broom", output = "excel", excel_path = path)
  xl <- openxlsx2::read_xlsx(path, col_names = FALSE)
  cells <- unlist(xl, use.names = FALSE)
  expect_true("ar1" %in% cells)
  expect_true(any(grepl("broom::tidy()", cells, fixed = TRUE)))
})

test_that("beside a selection model, the fallback model keeps one column group", {
  skip_if_not_installed("broom")
  skip_if_not_installed("sampleSelection")
  data("Mroz87", package = "sampleSelection", envir = environment())
  sel <- sampleSelection::selection(
    lfp ~ age + kids5,
    wage ~ exper,
    data = Mroz87,
    method = "2step"
  )
  fit <- stats::arima(datasets::lh, order = c(1, 0, 0))
  td <- broom::tidy(table_regression(
    list(Sel = sel, AR = fit),
    fallback = "broom"
  ))
  ar <- td[td$model_id == "AR", ]
  expect_identical(ar$term, c("ar1", "intercept"))
  expect_equal(ar$estimate, broom::tidy(fit)$estimate)
})

test_that("the AME df column beside an lm is the refusal of the fallback", {
  skip_if_not_installed("broom")
  fit <- stats::arima(datasets::lh, order = c(1, 0, 0))
  m <- lm(mpg ~ wt, data = mtcars)
  expect_error(
    table_regression(
      list(m, fit),
      fallback = "broom",
      show_columns = c("b", "ame_df")
    ),
    "AME column `\"ame_df\"` is not available for model 2",
    class = "spicy_unsupported"
  )
})

test_that("a default column the tidier returns for no row is left out", {
  skip_if_not_installed("broom")
  fit <- stats::arima(datasets::lh, order = c(1, 0, 0))
  # broom gives an arima no p-value: the default drops the p column.
  expect_false(any(
    names(table_regression(
      fit,
      fallback = "broom",
      output = "data.frame"
    )) ==
      "p"
  ))
  # Asked for, it stays, with its dashes.
  expect_true(
    "p" %in%
      names(table_regression(
        fit,
        fallback = "broom",
        show_columns = c("b", "se", "p"),
        output = "data.frame"
      ))
  )
  # A model of the table that has p-values keeps the column.
  expect_true(any(grepl(
    "p",
    names(table_regression(
      list(lm(mpg ~ wt, data = mtcars), fit),
      fallback = "broom",
      output = "data.frame"
    ))
  )))
})

test_that("the outcome is read from the formula, else from insight", {
  .local_fake_methods()
  .local_fake_method("formula", "stats", function(x, ...) y ~ x)
  tb <- table_regression(.fake_fit(), fallback = "broom")
  expect_identical(attr(tb, "title"), "Regression: y")
})

test_that("the criteria of two fallback models on different rows raise the caveat", {
  skip_on_cran()
  .local_fake_methods()
  # logLik() gives the AIC of the frame.
  .local_fake_method("logLik", "stats", function(object, ...) {
    structure(-10, df = 2, nobs = object$n, class = "logLik")
  })
  two <- function(n) list(.fake_fit(), .fake_fit(n = n))
  expect_warning(
    table_regression(
      two(25),
      fallback = "broom",
      show_columns = "none",
      show_fit_stats = c("nobs", "aic")
    ),
    "different numbers of observations (n = 20, 25)",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  expect_no_warning(
    table_regression(
      two(20),
      fallback = "broom",
      show_columns = "none",
      show_fit_stats = c("nobs", "aic")
    ),
    class = "spicy_caveat"
  )
})

test_that("a model without a criterion is not compared on it", {
  skip_on_cran()
  .local_fake_methods()
  # No logLik() method: the AIC of the second column is empty.
  expect_no_warning(
    table_regression(
      list(lm(mpg ~ wt, data = mtcars), .fake_fit()),
      fallback = "broom",
      show_columns = "none",
      show_fit_stats = c("nobs", "aic")
    ),
    class = "spicy_caveat"
  )
  expect_warning(
    table_regression(
      list(lm(mpg ~ wt, data = mtcars), lm(mpg ~ wt, data = mtcars[1:20, ])),
      show_columns = "none",
      show_fit_stats = c("nobs", "aic")
    ),
    "different numbers of observations (n = 32, 20)",
    fixed = TRUE,
    class = "spicy_caveat"
  )
})

test_that("the frame of a fit read by its tidier claims no Wald interval", {
  skip_on_cran()
  skip_if_not_installed("broom")
  fr <- .fallback_frame(
    nls(mpg ~ a + b * wt, mtcars, c(a = 40, b = -5)),
    "broom"
  )
  expect_identical(fr$info$ci_method, "tidier")
  expect_false(anyNA(fr$coefs$ci_lower))
})
