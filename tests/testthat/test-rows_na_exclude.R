# A fit with `na.action = na.exclude` reads, in table_regression(), as its
# `na.omit` twin: its `na.action` is re-classed "omit" once, on entry
# (.fit_as_omit(), dev/decisions/2026-12-17-lignes-na-exclude.md). Under
# na.exclude, residuals(), fitted(), weights() and predict() pad the
# dropped rows with NA; before, the partial tests, omega2 and the RMSE of
# an lm failed, a CR* variance failed or printed dashes, the refit
# standardization of a glm fell back to posthoc, the deviance of a glmer
# or a glmmTMB went missing.
#
# The standard is metamorphic: the long table of the na.exclude fit equals
# that of its na.omit twin, every numeric column to 1e-8, with the same
# warnings.

ne_rows <- c(3L, 17L, 50L, 121L)

# The data of the class fixtures with missing values in the predictors.
ne_data <- function() {
  d <- .class_fixture_data()
  for (v in c("x", "xnl", "xen")) {
    d[[v]][ne_rows] <- NA
  }
  d
}

# The table of `fit` (its long frame, the long frame of `output = "long"`
# with the reference rows; its fit statistics; its note) and its warnings,
# with the session `na.action` set to `na`: the refits table_regression()
# builds from the call of the fit (refit standardization, bootstrap,
# partial tests) then drop the rows as the fit did. The seed is fixed for
# the bootstrap.
ne_long <- function(fit, na, ...) {
  warned <- character()
  set.seed(20261217)
  tab <- withr::with_options(
    list(na.action = na),
    withCallingHandlers(
      table_regression(fit, ...),
      warning = function(w) {
        if (!inherits(w, "deprecatedWarning")) {
          warned <<- c(warned, conditionMessage(w))
        }
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    )
  )
  list(
    long = as.data.frame(attr(tab, "spicy_long")),
    fit_stats = as.data.frame(attr(tab, "spicy_fit_stats")),
    note = attr(tab, "spicy_note"),
    warnings = warned
  )
}

# The table of the na.exclude fit `fx` equals that of its na.omit twin
# `fo`, warnings included. An option the twin refuses (a column the class
# does not offer) is not compared: FALSE is returned.
ne_expect_twin <- function(fx, fo, label, ...) {
  o <- tryCatch(ne_long(fo, "na.omit", ...), spicy_error = function(e) NULL)
  if (is.null(o)) {
    return(invisible(FALSE))
  }
  x <- ne_long(fx, "na.exclude", ...)
  expect_gt(nrow(o$long), 0L)
  expect_equal(x$long, o$long, tolerance = 1e-8, label = label)
  expect_equal(x$fit_stats, o$fit_stats, tolerance = 1e-8, label = label)
  expect_identical(x$note, o$note, label = label)
  expect_identical(x$warnings, o$warnings, label = label)
  invisible(TRUE)
}

# The richest options of a class, each tried on the twin first.
ne_column_sets <- list(
  partial_f = c(
    "b",
    "se",
    "p",
    "partial_f",
    "partial_p",
    "partial_eta2",
    "partial_omega2",
    "partial_f2"
  ),
  partial_chi2 = c("b", "se", "p", "partial_chi2", "partial_p"),
  ame = c("b", "ame", "ame_se", "ame_p")
)

ne_sweep <- function(fx, fo, id) {
  cl <- .reg_registry_class(fo)
  stats <- .reg_cell_tokens(.supported_models_registry()$fit_stats[
    .supported_models_registry()$class == cl
  ])
  stats <- stats[vapply(stats, function(tk) .reg_offers(fo, tk), NA)]
  ne_expect_twin(fx, fo, paste(id, "fit statistics"), show_fit_stats = stats)
  for (k in names(ne_column_sets)) {
    ne_expect_twin(
      fx,
      fo,
      paste(id, k),
      show_columns = ne_column_sets[[k]]
    )
  }
  ne_expect_twin(
    fx,
    fo,
    paste(id, "refit"),
    standardized = "refit",
    show_columns = c("b", "beta")
  )
  clu <- .CLASS_FIXTURES[[id]]$cluster
  vc <- .reg_vcov_values(cl, fo)
  for (m in vc[grepl("^CR", vc) | vc %in% c("bootstrap", "jackknife")]) {
    args <- list(vcov = m, show_columns = c("b", "se", "p"))
    if (grepl("^CR", m) && !is.null(clu)) {
      args$cluster <- if (is.function(clu)) clu(fo) else clu
    }
    if (m == "bootstrap") {
      args$boot_n <- 20L
    }
    do.call(ne_expect_twin, c(list(fx, fo, paste(id, m)), args))
  }
}

# One fixture per class whose fitting function takes `na.action` from the
# session option. nlme, estimatr, fixest, mmrm, rms and the survey fits
# without it are below or out of scope (their functions refuse na.exclude
# or have no na.action).
ne_ids <- c(
  "lm",
  "glm_logit",
  "glm_poisson",
  "nls",
  "glm.nb",
  "rlm",
  "lmrob",
  "glmrob",
  "ivreg",
  "ivreg_AER",
  "rivreg",
  "tobit",
  "rq",
  "plm_within",
  "lmer",
  "glmer",
  "glmmTMB",
  "glmmTMB_zi",
  "polr",
  "clm",
  "clmm",
  "multinom",
  "mblogit",
  "zeroinfl",
  "hurdle",
  "coxph",
  "survreg",
  "svyglm_binomial",
  "gam_logit",
  "betareg",
  "betareg_extended",
  "brglm_mean",
  "logistf",
  "flic"
)

for (id in ne_ids) {
  local({
    id <- id
    test_that(
      paste0("a na.exclude fit gives the table of its na.omit twin: ", id),
      {
        skip_on_cran()
        fx_def <- .CLASS_FIXTURES[[id]]
        pk <- fx_def$pkgs
        nm <- names(pk) %||% rep("", length(pk))
        for (i in seq_along(pk)) {
          if (nzchar(nm[i])) {
            skip_if_not_installed(nm[i], pk[[i]])
          } else {
            skip_if_not_installed(pk[[i]])
          }
        }
        d <- ne_data()
        fit_under <- function(na) {
          withr::with_options(
            list(na.action = na),
            suppressWarnings(suppressMessages(fx_def$fit(d)))
          )
        }
        fx <- fit_under("na.exclude")
        fo <- fit_under("na.omit")
        # The fixture is a na.exclude fit (else the test would compare two
        # na.omit fits).
        expect_true(
          inherits(stats::na.action(fx), "exclude") ||
            (isS4(fx) && inherits(attr(fx@frame, "na.action"), "exclude")) ||
            (is.list(fx) &&
              (inherits(attr(fx$model, "na.action"), "exclude") ||
                inherits(attr(fx$frame, "na.action"), "exclude"))),
          label = id
        )
        ne_sweep(fx, fo, id)
      }
    )
  })
}

test_that("an lme or gls fit under na.exclude gives the table of its na.omit twin", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- ne_data()
  # nlme's default na.action is na.fail, written in its formals: the
  # session option does not reach it.
  lme_fit <- function(na) {
    nlme::lme(y ~ x + z, random = ~ 1 | g, data = d, na.action = na)
  }
  ne_expect_twin(
    lme_fit(stats::na.exclude),
    lme_fit(stats::na.omit),
    "lme",
    show_columns = c("b", "se", "p", "partial_chi2", "partial_p"),
    show_fit_stats = c("nobs", "aic", "bic", "icc"),
    re_test = "lrt"
  )
  ne_expect_twin(
    lme_fit(stats::na.exclude),
    lme_fit(stats::na.omit),
    "lme refit",
    standardized = "refit",
    show_columns = c("b", "beta")
  )
  gls_fit <- function(na) nlme::gls(y ~ x + z, data = d, na.action = na)
  expect_true(ne_expect_twin(
    gls_fit(stats::na.exclude),
    gls_fit(stats::na.omit),
    "gls",
    show_fit_stats = c("nobs", "aic", "bic")
  ))
})

test_that("na.exclude, the extras: re_test, survival estimands, a nested pair", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("survival")
  d <- ne_data()
  lmer_fit <- function(na) lme4::lmer(y ~ x + (1 | g), d, na.action = na)
  expect_true(ne_expect_twin(
    lmer_fit(stats::na.exclude),
    lmer_fit(stats::na.omit),
    "lmer re_test",
    re_test = "lrt"
  ))
  # A binomial glmer with several trials per row: the trials weight the
  # Nakagawa R^2.
  set.seed(3)
  d$m <- rep(c(2L, 5L), length.out = nrow(d))
  d$s <- stats::rbinom(nrow(d), d$m, stats::plogis(0.5 * d$z))
  glmer_fit <- function(na) {
    lme4::glmer(
      cbind(s, m - s) ~ x + (1 | g),
      family = binomial,
      data = d,
      na.action = na
    )
  }
  expect_true(ne_expect_twin(
    glmer_fit(stats::na.exclude),
    glmer_fit(stats::na.omit),
    "glmer trials",
    show_fit_stats = c("nobs", "r2_marginal", "r2_conditional")
  ))
  cox_fit <- function(na) {
    survival::coxph(survival::Surv(time, status) ~ x + z, d, na.action = na)
  }
  expect_true(ne_expect_twin(
    cox_fit(stats::na.exclude),
    cox_fit(stats::na.omit),
    "coxph estimands",
    show_columns = c("b", "rmst", "rmst_se", "risk_diff", "risk_diff_se"),
    tau = 2,
    at_time = 1,
    # The standard errors of the estimands are bootstrapped: a few
    # replicates, at the seed of ne_long(), keep the test short.
    boot_n = 20L
  ))
  pair <- function(na) {
    list(
      lm(y ~ x, d, na.action = na),
      lm(y ~ x + z + g, d, na.action = na)
    )
  }
  expect_true(ne_expect_twin(
    pair(stats::na.exclude),
    pair(stats::na.omit),
    "nested lm",
    nested = TRUE,
    show_fit_stats = c("nobs", "r2", "r2_change", "f_change")
  ))
  glm_pair <- function(na) {
    list(
      glm(yb ~ x, binomial, d, na.action = na),
      glm(yb ~ x + z + g, binomial, d, na.action = na)
    )
  }
  expect_true(ne_expect_twin(
    glm_pair(stats::na.exclude),
    glm_pair(stats::na.omit),
    "nested glm",
    nested = TRUE
  ))
})

# ---- The values, computed apart ---------------------------------------------

# The B rows and the fit statistics of a table.
ne_parts <- function(fit, ...) {
  tab <- table_regression(fit, ...)
  long <- as.data.frame(attr(tab, "spicy_long"))
  list(long = long, fit_stats = attr(tab, "spicy_fit_stats"))
}

ne_birthwt <- function() {
  d <- MASS::birthwt
  d$id <- rep(1:40, length.out = nrow(d))
  d$bwt[c(5, 50, 120)] <- NA
  d
}

test_that("lm under na.exclude: partial F, RMSE, omega2 and CR2 of the clean fit", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("clubSandwich")
  d <- ne_birthwt()
  clean <- d[!is.na(d$bwt), ]
  fx <- lm(bwt ~ age * lwt + smoke, d, na.action = na.exclude)
  fo <- lm(bwt ~ age * lwt + smoke, clean)
  got <- ne_parts(
    fx,
    show_columns = c("b", "partial_f", "partial_p", "partial_omega2"),
    show_fit_stats = c("nobs", "omega2", "rmse")
  )
  # F of age:lwt, 1.3848: anova() on the clean data (the last term, so the
  # sequential F is the Type II one).
  f_ref <- stats::anova(fo)["age:lwt", "F value"]
  expect_equal(f_ref, 1.3848, tolerance = 1e-4)
  f_row <- got$long[
    got$long$term == "age:lwt" & got$long$estimate_type == "partial_f",
  ]
  expect_equal(f_row$estimate, f_ref, tolerance = 1e-8)
  # RMSE 698.1023: sqrt(mean(resid^2)) of the clean fit.
  rmse <- sqrt(mean(stats::residuals(fo)^2))
  expect_equal(rmse, 698.1023, tolerance = 1e-7)
  expect_equal(got$fit_stats$rmse, rmse, tolerance = 1e-8)
  expect_equal(got$fit_stats$nobs, nrow(clean))
  expect_false(is.na(got$fit_stats$omega2))
  # CR2: clubSandwich on the clean fit.
  v <- clubSandwich::vcovCR(fo, cluster = clean$id, type = "CR2")
  cr2 <- ne_parts(fx, vcov = "CR2", cluster = ~id)$long
  cr2 <- cr2[cr2$estimate_type == "B", ]
  expect_equal(
    cr2$se[match(names(stats::coef(fo)), cr2$term)],
    unname(sqrt(diag(as.matrix(v)))),
    tolerance = 1e-8
  )
})

test_that("glm under na.exclude: the refit standardization is not replaced", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- MASS::birthwt
  d$low[c(5, 60)] <- NA
  fx <- glm(low ~ age + lwt + smoke, binomial, d, na.action = na.exclude)
  expect_no_warning(
    got <- ne_parts(fx, standardized = "refit", show_columns = c("b", "beta"))
  )
  # The refit by hand: the predictors z-scored over the rows of the fit.
  clean <- d[!is.na(d$low), ]
  z <- clean
  for (v in c("age", "lwt", "smoke")) {
    z[[v]] <- (z[[v]] - mean(z[[v]])) / stats::sd(z[[v]])
  }
  ref <- stats::coef(glm(low ~ age + lwt + smoke, binomial, z))[-1L]
  beta <- got$long[got$long$estimate_type == "beta", ]
  expect_equal(
    beta$estimate[match(names(ref), beta$term)],
    unname(ref),
    tolerance = 1e-8
  )
})

test_that("coxph under na.exclude: the CR0 errors of survival's cluster fit", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("sandwich")
  d <- survival::lung
  rownames(d) <- NULL
  set.seed(1)
  d$grp <- factor(sample(1:25, nrow(d), TRUE))
  d$ph.karno[c(10, 20, 30, 40, 50)] <- NA
  f <- survival::Surv(time, status) ~ age + ph.karno
  fx <- survival::coxph(f, d, na.action = na.exclude)
  expect_no_warning(got <- ne_parts(fx, vcov = "CR0", cluster = ~grp))
  b <- got$long[got$long$estimate_type == "B", ]
  # 0.010317884 and 0.007131539: coxph(cluster = grp)$var on the rows of
  # the fit.
  ref <- sqrt(diag(survival::coxph(f, d, cluster = grp)$var))
  expect_equal(ref, c(0.010317884, 0.007131539), tolerance = 1e-7)
  expect_equal(b$se, ref, tolerance = 1e-8)
  expect_false(anyNA(b$p_value))
})

test_that("glmer and glmmTMB under na.exclude keep their deviance", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("MASS")
  b <- as.data.frame(MASS::bacteria)
  b$yb <- as.integer(b$y == "y")
  b$yb[c(5, 40, 100)] <- NA
  fx <- lme4::glmer(
    yb ~ trt + week + (1 | ID),
    family = binomial,
    data = b,
    na.action = na.exclude
  )
  # 152.7944: the sum of the squared deviance residuals over the rows of
  # the fit (deviance() itself gives NA under na.exclude).
  ref <- sum(stats::residuals(fx, type = "deviance")^2, na.rm = TRUE)
  expect_equal(ref, 152.7944, tolerance = 1e-6)
  got <- ne_parts(fx, show_fit_stats = c("nobs", "deviance"))
  expect_equal(got$fit_stats$deviance, ref, tolerance = 1e-8)
  o <- as.data.frame(nlme::Orthodont)
  o$distance[c(3, 50)] <- NA
  tx <- glmmTMB::glmmTMB(
    distance ~ age + (1 | Subject),
    data = o,
    na.action = na.exclude
  )
  # 168.5973: deviance() of the same model on the clean rows.
  ref_tmb <- stats::deviance(glmmTMB::glmmTMB(
    distance ~ age + (1 | Subject),
    data = o[!is.na(o$distance), ]
  ))
  expect_equal(ref_tmb, 168.5973, tolerance = 1e-6)
  got <- ne_parts(tx, show_fit_stats = c("nobs", "deviance"))
  expect_equal(got$fit_stats$deviance, ref_tmb, tolerance = 1e-6)
})

test_that("the fit of the user keeps its na.exclude", {
  skip_on_cran()
  d <- ne_data()
  fx <- lm(y ~ x, d, na.action = na.exclude)
  table_regression(fx, show_fit_stats = c("nobs", "rmse"))
  expect_s3_class(fx$na.action, "exclude")
  expect_s3_class(attr(fx$model, "na.action"), "exclude")
  expect_length(stats::residuals(fx), nrow(d))
  # The copy read by the table is its na.omit twin, the rows kept.
  om <- .fit_as_omit(fx)
  expect_s3_class(om$na.action, "omit")
  expect_identical(as.integer(om$na.action), ne_rows)
  expect_length(stats::residuals(om), nrow(d) - length(ne_rows))
  # A fit without na.exclude is returned as it is.
  fo <- lm(y ~ x, d)
  expect_identical(.fit_as_omit(fo), fo)
  expect_identical(.fit_as_omit("not a fit"), "not a fit")
})

test_that("a session na.exclude reaches the screens as their na.omit twins", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("clubSandwich")
  d <- MASS::birthwt
  d$id <- rep(1:40, length.out = nrow(d))
  d$lwt[c(5, 50, 120)] <- NA
  d$age[c(7, 8)] <- NA
  screens <- list(
    uv = function() {
      table_regression_uv(
        d,
        "bwt",
        c("age", "lwt", "smoke"),
        vcov = "CR1",
        cluster = d$id
      )
    },
    outcomes = function() {
      table_regression_outcomes(
        d,
        c("low", "ht"),
        "smoke",
        c("age", "lwt"),
        method = "glm",
        vcov = "CR1",
        cluster = d$id
      )
    }
  )
  for (k in names(screens)) {
    run <- function(na) {
      withr::with_options(list(na.action = na), screens[[k]]())
    }
    x <- run("na.exclude")
    o <- run("na.omit")
    expect_equal(
      as.data.frame(attr(x, "spicy_long")),
      as.data.frame(attr(o, "spicy_long")),
      tolerance = 1e-8,
      label = k
    )
    expect_identical(attr(x, "spicy_note"), attr(o, "spicy_note"))
  }
})
