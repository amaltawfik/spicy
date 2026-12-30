# The AME is averaged over the rows the model used, with its weights
# (dev/decisions/2026-12-17-lignes-donnees-ame.md). The table of a fit
# made with `subset`, missing values, zero weights or on data local to a
# function equals the table of the same model fitted on the clean rows,
# every numeric column to 1e-8; each case also has a value computed by
# hand from the coefficients.

# The long table of a fit, with its B and AME rows, and the classes of
# the warnings it raised (muffled).
rad_long <- function(fit, ...) {
  cls <- character()
  lo <- withCallingHandlers(
    as.data.frame(table_regression(
      fit,
      show_columns = c("b", "se", "ame", "ame_se", "ame_ci", "ame_p"),
      output = "long",
      ...
    )),
    warning = function(w) {
      cls <<- c(cls, class(w))
      invokeRestart("muffleWarning")
    }
  )
  attr(lo, "warning_classes") <- cls
  lo
}

rad_ame <- function(lo, term) {
  lo$estimate[lo$estimate_type == "ame" & lo$term == term]
}

# Every numeric column of two long tables, row by row.
expect_same_table <- function(a, b, tolerance = 1e-8) {
  expect_identical(
    paste(a$estimate_type, a$term),
    paste(b$estimate_type, b$term)
  )
  expect_true(any(a$estimate_type == "ame" & !is.na(a$estimate)))
  num <- names(a)[vapply(a, is.numeric, logical(1))]
  num <- setdiff(num, c("n", "n_obs", "nobs"))
  for (nm in num) {
    expect_equal(a[[nm]], b[[nm]], tolerance = tolerance, label = nm)
  }
}

rad_birthwt <- function() {
  d <- MASS::birthwt
  d$w <- rep(c(0.5, 1, 2.5), length.out = nrow(d))
  d$id <- rep(seq_len(30), length.out = nrow(d))
  d
}


# ---- A1: rms fits with weights ---------------------------------------------

test_that("the AME of a weighted rms::ols under subset and NA is weighted", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rad_birthwt()
  d$lwt[c(30, 60, 90)] <- NA
  rows <- d$age > 18 & !is.na(d$lwt)
  dc <- d[rows, ]
  fa <- rms::ols(
    bwt ~ age * lwt + smoke,
    data = d,
    subset = age > 18,
    weights = w
  )
  fb <- rms::ols(bwt ~ age * lwt + smoke, data = dc, weights = w)
  a <- rad_long(fa)
  b <- rad_long(fb)
  expect_same_table(a, b)
  expect_false("spicy_fallback" %in% attr(a, "warning_classes"))
  # By hand: the slope of age is b_age + b_age:lwt * lwt, averaged with
  # the weights over the rows of the fit.
  cf <- stats::coef(fb)
  expect_equal(
    rad_ame(a, "age"),
    unname(cf["age"] + cf["age * lwt"] * stats::weighted.mean(dc$lwt, dc$w)),
    tolerance = 1e-8
  )
})

test_that("the AME of a weighted rms::Glm under subset and NA is weighted", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rad_birthwt()
  d$lwt[c(30, 60, 90)] <- NA
  d$w[c(40, 41)] <- 0
  dc <- d[d$age > 18 & !is.na(d$lwt), ]
  fa <- rms::Glm(
    ftv ~ age * lwt + smoke,
    family = stats::poisson,
    data = d,
    subset = age > 18,
    weights = w
  )
  fb <- rms::Glm(
    ftv ~ age * lwt + smoke,
    family = stats::poisson,
    data = dc,
    weights = w
  )
  a <- rad_long(fa)
  expect_same_table(a, rad_long(fb), tolerance = 1e-7)
  # By hand: exp(eta) (b_age + b_age:lwt * lwt), weighted.
  cf <- stats::coef(fb)
  eta <- cf[1] +
    cf["age"] * dc$age +
    cf["lwt"] * dc$lwt +
    cf["smoke"] * dc$smoke +
    cf["age * lwt"] * dc$age * dc$lwt
  expect_equal(
    rad_ame(a, "age"),
    stats::weighted.mean(
      exp(eta) * (cf["age"] + cf["age * lwt"] * dc$lwt),
      dc$w
    ),
    tolerance = 1e-6
  )
})


# ---- A2: weights that cannot be aligned ------------------------------------

test_that("weights that cannot be aligned with the rows of the model are named", {
  skip_on_cran()
  d <- rad_birthwt()
  # A fit that keeps its weights only in `weights`, padded with NA that
  # no na.action accounts for.
  fit <- lm(bwt ~ age + lwt, data = d, weights = w)
  fit$model[["(weights)"]] <- NULL
  fit$weights[5] <- NA
  expect_error(.spicy_ame_fit_wts(fit), class = "spicy_ame_wts_unaligned")
  expect_match(
    .ame_wts_unaligned(fit),
    "weights could not be aligned with the rows of the model"
  )
  # Finite weights, one row short of the data the AME is averaged over.
  fit <- lm(bwt ~ age + lwt, data = d, weights = w)
  fit$model[["(weights)"]] <- NULL
  fit$weights <- fit$weights[-1]
  expect_null(.ame_wts_unaligned(fit))
  expect_match(.ame_wts_unaligned(fit, nrow(d)), "could not be aligned")
  expect_null(.ame_wts_unaligned(fit, nrow(d) - 1L))
  # A binomial glm with a cbind() response is weighted by its weights
  # times its trials, which weights() holds and the model frame does not.
  d$k <- 5
  d$s <- rep(0:5, length.out = nrow(d))
  g <- glm(cbind(s, k - s) ~ age, data = d, weights = w, family = binomial)
  expect_equal(.spicy_ame_fit_wts(g), d$w * 5)
  # The rms padding, removed through the `$omit` of its na.action.
  skip_if_not_installed("rms")
  d$lwt[c(30, 60)] <- NA
  f <- rms::ols(bwt ~ age + lwt, data = d, weights = w)
  f$model <- NULL
  expect_identical(anyNA(stats::weights(f)), TRUE)
  expect_equal(.spicy_ame_fit_wts(f), d$w[!is.na(d$lwt)])
})

test_that("weights that cannot be aligned give no AME, with a warning", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("fixest")
  local_mocked_bindings(
    .spicy_ame_fit_wts = function(fit) {
      stop(structure(
        class = c("spicy_ame_wts_unaligned", "error", "condition"),
        list(message = "unaligned", call = NULL)
      ))
    }
  )
  d <- rad_birthwt()
  fits <- list(
    lm(bwt ~ age + lwt, data = d, weights = w),
    fixest::feols(bwt ~ age + lwt, data = d, weights = ~w)
  )
  for (fit in fits) {
    expect_warning(
      lo <- as.data.frame(table_regression(
        fit,
        show_columns = c("b", "ame"),
        output = "long"
      )),
      "weights could not be aligned with the rows of the model",
      class = "spicy_fallback"
    )
    expect_true(all(is.na(lo$estimate[lo$estimate_type == "ame"])))
    expect_equal(
      lo$estimate[lo$estimate_type == "B" & lo$term == "age"],
      unname(stats::coef(fit)["age"]),
      tolerance = 1e-10
    )
  }
})

test_that("constant weights and nlme variance weights leave the AME unweighted", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- rad_birthwt()
  expect_null(.spicy_ame_fit_wts(lm(
    bwt ~ age,
    data = d,
    weights = rep(2, nrow(d))
  )))
  g <- nlme::gls(
    bwt ~ age,
    data = d,
    weights = nlme::varIdent(form = ~ 1 | race)
  )
  expect_null(.spicy_ame_fit_wts(g))
  expect_null(.ame_wts_unaligned(g))
})


# ---- A3: fixest under subset, missing values, zero weights -----------------

test_that("the AME of a feols fit under subset is taken on the rows it used", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rad_birthwt()
  fa <- fixest::feols(bwt ~ age * lwt + smoke, data = d, subset = ~ age > 18)
  dc <- d[d$age > 18, ]
  fb <- fixest::feols(bwt ~ age * lwt + smoke, data = dc)
  a <- rad_long(fa)
  expect_same_table(a, rad_long(fb))
  expect_false("spicy_fallback" %in% attr(a, "warning_classes"))
  # By hand, b_age + b_age:lwt * mean(lwt): 17.47677, also given by
  # marginaleffects::avg_slopes() on the filtered rows (0.14.1 printed
  # 18.737, the average over every row of the data).
  cf <- stats::coef(fb)
  expect_equal(
    rad_ame(a, "age"),
    unname(cf["age"] + cf["age:lwt"] * mean(dc$lwt)),
    tolerance = 1e-8
  )
  expect_equal(rad_ame(a, "age"), 17.47677, tolerance = 1e-6)
})

test_that("fixest fits with missing values, zero weights and fixed effects", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rad_birthwt()
  d$w[c(4, 17, 50)] <- 0
  d$lwt[c(7, 9)] <- NA
  keep <- d$w > 0 & !is.na(d$lwt) & d$age > 18
  dc <- d[keep, ]
  fits <- list(
    feols = function(data, ...) {
      fixest::feols(bwt ~ age * lwt + smoke, data = data, weights = ~w, ...)
    },
    feols_fe = function(data, ...) {
      fixest::feols(
        bwt ~ age * lwt + smoke | race,
        data = data,
        weights = ~w,
        ...
      )
    },
    feglm = function(data, ...) {
      fixest::feglm(
        low ~ age * lwt + smoke,
        data = data,
        weights = ~w,
        family = "logit",
        ...
      )
    },
    fepois = function(data, ...) {
      fixest::fepois(ftv ~ age * lwt + smoke, data = data, weights = ~w, ...)
    }
  )
  for (nm in names(fits)) {
    fa <- suppressMessages(fits[[nm]](d, subset = ~ age > 18))
    fb <- suppressMessages(fits[[nm]](dc))
    expect_identical(stats::nobs(fa), nrow(dc), label = nm)
    a <- rad_long(fa)
    expect_false("spicy_fallback" %in% attr(a, "warning_classes"), label = nm)
    expect_same_table(a, rad_long(fb), tolerance = 1e-7)
  }
  # By hand for the weighted feols: the weighted mean of lwt.
  fb <- fixest::feols(bwt ~ age * lwt + smoke, data = dc, weights = ~w)
  cf <- stats::coef(fb)
  fa <- suppressMessages(fits$feols(d, subset = ~ age > 18))
  expect_equal(
    rad_ame(rad_long(fa), "age"),
    unname(cf["age"] + cf["age:lwt"] * stats::weighted.mean(dc$lwt, dc$w)),
    tolerance = 1e-8
  )
})

test_that("a fixest fit with fixed effects, made in a function, has its AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("fixest")
  local_rows <- rad_birthwt()
  fit <- fixest::feols(bwt ~ age + lwt | race, data = local_rows)
  # formula() gives it the global environment, which has no such data.
  got <- rad_long(fit)
  expect_equal(
    c(rad_ame(got, "age"), rad_ame(got, "lwt")),
    unname(stats::coef(fit)),
    tolerance = 1e-6
  )
})

test_that("a fixest fit that dropped no row keeps the data insight reads", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  d <- rad_birthwt()
  fit <- fixest::feols(bwt ~ age * lwt + smoke, data = d)
  expect_null(.fixest_ame_rows(fit))
  # Rows of the data removed after a subset fit: the rows of the fit are
  # gone, nothing is attached and the AME is refused for it.
  fa <- fixest::feols(bwt ~ age * lwt + smoke, data = d, subset = ~ age > 18)
  d <- d[-(1:10), ]
  expect_null(.fixest_ame_rows(fa))
  expect_warning(
    table_regression(fa, show_columns = c("b", "ame"), output = "long"),
    "no longer those it was fitted on",
    class = "spicy_fallback"
  )
})


# ---- A4: logistf ignores `subset` ------------------------------------------

test_that("the AME of a logistf fit is taken on the rows it used, not on `subset`", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rad_birthwt()
  # logistf() has no `subset`: the argument goes into `...` and the fit
  # uses every row.
  fa <- logistf::logistf(low ~ age * lwt, data = d, subset = age > 18)
  fb <- logistf::logistf(low ~ age * lwt, data = d)
  expect_equal(fa$n, nrow(d))
  a <- rad_long(fa)
  expect_false("spicy_fallback" %in% attr(a, "warning_classes"))
  expect_same_table(a, rad_long(fb))
  # By hand: p (1 - p) (b_age + b_age:lwt * lwt), averaged over the 189
  # rows (-0.007816361).
  cf <- stats::coef(fb)
  p <- stats::plogis(
    cf[1] +
      cf["age"] * d$age +
      cf["lwt"] * d$lwt +
      cf["age:lwt"] * d$age * d$lwt
  )
  expect_equal(
    rad_ame(a, "age"),
    mean(p * (1 - p) * (cf["age"] + cf["age:lwt"] * d$lwt)),
    tolerance = 1e-6
  )
  expect_equal(rad_ame(a, "age"), -0.007816361, tolerance = 1e-6)
})

test_that("rms and logistf fits read a predictor kept outside their data", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rad_birthwt()
  out <- d$lwt
  fits <- list(
    function(d) logistf::logistf(low ~ age * out, data = d),
    function(d) rms::ols(bwt ~ age * out, data = d)
  )
  for (lost in list(integer(), c(4, 90))) {
    # The variable is longer than the rows of the fit.
    d$age[lost] <- NA
    for (fit in fits) {
      a <- rad_long(fit(d))
      expect_length(rad_ame(a, "out"), 1L)
      expect_length(attr(a, "warning_classes"), 0L)
      expect_same_table(a, rad_long(fit(transform(d, out = lwt))))
    }
  }
})

test_that("a logistf fit whose data lost its rows keeps the refusal", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- rad_birthwt()
  fit <- logistf::logistf(low ~ age + lwt, data = d)
  d <- d[-(1:10), ]
  expect_null(.logistf_ame_rows(fit))
  expect_warning(
    table_regression(fit, show_columns = c("b", "ame"), output = "long"),
    "no longer those it was fitted on",
    class = "spicy_fallback"
  )
})


# ---- A5: IV and estimatr fits made in a function ---------------------------

rad_psid <- function() {
  e <- new.env()
  utils::data("PSID1976", package = "AER", envir = e)
  d <- e$PSID1976[e$PSID1976$participation == "yes", ]
  d$id <- rep(seq_len(40), length.out = nrow(d))
  d$wage[c(3, 50, 200)] <- NA
  d
}

# The df of each AME row is the smallest of those of the coefficients
# that hold its variable (estimatr). Under CR2, an ivreg takes the df of
# each AME contrast (decision of 2026-12-18, test-ame_contrast_df.R):
# that of the coefficient for a variable outside any interaction, up to
# the noise of the numerical Jacobian (5e-6 measured under Windows, 1e-3
# allowed).
expect_ame_df_of_terms <- function(lo, contrast = FALSE) {
  df_b <- function(t) lo$df[lo$estimate_type == "B" & lo$term %in% t]
  df_a <- function(t) lo$df[lo$estimate_type == "ame" & lo$term == t]
  expect_equal(
    df_a("education"),
    df_b("education"),
    tolerance = if (contrast) 1e-3 else 1e-10
  )
  if (contrast) {
    return(invisible())
  }
  expect_equal(
    df_a("experience"),
    min(df_b(c("experience", "experience:cityyes"))),
    tolerance = 1e-10
  )
  expect_equal(
    df_a("cityyes"),
    min(df_b(c("cityyes", "experience:cityyes"))),
    tolerance = 1e-10
  )
}

test_that("an ivreg fitted in a function keeps the df of each AME", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rad_psid()
  g <- AER::ivreg(
    log(wage) ~
      education +
        experience * city |
        feducation + meducation + experience * city,
    data = d
  )
  local_fit <- function() {
    dl <- d
    AER::ivreg(
      log(wage) ~
        education +
          experience * city |
          feducation + meducation + experience * city,
      data = dl
    )
  }
  a <- rad_long(local_fit(), vcov = "CR2", cluster = ~id)
  b <- rad_long(g, vcov = "CR2", cluster = ~id)
  expect_same_table(a, b)
  expect_ame_df_of_terms(a, contrast = TRUE)
  # The three df differ: each AME has the df of its own contrast, not the
  # smallest of all.
  expect_gt(length(unique(round(a$df[a$estimate_type == "ame"], 6))), 1L)
})

test_that("iv_robust and lm_robust keep the df of each AME, in a function too", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("estimatr")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rad_psid()
  f_iv <- log(wage) ~
    education + experience * city | feducation + meducation + experience * city
  expect_ame_df_of_terms(rad_long(estimatr::iv_robust(
    f_iv,
    data = d,
    clusters = id
  )))
  local_lm <- function() {
    dl <- d
    estimatr::lm_robust(
      log(wage) ~ education + experience * city,
      data = dl,
      clusters = id
    )
  }
  a <- rad_long(local_lm())
  f_lm <- log(wage) ~ education + experience * city
  expect_same_table(
    a,
    rad_long(estimatr::lm_robust(f_lm, data = d, clusters = id))
  )
  expect_ame_df_of_terms(a)
  local_iv <- function() {
    dl <- d
    estimatr::iv_robust(
      log(wage) ~
        education +
          experience * city |
          feducation + meducation + experience * city,
      data = dl,
      clusters = id
    )
  }
  local_iv_hc <- function() {
    dl <- d
    estimatr::iv_robust(
      log(wage) ~
        education +
          experience * city |
          feducation + meducation + experience * city,
      data = dl
    )
  }
  a <- rad_long(local_iv())
  expect_same_table(
    a,
    rad_long(estimatr::iv_robust(f_iv, data = d, clusters = id))
  )
  expect_ame_df_of_terms(a)
  expect_same_table(
    rad_long(local_iv_hc()),
    rad_long(estimatr::iv_robust(f_iv, data = d))
  )
})


# ---- A6, A7: rows of zero weight -------------------------------------------

# A row of zero weight is not an observation of the model: for every
# class whose function takes zero weights and gives the same
# coefficients with and without those rows, the AME table (estimate,
# SE, df, CI, p), per unit of slope and per standard deviation, equals
# that of the model refitted without them.
rad_zero_data <- function() {
  d <- MASS::birthwt
  d$smoke <- factor(d$smoke, labels = c("no", "yes"))
  d$ord <- cut(
    d$bwt,
    c(0, 2500, 3200, 6000),
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  d$race <- factor(d$race, labels = c("white", "black", "other"))
  d$y01 <- d$bwt / 5000
  d$id <- rep(seq_len(40), length.out = nrow(d))
  d$w <- rep(c(1, 2, 3), length.out = nrow(d))
  d$w[c(4, 17, 50, 51, 120, 130, 150, 170)] <- 0
  d
}

# Each class: the packages it needs, the call (on `data`), and the
# tolerance of the SE, CI and p of a slope when it is not that of the
# optimizers. marginaleffects takes its numerical derivative on the rows
# attached to the model, the same rows for both fits (with the zero rows
# left in, the SE of a slope moved by 2e-5 to 6e-4). For lm_robust,
# iv_robust and logistf, avg_slopes() called alone on the two fits, with
# the same coefficients, variance, model data and `newdata`, still gives
# SEs 5.6e-5, 3.1e-4 and 2e-5 apart (relative, measured on these data):
# a gap upstream, of the numerical derivative.
rad_zero_classes <- list(
  lm = list(NULL, quote(lm(bwt ~ age * smoke + lwt, data = data, weights = w))),
  glm_logit = list(
    NULL,
    quote(glm(
      low ~ age * smoke + lwt,
      data = data,
      weights = w,
      family = quasibinomial
    ))
  ),
  glm_poisson = list(
    NULL,
    quote(glm(
      ftv ~ age * smoke + lwt,
      data = data,
      weights = w,
      family = poisson
    ))
  ),
  negbin = list(
    "MASS",
    quote(MASS::glm.nb(
      ftv ~ age * smoke + lwt,
      data = data,
      weights = w
    ))
  ),
  rlm = list(
    "MASS",
    quote(MASS::rlm(
      bwt ~ age * smoke + lwt,
      data = data,
      weights = w,
      wt.method = "case"
    ))
  ),
  # lmrob draws random subsamples for its initial estimate.
  lmrob = list(
    c("robustbase", "withr"),
    quote(withr::with_seed(
      1,
      robustbase::lmrob(bwt ~ age * smoke + lwt, data = data, weights = w)
    ))
  ),
  # betareg and polr are fitted by optim(): the fits with and without the
  # rows of weight 0 stop at points 1e-6 apart, and the standard errors
  # (the numerical Hessian of polr) agree to 5e-4 only. Seen on the Linux
  # and macOS runners, 2026-12-18; the two fits are equal on Windows.
  betareg = list(
    "betareg",
    quote(betareg::betareg(
      y01 ~ age * smoke + lwt,
      data = data,
      weights = w
    )),
    1e-3
  ),
  polr = list(
    "MASS",
    quote(MASS::polr(
      ord ~ age * smoke + lwt,
      data = data,
      weights = w,
      Hess = TRUE
    )),
    1e-3
  ),
  clm = list(
    "ordinal",
    quote(ordinal::clm(
      ord ~ age * smoke + lwt,
      data = data,
      weights = w
    ))
  ),
  feols = list(
    "fixest",
    quote(fixest::feols(
      bwt ~ age * smoke + lwt,
      data = data,
      weights = ~w
    ))
  ),
  ivreg = list(
    "AER",
    quote(AER::ivreg(
      bwt ~ age * smoke + lwt | age * smoke + race,
      data = data,
      weights = w
    ))
  ),
  lm_robust = list(
    "estimatr",
    quote(estimatr::lm_robust(
      bwt ~ age * smoke + lwt,
      data = data,
      weights = w
    )),
    1e-3
  ),
  iv_robust = list(
    "estimatr",
    quote(estimatr::iv_robust(
      bwt ~ age * smoke + lwt | age * smoke + race,
      data = data,
      weights = w
    )),
    1e-3
  ),
  logistf = list(
    "logistf",
    quote(logistf::logistf(low ~ age * smoke + lwt, data = data, weights = w)),
    1e-3
  )
)

rad_ame_rows <- function(fit, ame_type) {
  lo <- rad_long(fit, ame_type = ame_type)
  expect_false("spicy_fallback" %in% attr(lo, "warning_classes"))
  a <- lo[lo$estimate_type == "ame" & !is.na(lo$estimate), ]
  a[order(a$term, a$outcome_level), ]
}

for (cl in names(rad_zero_classes)) {
  local({
    spec <- rad_zero_classes[[cl]]
    test_that(paste0("rows of zero weight stay out of the AME: ", cl), {
      skip_on_cran()
      skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
      for (p in spec[[1]]) {
        skip_if_not_installed(p)
      }
      # Each fit names its own data, as a user's script would.
      dz <- rad_zero_data()
      dd <- dz[dz$w > 0, ]
      fit_on <- function(sym) {
        cl <- do.call(substitute, list(spec[[2]], list(data = sym)))
        suppressMessages(suppressWarnings(eval(cl)))
      }
      fz <- fit_on(quote(dz))
      fd <- fit_on(quote(dd))
      expect_equal(
        unname(stats::coef(fz)),
        unname(stats::coef(fd)),
        tolerance = 1e-6
      )
      tol <- if (length(spec) > 2L) spec[[3]] else 1e-6
      for (type in c("slope", "sd")) {
        a <- rad_ame_rows(fz, type)
        b <- rad_ame_rows(fd, type)
        expect_gt(nrow(a), 0L)
        expect_identical(
          paste(a$term, a$outcome_level),
          paste(b$term, b$outcome_level)
        )
        expect_equal(a$estimate, b$estimate, tolerance = 1e-6, label = type)
        for (nm in c("std.error", "df", "conf.low", "conf.high", "p.value")) {
          expect_equal(a[[nm]], b[[nm]], tolerance = tol, label = nm)
        }
      }
    })
  })
}

test_that("the AME per standard deviation takes the SD on rows of positive weight", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rad_zero_data()
  fit <- lm(bwt ~ age * smoke + lwt, data = d, weights = w)
  dd <- d[d$w > 0, ]
  # By hand: the average slope of age, times the weighted SD of age on
  # the 181 rows of positive weight (weights brought to 181, denominator
  # 180; decision of 2026-12-18). The unweighted SD gave 2.9823175 on the
  # 181 rows, 3.1267827 on the 189.
  cf <- stats::coef(fit)
  slope <- cf[["age"]] +
    cf[["age:smokeyes"]] * stats::weighted.mean(dd$smoke == "yes", dd$w)
  wn <- dd$w * nrow(dd) / sum(dd$w)
  m_age <- sum(wn * dd$age) / sum(wn)
  sd_w <- sqrt(sum(wn * (dd$age - m_age)^2) / (nrow(dd) - 1))
  expect_equal(
    rad_ame(rad_long(fit, ame_type = "sd"), "age"),
    slope * sd_w,
    tolerance = 1e-8
  )
  expect_equal(.ame_gap_size(c(1, 2, 100), "sd", c(1, 1, 0)), sd(c(1, 2)))
  expect_identical(.ame_gap_size(c(1, 2, 100), "unit", c(1, 1, 0)), 1)
})

test_that("a clm with zero weights has its AME, that of the refitted model", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rad_zero_data()
  fz <- ordinal::clm(ord ~ age * smoke + lwt, data = d, weights = w)
  # clm keeps a fitted value for the 181 rows of positive weight only.
  expect_length(stats::fitted(fz), 181L)
  expect_null(.ame_data_check(fz, d))
  a <- rad_long(fz)
  expect_false("spicy_fallback" %in% attr(a, "warning_classes"))
  # The AME of lwt per category, as the model refitted without the rows
  # of zero weight gives them (and as 0.14.1 printed them).
  got <- a$estimate[a$estimate_type == "ame" & a$term == "lwt"]
  expect_equal(
    got,
    c(-0.00259176038, -0.00026733802, 0.00285909840),
    tolerance = 1e-6
  )
  # Rows removed from the data after the fit stay refused.
  expect_match(
    .ame_data_check(fz, d[-(1:3), ]),
    "no longer those it was fitted on"
  )
})


test_that("the SD of the closed-form contrast and of an ordinal offset fit skips zero rows", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- rad_zero_data()
  dp <- d
  dp$w[dp$w == 0] <- 0.5
  # Weighted lm under a cluster-robust variance: the AME goes through
  # the closed-form contrast, its gap is the SD of age (no zero weight
  # here: the cluster-robust variance refuses them).
  fit <- lm(bwt ~ age * smoke + lwt, data = dp, weights = w)
  cf <- stats::coef(fit)
  slope <- cf[["age"]] +
    cf[["age:smokeyes"]] * stats::weighted.mean(dp$smoke == "yes", dp$w)
  lo <- rad_long(fit, ame_type = "sd", vcov = "CR2", cluster = ~id)
  # The weighted SD of age (weights brought to n, denominator n - 1).
  wn <- dp$w * nrow(dp) / sum(dp$w)
  m_age <- sum(wn * dp$age) / sum(wn)
  sd_w <- sqrt(sum(wn * (dp$age - m_age)^2) / (nrow(dp) - 1))
  expect_equal(rad_ame(lo, "age"), slope * sd_w, tolerance = 1e-8)
  # A 0/1 predictor keeps its contrast of 0 and 1 under every type: in a
  # model without interaction, its AME is its coefficient.
  dp$smoke01 <- as.numeric(dp$smoke == "yes")
  fit01 <- lm(bwt ~ age + smoke01 + lwt, data = dp, weights = w)
  lo <- rad_long(fit01, ame_type = "sd", vcov = "CR2", cluster = ~id)
  expect_equal(
    rad_ame(lo, "smoke01"),
    unname(stats::coef(fit01)["smoke01"]),
    tolerance = 1e-8
  )

  # A polr with an offset, AME per SD: equal to the model refitted
  # without the rows of zero weight.
  skip_if_not_installed("MASS")
  dd <- d[d$w > 0, ]
  fz <- MASS::polr(
    ord ~ age + lwt + offset(0.01 * lwt),
    data = d,
    weights = w,
    Hess = TRUE
  )
  fd <- MASS::polr(
    ord ~ age + lwt + offset(0.01 * lwt),
    data = dd,
    weights = w,
    Hess = TRUE
  )
  a <- rad_ame_rows(fz, "sd")
  b <- rad_ame_rows(fd, "sd")
  expect_gt(nrow(a), 0L)
  expect_equal(a$estimate, b$estimate, tolerance = 1e-6)
  expect_equal(a$std.error, b$std.error, tolerance = 1e-6)
})

test_that("a logistf fit without its model frame keeps the data insight reads", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- rad_birthwt()
  fit <- logistf::logistf(low ~ age + lwt, data = d, model = FALSE)
  expect_null(.logistf_ame_rows(fit))
})

test_that("a coefficient the stored design does not name sends the reading to insight", {
  skip_on_cran()
  d <- rad_birthwt()
  fit <- lm(bwt ~ age + lwt, data = d)
  rows <- data.frame(
    term = c("age", "lwt"),
    parent_var = c("age", "lwt"),
    is_ref = FALSE,
    estimate = c(1, 2),
    std_error = c(0.5, 0.5),
    df = Inf,
    test_type = "z",
    p_value = NA_real_,
    ci_lower = NA_real_,
    ci_upper = NA_real_
  )
  # `other` is no column of model.matrix(fit): insight is asked, and the
  # rule by term holds for the coefficients it names.
  out <- .ame_rows_min_df(rows, fit, c(age = 10, lwt = 20, other = 5), 0.95)
  expect_equal(out$df, c(10, 20))
})
