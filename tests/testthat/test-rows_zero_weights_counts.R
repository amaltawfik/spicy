# ---------------------------------------------------------------------------
# Rows of prior weight 0: counts and fit statistics.
#
# A row of weight 0 stays in the model frame without being an observation.
# For a class whose engine gives the same estimates with and without these
# rows, the table of the fit with zero weights is the table of the same
# model refitted without them (`d[d$w > 0, ]`): every number of the
# coefficient rows, every fit statistic, n and the groups. Where spicy
# cannot give that number, the statistic is left out with a warning, or
# the call is refused. Decision record:
# dev/decisions/2026-12-17-lignes-poids-nuls-effectifs.md.
#
# Each class weighted by an argument falls in one of three cases:
#   * "equal": the two tables are equal;
#   * "upstream": the fitting function refuses weights of 0;
#   * "spicy": spicy refuses the fit, with the class and text checked.
# A class whose engine counts the rows of weight 0 is refused by spicy;
# its cause, its sentinel on the engine alone and the configurations of
# the class that are tabulated are in test-rows_zero_weights_engine.R
# (dev/decisions/2026-12-18-lignes-poids-nuls-moteur.md).
# ---------------------------------------------------------------------------

# MASS::birthwt, 189 rows, sorted by cluster (geeglm), weights 1 to 3, 8
# rows of weight 0 and every row of cluster 40 at weight 0: 12 rows of
# weight 0, 177 observations, 39 clusters with an observation.
.zw_data <- function() {
  d <- MASS::birthwt
  d$smoke <- factor(d$smoke, labels = c("no", "yes"))
  d$race <- factor(d$race, labels = c("white", "black", "other"))
  d$id <- rep(1:40, length.out = nrow(d))
  d <- d[order(d$id), ]
  rownames(d) <- NULL
  d$w <- rep(c(1, 2, 3), length.out = nrow(d))
  d$w[c(4, 17, 50, 51, 120, 130, 150, 170)] <- 0
  d$w[d$id == 40] <- 0
  d$lwt10 <- d$lwt / 10
  d$prop <- pmin(pmax(d$bwt / 5000, 0.02), 0.98)
  d$ord <- cut(
    d$bwt,
    c(0, 2500, 3200, 6000),
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  d
}

.zw_drop <- function(d) {
  out <- d[d$w > 0, ]
  rownames(out) <- NULL
  out
}

# The frame and the long table of a fit. The warnings of the engine
# (singular fit, dispersion of a glm with zero weights) are muffled; those
# of spicy are recorded by class, so that the two fits can be held to the
# same ones.
.zw_tables <- function(fit, args) {
  spicy_cls <- character(0)
  out <- withCallingHandlers(
    list(
      frame = do.call(as_regression_frame, c(list(fit), args)),
      long = as.data.frame(table_regression(fit, output = "long"))
    ),
    warning = function(w) {
      if (inherits(w, "spicy_warning")) {
        cl <- setdiff(
          class(w),
          c("spicy_warning", "rlang_warning", "warning", "condition")
        )
        spicy_cls <<- c(spicy_cls, cl[1L])
      }
      invokeRestart("muffleWarning")
    }
  )
  c(out, list(warn_class = spicy_cls))
}

# Every number of two frames and of their long tables, the same note (its
# count of the rows removed for a missing value too) and the same warnings of
# spicy on both sides.
.zw_expect_same <- function(fZ, fD, tol, args = list()) {
  tz <- .zw_tables(fZ, args)
  td <- .zw_tables(fD, args)
  a <- tz$frame
  b <- td$frame
  ka <- paste(a$coefs$term, a$coefs$estimate_type, a$coefs$outcome_level)
  kb <- paste(b$coefs$term, b$coefs$estimate_type, b$coefs$outcome_level)
  expect_identical(ka, kb)
  num <- names(a$coefs)[vapply(a$coefs, is.numeric, logical(1))]
  for (col in num) {
    expect_equal(a$coefs[[col]], b$coefs[[col]], tolerance = tol, info = col)
  }
  fa <- unlist(a$info$fit_stats)
  fb <- unlist(b$info$fit_stats)
  keep <- intersect(names(fa), names(fb))
  keep <- keep[vapply(fb[keep], is.numeric, logical(1))]
  expect_equal(fa[keep], fb[keep], tolerance = tol)
  expect_identical(as.integer(a$info$n_obs), as.integer(b$info$n_obs))
  expect_identical(
    lapply(a$info$n_groups, as.integer),
    lapply(b$info$n_groups, as.integer)
  )
  la <- tz$long
  lb <- td$long
  expect_identical(dim(la), dim(lb))
  num <- names(la)[vapply(la, is.numeric, logical(1))]
  for (col in num) {
    expect_equal(la[[col]], lb[[col]], tolerance = tol, info = col)
  }
  expect_identical(attr(la, "note"), attr(lb, "note"))
  expect_identical(sort(tz$warn_class), sort(td$warn_class))
  invisible(list(a = a, b = b))
}

# The largest relative difference of the estimates of the two fits (the
# fixed effects of a mixed fit).
.zw_coef_gap <- function(fZ, fD) {
  cf <- function(f) {
    if (inherits(f, "merMod")) {
      lme4::fixef(f)
    } else if (inherits(f, "glmmTMB")) {
      glmmTMB::fixef(f)$cond
    } else {
      unlist(stats::coef(f))
    }
  }
  cz <- cf(fZ)
  cd <- cf(fD)
  max(abs(cz - cd) / pmax(abs(cd), 1e-8))
}

# The table of the sweep. `tol`: 1e-8, or the tolerance of the optimizer
# where the fit iterates (measured 2026-12-17, the gap of the two fits
# well below it).
.zw_cases <- list(
  # ---- equal ----------------------------------------------------------
  list(
    name = "lm",
    case = "equal",
    pkgs = "stats",
    fit = function(d) lm(bwt ~ age * smoke + lwt, data = d, weights = w)
  ),
  list(
    name = "glm binomial",
    case = "equal",
    pkgs = "stats",
    tol = 1e-7,
    fit = function(d) {
      glm(low ~ age * smoke + lwt, family = binomial, data = d, weights = w)
    }
  ),
  list(
    name = "glm Poisson",
    case = "equal",
    pkgs = "stats",
    tol = 1e-7,
    fit = function(d) {
      glm(ftv ~ age + smoke + lwt, family = poisson, data = d, weights = w)
    }
  ),
  list(
    name = "glm Gamma",
    case = "equal",
    pkgs = "stats",
    tol = 1e-7,
    fit = function(d) {
      glm(
        bwt ~ age + smoke + lwt,
        family = Gamma(link = "log"),
        data = d,
        weights = w
      )
    }
  ),
  # An rms Glm is the glm it also is: rms counts every row of the model
  # frame, and n and the BIC are read over the rows of positive weight.
  list(
    name = "Glm binomial",
    case = "equal",
    pkgs = "rms",
    tol = 1e-7,
    fit = function(d) {
      rms::Glm(
        low ~ age * smoke + lwt,
        family = binomial,
        data = d,
        weights = w
      )
    }
  ),
  list(
    name = "Glm Poisson",
    case = "equal",
    pkgs = "rms",
    tol = 1e-7,
    fit = function(d) {
      rms::Glm(ftv ~ age + smoke + lwt, family = poisson, data = d, weights = w)
    }
  ),
  list(
    name = "Glm Gamma",
    case = "equal",
    pkgs = "rms",
    tol = 1e-7,
    fit = function(d) {
      rms::Glm(
        bwt ~ age + smoke + lwt,
        family = Gamma(link = "log"),
        data = d,
        weights = w
      )
    }
  ),
  list(
    name = "negbin",
    case = "equal",
    pkgs = "MASS",
    tol = 1e-6,
    fit = function(d) {
      MASS::glm.nb(ftv ~ age + smoke + lwt, data = d, weights = w)
    }
  ),
  list(
    name = "brglmFit",
    case = "equal",
    pkgs = "brglm2",
    tol = 1e-6,
    fit = function(d) {
      glm(
        low ~ age + smoke + lwt,
        family = binomial,
        data = d,
        weights = w,
        method = brglm2::brglmFit
      )
    }
  ),
  list(
    name = "logistf",
    case = "equal",
    pkgs = "logistf",
    tol = 1e-6,
    fit = function(d) {
      logistf::logistf(low ~ age + smoke + lwt, data = d, weights = w)
    }
  ),
  list(
    name = "rlm, wt.method = \"case\"",
    case = "equal",
    pkgs = "MASS",
    tol = 1e-6,
    fit = function(d) {
      MASS::rlm(
        bwt ~ age + smoke + lwt,
        data = d,
        weights = w,
        wt.method = "case"
      )
    }
  ),
  list(
    name = "lmrob",
    case = "equal",
    pkgs = "robustbase",
    tol = 1e-6,
    fit = function(d) {
      set.seed(1)
      robustbase::lmrob(bwt ~ age + smoke + lwt, data = d, weights = w)
    }
  ),
  list(
    name = "nls",
    case = "equal",
    pkgs = "stats",
    tol = 1e-6,
    fit = function(d) {
      nls(
        bwt ~ a + b * lwt10,
        data = d,
        weights = w,
        start = list(a = 2000, b = 50)
      )
    }
  ),
  list(
    name = "betareg",
    case = "equal",
    pkgs = "betareg",
    tol = 1e-6,
    fit = function(d) {
      betareg::betareg(prop ~ age + smoke + lwt10, data = d, weights = w)
    }
  ),
  list(
    name = "ivreg (AER)",
    case = "equal",
    pkgs = "AER",
    fit = function(d) {
      AER::ivreg(
        bwt ~ lwt + smoke * age | ht + ui + smoke * age,
        data = d,
        weights = w
      )
    }
  ),
  list(
    name = "lm_robust",
    case = "equal",
    pkgs = "estimatr",
    fit = function(d) {
      estimatr::lm_robust(
        bwt ~ age * smoke + lwt,
        data = d,
        weights = w,
        se_type = "HC2"
      )
    }
  ),
  list(
    name = "iv_robust",
    case = "equal",
    pkgs = "estimatr",
    fit = function(d) {
      estimatr::iv_robust(
        bwt ~ lwt + age | ht + ui + age,
        data = d,
        weights = w,
        se_type = "HC2"
      )
    }
  ),
  list(
    name = "feols",
    case = "equal",
    pkgs = "fixest",
    fit = function(d) {
      fixest::feols(bwt ~ age + smoke + lwt | race, data = d, weights = ~w)
    }
  ),
  list(
    name = "feglm",
    case = "equal",
    pkgs = "fixest",
    tol = 1e-6,
    fit = function(d) {
      fixest::feglm(
        low ~ age + smoke + lwt | race,
        family = binomial,
        data = d,
        weights = ~w
      )
    }
  ),
  list(
    name = "fepois",
    case = "equal",
    pkgs = "fixest",
    tol = 1e-6,
    fit = function(d) {
      fixest::fepois(ftv ~ age + smoke + lwt | race, data = d, weights = ~w)
    }
  ),
  list(
    name = "glmer binomial",
    case = "equal",
    pkgs = "lme4",
    tol = 1e-5,
    fit = function(d) {
      lme4::glmer(
        low ~ age + smoke + lwt10 + (1 | id),
        family = binomial,
        data = d,
        weights = w
      )
    }
  ),
  list(
    name = "glmer Poisson",
    case = "equal",
    pkgs = "lme4",
    tol = 1e-5,
    fit = function(d) {
      lme4::glmer(
        ftv ~ age + lwt10 + (1 | id),
        family = poisson,
        data = d,
        weights = w
      )
    }
  ),
  list(
    name = "glmmTMB gaussian",
    case = "equal",
    pkgs = "glmmTMB",
    tol = 1e-5,
    fit = function(d) {
      glmmTMB::glmmTMB(bwt ~ age + lwt10 + (1 | race), data = d, weights = w)
    }
  ),
  list(
    name = "glmmTMB Poisson",
    case = "equal",
    pkgs = "glmmTMB",
    tol = 1e-5,
    fit = function(d) {
      glmmTMB::glmmTMB(
        ftv ~ age + lwt10 + (1 | id),
        family = poisson,
        data = d,
        weights = w
      )
    }
  ),
  list(
    name = "glmmTMB binomial",
    case = "equal",
    pkgs = "glmmTMB",
    tol = 1e-5,
    fit = function(d) {
      glmmTMB::glmmTMB(
        low ~ age + lwt10 + (1 | race),
        family = binomial,
        data = d,
        weights = w
      )
    }
  ),
  list(
    name = "geeglm binomial, independence",
    case = "equal",
    pkgs = "geepack",
    tol = 1e-6,
    args = list(show_fit_stats = c("qic", "qicu")),
    fit = function(d) {
      geepack::geeglm(
        low ~ age + smoke + lwt,
        id = id,
        family = binomial,
        data = d,
        weights = w
      )
    }
  ),
  list(
    name = "geeglm Poisson, independence",
    case = "equal",
    pkgs = "geepack",
    tol = 1e-6,
    args = list(show_fit_stats = c("qic", "qicu")),
    fit = function(d) {
      geepack::geeglm(
        ftv ~ age + smoke + lwt,
        id = id,
        family = poisson,
        data = d,
        weights = w
      )
    }
  ),
  list(
    name = "geeglm gaussian, independence",
    case = "equal",
    pkgs = "geepack",
    tol = 1e-6,
    args = list(show_fit_stats = c("qic", "qicu")),
    fit = function(d) {
      geepack::geeglm(bwt ~ age + smoke + lwt, id = id, data = d, weights = w)
    }
  ),
  list(
    name = "clmm",
    case = "equal",
    pkgs = "ordinal",
    tol = 1e-4,
    fit = function(d) {
      ordinal::clmm(ord ~ age + smoke + lwt10 + (1 | id), data = d, weights = w)
    }
  ),
  list(
    name = "polr",
    case = "equal",
    pkgs = "MASS",
    tol = 1e-5,
    fit = function(d) {
      MASS::polr(ord ~ age + smoke + lwt10, data = d, weights = w, Hess = TRUE)
    }
  ),
  list(
    name = "clm",
    case = "equal",
    pkgs = "ordinal",
    tol = 1e-6,
    fit = function(d) {
      ordinal::clm(ord ~ age + smoke + lwt10, data = d, weights = w)
    }
  ),
  list(
    name = "multinom",
    case = "equal",
    pkgs = "nnet",
    tol = 1e-4,
    fit = function(d) {
      nnet::multinom(race ~ age + lwt10, data = d, weights = w, trace = FALSE)
    }
  ),
  list(
    name = "zeroinfl Poisson",
    case = "equal",
    pkgs = "pscl",
    tol = 1e-5,
    fit = function(d) {
      pscl::zeroinfl(ftv ~ age + lwt10 | age, data = d, weights = w)
    }
  ),
  list(
    name = "hurdle Poisson",
    case = "equal",
    pkgs = "pscl",
    tol = 1e-5,
    fit = function(d) {
      pscl::hurdle(ftv ~ age + lwt10 | age, data = d, weights = w)
    }
  ),
  # By maximum likelihood the estimates are those of the fit without
  # these rows (3e-13 apart under a tight tolerance), and the frame takes
  # n, N1, the df and the BIC on the rows of positive weight. One
  # tolerance holds every column here: that of the inference of two fits
  # of an optimizer (1e-3); the coefficients are held to 1e-6 in
  # test-rows_zero_weights_engine.R.
  list(
    name = "selection, maximum likelihood",
    case = "equal",
    pkgs = "sampleSelection",
    tol = 1e-3,
    fit = function(d) {
      sampleSelection::selection(
        I(smoke == "yes") ~ age + lwt + race,
        bwt ~ age + lwt + ht,
        data = d,
        weights = d$w,
        reltol = 1e-14
      )
    }
  ),
  # An outcome with overdispersion: without it theta has no maximum, and the
  # fit stops where the rounding of the platform says.
  list(
    name = "hurdle negative binomial",
    case = "equal",
    pkgs = "pscl",
    tol = 1e-5,
    fit = function(d) {
      pscl::hurdle(
        I(ftv * (1 + ftv)) ~ age + lwt10 | age,
        dist = "negbin",
        data = d,
        weights = w
      )
    }
  ),
  # ---- refused by the fitting function --------------------------------
  list(
    name = "glmrob",
    case = "upstream",
    pkgs = "robustbase",
    fit = function(d) {
      robustbase::glmrob(
        low ~ age + lwt,
        family = binomial,
        data = d,
        weights = w
      )
    }
  ),
  list(
    name = "tobit",
    case = "upstream",
    pkgs = "AER",
    fit = function(d) {
      AER::tobit(bwt ~ age + lwt, left = 1000, data = d, weights = w)
    }
  ),
  list(
    name = "coxph",
    case = "upstream",
    pkgs = "survival",
    fit = function(d) {
      survival::coxph(survival::Surv(bwt, low) ~ age, data = d, weights = w)
    }
  ),
  list(
    name = "survreg",
    case = "upstream",
    pkgs = "survival",
    fit = function(d) {
      survival::survreg(survival::Surv(bwt, low) ~ age, data = d, weights = w)
    }
  ),
  list(
    name = "cph",
    case = "upstream",
    pkgs = "rms",
    fit = function(d) {
      rms::cph(survival::Surv(bwt, low) ~ age, data = d, weights = w)
    }
  ),
  list(
    name = "flexsurvreg",
    case = "upstream",
    pkgs = "flexsurv",
    fit = function(d) {
      flexsurv::flexsurvreg(
        survival::Surv(bwt, low) ~ age,
        dist = "weibull",
        data = d,
        weights = w
      )
    }
  ),
  list(
    name = "mmrm",
    case = "upstream",
    pkgs = "mmrm",
    fit = function(d) {
      fe <- mmrm::fev_data
      fe$w <- rep(c(1, 2, 3), length.out = nrow(fe))
      fe$w[c(3, 10)] <- 0
      mmrm::mmrm(FEV1 ~ ARMCD + us(AVISIT | USUBJID), data = fe, weights = fe$w)
    }
  ),
  # ---- refused by spicy -----------------------------------------------
  list(
    name = "rq",
    case = "spicy",
    pkgs = "quantreg",
    class = "spicy_unsupported",
    msg = "An `rq` fit with zero weights is not supported",
    fit = function(d) {
      quantreg::rq(bwt ~ age + smoke + lwt, data = d, weights = w)
    }
  ),
  list(
    name = "ols",
    case = "spicy",
    pkgs = "rms",
    class = "spicy_unsupported",
    msg = "An `ols` fit with zero weights is not supported",
    fit = function(d) rms::ols(bwt ~ age + smoke + lwt, data = d, weights = w)
  ),
  list(
    name = "lrm",
    case = "spicy",
    pkgs = "rms",
    class = "spicy_unsupported",
    msg = "An `lrm` fit with zero weights is not supported",
    fit = function(d) rms::lrm(low ~ age + smoke + lwt, data = d, weights = w)
  ),
  list(
    name = "lrm, ordinal",
    case = "spicy",
    pkgs = "rms",
    class = "spicy_unsupported",
    msg = "An `lrm` fit with zero weights is not supported",
    fit = function(d) rms::lrm(ord ~ age + smoke + lwt, data = d, weights = w)
  ),
  # The engine counts the rows of weight 0
  # (test-rows_zero_weights_engine.R): lme4 does not treat a weight of 0
  # as an absent row.
  list(
    name = "lmer",
    case = "spicy",
    pkgs = "lme4",
    class = "spicy_unsupported",
    msg = "An `lmerMod` fit with zero weights is not supported",
    fit = function(d) {
      lme4::lmer(bwt ~ age + lwt10 + (1 | id), data = d, weights = w)
    }
  ),
  # The basis of a smooth term and the residual df take every row.
  list(
    name = "gam",
    case = "spicy",
    pkgs = "mgcv",
    class = "spicy_unsupported",
    msg = "A `gam` fit with zero weights is not supported",
    fit = function(d) mgcv::gam(bwt ~ s(age) + lwt, data = d, weights = w)
  ),
  # Inverse-variance weights leave rows of zeros whose residual enters
  # the scale.
  list(
    name = "rlm, wt.method = \"inv.var\"",
    case = "spicy",
    pkgs = "MASS",
    class = "spicy_unsupported",
    msg = "An `rlm` fit with zero weights is not supported",
    fit = function(d) MASS::rlm(bwt ~ age + smoke + lwt, data = d, weights = w)
  ),
  # The working correlation of a cluster is inverted over all its rows.
  list(
    name = "geeglm, exchangeable",
    case = "spicy",
    pkgs = "geepack",
    class = "spicy_unsupported",
    msg = "A `geeglm` fit with zero weights is not supported",
    fit = function(d) {
      geepack::geeglm(
        low ~ age + smoke + lwt,
        id = id,
        family = binomial,
        corstr = "exchangeable",
        data = d,
        weights = w
      )
    }
  ),
  # In two steps the estimates count the rows of weight 0.
  list(
    name = "selection, two steps",
    case = "spicy",
    pkgs = "sampleSelection",
    class = "spicy_unsupported",
    msg = "A two-step `selection` fit with zero weights is not supported",
    fit = function(d) {
      sampleSelection::selection(
        I(smoke == "yes") ~ age + lwt + race,
        bwt ~ age + lwt + ht,
        data = d,
        weights = d$w,
        method = "2step"
      )
    }
  ),
  # The gradient of theta sums its term without the weights: refused
  # under any weights other than 1.
  list(
    name = "zeroinfl negative binomial",
    case = "spicy",
    pkgs = "pscl",
    class = "spicy_unsupported",
    msg = "A weighted negative binomial `zeroinfl` fit is not supported",
    fit = function(d) {
      pscl::zeroinfl(
        ftv ~ age + lwt10 | age,
        dist = "negbin",
        data = d,
        weights = w
      )
    }
  ),
  # plm counts the rows of weight 0 in its n and its residual df.
  list(
    name = "plm",
    case = "spicy",
    pkgs = "plm",
    class = "spicy_unsupported",
    msg = "A weighted `plm` fit with zero weights is not supported",
    fit = function(d) {
      plm::plm(
        bwt ~ age + lwt,
        data = d,
        index = "id",
        model = "pooling",
        weights = w
      )
    }
  )
)

for (.zw_case in .zw_cases) {
  local({
    cs <- .zw_case
    test_that(sprintf("zero weights, %s: %s", cs$case, cs$name), {
      skip_on_cran()
      skip_if_not_installed(cs$pkgs)
      d <- .zw_data()
      if (identical(cs$case, "upstream")) {
        expect_error(suppressWarnings(cs$fit(d)))
        return(invisible())
      }
      fZ <- suppressWarnings(cs$fit(d))
      if (identical(cs$case, "spicy")) {
        expect_error(
          as_regression_frame(fZ),
          regexp = cs$msg,
          fixed = TRUE,
          class = cs$class
        )
        expect_error(
          table_regression(fZ),
          regexp = cs$msg,
          fixed = TRUE,
          class = cs$class
        )
        return(invisible())
      }
      fD <- suppressWarnings(cs$fit(.zw_drop(d)))
      expect_lt(.zw_coef_gap(fZ, fD), cs$tol %||% 1e-8)
      .zw_expect_same(
        fZ,
        fD,
        tol = cs$tol %||% 1e-8,
        args = cs$args %||% list()
      )
    })
  })
}

# ---- Values computed apart -------------------------------------------------

test_that("zero weights: RMSE and BIC of lm and glm on the rows of positive weight", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .zw_data()
  dD <- .zw_drop(d)
  fit <- lm(bwt ~ age * smoke + lwt, data = d, weights = w)
  ref <- lm(bwt ~ age * smoke + lwt, data = dD, weights = w)
  fs <- as_regression_frame(fit)$info$fit_stats
  # Over the 177 rows of positive weight, weighted (decision of
  # 2026-12-18): sqrt(sum(w e^2) / sum(w)). The residuals of the 189 rows
  # over nobs() gave 717.3 before the zero-weight fix.
  expect_equal(
    fs$rmse,
    sqrt(sum(dD$w * stats::residuals(ref)^2) / sum(dD$w)),
    tolerance = 1e-10
  )
  g <- glm(low ~ age * smoke + lwt, family = binomial, data = d, weights = w)
  fs <- as_regression_frame(g)$info$fit_stats
  # stats::BIC() takes the "nobs" attribute of logLik.glm(): 189 up to
  # R 4.6, the rows of weight 0 counted, and 177 in R-devel (seen on the
  # runner of 2026-12-18). The table takes 177 under both.
  ll <- stats::logLik(g)
  expect_equal(fs$bic, -2 * as.numeric(ll) + 5 * log(177), tolerance = 1e-10)
  if (isTRUE(all.equal(attr(ll, "nobs"), 177))) {
    expect_equal(stats::BIC(g), fs$bic, tolerance = 1e-10)
  } else {
    expect_gt(abs(stats::BIC(g) - fs$bic), 0.1)
  }
  # The AICc and the BIC of the row take the same n.
  expect_equal(
    fs$AICc,
    stats::AIC(g) + 2 * 5 * 6 / (177 - 5 - 1),
    tolerance = 1e-10
  )
  # negbin: MASS:::logLik.negbin counts the rows too.
  nb <- MASS::glm.nb(ftv ~ age + smoke + lwt, data = d, weights = w)
  ll <- stats::logLik(nb)
  expect_equal(
    as_regression_frame(nb)$info$fit_stats$bic,
    -2 * as.numeric(ll) + attr(ll, "df") * log(177),
    tolerance = 1e-10
  )
})

test_that("without a weight of 0 the BIC is stats::BIC()'s, to the bit", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .zw_data()
  d$w[d$w == 0] <- 1
  g <- glm(low ~ age * smoke + lwt, family = binomial, data = d, weights = w)
  # The same call: .bic_on_n() returns stats::BIC(fit) itself.
  expect_identical(as_regression_frame(g)$info$fit_stats$bic, stats::BIC(g))
  g0 <- glm(low ~ age * smoke + lwt, family = binomial, data = d)
  expect_identical(as_regression_frame(g0)$info$fit_stats$bic, stats::BIC(g0))
  m <- suppressMessages(lme4::glmer(
    low ~ age + smoke + lwt10 + (1 | id),
    family = binomial,
    data = d,
    weights = w
  ))
  expect_identical(
    suppressWarnings(as_regression_frame(m))$info$fit_stats$bic,
    stats::BIC(m)
  )
})

test_that("zero weights: n, groups and BIC of glmer and glmmTMB", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  d <- .zw_data()
  m <- suppressMessages(lme4::glmer(
    low ~ age + smoke + lwt10 + (1 | id),
    family = binomial,
    data = d,
    weights = w
  ))
  # lme4: nobs() = nrow(frame) = 189, ngrps() = 40 levels.
  expect_identical(stats::nobs(m), 189L)
  expect_equal(unname(lme4::ngrps(m)), 40)
  info <- suppressWarnings(as_regression_frame(m))$info
  expect_identical(info$n_obs, 177L)
  expect_identical(info$fit_stats$nobs, 177L)
  expect_identical(info$n_groups, c(id = 39L))
  ll <- stats::logLik(m)
  expect_equal(
    info$fit_stats$bic,
    -2 * as.numeric(ll) + attr(ll, "df") * log(177),
    tolerance = 1e-10
  )
  t <- glmmTMB::glmmTMB(
    ftv ~ age + lwt10 + (1 | id),
    family = poisson,
    data = d,
    weights = w
  )
  expect_identical(stats::nobs(t), 189L)
  info <- suppressWarnings(as_regression_frame(t))$info
  expect_identical(info$n_obs, 177L)
  expect_identical(info$n_groups, c(id = 39L))
  ll <- stats::logLik(t)
  expect_equal(
    info$fit_stats$bic,
    -2 * as.numeric(ll) + attr(ll, "df") * log(177),
    tolerance = 1e-10
  )
})

test_that("zero weights: the Nakagawa R2 of a binomial glmer", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .zw_data()
  # Binomial: the trials weight the variance, the rows of weight 0 have
  # no part in it; the R2 is that of the fit without them.
  b <- suppressMessages(lme4::glmer(
    low ~ age + lwt10 + (1 | race),
    family = binomial,
    data = d,
    weights = w
  ))
  bD <- suppressMessages(lme4::glmer(
    low ~ age + lwt10 + (1 | race),
    family = binomial,
    data = .zw_drop(d),
    weights = w
  ))
  expect_equal(
    unlist(.nakagawa_r2(b, .positive_weight_rows(stats::weights(b)))),
    unlist(.nakagawa_r2(bD)),
    tolerance = 1e-6
  )
})

test_that("zero weights: n of multinom and logistf", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("logistf")
  d <- .zw_data()
  m <- nnet::multinom(race ~ age + lwt10, data = d, weights = w, trace = FALSE)
  expect_identical(nrow(m$fitted.values), 189L)
  expect_identical(as_regression_frame(m)$info$fit_stats$nobs, 177L)
  l <- logistf::logistf(low ~ age + smoke + lwt, data = d, weights = w)
  expect_length(l$linear.predictors, 189L)
  info <- as_regression_frame(l)$info
  expect_identical(info$n_obs, 177L)
  expect_identical(info$fit_stats$nobs, 177L)
})

test_that("zero weights: adjusted R2 of ivreg on nobs()", {
  skip_on_cran()
  skip_if_not_installed("AER")
  d <- .zw_data()
  f <- function(x) {
    AER::ivreg(
      bwt ~ lwt + smoke * age | ht + ui + smoke * age,
      data = x,
      weights = w
    )
  }
  fit <- f(d)
  sm <- summary(fit)
  # AER takes n = NROW(residuals) = 189; nobs() and df.residual leave the
  # rows of weight 0 out (177 and 172).
  expect_identical(stats::nobs(fit), 177L)
  expect_identical(fit$df.residual, 172L)
  adj <- 1 - (1 - sm$r.squared) * (177 - 1) / 172
  got <- as_regression_frame(fit)$info$fit_stats$adj_r_squared
  expect_equal(got, adj, tolerance = 1e-12)
  expect_equal(got, summary(f(.zw_drop(d)))$adj.r.squared, tolerance = 1e-10)
  expect_gt(abs(got - sm$adj.r.squared), 0.01)
})

test_that("zero weights: n and BIC of an rms Glm on the rows of positive weight", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- .zw_data()
  f <- rms::Glm(
    ftv ~ age + smoke + lwt,
    family = poisson,
    data = d,
    weights = w
  )
  # rms keeps every row of the model frame, the 12 of weight 0 included.
  expect_identical(length(f$residuals), 189L)
  fr <- as_regression_frame(f)
  expect_identical(as.integer(fr$info$n_obs), 177L)
  expect_identical(as.integer(fr$info$fit_stats$nobs), 177L)
  # -2 logLik + 4 log(177), from glm() on the 177 rows of positive weight
  # (stats alone, 2026-12-17); with log(189) the value is 874.5074426653.
  expect_equal(fr$info$fit_stats$bic, 874.2450535354, tolerance = 1e-10)
  # Without a weight of 0 the BIC is that of the glm twin, to the bit.
  d1 <- d
  d1$w[d1$w == 0] <- 1
  f1 <- rms::Glm(
    ftv ~ age + smoke + lwt,
    family = poisson,
    data = d1,
    weights = w
  )
  g1 <- glm(ftv ~ age + smoke + lwt, family = poisson, data = d1, weights = w)
  expect_identical(as_regression_frame(f1)$info$fit_stats$bic, stats::BIC(g1))
  expect_identical(as.integer(as_regression_frame(f1)$info$n_obs), 189L)
})

test_that("zero weights: rq and ols refused, the estimates being those without the rows", {
  skip_on_cran()
  skip_if_not_installed("quantreg")
  skip_if_not_installed("rms")
  d <- .zw_data()
  dD <- .zw_drop(d)
  # The estimates do not change (method "br", the default, and "fn").
  for (m in c("br", "fn")) {
    a <- quantreg::rq(bwt ~ age + lwt, data = d, weights = w, method = m)
    b <- quantreg::rq(bwt ~ age + lwt, data = dD, weights = w, method = m)
    expect_equal(stats::coef(a), stats::coef(b), tolerance = 1e-8)
  }
  expect_error(
    as_regression_frame(a),
    "12 row(s) have a prior weight of 0, and the standard errors, the residual df, n and the AIC of the fit count them",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression(a),
    "Drop the rows of weight 0 from the data and refit: the estimates are the same.",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
  # Without a weight of 0, rq is tabulated.
  d1 <- d
  d1$w[d1$w == 0] <- 1
  expect_s3_class(
    as_regression_frame(quantreg::rq(bwt ~ age + lwt, data = d1, weights = w)),
    "spicy_regression_frame"
  )
  o <- rms::ols(bwt ~ age + lwt, data = d, weights = w)
  expect_equal(
    stats::coef(o),
    stats::coef(rms::ols(bwt ~ age + lwt, data = dD, weights = w)),
    tolerance = 1e-10
  )
  expect_error(
    as_regression_frame(o),
    "and n, the statistics of the model and the robust variance of the fit count them",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
  # Without a weight of 0, ols is tabulated.
  expect_s3_class(
    as_regression_frame(rms::ols(bwt ~ age + lwt, data = d1, weights = w)),
    "spicy_regression_frame"
  )
})

# ---- QIC of a GEE ------------------------------------------------------------

.zw_qic <- function(fit) {
  fs <- as_regression_frame(
    fit,
    show_fit_stats = c("qic", "qicu")
  )$info$fit_stats
  c(qic = fs$qic, qicu = fs$qicu)
}

test_that("QIC without weights: geepack's value for gaussian, binomial and Poisson", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  d <- .zw_data()
  fits <- list(
    geepack::geeglm(bwt ~ age + smoke + lwt, id = id, data = d),
    geepack::geeglm(
      low ~ age + smoke + lwt,
      id = id,
      family = binomial,
      data = d
    ),
    geepack::geeglm(
      ftv ~ age + smoke + lwt,
      id = id,
      family = poisson,
      data = d
    )
  )
  for (f in fits) {
    up <- geepack::QIC(f)
    expect_equal(
      .zw_qic(f),
      c(qic = up[["QIC"]], qicu = up[["QICu"]]),
      tolerance = 1e-12
    )
  }
})

test_that("QIC with integer weights: that of the same fit on the expanded rows", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  d <- .zw_drop(.zw_data())
  ex <- d[rep(seq_len(nrow(d)), d$w), ]
  ex <- ex[order(ex$id), ]
  ex$w <- 1
  forms <- list(
    gaussian = list(bwt ~ age + smoke + lwt, gaussian()),
    binomial = list(low ~ age + smoke + lwt, binomial()),
    poisson = list(ftv ~ age + smoke + lwt, poisson())
  )
  for (nm in names(forms)) {
    fw <- geepack::geeglm(
      forms[[nm]][[1]],
      id = id,
      family = forms[[nm]][[2]],
      data = d,
      weights = w
    )
    fe <- geepack::geeglm(
      forms[[nm]][[1]],
      id = id,
      family = forms[[nm]][[2]],
      data = ex
    )
    expect_equal(stats::coef(fw), stats::coef(fe), tolerance = 1e-8)
    expect_equal(.zw_qic(fw), .zw_qic(fe), tolerance = 1e-8, info = nm)
    # geepack's own value leaves the weights out of the quasi-likelihood
    # (Poisson: 370.9 weighted against 714.5 expanded, 2026-12-17).
    expect_gt(abs(geepack::QIC(fw)[["QIC"]] - geepack::QIC(fe)[["QIC"]]), 1)
  }
})

test_that("QIC of a Gamma GEE: the quasi-likelihood -y/mu - log(mu)", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  d <- .zw_data()
  f <- geepack::geeglm(
    bwt ~ age + smoke + lwt,
    id = id,
    family = Gamma(link = "log"),
    data = d
  )
  up <- geepack::QIC(f)
  mu <- stats::fitted(f)
  y <- f$y
  # McCullagh and Nelder (1989), table 9.1: V(mu) = mu^2 gives
  # Q = -y/mu - log(mu). geepack writes -y/(mu - log(mu)): its QIC is 384.1
  # on this fit (unweighted MASS::birthwt), the quasi-likelihood 3402.
  q <- sum(-y / mu - log(mu))
  expect_equal(
    .zw_qic(f),
    c(qic = -2 * (q - up[["CIC"]]), qicu = -2 * (q - up[["params"]])),
    tolerance = 1e-12
  )
  expect_gt(abs(.zw_qic(f)[["qic"]] - up[["QIC"]]), 1000)
})

test_that("QIC of a GEE family without its quasi-likelihood: left out, with the cause", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  d <- .zw_data()
  # geese() fits the gaussian, binomial, Poisson and Gamma variances only
  # (geepack 1.3.13 refuses inverse.gaussian, "variance invalid"): the
  # family of a fitted object is renamed to reach the guard, which holds
  # for a later version that fits more.
  f <- geepack::geeglm(bwt ~ age + smoke + lwt, id = id, data = d)
  f$family$family <- "inverse.gaussian"
  expect_warning(
    q <- .geeglm_qic(f, environment()),
    "The quasi-likelihood of the `inverse.gaussian` family is not implemented.",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_null(q)
  # geepack::QIC() refits the call where the data cannot be found: no
  # QIC, as before.
  f$family$family <- "gaussian"
  expect_null(.geeglm_qic(f, new.env(parent = baseenv())))
})

test_that("GEE with zero weights: clusters counted on the rows of positive weight", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  d <- .zw_data()
  f <- geepack::geeglm(
    low ~ age + lwt,
    id = id,
    family = binomial,
    data = d,
    weights = w
  )
  expect_length(f$geese$clusz, 40L)
  info <- as_regression_frame(f)$info
  expect_identical(unname(info$n_groups), 39L)
  expect_identical(info$fit_stats$max_cluster_size, 5L)
  expect_identical(info$n_obs, 177L)
})

test_that("GEE with zero weights: `df = \"clusters\"` takes the clusters of the table", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  d <- .zw_data()
  gee <- function(d) {
    geepack::geeglm(
      low ~ age + smoke + lwt,
      id = id,
      family = binomial,
      data = d,
      weights = w
    )
  }
  long <- function(f) {
    as.data.frame(table_regression(f, df = "clusters", output = "long"))
  }
  p_lwt <- function(l) l$p.value[l$estimate_type == "B" & l$term == "lwt"]
  # The p-value of lwt on t(df), from the coefficients geepack prints.
  by_hand <- function(f, df) {
    cf <- summary(f)$coefficients
    2 * stats::pt(-abs(cf["lwt", 1L] / cf["lwt", 2L]), df)
  }
  fz <- gee(d)
  lz <- long(fz)
  ld <- long(gee(.zw_drop(d)))
  num <- names(lz)[vapply(lz, is.numeric, logical(1))]
  for (col in num) {
    expect_equal(lz[[col]], ld[[col]], tolerance = 1e-6, info = col)
  }
  # 39 clusters with an observation: t(38). geepack keeps the 40 clusters
  # of the data, and t(39) gave 0.007255744.
  expect_length(fz$geese$clusz, 40L)
  expect_equal(p_lwt(lz), by_hand(fz, 38), tolerance = 1e-10)
  expect_equal(p_lwt(lz), 0.007332957175, tolerance = 1e-8)
  # Ids that are not sorted: geepack takes each run of ids for a cluster,
  # the table shows these clusters and the law follows them.
  du <- .zw_drop(d)
  du <- du[order(du$age, du$lwt), ]
  fu <- gee(du)
  runs <- length(fu$geese$clusz)
  expect_gt(runs, 39L)
  expect_identical(unname(as_regression_frame(fu)$info$n_groups), runs)
  expect_equal(p_lwt(long(fu)), by_hand(fu, runs - 1), tolerance = 1e-10)
})
