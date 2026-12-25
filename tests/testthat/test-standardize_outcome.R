# When the outcome enters a standardized coefficient: the coefficients of a
# Gaussian or Student model with the identity link are on the scale of the
# outcome, and the beta of x is B x SD(X)/SD(Y). Under another family or
# another link they are on the scale of the link: B x SD(X). The two are a
# factor SD(Y) = 1.2 apart.

.so_data <- function() {
  set.seed(12)
  n <- 160
  d <- data.frame(
    g = factor(rep(1:16, each = 10)),
    x = stats::rnorm(n, 1, 1.7),
    f = factor(sample(c("a", "b"), n, TRUE))
  )
  re <- stats::rnorm(16, 0, 0.2)
  mu <- exp(0.6 + 0.2 * d$x + 0.3 * (d$f == "b") + re[d$g])
  d$y <- pmax(0.2, mu + stats::rnorm(n, 0, 0.8))
  d
}

test_that("the outcome is standardized for a linear model only", {
  skip_on_cran()
  scales <- function(family, link) {
    .std_scales_outcome(list(family = family, link = link))
  }
  expect_true(.std_scales_outcome(NULL))
  for (family in c("gaussian", "student", "t")) {
    expect_true(scales(family, "identity"))
    for (link in c("log", "inverse")) {
      expect_false(scales(family, link))
    }
  }
  # quasi() is the model of lm() when its variance is constant.
  expect_true(.std_scales_outcome(stats::quasi("identity", "constant")))
  expect_false(.std_scales_outcome(stats::quasi("identity", "mu")))
  expect_false(.std_scales_outcome(stats::quasi("log", "constant")))
  for (family in c("lognormal", "poisson", "binomial", "Gamma")) {
    expect_false(scales(family, "identity"))
  }
})

# One line per model: the fit, whether its beta divides by SD(Y), the
# response as the model sees it (y when not given), the methods it takes, the tolerance (a refit meets the algebraic value within
# the convergence of its optimizer).
.SO_ALGEBRAIC <- c("posthoc", "basic", "smart")
.SO_MODELS <- list(
  lm = list(
    fit = function(d) stats::lm(y ~ x + f, d),
    scaled = TRUE,
    methods = c("refit", .SO_ALGEBRAIC),
    tolerance = 1e-8
  ),
  lm_log_y = list(
    fit = function(d) stats::lm(log(y) ~ x + f, d),
    scaled = TRUE,
    outcome = function(d) log(d$y)
  ),
  glm_quasi = list(
    fit = function(d) stats::glm(y ~ x + f, stats::quasi(), d),
    scaled = TRUE,
    methods = c("refit", .SO_ALGEBRAIC),
    tolerance = 1e-8
  ),
  glm_quasi_mu = list(
    fit = function(d) {
      stats::glm(
        y ~ x + f,
        stats::quasi("identity", "mu"),
        transform(d, y = y + 5)
      )
    },
    scaled = FALSE,
    methods = c("refit", .SO_ALGEBRAIC),
    tolerance = 1e-5
  ),
  glm_log = list(
    fit = function(d) {
      stats::glm(
        y ~ x + f,
        stats::gaussian("log"),
        d,
        start = c(0.6, 0.2, 0.3)
      )
    },
    scaled = FALSE,
    methods = c("refit", .SO_ALGEBRAIC),
    tolerance = 1e-5
  ),
  lmer = list(
    fit = function(d) lme4::lmer(y ~ x + f + (1 | g), d),
    scaled = TRUE,
    pkgs = "lme4",
    methods = "refit",
    tolerance = 1e-4
  ),
  lme = list(
    fit = function(d) nlme::lme(y ~ x + f, random = ~ 1 | g, data = d),
    scaled = TRUE,
    pkgs = "nlme",
    methods = "refit",
    tolerance = 1e-4
  ),
  glmer_log = list(
    fit = function(d) {
      lme4::glmer(
        y ~ x + f + (1 | g),
        d,
        family = stats::gaussian("log"),
        start = list(fixef = c(0.6, 0.2, 0.3))
      )
    },
    scaled = FALSE,
    pkgs = "lme4",
    methods = "refit",
    tolerance = 1e-3
  ),
  glmmTMB = list(
    fit = function(d) glmmTMB::glmmTMB(y ~ x + f + (1 | g), d),
    scaled = TRUE,
    pkgs = "glmmTMB",
    methods = "refit",
    tolerance = 1e-4
  ),
  # The z-scored outcome is negative on half of the rows: no such refit
  # starts under a log link.
  glmmTMB_log = list(
    fit = function(d) {
      glmmTMB::glmmTMB(
        y ~ x + f + (1 | g),
        d,
        family = stats::gaussian("log")
      )
    },
    scaled = FALSE,
    pkgs = "glmmTMB",
    methods = "refit",
    tolerance = 1e-4
  ),
  glmmTMB_t = list(
    fit = function(d) {
      glmmTMB::glmmTMB(
        y ~ x + f + (1 | g),
        d,
        family = glmmTMB::t_family()
      )
    },
    scaled = TRUE,
    pkgs = "glmmTMB",
    methods = "refit",
    tolerance = 1e-3
  ),
  stan_glm = list(
    fit = function(d) {
      .stan_cached_fit("so_stan_id", .STAN_CACHE_PKGS_RSTANARM, function() {
        rstanarm::stan_glm(
          y ~ x + f,
          data = .so_data(),
          chains = 2,
          iter = 2000,
          refresh = 0,
          seed = 1
        )
      })
    },
    scaled = TRUE,
    pkgs = c("rstanarm", "posterior")
  ),
  stan_glm_log_y = list(
    fit = function(d) {
      .stan_cached_fit("so_stan_log_y", .STAN_CACHE_PKGS_RSTANARM, function() {
        rstanarm::stan_glm(
          log(y) ~ x + f,
          data = .so_data(),
          chains = 2,
          iter = 2000,
          refresh = 0,
          seed = 1
        )
      })
    },
    scaled = TRUE,
    outcome = function(d) log(d$y),
    pkgs = c("rstanarm", "posterior")
  ),
  stan_glm_log = list(
    fit = function(d) {
      .stan_cached_fit("so_stan_log", .STAN_CACHE_PKGS_RSTANARM, function() {
        rstanarm::stan_glm(
          y ~ x + f,
          data = .so_data(),
          family = stats::gaussian("log"),
          chains = 2,
          iter = 2000,
          refresh = 0,
          seed = 1
        )
      })
    },
    scaled = FALSE,
    pkgs = c("rstanarm", "posterior")
  ),
  brm_log_y = list(
    fit = function(d) {
      .stan_cached_fit("so_brm_log_y", .STAN_CACHE_PKGS_BRMS, function() {
        brms::brm(
          log(y) ~ x + f,
          data = .so_data(),
          chains = 2,
          iter = 2000,
          refresh = 0,
          seed = 1,
          backend = "rstan"
        )
      })
    },
    scaled = TRUE,
    outcome = function(d) log(d$y),
    pkgs = c("brms", "insight", "posterior")
  ),
  brm_log = list(
    fit = function(d) {
      .stan_cached_fit("so_brm_log", .STAN_CACHE_PKGS_BRMS, function() {
        brms::brm(
          y ~ x + f,
          data = .so_data(),
          family = stats::gaussian("log"),
          chains = 2,
          iter = 2000,
          refresh = 0,
          seed = 1,
          backend = "rstan"
        )
      })
    },
    scaled = FALSE,
    pkgs = c("brms", "insight", "posterior")
  ),
  brm_student = list(
    fit = function(d) {
      .stan_cached_fit("so_brm_student", .STAN_CACHE_PKGS_BRMS, function() {
        brms::brm(
          y ~ x + f,
          data = .so_data(),
          family = brms::student(),
          chains = 2,
          iter = 2000,
          refresh = 0,
          seed = 1,
          backend = "rstan"
        )
      })
    },
    scaled = TRUE,
    pkgs = c("brms", "insight", "posterior")
  ),
  brm_lognormal = list(
    fit = function(d) {
      .stan_cached_fit("so_brm_lognormal", .STAN_CACHE_PKGS_BRMS, function() {
        brms::brm(
          y ~ x + f,
          data = .so_data(),
          family = brms::lognormal(),
          chains = 2,
          iter = 2000,
          refresh = 0,
          seed = 1,
          backend = "rstan"
        )
      })
    },
    scaled = FALSE,
    pkgs = c("brms", "insight", "posterior")
  )
)

for (id in names(.SO_MODELS)) {
  test_that(paste0("beta is on the scale its note gives: ", id), {
    skip_on_cran()
    model <- .SO_MODELS[[id]]
    stan <- "posterior" %in% model$pkgs
    if (stan) {
      .skip_unless_local_stan()
    }
    for (pkg in model$pkgs) {
      skip_if_not_installed(pkg)
    }
    d <- .so_data()
    fit <- model$fit(d)
    outcome <- model$outcome %||% function(d) d$y
    sd_y <- if (model$scaled) stats::sd(outcome(d)) else 1
    for (method in model$methods %||% .SO_ALGEBRAIC) {
      tab <- table_regression(
        fit,
        standardized = method,
        show_columns = c("b", "beta"),
        show_fit_stats = "nobs"
      )
      long <- as.data.frame(table_regression(
        fit,
        standardized = method,
        show_columns = c("b", "beta"),
        show_fit_stats = "nobs",
        output = "long"
      ))
      ratio <- function(term) {
        est <- function(type) {
          long$estimate[long$estimate_type == type & long$term == term]
        }
        est("beta") / est("B")
      }
      sd_x <- stats::sd(d$x) * if (method == "smart") 2 else 1
      sd_f <- if (method == "basic") stats::sd(d$f == "b") else 1
      expect_equal(
        c(x = ratio("x"), fb = ratio("fb")),
        c(x = sd_x, fb = sd_f) / sd_y,
        tolerance = model$tolerance %||% 1e-8
      )
      expect_identical(
        grepl("outcome not standardized", attr(tab, "note"), fixed = TRUE),
        !model$scaled
      )
    }
  })
}

test_that("a Gaussian glm with the identity link has the betas of its lm", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  d <- .so_data()
  d$w <- rep(c(0.5, 1, 1.5, 2), 40)
  d$o <- d$x / 4 + as.integer(d$g) / 10
  # The coefficients table of a frame, the SE, the interval and the test
  # with it.
  betas <- function(fit, method, vcov) {
    fr <- as_regression_frame(
      fit,
      standardized = method,
      show_columns = c("b", "beta"),
      vcov = vcov
    )
    out <- fr$coefs[fr$coefs$estimate_type == "beta" & !fr$coefs$is_ref, ]
    expect_identical(out$term, c("(Intercept)", "x", "fb"))
    expect_true(all(is.finite(out$estimate[-1L])))
    list(
      extras = fr$info$extras$standardized_outcome,
      rows = out[c(
        "estimate",
        "std_error",
        "ci_lower",
        "ci_upper",
        "statistic",
        "df",
        "p_value"
      )]
    )
  }
  for (args in list(
    list(formula = y ~ x + f),
    list(formula = y ~ x + f, weights = d$w),
    list(formula = y ~ x + f, offset = d$o),
    list(formula = y ~ x + f, weights = d$w, offset = d$o)
  )) {
    args$data <- d
    lin <- do.call(stats::lm, args)
    for (family in list(stats::gaussian(), stats::quasi())) {
      gen <- do.call(stats::glm, c(args, list(family = family)))
      for (vcov in c("classical", "HC3")) {
        for (method in c("refit", .SO_ALGEBRAIC)) {
          got <- betas(gen, method, vcov)
          expect_true(got$extras)
          expect_equal(
            got$rows,
            betas(lin, method, vcov)$rows,
            tolerance = 1e-7,
            ignore_attr = TRUE
          )
        }
      }
    }
  }
  # A row of weight 0 is not an observation: the SD of the outcome is that
  # of the fit without it.
  d$w[1:20] <- 0
  expect_equal(
    .glm_sd_y(stats::glm(y ~ x + f, data = d, weights = w)),
    .glm_sd_y(stats::glm(y ~ x + f, data = d[-(1:20), ], weights = w)),
    tolerance = 1e-12
  )
  # A refit that cannot re-evaluate log(y) falls back to "posthoc", which
  # divides by the SD of log(y).
  gen <- stats::glm(log(y) ~ x + f, data = d)
  expect_warning(
    got <- betas(gen, "refit", "classical"),
    "algebraic scaling",
    class = "spicy_fallback"
  )
  expect_equal(
    got$rows$estimate[2L],
    stats::coef(gen)[["x"]] * stats::sd(d$x) / stats::sd(log(d$y)),
    tolerance = 1e-10
  )
})
