# ---------------------------------------------------------------------------
# The random effects of the zero-inflation and of the dispersion of a glmmTMB
# fit: a block for each part, named after that of its coefficients.
# ---------------------------------------------------------------------------

# The covariance parameters of a part, each the log of a standard deviation,
# their SE in the fit and their Wald interval, on the scale of the table.
.rp_own <- function(fit, part, V = fit$sdr$cov.fixed) {
  par <- c(cond = "theta", zi = "thetazi", disp = "thetadisp")[[part]]
  own <- names(fit$fit$par) == par
  sd <- unname(exp(fit$fit$par[own]))
  se <- unname(sqrt(diag(V))[own])
  z <- stats::qnorm(0.975)
  cbind(sd, sd * se, sd * exp(-z * se), sd * exp(z * se), deparse.level = 0)
}

# The rows of the random effects of a table and their values.
.rp_rows <- function(...) {
  rows <- as.data.frame(table_regression(..., output = "long"))
  rows[rows$estimate_type == "vc", ]
}
.rp_values <- function(rows) {
  unname(as.matrix(rows[c("estimate", "std.error", "conf.low", "conf.high")]))
}
.rp_labels <- function(...) {
  gsub("\u00A0", " ", trimws(table_regression(...)$Variable), fixed = TRUE)
}
.rp_loglik <- function(fit) as.numeric(stats::logLik(fit))

.rp_salamanders <- function(formula, ziformula) {
  skip_if_not_installed("glmmTMB")
  glmmTMB::glmmTMB(
    formula,
    ziformula = ziformula,
    family = stats::poisson,
    data = glmmTMB::Salamanders
  )
}

test_that("the random effects of the zero-inflation have their block", {
  skip_on_cran()
  both <- .rp_salamanders(count ~ mined + (1 | site), ~ mined + (1 | site))
  rows <- .rp_rows(both)
  expect_identical(
    rows$term,
    c("re::site::(Intercept)", "re::Zero-inflation::site::(Intercept)")
  )
  blocks <- c("Random effects", "Random effects, zero-inflation")
  expect_identical(rows$factor_term, blocks)
  want <- rbind(.rp_own(both, "cond"), .rp_own(both, "zi"))
  expect_equal(.rp_values(rows), want, tolerance = 1e-8)
  v <- .rp_labels(both)
  at <- match(paste0(c("Zero-inflation", blocks), ":"), v)
  expect_false(anyNA(at))
  expect_false(is.unsorted(at))
  expect_identical(v[at[2:3] + 1L], rep("\u03C3 site (Intercept)", 2L))
  expect_true("Groups (site)" %in% v)
  # Random effects in the zero-inflation alone.
  zi <- .rp_salamanders(count ~ mined, ~ mined + (1 | site))
  rows <- .rp_rows(zi)
  expect_identical(rows$term, "re::Zero-inflation::site::(Intercept)")
  expect_equal(.rp_values(rows), .rp_own(zi, "zi"), tolerance = 1e-8)
  v <- .rp_labels(zi)
  expect_true("Random effects, zero-inflation:" %in% v)
  expect_false("Random effects:" %in% v)
  # The ICC and the R-squared are those of the conditional part.
  info <- as_regression_frame(zi)$info
  expect_identical(info$n_groups, c(site = 23L))
  expect_true(is.na(info$random_effects$icc))
  expect_true(is.na(info$fit_stats$r2_conditional))
  expect_true(.reg_offers(zi, "n_groups"))
  expect_false(.reg_offers(zi, "icc"))
  expect_error(
    table_regression(zi, show_fit_stats = c("nobs", "icc")),
    "a model with a random effect in its conditional part",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("their standard errors are those of a numerical Hessian", {
  skip_on_cran()
  skip_if_not_installed("numDeriv")
  fit <- .rp_salamanders(count ~ mined + (1 | site), ~ mined + (1 | site))
  V <- solve(numDeriv::hessian(fit$obj$fn, fit$fit$par))
  want <- rbind(.rp_own(fit, "cond", V), .rp_own(fit, "zi", V))
  expect_equal(.rp_values(.rp_rows(fit)), want, tolerance = 1e-3)
})

test_that("the machine outputs give the part with the block", {
  skip_on_cran()
  skip_if_not_installed("broom")
  fit <- .rp_salamanders(count ~ mined + (1 | site), ~ mined + (1 | site))
  tab <- table_regression(fit)
  block <- "Random effects, zero-inflation"
  key <- "re::Zero-inflation::site::(Intercept)"
  for (long in list(
    broom::tidy(tab),
    as.data.frame(table_regression(fit, output = "long"))
  )) {
    expect_identical(long$factor_term[long$term == key], block)
    # The part of the coefficients is that of coefficients alone.
    zi <- long[long$factor_term %in% "Zero-inflation", ]
    expect_identical(unique(zi$estimate_type), "B")
    zi <- zi[!is.na(zi$estimate), ]
    expect_identical(
      zi$term,
      paste0("Zero-inflation::", names(glmmTMB::fixef(fit)$zi))
    )
  }
  wide <- table_regression(fit, output = "data.frame")
  own <- wide[wide$.row_role == "vc", ]
  expect_identical(own$variable, c("Random effects", block))
  expect_equal(own$B[[2L]], .rp_own(fit, "zi")[[1L]], tolerance = 1e-8)
  body <- as_structured(tab)$body
  own <- body[body$.row_role == "vc", ]
  expect_identical(own$.variable, c("Random effects", block))
  expect_false(any(body$.row_role == "vc" & body$.variable == "Zero-inflation"))
})

test_that("a table of several models has the block once", {
  skip_on_cran()
  one <- .rp_salamanders(count ~ mined + (1 | site), ~mined)
  both <- .rp_salamanders(count ~ mined + (1 | site), ~ mined + (1 | site))
  heads <- c("Random effects:", "Random effects, zero-inflation:")
  tab <- table_regression(list(one, both))
  v <- .rp_labels(list(one, both))
  expect_identical(v[v %in% heads], heads)
  at <- match(heads[[2L]], v) + 1L
  expect_identical(v[[at]], "\u03C3 site (Intercept)")
  cells <- trimws(unlist(tab[at, -1L], use.names = FALSE))
  first <- seq_len(length(cells) / 2)
  expect_true(all(cells[first] %in% c("", "\u2013")))
  expect_match(cells[-first][[1L]], "^0\\.65$")
  # The rows of a model whose part has none of them are not made.
  rows <- .rp_rows(list(one, both))
  expect_identical(sum(startsWith(rows$term, "re::Zero-inflation::")), 1L)
})

test_that("the zero part of a hurdle model is a logistic model", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  # Its likelihood is that of the zeros times that of the positive counts, so
  # a random slope of the zero part is that of the logistic model.
  owls <- glmmTMB::Owls
  owls$zero <- as.integer(owls$SiblingNegotiation == 0)
  hurdle <- glmmTMB::glmmTMB(
    SiblingNegotiation ~ FoodTreatment + (1 | Nest),
    ziformula = ~ FoodTreatment + (FoodTreatment | Nest),
    family = glmmTMB::truncated_nbinom2(),
    data = owls
  )
  logistic <- glmmTMB::glmmTMB(
    zero ~ FoodTreatment + (FoodTreatment | Nest),
    family = stats::binomial(),
    data = owls
  )
  rows <- .rp_rows(hurdle)
  block <- "Random effects, zero hurdle, Pr(y = 0)"
  own <- rows[rows$factor_term == block, ]
  want <- .rp_rows(logistic)
  expect_length(want$term, 3L)
  expect_identical(
    own$term,
    sub("re::", "re::Zero hurdle, Pr(y = 0)::", want$term, fixed = TRUE)
  )
  expect_equal(.rp_values(own), .rp_values(want), tolerance = 2e-3)
  expect_true(
    "Random effects, zero hurdle, Pr(y = 0):" %in% .rp_labels(hurdle)
  )
})

.rp_data <- function() {
  skip_if_not_installed("glmmTMB")
  withr::with_seed(4, {
    d <- data.frame(
      g = factor(rep(1:40, each = 15)),
      t = factor(rep(1:15, 40)),
      x = stats::rnorm(600),
      z = stats::runif(600, 0, 3)
    )
    u <- stats::rnorm(40, sd = 0.7)[d$g]
    s <- exp(stats::rnorm(40, sd = 0.5)[d$g])
    d$y <- 1 + 0.5 * d$x + u + stats::rnorm(600, sd = s)
    d$p <- stats::rbeta(
      600,
      30 / s * stats::plogis(0.3 * d$x + u),
      30 / s * stats::plogis(-0.3 * d$x - u)
    )
    # An autoregressive series by group in the zeros.
    e <- replicate(40, as.numeric(stats::arima.sim(list(ar = 0.7), 15)))
    zero <- stats::runif(600) < stats::plogis(-0.5 + as.numeric(e))
    d$k <- stats::rpois(600, exp(1 + 0.3 * d$x)) * !zero
    # A curve in the zeros of a second count, and a factor in its mean.
    d$h <- factor(rep(1:15, 40))
    p <- stats::plogis(-0.5 + 1.7 * u + 2 * sin(2 * d$z))
    mu <- exp(1 + 0.3 * d$x + stats::rnorm(15, sd = 0.4)[d$h])
    d$k2 <- stats::rpois(600, mu) * (stats::runif(600) > p)
  })
  d
}

test_that("the dispersion and the precision have theirs", {
  skip_on_cran()
  d <- .rp_data()
  fit <- glmmTMB::glmmTMB(y ~ x + (1 | g), d, dispformula = ~ 1 + (1 | g))
  rows <- .rp_rows(fit)
  expect_identical(
    rows$term,
    c("re::g::(Intercept)", "re::Dispersion::g::(Intercept)")
  )
  expect_identical(
    rows$factor_term,
    c("Random effects", "Random effects, dispersion")
  )
  want <- rbind(.rp_own(fit, "cond"), .rp_own(fit, "disp"))
  expect_equal(.rp_values(rows), want, tolerance = 1e-8)
  # beta_family() has a precision.
  fit <- glmmTMB::glmmTMB(
    p ~ x,
    d,
    dispformula = ~ x + (1 | g),
    family = glmmTMB::beta_family()
  )
  rows <- .rp_rows(fit)
  expect_identical(rows$factor_term, "Random effects, precision")
  expect_identical(rows$term, "re::Precision::g::(Intercept)")
  expect_equal(.rp_values(rows), .rp_own(fit, "disp"), tolerance = 1e-8)
})

test_that("a structured block of another part has its rows", {
  skip_on_cran()
  d <- .rp_data()
  fit <- glmmTMB::glmmTMB(
    k ~ x,
    d,
    family = stats::poisson(),
    ziformula = ~ ar1(0 + t | g)
  )
  rows <- .rp_rows(fit)
  expect_identical(
    rows$term,
    paste0("re::Zero-inflation::g::t", c("", "::AR(1)::cor"))
  )
  vc <- glmmTMB::VarCorr(fit)$zi[[1L]]
  want <- c(attr(vc, "stddev")[[1L]], attr(vc, "correlation")[1L, 2L])
  expect_equal(rows$estimate, want, tolerance = 1e-8)
  expect_true(all(is.finite(.rp_values(rows))))
  expect_match(
    attr(table_regression(fit), "note"),
    "Random-effect covariance (Zero-inflation: g t): ",
    fixed = TRUE
  )
})

test_that("each part has its own grouping factor and its own smooth", {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  d <- .rp_data()
  zip <- function(ziformula) {
    glmmTMB::glmmTMB(
      k2 ~ x + (1 | h),
      d,
      family = stats::poisson(),
      ziformula = ziformula
    )
  }
  fit <- zip(~ s(z) + (1 | g))
  rows <- .rp_rows(fit, re_test = "lrt")
  expect_identical(
    rows$term,
    c(
      "re::h::(Intercept)",
      "re::Zero-inflation::s(z)::",
      "re::Zero-inflation::g::(Intercept)"
    )
  )
  want <- rbind(.rp_own(fit, "cond"), .rp_own(fit, "zi"))
  expect_equal(.rp_values(rows), want, tolerance = 1e-8)
  expect_equal(
    rows$statistic[2:3],
    2 *
      (.rp_loglik(fit) -
        c(.rp_loglik(zip(~ z + (1 | g))), .rp_loglik(zip(~ s(z))))),
    tolerance = 1e-5
  )
  expect_true("\u03C3 s(z)" %in% .rp_labels(fit))
  expect_identical(
    as_regression_frame(fit)$info$n_groups,
    c(h = 15L, g = 40L)
  )
})

test_that("each random term of each part has its own test", {
  skip_on_cran()
  both <- .rp_salamanders(count ~ mined + (1 | site), ~ mined + (1 | site))
  cond <- .rp_salamanders(count ~ mined + (1 | site), ~mined)
  zi <- .rp_salamanders(count ~ mined, ~ mined + (1 | site))
  res <- .compute_re_term_tests(both, "lrt")
  want <- 2 * (.rp_loglik(both) - c(.rp_loglik(zi), .rp_loglik(cond)))
  expect_gt(min(want), 5)
  expect_equal(res$statistic, want, tolerance = 1e-5)
  expect_identical(res$component, c(NA, "Zero-inflation"))
  rows <- .rp_rows(both, re_test = "lrt")
  expect_equal(rows$statistic, want, tolerance = 1e-5)
  expect_identical(rows$test_type, rep("chibar2", 2L))
  # The only random term of the model: the test of the note.
  res <- .compute_re_term_tests(zi, "lrt")
  want <- 2 *
    (.rp_loglik(zi) -
      .rp_loglik(
        .rp_salamanders(count ~ mined, ~mined)
      ))
  expect_equal(res$statistic, want, tolerance = 1e-5)
  # Without them, a zero of `~ 0 + (1 | site)` is structural with probability
  # 1/2, and the conditional part keeps its random effects.
  half <- .rp_salamanders(count ~ mined + (1 | site), ~ 0 + (1 | site))
  null <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~1,
    family = stats::poisson,
    data = glmmTMB::Salamanders,
    map = list(betazi = factor(NA)),
    start = list(betazi = 0)
  )
  res <- .compute_re_term_tests(half, "lrt")
  expect_equal(
    res$statistic[[2L]],
    2 * (.rp_loglik(half) - .rp_loglik(null)),
    tolerance = 1e-5
  )
})

test_that("the arguments of the random effects act on every part", {
  skip_on_cran()
  fit <- .rp_salamanders(count ~ mined + (1 | site), ~ mined + (1 | site))
  own <- c(.rp_own(fit, "cond")[[1L]], .rp_own(fit, "zi")[[1L]])
  expect_equal(
    .rp_rows(fit, re_scale = "variance")$estimate,
    own^2,
    tolerance = 1e-8
  )
  # The blocks of a part come and go together.
  v <- .rp_labels(fit, show_components = FALSE)
  expect_true("Random effects:" %in% v)
  expect_false(any(grepl("ero-inflation", v, fixed = TRUE)))
  v <- .rp_labels(fit, show_re = FALSE)
  expect_true("Zero-inflation:" %in% v)
  expect_false(any(startsWith(v, "Random effects")))
  zi <- .rp_salamanders(count ~ mined, ~ mined + (1 | site))
  expect_warning(
    tab <- table_regression(zi, show_components = FALSE, re_test = "lrt"),
    "no model in the table has random",
    fixed = TRUE,
    class = "spicy_ignored_arg"
  )
  expect_false(any(grepl("Random effects", tab$Variable, fixed = TRUE)))
  expect_no_match(attr(tab, "note"), "Random", fixed = TRUE)
  # `keep` leaves them, and `labels` names the grouping factor of each.
  v <- .rp_labels(fit, keep = "^mined", labels = c(site = "Stream"))
  expect_identical(sum(v == "\u03C3 Stream (Intercept)"), 2L)
  # Without headers, a row names its part.
  v <- .rp_labels(fit, factor_layout = "flat")
  expect_true("Zero-inflation: \u03C3 site (Intercept)" %in% v)
  expect_true("\u03C3 site (Intercept)" %in% v)
})

test_that("the AME at zero has the random effects of every part at zero", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  # The AME of mined and, its random effects being constants, its SE. `zero`:
  # the parts whose random effects are set to zero.
  by_hand <- function(fit, zero) {
    b <- glmmTMB::fixef(fit)
    site <- as.character(glmmTMB::Salamanders$site)
    u <- glmmTMB::ranef(fit)[c("cond", "zi")]
    u <- Map(
      function(r, part) {
        if (part %in% zero || is.null(r$site)) 0 else r$site[site, 1L]
      },
      u,
      names(u)
    )
    side <- function(level) {
      X <- glmmTMB::getME(fit, "X")
      Xzi <- glmmTMB::getME(fit, "Xzi")
      X[, "minedno"] <- Xzi[, "minedno"] <- level
      m <- exp(drop(X %*% b$cond) + u$cond)
      p <- stats::plogis(drop(Xzi %*% b$zi) + u$zi)
      dp <- p * (1 - p) * m
      c(mean((1 - p) * m), colMeans((1 - p) * m * X), -colMeans(dp * Xzi))
    }
    J <- side(1) - side(0)
    at <- seq_len(length(J) - 1L)
    V <- stats::vcov(fit, full = TRUE)[at, at]
    c(J[[1L]], sqrt(drop(J[-1L] %*% V %*% J[-1L])))
  }
  own <- function(fit, ame_re) {
    tab <- table_regression(
      fit,
      show_columns = c("b", "ame", "ame_se"),
      ame_re = ame_re
    )
    rows <- as.data.frame(broom::tidy(tab))
    rows <- rows[rows$estimate_type == "ame" & rows$term == "minedno", ]
    list(ame = c(rows$estimate, rows$std.error), note = attr(tab, "note"))
  }
  fits <- list(
    .rp_salamanders(count ~ mined + (1 | site), ~ mined + (1 | site)),
    .rp_salamanders(count ~ mined, ~ mined + (1 | site))
  )
  for (fit in fits) {
    zero <- own(fit, "zero")
    hand <- by_hand(fit, c("cond", "zi"))
    expect_equal(zero$ame[[1L]], hand[[1L]], tolerance = 1e-6)
    expect_equal(zero$ame[[2L]], hand[[2L]], tolerance = 7e-3)
    expect_match(zero$note, "every random effect set to zero", fixed = TRUE)
    expect_gt(abs(by_hand(fit, "cond")[[1L]] / hand[[1L]] - 1), 0.01)
    groups <- own(fit, "conditional")
    hand <- by_hand(fit, character(0))
    expect_equal(groups$ame[[1L]], hand[[1L]], tolerance = 1e-6)
    expect_match(
      groups$note,
      "conditional on the estimated random effects.",
      fixed = TRUE
    )
  }
})

test_that("a zero-inflation at its boundary has no standard error", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Salamanders
  d$none <- factor(rep_len(1:7, nrow(d)))
  fit <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~ mined + (1 | none),
    family = stats::poisson,
    data = d
  )
  expect_warning(
    rows <- .rp_rows(fit),
    "Singular fit",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  expect_lt(rows$estimate[[2L]], 1e-3)
  expect_identical(anyNA(rows$estimate), FALSE)
  expect_true(all(is.na(.rp_values(rows)[, -1L])))
})

test_that("the block of a part is written in French and in a rich format", {
  skip_on_cran()
  skip_if_not_installed("flextable")
  fit <- .rp_salamanders(count ~ mined + (1 | site), ~ mined + (1 | site))
  body <- function() {
    x <- table_regression(fit, output = "flextable")$body$dataset
    gsub("\u00A0", " ", trimws(x[[1L]]), fixed = TRUE)
  }
  v <- body()
  at <- which(startsWith(v, "Random effects, zero-inflation"))
  expect_length(at, 1L)
  expect_identical(v[[at + 1L]], "\u03C3 site (Intercept)")
  withr::local_options(spicy.language = "fr")
  v <- body()
  head <- "Effets al\u00E9atoires, inflation de z\u00E9ros"
  at <- which(startsWith(v, head))
  expect_length(at, 1L)
  expect_identical(v[[at + 1L]], "\u03C3 site (Intercept)")
  expect_true(any(startsWith(.rp_labels(fit), head)))
})
