# The AME of a glm under a cluster-robust variance. Its SE is the delta
# method under spicy's matrix: marginaleffects::avg_slopes() given
# clubSandwich::vcovCR(), whatever the formula. Its df are the
# Satterthwaite df of the delta-method contrast: the Jacobian of the AME,
# tested by clubSandwich::linear_contrast(), as the contrast of an lm.

# Few informative clusters: 40 clusters, 8 of which hold `militaire` = 1.
agc_data <- function(G = 40L, G_inf = 8L, seed = 20261130L) {
  set.seed(seed)
  sz <- sample(15:45, G, replace = TRUE)
  d <- data.frame(pays = factor(rep(sprintf("c%02d", seq_len(G)), sz)))
  n <- nrow(d)
  d$militaire <- 0L
  for (g in seq_len(G_inf)) {
    rows <- which(as.integer(d$pays) == g)
    len <- sample(4:10, 1)
    start <- sample(seq_len(length(rows) - len + 1L), 1)
    d$militaire[rows[start:(start + len - 1L)]] <- 1L
  }
  d$x1 <- rnorm(n) + rnorm(G, 0, 0.7)[d$pays]
  d$x2 <- rnorm(G)[d$pays]
  d$parti <- rbinom(n, 1, 0.3)
  u <- rnorm(G, 0, 0.6)[d$pays]
  eta <- -3.3 + 0.9 * d$militaire + 0.3 * d$x1 + 0.25 * d$x2 + 0.2 * d$parti + u
  d$y <- rbinom(n, 1, plogis(eta))
  d$o <- factor(
    cut(d$x1, 3, labels = c("lo", "mid", "hi")),
    ordered = TRUE
  )
  d$cnt <- rnbinom(n, size = 2, mu = exp(0.5 + 0.3 * d$x1 + u))
  d$pos <- rgamma(n, shape = 5, rate = 5 / exp(0.2 * d$x1 + u))
  d
}

# The AME rows of the table.
agc_ame <- function(fit, d, vcov = "CR2", ...) {
  td <- suppressWarnings(broom::tidy(table_regression(
    fit,
    vcov = vcov,
    cluster = d$pays,
    show_columns = c("b", "ame", "ame_ci", "ame_p"),
    ...
  )))
  as.data.frame(td[td$estimate_type == "ame", ])
}

# marginaleffects under the same matrix, with the key of each row in the
# table: the variable, or the variable and its level.
agc_me <- function(fit, d, type = "CR2") {
  V <- clubSandwich::vcovCR(fit, type = type, cluster = d$pays)
  # The data are passed: the fit's environment does not hold them, and
  # the model frame holds the basis of poly(), not x1.
  me <- marginaleffects::avg_slopes(fit, vcov = V, newdata = d)
  lvl <- sub(" - .*$", "", me$contrast)
  is_fac <- !me$contrast %in% c("dY/dX", "1 - 0")
  list(
    me = me,
    V = V,
    key = ifelse(is_fac, paste0(me$term, lvl), me$term)
  )
}

agc_formulas <- list(
  main = y ~ militaire + x1 + x2 + parti,
  interaction = y ~ militaire * x1 + parti,
  poly = y ~ poly(x1, 2) + parti,
  ordered = y ~ o + parti
)

# A binomial glm whose formula sees the data: the AME of poly(x1, 2)
# reads x1 again from the fit's environment.
agc_glm <- function(nm, d) {
  f <- agc_formulas[[nm]]
  environment(f) <- environment()
  glm(f, family = binomial, data = d)
}

test_that("the SE of a glm AME under CR1 and CR2 is the delta method under vcovCR", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- agc_data()
  for (nm in names(agc_formulas)) {
    fit <- agc_glm(nm, d)
    for (type in c("CR1", "CR2")) {
      o <- agc_me(fit, d, type)
      a <- agc_ame(fit, d, vcov = type)
      i <- match(o$key, a$term)
      expect_false(anyNA(i), label = paste(nm, type))
      expect_equal(a$estimate[i], o$me$estimate, label = paste(nm, type))
      expect_equal(
        a$std.error[i],
        o$me$std.error,
        tolerance = 1e-8,
        label = paste(nm, type)
      )
    }
  }
})

# ---- The df: the Satterthwaite df of the delta-method contrast ------------

# The oracle: the Jacobian of the AME, from marginaleffects, tested by
# clubSandwich::linear_contrast().
agc_contrast_df <- function(o, fit, d) {
  J <- marginaleffects::components(o$me, "jacobian")
  clubSandwich::linear_contrast(
    fit,
    vcov = o$V,
    cluster = d$pays,
    contrasts = J,
    test = "Satterthwaite"
  )$df
}

test_that("the AME of a glm under CR* takes the df of its delta-method contrast", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- agc_data()
  fit <- agc_glm("main", d)
  for (type in c("CR1", "CR2")) {
    o <- agc_me(fit, d, type)
    a <- agc_ame(fit, d, vcov = type)
    i <- match(o$key, a$term)
    df <- agc_contrast_df(o, fit, d)
    expect_equal(a$df[i], df, tolerance = 1e-8, label = type)
    expect_true(all(a$test_type == "t"))
    # p and interval from the estimate, the SE and those df.
    expect_equal(
      a$p.value[i],
      2 * stats::pt(-abs(o$me$estimate / o$me$std.error), df),
      tolerance = 1e-8
    )
    expect_equal(
      a$conf.high[i],
      o$me$estimate + stats::qt(0.975, df) * o$me$std.error,
      tolerance = 1e-8
    )
    # The HTZ Wald test of each row has the same df.
    J <- marginaleffects::components(o$me, "jacobian")
    htz <- vapply(
      seq_len(nrow(J)),
      function(r) {
        clubSandwich::Wald_test(
          fit,
          constraints = J[r, , drop = FALSE],
          vcov = o$V,
          test = "HTZ"
        )$df_denom
      },
      numeric(1)
    )
    expect_equal(a$df[i], htz, tolerance = 1e-6, label = type)
  }
  # Few informative clusters: the df of militaire sit far below G - 1 = 39,
  # and below the df of its coefficient (7.6 under CR2).
  a <- agc_ame(fit, d, vcov = "CR2")
  expect_lt(a$df[a$term == "militaire"], 7.6)
})

test_that("interaction, poly(), ordered factor, glm.nb and Gamma take the contrast df", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("MASS")
  d <- agc_data()
  fits <- list(
    interaction = agc_glm("interaction", d),
    poly = agc_glm("poly", d),
    ordered = agc_glm("ordered", d),
    nb = MASS::glm.nb(cnt ~ x1 + parti, data = d),
    gamma = glm(pos ~ x1 + parti, family = Gamma(link = "log"), data = d)
  )
  for (nm in names(fits)) {
    fit <- fits[[nm]]
    o <- agc_me(fit, d, "CR2")
    a <- agc_ame(fit, d, vcov = "CR2")
    i <- match(o$key, a$term)
    expect_false(anyNA(i), label = nm)
    expect_equal(
      a$df[i],
      agc_contrast_df(o, fit, d),
      tolerance = 1e-8,
      label = nm
    )
    # Every row is a t-test: poly() and the ordered levels left z.
    expect_true(all(a$test_type == "t"), label = nm)
  }
})

test_that("an offset-only variable has no AME row and the others keep their df", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- agc_data()
  set.seed(5)
  d$expo <- runif(nrow(d), 0.5, 3)
  d$ev <- rpois(nrow(d), d$expo * exp(-1 + 0.3 * d$x1))
  fit <- glm(ev ~ x1 + parti + offset(log(expo)), family = poisson, data = d)
  o <- agc_me(fit, d, "CR2")
  a <- agc_ame(fit, d, vcov = "CR2")
  expect_false("expo" %in% a$term)
  # The Jacobian rows of the variables the table keeps, in its order.
  keep <- o$key != "expo"
  df <- agc_contrast_df(o, fit, d)[keep]
  expect_equal(a$df[match(o$key[keep], a$term)], df, tolerance = 1e-8)
  expect_true(all(a$test_type == "t"))
})

test_that("an aliased predictor has no AME and the others keep their df", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- agc_data()
  d$x3 <- 2 * d$x1
  f <- y ~ militaire + x1 + x3 + parti
  environment(f) <- environment()
  fit <- glm(f, family = binomial, data = d)
  expect_true(is.na(stats::coef(fit)[["x3"]]))
  # The AME of x3 is 0 with no SE: its row is left as is, with no
  # fallback warning.
  cls <- character(0)
  tab <- withCallingHandlers(
    table_regression(
      fit,
      vcov = "CR2",
      cluster = d$pays,
      show_columns = c("b", "ame", "ame_ci", "ame_p")
    ),
    warning = function(w) {
      cls <<- c(cls, class(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false("spicy_fallback" %in% cls)
  td <- as.data.frame(broom::tidy(tab))
  a <- td[td$estimate_type == "ame", ]
  expect_false("x3" %in% a$term)
  expect_match(
    attr(tab, "note"),
    "Satterthwaite df (delta-method contrast)",
    fixed = TRUE
  )
  o <- suppressWarnings(agc_me(fit, d, "CR2"))
  keep <- o$key != "x3"
  df <- suppressWarnings(agc_contrast_df(o, fit, d))[keep]
  expect_equal(a$df[match(o$key[keep], a$term)], df, tolerance = 1e-8)
  expect_true(all(a$test_type == "t"))
})

test_that("a weighted glm takes the df of its delta-method contrast", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- agc_data()
  set.seed(6)
  d$w <- runif(nrow(d), 0.5, 2)
  f <- agc_formulas$main
  environment(f) <- environment()
  # Non-integer weights: glm() warns of non-integer successes.
  fit <- suppressWarnings(glm(f, family = binomial, data = d, weights = w))
  V <- clubSandwich::vcovCR(fit, type = "CR2", cluster = d$pays)
  # The AME of a weighted fit is the weighted average of the unit slopes.
  me <- marginaleffects::avg_slopes(fit, vcov = V, wts = d$w, newdata = d)
  J <- marginaleffects::components(me, "jacobian")
  df <- clubSandwich::linear_contrast(
    fit,
    vcov = V,
    cluster = d$pays,
    contrasts = J,
    test = "Satterthwaite"
  )$df
  a <- agc_ame(fit, d, vcov = "CR2")
  i <- match(me$term, a$term)
  expect_equal(a$std.error[i], me$std.error, tolerance = 1e-8)
  expect_equal(a$df[i], df, tolerance = 1e-8)
})

test_that("ame_type = \"unit\" and \"sd\" take the df of their own contrast", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- agc_data()
  fit <- agc_glm("main", d)
  V <- clubSandwich::vcovCR(fit, type = "CR2", cluster = d$pays)
  for (at in c("unit", "sd")) {
    me <- spicy:::.spicy_avg_ame(fit, at, vcov = V, newdata = d)
    J <- marginaleffects::components(me, "jacobian")
    df <- clubSandwich::linear_contrast(
      fit,
      vcov = V,
      cluster = d$pays,
      contrasts = J,
      test = "Satterthwaite"
    )$df
    a <- agc_ame(fit, d, vcov = "CR2", ame_type = at)
    expect_equal(
      a$df[match(me$term, a$term)],
      df,
      tolerance = 1e-8,
      label = at
    )
  }
})

test_that("df that cannot be computed put the AME rows on z, with a warning", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- agc_data()
  fit <- agc_glm("main", d)
  tb <- function() {
    table_regression(
      fit,
      vcov = "CR2",
      cluster = d$pays,
      show_columns = c("b", "ame", "ame_ci", "ame_p")
    )
  }
  z_rows <- function(a) {
    # A table that lost its AME rows would pass every line below.
    expect_gt(nrow(a), 0L)
    expect_true(all(a$test_type == "z"))
    expect_true(all(is.infinite(a$df)))
    expect_equal(
      a$p.value,
      2 * stats::pnorm(-abs(a$estimate / a$std.error))
    )
    expect_equal(a$conf.high, a$estimate + stats::qnorm(0.975) * a$std.error)
  }
  real <- clubSandwich::linear_contrast
  # One row whose df are not finite: that row alone, named in the warning.
  local({
    local_mocked_bindings(
      linear_contrast = function(...) {
        out <- real(...)
        out$df[1L] <- NaN
        out
      },
      .package = "clubSandwich"
    )
    expect_warning(out <- tb(), "`militaire`", class = "spicy_fallback")
    td <- broom::tidy(out)
    a <- td[td$estimate_type == "ame", ]
    z_rows(a[a$term == "militaire", ])
    expect_true(all(a$test_type[a$term != "militaire"] == "t"))
    # The other rows took Satterthwaite df: the note says so.
    expect_match(attr(out, "note"), "delta-method contrast", fixed = TRUE)
  })
  # The contrast cannot be tested: every row, and the note no longer
  # names Satterthwaite for the AME.
  local({
    local_mocked_bindings(
      linear_contrast = function(...) stop("synthetic failure"),
      .package = "clubSandwich"
    )
    expect_warning(out <- tb(), "synthetic failure", class = "spicy_fallback")
    td <- broom::tidy(out)
    z_rows(td[td$estimate_type == "ame", ])
    expect_no_match(attr(out, "note"), "AME inference", fixed = TRUE)
  })
})

# The Jacobian is read by marginaleffects::components(), which avg_slopes()
# calls too: a mock of it stops the AME before the contrast, and the table
# has no AME row left to look at. The helper is given what it would
# receive from an AME whose Jacobian cannot be read.
test_that("without a Jacobian every AME row with an SE is tested in z, with the reason", {
  ame <- data.frame(
    term = c("militaire", "x1", "x2"),
    std.error = c(0.03, 0.005, NA)
  )
  w <- expect_warning(
    df <- .glm_ame_contrast_df(
      fit = NULL,
      vc = NULL,
      cluster = NULL,
      jac = simpleError("no Jacobian"),
      keep = rep(TRUE, 3L),
      ame_table = ame
    ),
    class = "spicy_fallback"
  )
  expect_identical(df, rep(NA_real_, 3L))
  # The row without SE (an aliased coefficient) is not named.
  expect_match(
    conditionMessage(w),
    "z-test for `militaire`, `x1`.",
    fixed = TRUE
  )
  expect_match(conditionMessage(w), "Reason: no Jacobian", fixed = TRUE)
})
