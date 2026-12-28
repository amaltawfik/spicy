# Partial proportional odds (ordinal::clm with nominal = ~): the non-
# proportional terms render as a "Non-proportional effects" block of rows (one
# coefficient per cut-point), cross-validated to summary.clm; the baseline
# thresholds stay a separate block; robust SEs are refused; profile CIs cover
# the PO terms only.

ppo_fit <- function() {
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal", envir = environment())
  ordinal::clm(rating ~ temp, nominal = ~contact, data = wine)
}
b_rows <- function(fr) fr$coefs[fr$coefs$estimate_type == "B", , drop = FALSE]

# The rows of the block, with the names of the coefficients of clm().
npo_rows <- function(...) {
  long <- table_regression(..., output = "long")
  long[long$factor_term %in% "Non-proportional effects", ]
}

test_that("PPO clm is tabulated with a Non-proportional effects block", {
  fit <- ppo_fit()
  df <- table_regression(fit)
  v <- trimws(df$Variable)
  expect_true(any(grepl("^Non-proportional effects", v))) # block header
  expect_true(any(grepl("contactyes @", v))) # per-cut rows
  expect_true(any(grepl("^Thresholds", v))) # thresholds kept
  expect_true(any(v == "warm")) # PO term
})

test_that("non-proportional coefficients match summary.clm to machine precision", {
  fit <- ppo_fit()
  fr <- as_regression_frame(
    fit,
    show_columns = expand_show_columns("b"),
    ci_level = 0.95
  )
  np <- fr$coefs[fr$coefs$parent_var == "Non-proportional effects", ]
  sm <- summary(fit)$coefficients
  expect_gt(nrow(np), 0L)
  # With the opposite sign, that of the other coefficients.
  expect_equal(np$estimate, -unname(sm[np$term, "Estimate"]), tolerance = 1e-9)
  expect_equal(
    np$std_error,
    unname(sm[np$term, "Std. Error"]),
    tolerance = 1e-9
  )
  expect_equal(np$p_value, unname(sm[np$term, "Pr(>|z|)"]), tolerance = 1e-9)
  # PO location coef matches fit$beta
  po <- fr$coefs[fr$coefs$term == "tempwarm", ]
  expect_equal(po$estimate, unname(fit$beta["tempwarm"]), tolerance = 1e-9)
})

test_that("thresholds block is the baseline cut-points only (not expanded)", {
  fit <- ppo_fit()
  thr <- as_regression_frame(fit)$info$extras$thresholds
  # 4 baseline thresholds for a 5-level response, labeled by the bare cut-point
  expect_equal(nrow(thr), 4L)
  expect_false(any(grepl("Intercept|contact", thr$term)))
})

test_that("exponentiate: non-proportional cells become OR; thresholds stay log", {
  fit <- ppo_fit()
  frx <- as_regression_frame(
    fit,
    show_columns = expand_show_columns("b"),
    exponentiate = FALSE
  )
  frx <- spicy:::.apply_exp_to_frame(frx$coefs, frx$info, exponentiate = TRUE)
  np <- frx$coefs[frx$coefs$parent_var == "Non-proportional effects", ]
  fr0 <- as_regression_frame(fit, show_columns = expand_show_columns("b"))
  np0 <- fr0$coefs[fr0$coefs$parent_var == "Non-proportional effects", ]
  expect_equal(np$estimate, exp(np0$estimate), tolerance = 1e-9) # OR
  # rendered table: thresholds stay on the log-odds scale (negative allowed)
  df <- table_regression(fit, exponentiate = TRUE)
  thr <- df[trimws(df$Variable) == "1 | 2", ]
  est_col <- setdiff(names(df), "Variable")[1]
  expect_lt(as.numeric(trimws(thr[[est_col]])), 0) # not exp()d
})

test_that("profile CIs cover the PO terms; non-proportional terms stay Wald", {
  fit <- ppo_fit()
  frp <- as_regression_frame(fit, ci_method = "profile")
  po <- frp$coefs[frp$coefs$term == "tempwarm", ]
  oracle <- suppressMessages(stats::confint(fit)) # PO terms only
  expect_equal(
    c(po$ci_lower, po$ci_upper),
    unname(oracle["tempwarm", ]),
    tolerance = 1e-6
  )
  # a non-proportional row keeps its Wald CI
  np <- frp$coefs[frp$coefs$term == "2|3.contactyes", ]
  z <- stats::qnorm(0.975)
  expect_equal(
    c(np$ci_lower, np$ci_upper),
    np$estimate + c(-1, 1) * z * np$std_error,
    tolerance = 1e-9
  )
})

test_that("a robust vcov is refused for a PPO fit", {
  fit <- ppo_fit()
  data(wine, package = "ordinal", envir = environment())
  expect_error(
    table_regression(
      fit,
      vcov = "CR2",
      cluster = wine$judge,
      output = "data.frame"
    ),
    class = "spicy_unsupported_vcov"
  )
})

test_that("the title reports partial proportional odds", {
  fit <- ppo_fit()
  expect_match(
    as_regression_frame(fit)$info$extras$title_prefix,
    "partial proportional odds",
    fixed = TRUE
  )
})

test_that("the title follows the effects that nominal frees", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal", envir = environment())
  title <- function(...) {
    attr(table_regression(ordinal::clm(..., data = wine)), "title")
  }
  none <- "Cumulative logit regression (non-proportional odds): rating"
  expect_identical(title(rating ~ 1, nominal = ~contact), none)
  # A term in both formulas is freed.
  expect_identical(title(rating ~ contact, nominal = ~contact), none)
  # The thresholds alone.
  po <- "Cumulative logit regression (proportional odds): rating"
  expect_identical(title(rating ~ contact, nominal = ~1), po)
  expect_identical(title(rating ~ contact), po)
  expect_identical(
    title(rating ~ 1, nominal = ~contact, link = "cloglog"),
    paste0(
      "Cumulative complementary log-log regression ",
      "(non-proportional hazards): rating"
    )
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    title(rating ~ 1, nominal = ~contact),
    paste0(
      "R\u00e9gression \u00e0 logit cumulatif ",
      "(cotes non proportionnelles)\u00a0: rating"
    )
  )
})


test_that("the Non-proportional effects block sorts below every predictor", {
  fit <- ppo_fit()
  # A second model introduces a predictor the first lacks: the block
  # was missing from the sort-to-bottom list in align_terms() and
  # landed at its first-appearance position, interleaved among the
  # later model's predictors. It now closes the coefficients, before
  # Thresholds, exactly as in the single-model layout.
  data(wine, package = "ordinal", envir = environment())
  f2 <- ordinal::clm(rating ~ temp + judge, data = wine)
  v <- trimws(table_regression(list(fit, f2))$Variable)
  np_head <- which(v == "Non-proportional effects:")
  judge_rows <- which(startsWith(v, "judge"))
  thr_head <- which(v == "Thresholds:")
  expect_length(np_head, 1L)
  expect_length(thr_head, 1L)
  expect_true(length(judge_rows) > 0L)
  expect_true(all(judge_rows < np_head))
  expect_true(np_head < thr_head)
})


test_that("the note gives the sign of the non-proportional effects", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal", envir = environment())
  note <- function(...) attr(table_regression(...), "note")
  sentence <- paste(
    "Non-proportional effects have the sign of the other coefficients, the",
    "opposite of the threshold shifts the model estimates: a positive one",
    "makes the higher categories more likely."
  )
  # What the sentence says, on the predicted probabilities, for each link:
  # with every row of `contact` and that of `temp` positive, both move the
  # response to the higher categories.
  new <- data.frame(
    temp = factor(c("cold", "warm", "cold"), levels(wine$temp)),
    contact = factor(c("no", "no", "yes"), levels(wine$contact))
  )
  for (link in c("logit", "probit", "cloglog", "loglog", "cauchit")) {
    fit <- ordinal::clm(
      rating ~ temp,
      nominal = ~contact,
      data = wine,
      link = link
    )
    expect_gt(fit$beta[["tempwarm"]], 0)
    own <- npo_rows(fit)
    expect_identical(nrow(own), 4L)
    expect_true(all(own$estimate > 0))
    cum <- predict(fit, newdata = new, type = "cum.prob")$cprob1[, 1:4]
    expect_true(all(cum[2L, ] < cum[1L, ]))
    expect_true(all(cum[3L, ] < cum[1L, ]))
    expect_match(note(fit), sentence, fixed = TRUE)
  }
  fit <- ppo_fit()
  expect_match(note(fit, exponentiate = TRUE), sentence, fixed = TRUE)
  # Said of its model only, and not where no coefficient is shown.
  po <- ordinal::clm(rating ~ temp + contact, data = wine)
  expect_no_match(note(po), "threshold shifts", fixed = TRUE)
  expect_match(
    note(list(po, fit)),
    "Model 2: non-proportional effects have the sign of the other coefficients",
    fixed = TRUE
  )
  expect_no_match(
    note(fit, show_columns = "p"),
    "threshold shifts",
    fixed = TRUE
  )
  # No other coefficient to compare with.
  all_np <- ordinal::clm(rating ~ 1, nominal = ~contact, data = wine)
  expect_match(
    note(all_np),
    paste(
      "Non-proportional effects have the opposite sign of the threshold",
      "shifts the model estimates: a positive one makes the higher",
      "categories more likely."
    ),
    fixed = TRUE
  )
  withr::with_options(list(spicy.language = "fr"), {
    expect_match(
      note(fit),
      paste0(
        "Les effets non proportionnels ont le signe des autres coefficients, ",
        "\u00E0 l'oppos\u00E9 des d\u00E9placements de seuil que le ",
        "mod\u00E8le estime\u00A0: un effet positif rend les ",
        "cat\u00E9gories sup\u00E9rieures plus probables."
      ),
      fixed = TRUE
    )
    expect_match(
      note(all_np),
      paste0(
        "Les effets non proportionnels ont le signe oppos\u00E9 aux ",
        "d\u00E9placements de seuil que le mod\u00E8le estime\u00A0: un ",
        "effet positif rend les cat\u00E9gories sup\u00E9rieures plus ",
        "probables."
      ),
      fixed = TRUE
    )
  })
})

test_that("a non-parallel vglm fit keeps its own sentence on the sign", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("VGAM")
  data(wine, package = "ordinal", envir = environment())
  fit <- VGAM::vglm(
    rating ~ temp + contact,
    VGAM::cumulative(parallel = FALSE ~ contact),
    data = wine
  )
  tab <- table_regression(fit)
  expect_true("Non-proportional effects:" %in% tab$Variable)
  expect_no_match(attr(tab, "note"), "threshold shifts", fixed = TRUE)
})


# ---- the sign of the non-proportional effects -------------------------------

# A four-category response, a three-level factor and a numeric predictor that
# do not have the same effect at every cut-point.
npo_data <- function() {
  set.seed(42)
  n <- 1500L
  d <- data.frame(
    x = rnorm(n),
    v = rnorm(n),
    f = factor(sample(c("a", "b", "c"), n, TRUE))
  )
  eta <- 0.5 * d$x + 0.4 * d$v + 0.6 * (d$f == "b") - 0.5 * (d$f == "c")
  latent <- eta + stats::rlogis(n) * (1 + 0.25 * (d$f == "b"))
  d$y <- cut(
    latent,
    c(-Inf, -1, 0.3, 1.6, Inf),
    labels = c("p", "q", "r", "s"),
    ordered_result = TRUE
  )
  d
}

test_that("non-proportional effects are minus the shifts of VGAM", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("VGAM")
  data(wine, package = "ordinal", envir = environment())
  d <- npo_data()
  # VGAM writes link P(Y <= j) = alpha_j + b x + g_j u: its g_j are the
  # threshold shifts of clm(), and the rows are their opposite.
  check <- function(fit, oracle) {
    own <- npo_rows(fit)
    cut <- match(sub("\\..*$", "", own$term), colnames(fit$alpha.mat))
    g <- VGAM::coef(VGAM::summaryvglm(oracle))
    g <- g[paste0(sub("^[^.]*\\.", "", own$term), ":", cut), ]
    expect_equal(own$estimate, -unname(g[, "Estimate"]), tolerance = 1e-3)
    # The expected information there, the observed one in clm().
    expect_equal(own$std.error, unname(g[, "Std. Error"]), tolerance = 0.04)
    nrow(own)
  }
  n <- check(
    ordinal::clm(rating ~ temp, nominal = ~contact, data = wine),
    VGAM::vglm(
      rating ~ temp + contact,
      VGAM::cumulative(parallel = FALSE ~ contact),
      data = wine,
      epsilon = 1e-10
    )
  )
  expect_identical(n, 4L)
  n <- check(
    ordinal::clm(y ~ x, nominal = ~ f + v, data = d, link = "cloglog"),
    VGAM::vglm(
      y ~ x + f + v,
      VGAM::cumulative(link = "clogloglink", parallel = FALSE ~ f + v),
      data = d,
      epsilon = 1e-10
    )
  )
  expect_identical(n, 9L)
})

test_that("non-proportional effects are minus those of coef(), bounds swapped", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- npo_data()
  z <- stats::qnorm(0.975)
  for (link in c("logit", "probit", "cloglog")) {
    fit <- ordinal::clm(y ~ x, nominal = ~ f + v, data = d, link = link)
    own <- npo_rows(fit)
    expect_identical(nrow(own), 9L)
    sm <- summary(fit)$coefficients[own$term, ]
    tau <- unname(sm[, "Estimate"])
    se <- unname(sm[, "Std. Error"])
    # Both signs are in the data.
    expect_true(any(tau > 0) && any(tau < 0))
    expect_equal(own$estimate, -tau, tolerance = 1e-10)
    expect_equal(own$std.error, se, tolerance = 1e-10)
    expect_equal(own$statistic, -unname(sm[, "z value"]), tolerance = 1e-10)
    expect_equal(own$p.value, unname(sm[, "Pr(>|z|)"]), tolerance = 1e-10)
    expect_equal(own$conf.low, -(tau + z * se), tolerance = 1e-10)
    expect_equal(own$conf.high, -(tau - z * se), tolerance = 1e-10)
    expect_true(all(own$conf.low < own$conf.high))
  }
  # The thresholds keep the sign of the fit.
  long <- table_regression(fit, output = "long")
  thr <- long[long$factor_term %in% "Thresholds", ]
  expect_identical(nrow(thr), 3L)
  expect_equal(
    thr$estimate,
    unname(coef(fit)[paste0(thr$term, ".(Intercept)")]),
    tolerance = 1e-10
  )
})

test_that("the odds ratios and tidy() have the sign of the table", {
  skip_on_cran()
  fit <- ppo_fit()
  td <- broom::tidy(table_regression(fit), conf.int = TRUE)
  td <- td[grepl("contactyes", td$term, fixed = TRUE), ]
  expect_identical(nrow(td), 4L)
  gamma <- -unname(coef(fit)[td$term])
  expect_equal(td$estimate, gamma, tolerance = 1e-10)
  or <- broom::tidy(table_regression(fit, exponentiate = TRUE), conf.int = TRUE)
  or <- or[grepl("contactyes", or$term, fixed = TRUE), ]
  expect_equal(or$estimate, exp(gamma), tolerance = 1e-10)
  expect_equal(or$conf.low, exp(td$conf.low), tolerance = 1e-10)
  expect_equal(or$conf.high, exp(td$conf.high), tolerance = 1e-10)
  # What the ratio says: the odds of a category above the cut-point.
  data(wine, package = "ordinal", envir = environment())
  new <- data.frame(
    temp = factor("cold", levels(wine$temp)),
    contact = factor(c("no", "yes"), levels(wine$contact))
  )
  cum <- predict(fit, newdata = new, type = "cum.prob")$cprob1[, 1:4]
  odds <- (1 - cum) / cum
  expect_equal(or$estimate, unname(odds[2L, ] / odds[1L, ]), tolerance = 1e-6)
})

test_that("a predictor has one sign beside the proportional model", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("MASS")
  data(wine, package = "ordinal", envir = environment())
  fit <- ppo_fit()
  common <- list(
    clm = ordinal::clm(rating ~ temp + contact, data = wine),
    polr = MASS::polr(rating ~ temp + contact, data = wine, Hess = TRUE)
  )
  for (k in names(common)) {
    td <- broom::tidy(table_regression(list(common[[k]], fit)))
    b <- td$estimate[grepl("contactyes", td$term, fixed = TRUE)]
    expect_length(b, 5L)
    expect_true(all(b > 0), label = k)
  }
})

test_that("the AME of a non-proportional effect is that of the probabilities", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  fit <- ppo_fit()
  data(wine, package = "ordinal", envir = environment())
  long <- table_regression(
    fit,
    show_columns = c("b", "ame"),
    output = "long"
  )
  own <- long[long$estimate_type %in% "ame" & long$term == "contactyes", ]
  expect_identical(nrow(own), 5L)
  at <- function(level) {
    new <- wine["temp"]
    new$contact <- factor(level, levels(wine$contact))
    predict(fit, newdata = new)$fit
  }
  expect_equal(
    own$estimate,
    unname(colMeans(at("yes") - at("no"))),
    tolerance = 1e-6
  )
})

test_that("structured thresholds have their own sentence on the sign", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal", envir = environment())
  note <- function(...) attr(table_regression(...), "note")
  sentence <- paste(
    "on-proportional effects have the opposite sign of the effects on the",
    "threshold parameters the model estimates: a positive one lowers a",
    "threshold or narrows a spacing."
  )
  higher <- "makes the higher categories more likely"
  for (threshold in c("symmetric", "symmetric2", "equidistant")) {
    fit <- ordinal::clm(
      rating ~ temp,
      nominal = ~contact,
      data = wine,
      threshold = threshold
    )
    own <- npo_rows(fit)
    spacing <- grepl("^spacing", own$term)
    expect_gt(sum(spacing), 0L)
    expect_equal(own$estimate, -unname(coef(fit)[own$term]), tolerance = 1e-10)
    # What the sentence says, on the thresholds a unit of each parameter
    # moves: minus its column of the Jacobian for a positive row.
    moved <- -fit$tJac
    at <- grepl("^spacing", colnames(moved))
    expect_true(all(moved[, !at] <= 0))
    expect_true(all(moved[nrow(moved), at] <= moved[1L, at]))
    gaps <- diff(moved[, at, drop = FALSE])
    expect_true(all(apply(gaps, 2L, min) < 0))
    expect_match(note(fit), paste0("N", sentence), fixed = TRUE)
    expect_no_match(note(fit), higher, fixed = TRUE)
    # The same without another coefficient.
    alone <- update(fit, rating ~ 1)
    expect_match(note(alone), paste0("N", sentence), fixed = TRUE)
    expect_no_match(note(alone), higher, fixed = TRUE)
    withr::with_options(list(spicy.language = "fr"), {
      expect_match(
        note(fit),
        paste0(
          "Les effets non proportionnels ont le signe oppos\u00E9 aux effets ",
          "sur les param\u00E8tres de seuil que le mod\u00E8le estime\u00A0: ",
          "un effet positif abaisse un seuil ou r\u00E9duit un espacement."
        ),
        fixed = TRUE
      )
    })
  }
  # Beside a model with free thresholds, each has its sentence.
  both <- note(list(ppo_fit(), fit))
  expect_match(both, paste0("Model 2: n", sentence), fixed = TRUE)
  expect_match(
    both,
    "Model 1: non-proportional effects have the sign of the other coefficients",
    fixed = TRUE
  )
  expect_no_match(note(ppo_fit()), "narrows a spacing", fixed = TRUE)
})

# cloglog P(Y <= j) = theta_j - x'beta - u'gamma_j: exp(-gamma_j) is the
# ratio of the cumulative hazards -log P(Y > j) of two values of u, as
# exp(-beta) is that of x at every cut-point.
test_that("a cloglog clm exponentiates its non-proportional effects", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- withr::with_seed(4L, {
    n <- 600L
    d <- data.frame(x = stats::rnorm(n), u = stats::rbinom(n, 1L, 0.5))
    d$y <- cut(
      0.6 * d$x + 0.5 * d$u - log(stats::rexp(n)),
      c(-Inf, -0.5, 0.4, 1.5, Inf),
      labels = 1:4,
      ordered_result = TRUE
    )
    d
  })
  fit <- ordinal::clm(y ~ x, nominal = ~u, data = d, link = "cloglog")
  cum_hazard <- function(x, u) {
    p <- stats::predict(fit, data.frame(x = x, u = u), type = "prob")$fit
    -log1p(-cumsum(p[1L, ])[1:3])
  }
  tb <- table_regression(fit, exponentiate = TRUE)
  out <- as.data.frame(table_regression(
    fit,
    exponentiate = TRUE,
    output = "long"
  ))
  raw <- as.data.frame(table_regression(fit, output = "long"))
  npo <- out$term %in% paste0(c("1|2", "2|3", "3|4"), ".u")
  expect_equal(sum(npo), 3L)
  expect_equal(
    out$estimate[npo],
    unname(cum_hazard(0.3, 1) / cum_hazard(0.3, 0)),
    tolerance = 1e-6
  )
  expect_equal(
    rep(out$estimate[out$term == "x"], 3L),
    unname(cum_hazard(1, 1) / cum_hazard(0, 1)),
    tolerance = 1e-6
  )
  # The bounds are those of the link scale, exponentiated and exchanged.
  expect_equal(out$conf.low[npo], exp(-raw$conf.high[npo]), tolerance = 1e-10)
  expect_equal(out$p.value[npo], raw$p.value[npo], tolerance = 1e-10)
  expect_match(
    attr(tb, "note"),
    "grouped-time hazard ratio exp",
    fixed = TRUE
  )
  skip_if_not_installed("VGAM")
  v <- VGAM::vglm(
    y ~ x + u,
    VGAM::cumulative(link = "clogloglink", parallel = FALSE ~ u),
    data = d
  )
  expect_equal(
    out$estimate[npo],
    unname(exp(VGAM::coef(v)[paste0("u:", 1:3)])),
    tolerance = 1e-4
  )
})

test_that("non-proportional effects keep their sense under the other signs", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  fit <- function(...) {
    ordinal::clm(
      rating ~ temp,
      nominal = ~contact,
      data = ordinal::wine,
      control = list(...)
    )
  }
  npo <- function(f, vcov = "model") {
    b <- as_regression_frame(f, vcov = vcov)$coefs
    b <- b[grepl("contactyes$", b$term), ]
    b[c("term", "estimate", "std_error", "statistic", "ci_lower", "ci_upper")]
  }
  ref <- fit()
  expect_equal(nrow(npo(ref)), 4L)
  expect_true(all(npo(ref)$estimate > 0))
  # `sign.nominal` changes the sign of the coefficients, not of the rows.
  neg <- fit(sign.nominal = "negative")
  expect_equal(neg$alpha[["1|2.contactyes"]], -ref$alpha[["1|2.contactyes"]])
  for (v in c("model", "HC0")) {
    expect_equal(npo(neg, v), npo(ref, v), tolerance = 1e-5)
  }
  # With `sign.location = "positive"` the other rows have the other sign.
  pos <- fit(sign.location = "positive")
  expect_equal(npo(pos), npo(ref), tolerance = 1e-5)
  expect_match(
    attr(table_regression(pos), "note"),
    "Non-proportional effects have the opposite sign of the threshold shifts",
    fixed = TRUE
  )
  expect_match(
    attr(table_regression(ref), "note"),
    "Non-proportional effects have the sign of the other coefficients",
    fixed = TRUE
  )
})
