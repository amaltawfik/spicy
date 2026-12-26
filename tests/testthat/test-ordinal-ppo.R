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
  expect_equal(np$estimate, unname(sm[np$term, "Estimate"]), tolerance = 1e-9)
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
    "Non-proportional effects act on the thresholds: a positive one makes",
    "the lower categories more likely, where a positive coefficient of the",
    "other rows makes the higher ones more likely."
  )
  # What the sentence says, on the predicted probabilities, for each link:
  # with every effect of `contact` negative and that of `temp` positive, both
  # move the response to the higher categories.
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
    expect_true(all(fit$alpha.mat["contactyes", ] < 0))
    cum <- predict(fit, newdata = new, type = "cum.prob")$cprob1[, 1:4]
    expect_true(all(cum[2L, ] < cum[1L, ]))
    expect_true(all(cum[3L, ] < cum[1L, ]))
    expect_match(note(fit), sentence, fixed = TRUE)
  }
  fit <- ppo_fit()
  expect_match(note(fit, exponentiate = TRUE), sentence, fixed = TRUE)
  # Said of its model only, and not where no coefficient is shown.
  po <- ordinal::clm(rating ~ temp + contact, data = wine)
  expect_no_match(note(po), "act on the thresholds", fixed = TRUE)
  expect_match(
    note(list(po, fit)),
    "Model 2: non-proportional effects act on the thresholds",
    fixed = TRUE
  )
  expect_no_match(
    note(fit, show_columns = "p"),
    "act on the thresholds",
    fixed = TRUE
  )
  # No other coefficient to compare with.
  all_np <- ordinal::clm(rating ~ 1, nominal = ~contact, data = wine)
  expect_match(
    note(all_np),
    "a positive one makes the lower categories more likely.",
    fixed = TRUE
  )
  withr::with_options(list(spicy.language = "fr"), {
    expect_match(
      note(fit),
      paste0(
        "Les effets non proportionnels portent sur les seuils\u00A0: un effet ",
        "positif rend les cat\u00E9gories inf\u00E9rieures plus probables, ",
        "l\u00E0 o\u00F9 un coefficient positif des autres lignes rend les ",
        "cat\u00E9gories sup\u00E9rieures plus probables."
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
  expect_no_match(attr(tab, "note"), "act on the thresholds", fixed = TRUE)
})
