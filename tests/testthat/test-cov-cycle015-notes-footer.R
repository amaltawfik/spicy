# Coverage of the notes of the regression tables, cycle 0.15:
# R/regression_titlefooter.R and R/i18n.R. The assertions bear on the
# text of the note, through table_regression() where a table reaches the
# branch, else on the helper that writes the sentence.

note_of <- function(x) gsub("\u00a0", " ", attr(x, "note"), fixed = TRUE)

# ---- fit_stats_layout = "note" -------------------------------------------

test_that("note layout: a sentence that opens on the fixed effects takes a capital", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  d <- mtcars
  fe <- fixest::feols(mpg ~ hp | cyl, data = d)
  x <- table_regression(fe, fit_stats_layout = "note")
  expect_match(
    note_of(x),
    "(fixed effects). Fixed effects: cyl, N = 32,",
    fixed = TRUE
  )
  # Asked after N, the fixed effects keep their place.
  y <- table_regression(
    fe,
    fit_stats_layout = "note",
    show_fit_stats = c("nobs", "fixed_effects")
  )
  expect_match(note_of(y), "N = 32, fixed effects: cyl.", fixed = TRUE)
  # After the name of a model, the lower case of a fragment.
  z <- table_regression(list(A = fe, B = fe), fit_stats_layout = "note")
  expect_match(note_of(z), "A: fixed effects: cyl, N = 32,", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  f <- table_regression(fe, fit_stats_layout = "note")
  expect_match(
    note_of(f),
    "(effets fixes). Effets fixes : cyl ; N = 32 ;",
    fixed = TRUE
  )
})

test_that("note layout: a model without the statistic has no sentence", {
  skip_on_cran()
  skip_if_not_installed("survival")
  m1 <- lm(mpg ~ hp, data = mtcars)
  m2 <- survival::coxph(survival::Surv(mpg) ~ hp, data = mtcars)
  x <- table_regression(
    list(m1, m2),
    fit_stats_layout = "note",
    show_fit_stats = "r2"
  )
  r2 <- formatC(summary(m1)$r.squared, format = "f", digits = 2)
  expect_match(note_of(x), paste0("Model 1: R\u00b2 = ", r2, "."), fixed = TRUE)
  expect_false(grepl("Model 2: R\u00b2", note_of(x), fixed = TRUE))
})

test_that("note layout: no statistic asked, no sentence", {
  skip_on_cran()
  x <- table_regression(
    lm(mpg ~ hp, data = mtcars),
    fit_stats_layout = "note",
    show_fit_stats = FALSE
  )
  expect_identical(
    note_of(x),
    "Note. Linear regression. Std. errors: classical (OLS). CI = confidence interval."
  )
})

test_that(".reg_fit_stats_note() reads the fixed effects without a fit-statistics frame", {
  skip_on_cran()
  args <- list(
    model_ids = "M1",
    refs = "Model 1",
    digits = 2,
    fit_digits = 2,
    ic_digits = 1,
    p_digits = 3,
    decimal_mark = "."
  )
  call_note <- function(aligned, show) {
    do.call(spicy:::.reg_fit_stats_note, c(list(aligned, show), args))
  }
  expect_null(call_note(list(), character(0)))
  aligned <- list(
    fit_stats_aligned = NULL,
    fixef_by_model = list(M1 = c("cyl", "gear"))
  )
  expect_identical(
    call_note(aligned, c("fixed_effects", "r2")),
    "Fixed effects: cyl, gear."
  )
  # A model without fixed effects and without the statistic: no sentence.
  none <- list(
    fit_stats_aligned = data.frame(model_id = "M1", r2 = NA_real_),
    fixef_by_model = list()
  )
  expect_null(call_note(none, c("fixed_effects", "r2")))
})

# ---- abbreviations -------------------------------------------------------

test_that("renamed chi-square columns are defined per test under their labels", {
  skip_on_cran()
  d <- mtcars
  d$cyl <- factor(d$cyl)
  g1 <- suppressWarnings(glm(am ~ hp + cyl, data = d, family = binomial))
  g2 <- suppressWarnings(glm(am ~ wt + cyl, data = d, family = binomial))
  x <- table_regression(
    list(g1, g2),
    vcov = list("classical", "HC3"),
    show_columns = c("b", "partial_chi2", "partial_p"),
    column_labels = c(partial_chi2 = "Chi", partial_p = "Global p")
  )
  nt <- note_of(x)
  expect_match(
    nt,
    "Chi (Model 1) = partial likelihood-ratio chi-squared (Type II)",
    fixed = TRUE
  )
  expect_match(
    nt,
    "Chi (Model 2) = partial Wald chi-squared (Type II)",
    fixed = TRUE
  )
  expect_match(
    nt,
    "Global p (Model 1) = p-value of the partial likelihood-ratio chi-squared (Type II)",
    fixed = TRUE
  )
  expect_match(
    nt,
    "Global p (Model 2) = p-value of the partial Wald chi-squared (Type II)",
    fixed = TRUE
  )
})

test_that("a renamed partial_p over two tests has one definition", {
  skip_on_cran()
  d <- mtcars
  d$cyl <- factor(d$cyl)
  tab <- function(...) {
    note_of(table_regression_outcomes(
      outcomes = list(
        mpg = lm(mpg ~ cyl, d),
        am = glm(am ~ cyl, binomial, d)
      ),
      exposure = cyl,
      show_columns = c("b", "partial_p"),
      column_labels = c(partial_p = "Global p"),
      ...
    ))
  }
  nt <- tab()
  expect_match(
    nt,
    paste(
      "Global p = p-value of the partial F statistic or partial",
      "likelihood-ratio chi-squared (Type II)"
    ),
    fixed = TRUE
  )
  expect_length(gregexpr("Global p = ", nt, fixed = TRUE)[[1L]], 1L)
  withr::local_options(spicy.language = "fr")
  expect_match(
    tab(),
    "(statistique F partielle ou khi-deux partiel du rapport de vraisemblance [type II])",
    fixed = TRUE
  )
})

test_that(".reg_abbrevs_in_use() keeps the items whose symbol the text uses", {
  skip_on_cran()
  full <- list(
    "se",
    spicy:::.abbr("ci", term = "interval", symbol = "Interval"),
    spicy:::.abbr("rmse", term = "error", symbol = ""),
    "aic"
  )
  # "SEs": the plural of a symbol counts; an empty symbol never does.
  out <- spicy:::.reg_abbrevs_in_use(full, list(), "Two Intervals and SEs.")
  expect_identical(out, full[1:2])
  # An item already kept stays, used or not.
  out <- spicy:::.reg_abbrevs_in_use(full, list("aic"), "Nothing here.")
  expect_identical(out, full[4L])
})

test_that("a random-effect block without correlation flags defines sigma", {
  skip_on_cran()
  f <- list(
    coefs = data.frame(estimate_type = "vc"),
    info = list(
      random_effects = list(variance_components = data.frame(group = "g"))
    )
  )
  expect_identical(spicy:::.reg_abbrev_random_effects(list(f)), list("sigma"))
  expect_identical(
    spicy:::.reg_abbrev_random_effects(list(f), re_scale = "variance"),
    list("sigma2")
  )
})

test_that("an exponentiated header the registry does not know names itself", {
  skip_on_cran()
  expect_identical(spicy:::.reg_exp_header_term("Ratio"), "Ratio")
  expect_identical(
    spicy:::.reg_exp_header_term("Ratio", "note_exp_scale_"),
    "Ratio"
  )
})

# ---- exponentiated coefficients of two families --------------------------

test_that("two exponentiated families: the sentence follows the SE and CI columns", {
  skip_on_cran()
  d <- mtcars
  g1 <- suppressWarnings(glm(am ~ hp, data = d, family = binomial))
  g2 <- glm(carb ~ hp, data = d, family = poisson)
  nt <- function(cols) {
    note_of(table_regression(
      list(g1, g2),
      exponentiate = TRUE,
      show_columns = cols
    ))
  }
  lead <- "Coefficients exponentiated and displayed as OR / IRR (per family)"
  se <- "SE on the displayed ratio scale (delta method)"
  ci <- "CI bounds exponentiated"
  a <- nt(c("b", "se", "ci"))
  expect_match(
    a,
    paste0(lead, "; ", se, "; ", ci, " (asymmetric)."),
    fixed = TRUE
  )
  b <- nt(c("b", "se"))
  expect_match(b, paste0(lead, "; ", se, "."), fixed = TRUE)
  expect_false(grepl(ci, b, fixed = TRUE))
  c_ <- nt(c("b", "ci"))
  expect_match(c_, paste0(lead, "; ", ci, "."), fixed = TRUE)
  expect_false(grepl(se, c_, fixed = TRUE))
  e <- nt("b")
  expect_match(e, paste0(lead, ". The (Intercept) row"), fixed = TRUE)
})

# ---- AME notes -----------------------------------------------------------

test_that("the AME quantity skips a frame whose rows carry no level position", {
  skip_on_cran()
  ame_frame <- function(type, pos = TRUE) {
    cf <- data.frame(estimate_type = "ame", is_ref = FALSE, estimate = 0.5)
    if (pos) {
      cf$factor_level_pos <- NA_integer_
    }
    list(coefs = cf, info = list(extras = list(ame_type = type)))
  }
  out <- spicy:::build_ame_quantity_footer_block_from_frames(
    list(ame_frame("unit"), ame_frame("sd", pos = FALSE)),
    show_columns = "ame"
  )
  expect_identical(out, spicy:::spicy_str("note_ame_unit"))
  expect_null(spicy:::build_ame_quantity_footer_block_from_frames(
    list(list(coefs = NULL, info = list())),
    show_columns = "ame"
  ))
})

test_that("footer blocks of a table without models say nothing", {
  skip_on_cran()
  expect_null(spicy:::build_ame_satterthwaite_footer_block_from_frames(
    list(),
    show_columns = "ame_p"
  ))
  expect_null(spicy:::build_re_profile_footer_block_from_frames(list()))
  expect_null(spicy:::build_re_se_unavailable_footer_block_from_frames(list()))
})

# ---- p-value adjustment --------------------------------------------------

test_that("an estimand label replaces its abbreviation only where it appears", {
  skip_on_cran()
  abbr <- spicy:::spicy_str("header_rmst_no_horizon")
  labels <- list(rmst = "Gain")
  txt <- "P-values adjusted for 2 tests (Holm method)."
  expect_identical(spicy:::.p_adjust_estimand_label(txt, "rmst", labels), txt)
  expect_identical(
    spicy:::.p_adjust_estimand_label(
      paste(abbr, "p-values adjusted."),
      "rmst",
      labels
    ),
    "Gain p-values adjusted."
  )
})

test_that("a frame without coefficients enters no family of term tests", {
  skip_on_cran()
  expect_identical(spicy:::.term_test_family_size(list(coefs = NULL)), 0L)
  expect_identical(
    spicy:::.term_test_family_size(list(coefs = data.frame())),
    0L
  )
  expect_null(spicy:::build_term_p_adjust_footer_block_from_frames(
    list(list(coefs = NULL)),
    p_adjust = "holm",
    show_columns = "partial_p"
  ))
})

test_that("an estimand family names its models when another model has none", {
  skip_on_cran()
  refs <- c("Model 1", "Model 2", "Model 3")
  out <- spicy:::.p_adjust_estimands(
    list(rmst = c(2L, 0L, 3L), risk_diff = c(0L, 0L, 0L)),
    refs
  )
  expect_identical(
    out,
    list(rmst = list(m = c(2L, 3L), ref = c("Model 1", "Model 3")))
  )
  # One model with the estimand: its count, unnamed.
  out <- spicy:::.p_adjust_estimands(list(rmst = c(0L, 4L, 0L)), refs)
  expect_identical(out, list(rmst = list(m = 4L, ref = NULL)))
})

# ---- reference levels by model -------------------------------------------

test_that("a model without coefficients gives no reference level", {
  skip_on_cran()
  f1 <- list(
    coefs = data.frame(
      is_ref = c(TRUE, FALSE),
      parent_var = "sex",
      label = c("Men", "Women"),
      term = c("sexMen", "sexWomen")
    )
  )
  f2 <- list(coefs = NULL)
  out <- spicy:::.reg_ref_levels_by_model(list(f1, f2), "sex")
  expect_identical(
    out,
    spicy:::spicy_fmt(
      "note_reference_categories_item",
      spicy:::.reg_ref_level_label("sex", "Men", NULL),
      "Model 1"
    )
  )
  expect_false(grepl("Model 2", out, fixed = TRUE))
})

# ---- i18n ----------------------------------------------------------------

test_that("an empty note gets no lead-in", {
  skip_on_cran()
  expect_null(spicy:::.note_with_prefix(NULL))
  expect_identical(spicy:::.note_with_prefix(""), "")
  expect_identical(
    spicy:::.note_with_prefix("Data: survey."),
    paste0(spicy:::.note_prefix_text(), "Data: survey.")
  )
})
