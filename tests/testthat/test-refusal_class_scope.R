# A refusal says what the class of the model lacks and proposes only what
# that class takes: the values come from the registry
# (R/table_regression_models.R), never from a list written in the message.
# Three refusals that used to propose a remedy foreign to the fit
# (dev/decisions/2026-12-17-divers.md): `ci_method = "profile"`,
# `df = "clusters"` without a variance by clusters, and the `"r2"` /
# `"adj_r2"` columns.

rcs_msg <- function(expr, class) {
  conditionMessage(expect_error(expr, class = class))
}

# ---- ci_method = "profile" -------------------------------------------------

test_that("profile: a class with the classical variance alone is offered no vcov", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  msg <- rcs_msg(
    table_regression(
      MASS::rlm(mpg ~ wt + hp, data = mtcars),
      ci_method = "profile"
    ),
    "spicy_invalid_input"
  )
  expect_match(msg, "not available for `rlm` fits", fixed = TRUE)
  expect_match(msg, "Use `ci_method = \"wald\"` (default).", fixed = TRUE)
  expect_no_match(msg, "vcov", fixed = TRUE)
  # Neither a class nor a variance foreign to the fit.
  expect_no_match(msg, "`glm`", fixed = TRUE)
  expect_no_match(msg, "polr", fixed = TRUE)
  expect_no_match(msg, "robust", fixed = TRUE)
})

test_that("profile: lmrob is offered no vcov either", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  msg <- rcs_msg(
    table_regression(
      robustbase::lmrob(mpg ~ wt + hp, data = mtcars),
      ci_method = "profile"
    ),
    "spicy_invalid_input"
  )
  expect_match(msg, "not available for `lmrob` fits", fixed = TRUE)
  expect_no_match(msg, "vcov", fixed = TRUE)
})

test_that("profile: an lm is offered the variances of its registry cell", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  msg <- rcs_msg(
    table_regression(fit, ci_method = "profile"),
    "spicy_invalid_input"
  )
  offered <- setdiff(.vcov_cited(fit)$values, "classical")
  expect_true(all(c("HC3", "CR2", "bootstrap") %in% offered))
  expect_match(msg, .fmt_and(.quote_val(offered), conj = "or"), fixed = TRUE)
})

test_that("profile: a panel model is offered what its estimator takes", {
  skip_on_cran()
  skip_if_not_installed("plm")
  data("Grunfeld", package = "plm", envir = environment())
  within <- plm::plm(inv ~ value + capital, data = Grunfeld, model = "within")
  msg <- rcs_msg(
    table_regression(within, ci_method = "profile"),
    "spicy_invalid_input"
  )
  expect_match(
    msg,
    "\"CR0\", \"CR1\", \"CR2\", \"CR3\" or \"CR1S\".",
    fixed = TRUE
  )
  expect_no_match(msg, "HC", fixed = TRUE)
  # A between model takes the classical variance alone.
  between <- plm::plm(inv ~ value + capital, data = Grunfeld, model = "between")
  msg <- rcs_msg(
    table_regression(between, ci_method = "profile"),
    "spicy_invalid_input"
  )
  expect_no_match(msg, "vcov", fixed = TRUE)
})

test_that("profile: a univariable screen of glm fits takes it", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  # The screen is judged by the fits it wraps: it was refused as a class
  # of its own.
  out <- table_regression_uv(
    mtcars,
    am,
    c(wt, hp),
    method = "glm",
    multivariable = FALSE,
    ci_method = "profile",
    output = "data.frame"
  )
  ref <- suppressMessages(suppressWarnings(stats::confint(
    glm(am ~ wt, data = mtcars, family = binomial)
  )))["wt", ]
  row <- out[out$variable == "wt", ]
  expect_equal(
    unname(unlist(row[grep("CI LL", names(row))])),
    unname(ref[[1L]])
  )
  expect_equal(
    unname(unlist(row[grep("CI UL", names(row))])),
    unname(ref[[2L]])
  )
  # A screen of lm fits is refused, as an lm is.
  expect_error(
    table_regression_uv(mtcars, mpg, c(wt, hp), ci_method = "profile"),
    "not available for `lm` fits",
    class = "spicy_invalid_input"
  )
})

test_that("profile: a screen of outcomes of glm fits takes it", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  out <- table_regression_outcomes(
    mtcars,
    outcomes = c(am, vs),
    exposure = mpg,
    method = "glm",
    ci_method = "profile",
    output = "data.frame"
  )
  ref <- suppressMessages(suppressWarnings(stats::confint(
    glm(vs ~ mpg, data = mtcars, family = binomial)
  )))["mpg", ]
  row <- out[out$variable == "vs", ]
  expect_equal(
    unname(unlist(row[grep("CI LL", names(row))])),
    unname(ref[[1L]])
  )
  expect_equal(
    unname(unlist(row[grep("CI UL", names(row))])),
    unname(ref[[2L]])
  )
})

# ---- df = "clusters" without a variance by clusters ------------------------

test_that("df = \"clusters\": a panel model is told to set a CR* vcov, not `cluster`", {
  skip_on_cran()
  skip_if_not_installed("plm")
  skip_if_not_installed("broom")
  data("Grunfeld", package = "plm", envir = environment())
  within <- plm::plm(inv ~ value + capital, data = Grunfeld, model = "within")
  msg <- rcs_msg(
    table_regression(within, df = "clusters"),
    "spicy_unsupported"
  )
  expect_match(
    msg,
    "\"CR0\", \"CR1\", \"CR2\", \"CR3\" or \"CR1S\"",
    fixed = TRUE
  )
  expect_match(msg, "Set `vcov` to one of these", fixed = TRUE)
  expect_no_match(msg, "Pass `cluster`", fixed = TRUE)
  expect_no_match(msg, "bootstrap", fixed = TRUE)
  # The advice holds: with CR1S and no `cluster`, the df are the
  # individuals less one.
  td <- broom::tidy(
    table_regression(within, vcov = "CR1S", df = "clusters")
  )
  td <- td[td$estimate_type %in% "B" & is.finite(td$std.error), ]
  expect_equal(unname(td$df), rep(nlevels(factor(Grunfeld$firm)) - 1, 2L))
  # A between model has no variance by clusters.
  between <- plm::plm(inv ~ value + capital, data = Grunfeld, model = "between")
  msg <- rcs_msg(
    table_regression(between, df = "clusters"),
    "spicy_unsupported"
  )
  expect_match(msg, "takes no variance computed by clusters", fixed = TRUE)
})

test_that("df = \"clusters\": each class is offered its own variances by clusters", {
  skip_on_cran()
  skip_if_not_installed("survival")
  msg <- rcs_msg(
    table_regression(
      survival::coxph(
        survival::Surv(time, status) ~ age,
        data = survival::lung
      ),
      df = "clusters"
    ),
    "spicy_unsupported"
  )
  expect_match(msg, "with `cluster`: \"CR0\".", fixed = TRUE)
  expect_no_match(msg, "CR1S", fixed = TRUE)
  expect_no_match(msg, "jackknife", fixed = TRUE)
  msg <- rcs_msg(
    table_regression(lm(mpg ~ wt, data = mtcars), df = "clusters"),
    "spicy_unsupported"
  )
  expect_match(
    msg,
    "\"CR0\", \"CR1\", \"CR2\", \"CR3\", \"CR1S\", \"bootstrap\" or \"jackknife\"",
    fixed = TRUE
  )
  expect_match(msg, "Pass `cluster` with one of these `vcov`", fixed = TRUE)
})

test_that("df = \"clusters\": a mixed model is told to pass `cluster`, and that works", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("broom")
  ss <- lme4::sleepstudy
  # glmmTMB takes CR0 and CR1 without `cluster` (its top-level grouping
  # factor), but `df = "clusters"` counts the clusters of `cluster`: the
  # advice to pass it is the true one, and following it works.
  tmb <- glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = ss)
  msg <- rcs_msg(
    table_regression(tmb, vcov = "CR1", df = "clusters"),
    "spicy_unsupported"
  )
  expect_match(msg, "with `cluster`: \"CR0\" or \"CR1\".", fixed = TRUE)
  expect_match(msg, "Pass `cluster` with one of these `vcov`", fixed = TRUE)
  td <- broom::tidy(
    table_regression(tmb, vcov = "CR1", cluster = ss$Subject, df = "clusters")
  )
  td <- td[td$estimate_type %in% "B" & is.finite(td$std.error), ]
  expect_equal(unname(td$df), rep(nlevels(ss$Subject) - 1, nrow(td)))
  # lmer needs `cluster` for its CR* variances too.
  fl <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = ss)
  msg <- rcs_msg(table_regression(fl, df = "clusters"), "spicy_unsupported")
  expect_match(msg, "\"CR0\", \"CR1\", \"CR2\" or \"CR3\"", fixed = TRUE)
  expect_match(msg, "Pass `cluster` with one of these `vcov`", fixed = TRUE)
})

test_that("df = \"clusters\": a fit by clusters is told the argument of its own class", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("estimatr")
  msg <- rcs_msg(
    table_regression(
      fixest::feols(mpg ~ wt | cyl, data = mtcars),
      df = "clusters"
    ),
    "spicy_unsupported"
  )
  expect_match(msg, "Refit with `cluster = ~<variable>`", fixed = TRUE)
  expect_no_match(msg, "estimatr", fixed = TRUE)
  expect_no_match(msg, "mmrm", fixed = TRUE)
  msg <- rcs_msg(
    table_regression(
      estimatr::lm_robust(mpg ~ wt, data = mtcars),
      df = "clusters"
    ),
    "spicy_unsupported"
  )
  expect_match(msg, "Refit with `clusters = <variable>`", fixed = TRUE)
  expect_no_match(msg, "fixest", fixed = TRUE)
  expect_no_match(msg, "mmrm", fixed = TRUE)
})

test_that("df = \"clusters\": an mmrm fit is told to refit with an empirical variance", {
  skip_on_cran()
  skip_if_not_installed("mmrm")
  fit <- mmrm::mmrm(
    FEV1 ~ ARMCD + AVISIT + us(AVISIT | USUBJID),
    data = mmrm::fev_data
  )
  msg <- rcs_msg(table_regression(fit, df = "clusters"), "spicy_unsupported")
  expect_match(msg, "Refit with `vcov = \"Empirical\"`", fixed = TRUE)
  expect_no_match(msg, "estimatr", fixed = TRUE)
  expect_no_match(msg, "fixest", fixed = TRUE)
})

# ---- The "r2" and "adj_r2" columns ----------------------------------------

test_that("r2 column: a class without an R-squared is asked to drop the token", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  gls <- nlme::gls(mpg ~ wt, data = mtcars)
  msg <- rcs_msg(
    table_regression(gls, show_columns = c("b", "r2")),
    "spicy_invalid_input"
  )
  expect_match(msg, "This class has no R\u00B2 in spicy", fixed = TRUE)
  expect_match(msg, "Drop the token.", fixed = TRUE)
  expect_no_match(msg, "coxph", fixed = TRUE)
  expect_no_match(msg, "pseudo", fixed = TRUE)
  skip_if_not_installed("survival")
  cox <- survival::coxph(
    survival::Surv(time, status) ~ age,
    data = survival::lung
  )
  msg <- rcs_msg(
    table_regression(list(gls, cox), show_columns = c("b", "r2")),
    "spicy_invalid_input"
  )
  # The concordance of the Cox model is proposed, and the row works.
  expect_match(
    msg,
    "These classes have no R\u00B2 in spicy. The concordance is a fit-statistics row",
    fixed = TRUE
  )
  expect_no_match(msg, "Drop the token", fixed = TRUE)
  msg <- rcs_msg(
    table_regression(cox, show_columns = c("b", "r2")),
    "spicy_invalid_input"
  )
  expect_match(
    msg,
    "This class has no R\u00B2 in spicy. Its concordance is a fit-statistics row: `show_fit_stats = \"concordance\"`.",
    fixed = TRUE
  )
  expect_no_error(table_regression(cox, show_fit_stats = "concordance"))
})

test_that("r2 column: mmrm is asked to drop the token", {
  skip_on_cran()
  skip_if_not_installed("mmrm")
  fit <- mmrm::mmrm(
    FEV1 ~ ARMCD + AVISIT + us(AVISIT | USUBJID),
    data = mmrm::fev_data
  )
  msg <- rcs_msg(
    table_regression(fit, show_columns = c("b", "r2")),
    "spicy_invalid_input"
  )
  expect_match(msg, "Drop the token.", fixed = TRUE)
  expect_no_match(msg, "coxph", fixed = TRUE)
})

test_that("r2 column: the R-squared rows of the class are proposed, and work", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("plm")
  skip_if_not_installed("robustbase")
  data("Grunfeld", package = "plm", envir = environment())
  fits <- list(
    feols = fixest::feols(mpg ~ wt | cyl, data = mtcars),
    within = plm::plm(inv ~ value + capital, data = Grunfeld, model = "within"),
    lmrob = robustbase::lmrob(mpg ~ wt + hp, data = mtcars),
    gamma = glm(mpg ~ wt, data = mtcars, family = Gamma(link = "log")),
    logit = glm(am ~ wt, data = mtcars, family = binomial)
  )
  wanted <- list(
    feols = c("r2", "adj_r2", "within_r2"),
    within = c("r2", "within_r2", "between_r2", "overall_r2"),
    lmrob = c("r2_robust", "adj_r2_robust"),
    gamma = "r2_deviance",
    logit = c("pseudo_r2_mcfadden", "pseudo_r2_nagelkerke", "pseudo_r2_tjur")
  )
  for (nm in names(fits)) {
    msg <- rcs_msg(
      table_regression(fits[[nm]], show_columns = c("b", "adj_r2")),
      "spicy_invalid_input"
    )
    shown <- if (length(wanted[[nm]]) > 1L) {
      .fmt_tokens(wanted[[nm]], conj = "or")
    } else {
      .quote_val(wanted[[nm]])
    }
    expect_match(msg, shown, fixed = TRUE, label = nm)
    expect_no_match(msg, "coxph", fixed = TRUE)
    expect_no_match(msg, "glmrob", fixed = TRUE)
    # Only the discrete family hears of pseudo-R-squared.
    if (nm == "logit") {
      expect_match(msg, "only pseudo-R\u00B2 measures exist", fixed = TRUE)
    } else {
      expect_no_match(msg, "pseudo", fixed = TRUE)
    }
    # Each proposed row is given by the fit.
    expect_no_error(
      table_regression(fits[[nm]], show_fit_stats = c("nobs", wanted[[nm]]))
    )
  }
  msg <- rcs_msg(
    table_regression(fits$gamma, show_columns = c("b", "r2")),
    "spicy_invalid_input"
  )
  expect_match(
    msg,
    "`show_fit_stats = c(\"nobs\", \"r2_deviance\")`",
    fixed = TRUE
  )
})

test_that("r2 column: a fit outside the registry is told it has no R2", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("broom")
  f <- rms::orm(mpg ~ wt, data = mtcars)
  msg <- rcs_msg(
    table_regression(f, fallback = "broom", show_columns = c("b", "r2")),
    "spicy_invalid_input"
  )
  expect_match(msg, "This class has no R\u00B2 in spicy", fixed = TRUE)
  expect_match(msg, "Drop the token.", fixed = TRUE)
})

# ---- Variance-explained tokens on glm fits ---------------------------------

test_that("partial_eta2: two glm fits whose partial chi-square tests differ are told neither", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  ml <- glm(am ~ wt, data = mtcars, family = binomial)
  br <- glm(
    am ~ wt,
    data = mtcars,
    family = binomial,
    method = brglm2::brglmFit
  )
  refusal <- function(models) {
    rcs_msg(
      table_regression(models, show_columns = c("b", "partial_eta2")),
      "spicy_invalid_input"
    )
  }
  # Alone, each fit is told the test its partial chi-square is.
  expect_match(
    refusal(ml),
    "partial likelihood-ratio chi-square",
    fixed = TRUE
  )
  expect_match(refusal(br), "partial Wald chi-square", fixed = TRUE)
  # Side by side the column would hold both tests: the message names none.
  both <- refusal(list(ml, br))
  expect_match(both, "(Type-II partial chi-square;", fixed = TRUE)
  expect_no_match(both, "Wald", fixed = TRUE)
  expect_no_match(both, "likelihood-ratio", fixed = TRUE)
})
