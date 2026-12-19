# The AME columns asked for a table where some models fill them and others
# cannot (a class or a fit without average marginal effects): the cells of
# the latter stay empty, and one warning per table says so, naming the
# models and the reason when the frame knows it (R/table_regression.R,
# .warn_ame_columns_empty()). A table where no model has an AME is still
# refused. dev/decisions/2026-12-18-grappe-lmer-ame-vide.md

ae_sc <- c("b", "se", "ame", "ame_se")

ae_glm <- function() {
  glm(low ~ age + lwt, data = MASS::birthwt, family = binomial)
}

ae_cox <- function() {
  survival::coxph(
    survival::Surv(time, status) ~ age + sex,
    data = survival::lung
  )
}

# The warnings of an expression, R's deprecation warnings left out.
ae_warnings <- function(expr) {
  ws <- list()
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      if (!inherits(w, "deprecatedWarning")) {
        ws[[length(ws) + 1L]] <<- w
      }
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = ws)
}

ae_empty <- function(ws) {
  Filter(
    function(w) {
      grepl("no average marginal effects", conditionMessage(w), fixed = TRUE)
    },
    ws
  )
}

test_that("a glm beside a coxph: one warning names the Cox model and its absolute-effect columns", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("marginaleffects")
  r <- ae_warnings(table_regression(
    list(ae_glm(), ae_cox()),
    show_columns = ae_sc,
    output = "long"
  ))
  hit <- ae_empty(r$warnings)
  expect_length(hit, 1L)
  expect_s3_class(hit[[1]], "spicy_fallback")
  msg <- conditionMessage(hit[[1]])
  expect_match(
    msg,
    "Model 2 (`coxph`) has no average marginal effects: its AME cells are left empty.",
    fixed = TRUE
  )
  expect_match(msg, "RMST and risk-difference columns", fixed = TRUE)
  # The cells: AME rows for the glm, none for the Cox model.
  long <- as.data.frame(r$value)
  expect_true(any(long$model_id == "M1" & long$estimate_type == "ame"))
  expect_false(any(long$model_id == "M2" & long$estimate_type == "ame"))
})

test_that("models without a reason of their own are named with the class, once per table", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("survival")
  skip_if_not_installed("mlogit")
  skip_if_not_installed("fixest")
  skip_if_not_installed("marginaleffects")
  data("Fishing", package = "mlogit", envir = environment())
  fd <- mlogit::mlogit.data(
    Fishing,
    varying = 2:9,
    shape = "wide",
    choice = "mode"
  )
  ml <- mlogit::mlogit(mode ~ price + catch, data = fd)
  fe <- fixest::feglm(
    low ~ age + lwt | race,
    data = MASS::birthwt,
    family = binomial,
    notes = FALSE
  )
  r <- ae_warnings(table_regression(
    list(ae_glm(), ae_cox(), ml, fe),
    show_columns = ae_sc,
    output = "data.frame"
  ))
  hit <- ae_empty(r$warnings)
  expect_length(hit, 1L)
  msg <- conditionMessage(hit[[1]])
  expect_match(
    msg,
    "Model 2 (`coxph`), Model 3 (`mlogit`) and Model 4 (`fixest`) have no average marginal effects: their AME cells are left empty.",
    fixed = TRUE
  )
  expect_match(
    msg,
    "Model 4 (`fixest`): a GLM with fixed effects",
    fixed = TRUE
  )
  expect_match(
    msg,
    "No average-marginal-effects backend exists for `mlogit`",
    fixed = TRUE
  )
  # A named list names its models.
  r2 <- ae_warnings(table_regression(
    list(Logit = ae_glm(), Choice = ml),
    show_columns = ae_sc,
    output = "data.frame"
  ))
  expect_match(
    conditionMessage(ae_empty(r2$warnings)[[1]]),
    "Choice (`mlogit`) has no average",
    fixed = TRUE
  )
})

test_that("a glmmTMB fit estimated by REML beside a glm: the remedy is named", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- lme4::sleepstudy
  g <- lm(Reaction ~ Days, data = d)
  tm <- glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = d, REML = TRUE)
  r <- ae_warnings(table_regression(
    list(g, tm),
    show_columns = ae_sc,
    output = "data.frame"
  ))
  hit <- ae_empty(r$warnings)
  expect_length(hit, 1L)
  expect_match(
    conditionMessage(hit[[1]]),
    "Refit with `REML = FALSE`",
    fixed = TRUE
  )
})

test_that("the reasons of fixest, plm and flic fits are named", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("plm")
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects")
  d <- mtcars
  ols <- lm(mpg ~ wt + hp, data = d)
  reason <- function(models) {
    r <- ae_warnings(table_regression(
      models,
      show_columns = ae_sc,
      output = "data.frame"
    ))
    hit <- ae_empty(r$warnings)
    expect_length(hit, 1L)
    conditionMessage(hit[[1]])
  }
  iv <- fixest::feols(mpg ~ 1 | hp ~ disp, data = d)
  expect_match(
    reason(list(ols, iv)),
    "without an exogenous regressor",
    fixed = TRUE
  )
  lean <- fixest::feols(mpg ~ wt + hp | cyl, data = d, lean = TRUE)
  expect_match(
    reason(list(ols, lean)),
    "Re-estimate it with `lean = FALSE`",
    fixed = TRUE
  )
  e <- new.env()
  utils::data("Grunfeld", package = "plm", envir = e)
  G <- e$Grunfeld
  piv <- plm::plm(inv ~ value | capital, data = G, model = "within")
  expect_match(
    reason(list(lm(inv ~ value, data = G), piv)),
    "panel model with instruments",
    fixed = TRUE
  )
  sx <- logistf::sex2
  # flic() refits in the global environment: the data are named there.
  fl <- logistf::flic(case ~ age + oc, data = logistf::sex2)
  expect_match(
    reason(list(glm(case ~ age + oc, data = sx, family = binomial), fl)),
    "`logistf::flac()` has the AME",
    fixed = TRUE
  )
})

test_that("no warning when every model has its AME, or without an AME column", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("survival")
  skip_if_not_installed("marginaleffects")
  r <- ae_warnings(table_regression(
    list(ae_glm(), ae_glm()),
    show_columns = ae_sc,
    output = "data.frame"
  ))
  expect_length(ae_empty(r$warnings), 0L)
  r <- ae_warnings(table_regression(
    list(ae_glm(), ae_cox()),
    show_columns = c("b", "se"),
    output = "data.frame"
  ))
  expect_length(ae_empty(r$warnings), 0L)
  # The univariable column carries the AME of its fits, though its frame
  # declares no backend of its own.
  r <- ae_warnings(table_regression_uv(
    MASS::birthwt,
    outcome = "low",
    predictors = c("age", "lwt"),
    family = binomial,
    show_columns = ae_sc,
    output = "data.frame"
  ))
  expect_length(ae_empty(r$warnings), 0L)
})

test_that("a table where no model has an AME is still refused, stacked panels included", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("marginaleffects")
  expect_error(
    table_regression(ae_cox(), show_columns = ae_sc),
    class = "spicy_invalid_input"
  )
  # Each panel of a stacked table is the table of its model alone.
  expect_error(
    table_regression(
      list(ae_glm(), ae_cox()),
      show_columns = ae_sc,
      layout = "stacked"
    ),
    class = "spicy_invalid_input"
  )
})
