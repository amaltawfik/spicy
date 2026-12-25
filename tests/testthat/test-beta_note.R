# The note of a standardized table defines beta by what the computation did:
# the method that ran (a refit can fall back to "posthoc", a mixed model is
# always refitted) and the scale of the outcome.

# The fixtures of helper-class-fixtures.R whose class has standardized
# coefficients: TRUE when the computation standardizes the outcome (the
# beta of x is B x SD(X)/SD(Y)), FALSE when it leaves it on its scale
# (B x SD(X)). Every other class refuses `standardized`.
.BETA_FIXTURES <- c(
  lm = TRUE,
  lm_weighted = TRUE,
  glm_gaussian = FALSE,
  glm_logit = FALSE,
  glm_probit = FALSE,
  glm_poisson = FALSE,
  glm_gamma = FALSE,
  glm_quasi = FALSE,
  glm.nb = FALSE,
  brglm_mean = FALSE,
  brglm_ml = FALSE,
  lmer = TRUE,
  lmer_ml = TRUE,
  glmer = FALSE,
  glmer_nb = FALSE,
  glmmTMB = TRUE,
  glmmTMB_reml = TRUE,
  glmmTMB_zi = FALSE,
  glmmTMB_hurdle = FALSE,
  glmmTMB_disp = TRUE,
  glmmTMB_nbinom2 = FALSE,
  glmmTMB_nbinom1 = FALSE,
  glmmTMB_beta = FALSE,
  lme = TRUE,
  lme_contrasts = TRUE,
  stanreg = TRUE,
  brmsfit = TRUE
)

# A table of B and beta. The warnings of the fits (a fallback, a singular
# fit) are not what these tests read.
.beta_table <- function(fit, method, ...) {
  drop <- function(w) invokeRestart("muffleWarning")
  withCallingHandlers(
    table_regression(
      fit,
      standardized = method,
      show_columns = c("b", "beta"),
      ...
    ),
    spicy_fallback = drop,
    spicy_caveat = drop
  )
}
.beta_note <- function(fit, method) attr(.beta_table(fit, method), "note")

test_that("the table of the classes with betas names fixtures that exist", {
  skip_on_cran()
  expect_identical(
    setdiff(names(.BETA_FIXTURES), names(.CLASS_FIXTURES)),
    character(0)
  )
})

for (id in names(.CLASS_FIXTURES)) {
  test_that(paste0("the note says how the beta is computed: ", id), {
    skip_on_cran()
    fit <- .class_fixture(id)
    stan <- isTRUE(.CLASS_FIXTURES[[id]]$stan)
    for (method in if (stan) "posthoc" else c("refit", "posthoc")) {
      if (!id %in% names(.BETA_FIXTURES)) {
        expect_error(
          .beta_table(fit, method),
          class = "spicy_unsupported_standardized"
        )
        next
      }
      term <- if (stan) "Days" else "x"
      tab <- as.data.frame(.beta_table(fit, method, output = "long"))
      est <- function(type) {
        tab$estimate[tab$estimate_type == type & tab$term == term][1L]
      }
      ratio <- est("beta") / est("B")
      expect_true(is.finite(ratio))
      d <- if (stan) lme4::sleepstudy else .class_fixture_data()
      scaled <- .BETA_FIXTURES[[id]]
      # The two scales are 10% apart or more; the weighted SDs of a
      # weighted fit and the optimum of a mixed refit move them less.
      expect_equal(
        ratio,
        stats::sd(d[[term]]) /
          if (scaled) stats::sd(d[[if (stan) "Reaction" else "y"]]) else 1,
        tolerance = 0.05
      )
      note <- .beta_note(fit, method)
      expect_match(
        note,
        nb("\u03B2 = standardized coefficient ("),
        fixed = TRUE
      )
      expect_identical(
        grepl("outcome not standardized", note, fixed = TRUE),
        !scaled
      )
    }
  })
}

test_that("the beta of a mixed model is defined by the refit that computes it", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .class_fixture_data()
  lin <- lme4::lmer(y ~ x * z + (1 | g), d)
  logit <- .class_fixture("glmer")
  for (method in c("posthoc", "basic", "smart", "pseudo")) {
    expect_identical(.beta_note(lin, method), .beta_note(lin, "refit"))
    expect_identical(.beta_note(logit, method), .beta_note(logit, "refit"))
  }
  note <- .beta_note(lin, "posthoc")
  expect_match(note, "(\"refit\": outcome and numeric", fixed = TRUE)
  expect_match(note, "after refit on z-scored data", fixed = TRUE)
  # Beside an lm that uses the method asked for: one sentence per model.
  both <- .beta_note(list(stats::lm(y ~ x * z, d), lin), "posthoc")
  expect_match(
    both,
    "Model 1: standardized \u03B2: interaction / transformed terms",
    fixed = TRUE
  )
  expect_match(
    both,
    "Model 2: standardized \u03B2: after refit on z-scored data",
    fixed = TRUE
  )
  expect_match(
    both,
    nb("\u03B2 (Model 1) = standardized coefficient (\"posthoc\": B"),
    fixed = TRUE
  )
  expect_match(
    both,
    nb("\u03B2 (Model 2) = standardized coefficient (\"refit\": outcome"),
    fixed = TRUE
  )
})

test_that("a refit that falls back defines the beta by the algebraic method", {
  skip_on_cran()
  d <- .class_fixture_data()
  lin <- stats::lm(y ~ x + factor(id %% 3), d)
  logit <- stats::glm(yb ~ x + factor(id %% 3), stats::binomial(), d)
  note <- .beta_note(lin, "refit")
  expect_match(note, "\"refit\" failed; algebraic (posthoc)", fixed = TRUE)
  expect_match(note, "(\"posthoc\": B \u00D7 SD(X)/SD(Y)", fixed = TRUE)
  expect_no_match(note, "z-scored", fixed = TRUE)
  expect_match(
    .beta_note(logit, "refit"),
    "(\"posthoc\": B \u00D7 SD(X) for numeric predictors, B for factor",
    fixed = TRUE
  )
})

test_that("a table without any beta defines none", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .class_fixture_data()
  # The refit on z-scored data declines exp(x).
  fit <- lme4::lmer(y ~ exp(x) + (1 | g), d)
  expect_warning(
    tab <- table_regression(
      fit,
      standardized = "refit",
      show_columns = c("b", "beta")
    ),
    "Standardized coefficients unavailable",
    class = "spicy_fallback"
  ) |>
    expect_warning("non-additive terms", class = "spicy_caveat")
  expect_no_match(attr(tab, "note"), "\u03B2", fixed = TRUE)
  # Beside a model that has its betas, the definition stays; the sentence
  # on the transformed terms, which only the first model has, goes.
  both <- .beta_note(list(fit, stats::lm(y ~ x, d)), "refit")
  expect_match(both, nb("\u03B2 = standardized coefficient ("), fixed = TRUE)
  expect_no_match(both, "Standardized \u03B2:", fixed = TRUE)
})
