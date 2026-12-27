# The column `vcov` of the registry is the contract of each class: on the
# fixtures of helper-class-fixtures.R, a value of .VCOV_MODES is accepted
# if and only if the cell of the class lists it, and a refusal is a
# classed error. dev/decisions/2026-11-19-capability-registry.md.

# The values a fixture refuses although its class cell lists them, each
# with its reason: the parenthesis of the cell, for the fits it names.
vc_refused <- list(
  ivreg_AER = list(
    vcov = c("HC2", "HC3", "HC4", "HC5"),
    why = "AER takes a leverage other than that of the second stage"
  ),
  plm_between = list(
    vcov = c("CR0", "CR1", "CR2", "CR3", "CR1S"),
    why = "a between model has one row per individual"
  ),
  plm_iv = list(
    vcov = c("CR2", "CR3"),
    why = "clubSandwich misses the first stage of an instrumented plm fit"
  ),
  plm_weighted = list(
    vcov = c("CR0", "CR1", "CR2", "CR3"),
    why = "clubSandwich reads a weighted within plm fit without its weights"
  ),
  glmmTMB_reml = list(
    vcov = c("CR0", "CR1"),
    why = "glmmTMB's sandwich is defined for maximum-likelihood fits only"
  ),
  glmmTMB_ordinal = list(
    vcov = c("CR0", "CR1"),
    why = "glmmTMB's sandwich does not cover the cut-points"
  ),
  lmer_ml = list(
    vcov = "kenward-roger",
    why = "the Kenward-Roger method is defined for a fit by REML"
  ),
  lme_contrasts = list(
    vcov = c("CR0", "CR1", "CR2", "CR3"),
    why = "clubSandwich rebuilds the design with the session contrasts"
  ),
  clm_scale = list(
    vcov = c("HC0", "CR1"),
    why = "ordinal has no estimating functions for the scale part"
  ),
  clm_nominal = list(
    vcov = c("HC0", "CR1"),
    why = "ordinal has no estimating functions for the nominal part"
  ),
  zeroinfl_negbin = list(
    vcov = "CR1",
    why = "the sandwich of pscl leaves out the score of theta"
  ),
  hurdle_negbin = list(
    vcov = "CR1",
    why = "the sandwich of pscl leaves out the score of theta"
  ),
  cph = list(
    vcov = "CR0",
    why = "rms::robcov() needs a fit with x = TRUE, y = TRUE"
  ),
  ols = list(
    vcov = "CR0",
    why = "rms::robcov() needs a fit with x = TRUE, y = TRUE"
  ),
  lrm = list(
    vcov = "CR0",
    why = "rms::robcov() needs a fit with x = TRUE, y = TRUE"
  ),
  lrm_ordinal = list(
    vcov = "CR0",
    why = "rms::robcov() needs a fit with x = TRUE, y = TRUE"
  ),
  rms_Glm = list(
    vcov = "CR0",
    why = "rms::robcov() needs a fit with x = TRUE, y = TRUE"
  ),
  rms_Glm_logit = list(
    vcov = "CR0",
    why = "rms::robcov() needs a fit with x = TRUE, y = TRUE"
  ),
  gam_betar = list(
    vcov = "CR1",
    why = "the sandwich of an mgcv fit covers the glm families and nb() only"
  )
)

.refusal_reset("vcov")

vc_call <- function(fit, id, mode) {
  args <- list(fit, vcov = mode, output = "data.frame")
  clu <- .CLASS_FIXTURES[[id]]$cluster
  if (grepl("^CR", mode) && !is.null(clu)) {
    args$cluster <- if (is.function(clu)) clu(fit) else clu
  }
  if (mode == "bootstrap") {
    args$boot_n <- 20L
  }
  suppressWarnings(suppressMessages(do.call(table_regression, args)))
}

test_that("every vcov cell parses to values of .VCOV_MODES", {
  reg <- .supported_models_registry()
  for (cell in reg$vcov) {
    toks <- .reg_cell_tokens(cell)
    expect_true("classical" %in% toks, label = cell)
    expect_true(all(toks %in% .VCOV_MODES), label = cell)
  }
  expect_true(all(names(vc_refused) %in% names(.CLASS_FIXTURES)))
  for (id in names(vc_refused)) {
    cl <- .CLASS_FIXTURES[[id]]$class
    expect_true(all(
      vc_refused[[id]]$vcov %in% .reg_cell_tokens(reg$vcov[reg$class == cl])
    ))
  }
})

# A parenthesis that begins with "classical only" reduces its cell, and
# the classes whose cell has one are those with a predicate.
test_that("the 'classical only' cells are those of the predicate table", {
  only <- names(.REG_VCOV)[grepl("(classical only", .REG_VCOV, fixed = TRUE)]
  expect_setequal(names(.REG_VCOV_CLASSICAL_ONLY), only)
  expect_identical(
    unname(vapply(
      .REG_VCOV[only],
      function(cell) {
        lengths(regmatches(
          cell,
          gregexpr("(classical only", cell, fixed = TRUE)
        ))
      },
      integer(1)
    )),
    rep(1L, length(only))
  )
})

# The gate reads the cell of the first class of the fit: a subclass
# outside the registry, admitted by inheritance, keeps `classical`, and
# the aliases read the cell of their registry class. A subclass is
# admitted only from .VERIFIED_SUBCLASSES (2026-12-18): logbin is one,
# outside the registry.
test_that("the vcov gate reads the first class of the fit and its aliases", {
  g <- glm(am ~ wt, binomial, mtcars)
  class(g) <- c("logbin", class(g))
  expect_identical(.robust_vcov_support(g), "classical")
  err <- expect_error(
    table_regression(g, vcov = "HC1"),
    class = "spicy_unsupported_vcov"
  )
  expect_match(
    conditionMessage(err),
    "`vcov = \"HC1\"` is not available for `logbin` models.",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err),
    "This class supports: classical. See ?table_regression_glm.",
    fixed = TRUE
  )
  expect_true(all(.REG_VCOV_ALIAS %in% names(.REG_VCOV)))
  expect_true(all(.REG_VCOV_AT_COMPUTE %in% names(.REG_VCOV_CLASSICAL_ONLY)))
  for (a in names(.REG_VCOV_ALIAS)) {
    expect_identical(
      .reg_vcov_class(structure(list(), class = a)),
      .REG_VCOV_ALIAS[[a]]
    )
  }
})

for (id in names(.CLASS_FIXTURES)) {
  local({
    id <- id
    test_that(paste0("the registry gives the vcov values of ", id), {
      skip_on_cran()
      fit <- .class_fixture(id)
      cl <- .CLASS_FIXTURES[[id]]$class
      ok <- setdiff(.reg_vcov_values(cl), vc_refused[[id]]$vcov)
      # The reader at the level of the fit gives the same values.
      expect_identical(.reg_vcov_values(cl, fit), ok, label = id)
      for (m in .VCOV_MODES) {
        res <- tryCatch(
          {
            vc_call(fit, id, m)
            "accepted"
          },
          spicy_error = function(e) {
            .refusal_note("vcov", id, paste0("vcov = \"", m, "\""), e)
            "refused"
          }
        )
        expect_identical(
          res,
          if (m %in% ok) "accepted" else "refused",
          label = paste(id, m)
        )
      }
      .refusal_ran("vcov", id)
    })
  })
}

# The text and the class of every refusal above, frozen
# (helper-refusal-log.R). The Stan fixtures, swept on local runs only,
# have a snapshot of their own.
test_that("the refusals of the vcov sweep keep their text and class", {
  skip_on_cran()
  .refusal_snapshot("vcov", .refusal_ids())
})

test_that("the refusals of the vcov sweep keep their text and class: Stan", {
  .skip_unless_local_stan()
  .refusal_snapshot("vcov", .refusal_ids(stan = TRUE))
})

# Two more messages of the variances, on every fixture: what a `cluster`
# passed with the default `vcov` gets (a warning, or a refusal), and the
# refusal of an unknown value with its list of valid ones.
.refusal_reset("vcov_args")

vc_args_cases <- function(fit, id) {
  clu <- .CLASS_FIXTURES[[id]]$cluster
  list(
    "cluster with vcov = \"classical\"" = list(
      cluster = if (is.null(clu)) {
        rep(1:2, length.out = .spicy_nobs(fit))
      } else if (is.function(clu)) {
        clu(fit)
      } else {
        clu
      }
    ),
    "vcov = \"HC9\"" = list(vcov = "HC9")
  )
}

for (id in names(.CLASS_FIXTURES)) {
  local({
    id <- id
    test_that(paste0("the cluster and unknown-vcov messages of ", id), {
      skip_on_cran()
      fit <- .class_fixture(id)
      cases <- vc_args_cases(fit, id)
      for (key in names(cases)) {
        tryCatch(
          withCallingHandlers(
            suppressMessages(do.call(
              table_regression,
              c(list(fit, output = "data.frame"), cases[[key]])
            )),
            warning = function(w) {
              if (
                inherits(w, "spicy_warning") &&
                  grepl("`cluster`", conditionMessage(w))
              ) {
                .refusal_note("vcov_args", id, key, w, kind = "warning")
              }
              invokeRestart("muffleWarning")
            }
          ),
          spicy_error = function(e) .refusal_note("vcov_args", id, key, e)
        )
      }
      .refusal_ran("vcov_args", id)
      succeed()
    })
  })
}

test_that("the cluster and unknown-vcov messages keep their text and class", {
  skip_on_cran()
  .refusal_snapshot("vcov_args", .refusal_ids())
})

test_that("the cluster and unknown-vcov messages keep their text and class: Stan", {
  .skip_unless_local_stan()
  .refusal_snapshot("vcov_args", .refusal_ids(stan = TRUE))
})
