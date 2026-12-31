# ---------------------------------------------------------------------------
# Non-convergence disclosure: glmmTMB fits (sections 1-7), then every
# other class whose fitted object keeps a verdict (sections 8-10).
#
# A glmmTMB fit that stopped before converging keeps its STARTING values
# (every coefficient at 1.00) and used to print them in full, in silence:
# the degeneracy guard removed the NaN uncertainty, but nothing said the
# optimizer never arrived. The table now carries a footer note and the
# build raises a classed warning (spicy_nonconvergence, under
# spicy_caveat). The estimates still print -- they are what the object
# holds, and the note says what they are worth.
#
# The criterion is glmmTMB's own, from finalizeTMB(): a non-zero
# fit$fit$convergence, or a non-positive-definite Hessian
# (isFALSE(fit$sdr$pdHess), read AFTER glmmTMB's own numDeriv rescue).
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_glmmTMB_nonconverged <- function() {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  # Deterministic: the optimizer is capped at one iteration and one
  # function evaluation, so it cannot reach a solution whatever the
  # platform's numerics.
  suppressWarnings(glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy,
    control = glmmTMB::glmmTMBControl(
      optCtrl = list(iter.max = 1, eval.max = 1)
    )
  ))
}

# The words of the note for the optimizer's verdict of `fit`: nlminb's
# PORT codes 9 and 10 (the evaluation and the iteration limits, reached
# by the capped fixture) are worded by spicy, any other message passes
# verbatim. `english`: the registry's English default, as the condition
# reads it.
.nc_glmmTMB_kind <- function(fit) {
  msg <- fit$fit$message
  if (grepl("without convergence (10)", msg, fixed = TRUE)) {
    "iterations"
  } else if (grepl("without convergence (9)", msg, fixed = TRUE)) {
    "evaluations"
  } else {
    "engine_message"
  }
}
.nc_glmmTMB_words <- function(fit, english = FALSE) {
  kind <- .nc_glmmTMB_kind(fit)
  if (kind == "engine_message") {
    return(fit$fit$message)
  }
  key <- paste0("note_nonconvergence_", kind)
  if (english) unname(spicy:::.spicy_strings[[key]]) else spicy:::spicy_str(key)
}

.fit_glmmTMB_converged <- function() {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
}


# ---- 1. The fixture really does trip glmmTMB's own flags ----------------

test_that("the capped fit trips both of glmmTMB's convergence flags", {
  fit <- .fit_glmmTMB_nonconverged()
  # If either of these stops holding, the fixture no longer tests what
  # the note is keyed on.
  expect_false(identical(as.numeric(fit$fit$convergence), 0))
  expect_false(isTRUE(fit$sdr$pdHess))
})


# ---- 2. The note names the fact, and names glmmTMB's own diagnosis ------

test_that("a non-converged glmmTMB carries a convergence note", {
  fit <- .fit_glmmTMB_nonconverged()
  out <- paste(
    capture.output(print(suppressWarnings(table_regression(fit)))),
    collapse = "\n"
  )
  expect_match(out, "Model convergence problem:", fixed = TRUE)
  # The optimizer's verdict, and the Hessian verdict.
  expect_match(out, .nc_glmmTMB_words(fit), fixed = TRUE)
  expect_match(out, "non-positive-definite Hessian matrix", fixed = TRUE)
  # What the printed numbers are.
  expect_match(
    out,
    "The estimates are the values the optimizer stopped at, not a converged fit.",
    fixed = TRUE
  )
  # And they ARE still printed: the object's starting values, all 1.00.
  expect_match(out, "(Intercept)", fixed = TRUE)
  expect_match(out, "Days", fixed = TRUE)

  # No suppressWarnings: the builder is pure, and asking it what the
  # note says raises nothing.
  note <- spicy:::.convergence_note(
    spicy:::.glmmTMB_convergence_problems(fit)
  )
  expect_type(note, "character")
  expect_identical(
    note,
    spicy:::spicy_fmt(
      "note_nonconvergence",
      paste(
        .nc_glmmTMB_words(fit),
        "non-positive-definite Hessian matrix",
        sep = "; "
      )
    )
  )
})


# ---- 3. The warning joins the taxonomy under spicy_caveat --------------

test_that("a non-converged glmmTMB raises spicy_nonconvergence", {
  fit <- .fit_glmmTMB_nonconverged()

  caught <- NULL
  suppressWarnings(withCallingHandlers(
    table_regression(fit),
    spicy_nonconvergence = function(w) {
      caught <<- w
      invokeRestart("muffleWarning")
    }
  ))
  expect_s3_class(caught, "spicy_nonconvergence")
  # Nested under spicy_caveat (so generic caveat handlers keep catching
  # it) and under the package-wide root.
  expect_s3_class(caught, "spicy_caveat")
  expect_s3_class(caught, "spicy_warning")
  expect_match(
    conditionMessage(caught),
    "Model convergence problem (outcome: Reaction)",
    fixed = TRUE
  )

  # A generic spicy_caveat handler sees it too.
  seen <- FALSE
  suppressWarnings(withCallingHandlers(
    table_regression(fit),
    spicy_caveat = function(w) {
      seen <<- TRUE
      invokeRestart("muffleWarning")
    }
  ))
  expect_true(seen)
})


# ---- 4. Control: a converged fit is silent -----------------------------

test_that("a converged glmmTMB gets neither note nor warning", {
  fit <- .fit_glmmTMB_converged()
  expect_null(spicy:::.convergence_note(
    spicy:::.glmmTMB_convergence_problems(fit)
  ))
  expect_null(
    spicy:::as_regression_frame(fit)$info$extras$convergence_note
  )

  hit <- FALSE
  out <- suppressWarnings(withCallingHandlers(
    table_regression(fit),
    spicy_nonconvergence = function(w) {
      hit <<- TRUE
      invokeRestart("muffleWarning")
    }
  ))
  expect_false(hit)
  expect_false(grepl(
    "Model convergence problem",
    paste(capture.output(print(out)), collapse = "\n"),
    fixed = TRUE
  ))
})


# ---- 4b. No fit statistic derived from a non-converged fit -------------
#
# The optimizer stopped at its starting values, so every model-level
# statistic computed FROM those values is meaningless. AIC/BIC come back
# NA on their own (logLik is NA) and so render blank; ICC and the
# Nakagawa R2 do not -- they would print a confident 0.50 / 0.81 / 0.90
# for a model that never fitted. They are blanked under the same
# criterion (decision 37). The estimates and the sigma rows still print.

# The fit-statistic tokens the structured view carries in `.variable`.
.nc_fit_stat_tokens <- function(fit) {
  st <- suppressWarnings(as_structured(table_regression(fit)))
  st$body$.variable[st$body$.row_role == "fit_stat"]
}

test_that("a non-converged glmmTMB reports no ICC and no R-squared", {
  fit <- .fit_glmmTMB_nonconverged()

  # (a) The rendered table: no ICC row, no R2 row of either flavor.
  out <- paste(
    capture.output(print(suppressWarnings(table_regression(fit)))),
    collapse = "\n"
  )
  expect_false(grepl("ICC", out, fixed = TRUE))
  expect_false(grepl("R²", out, fixed = TRUE))
  # The estimates and the variance components are still there: the note
  # says what they are worth, it does not withhold them.
  expect_match(out, "(Intercept)", fixed = TRUE)
  expect_match(out, "Subject (Intercept)", fixed = TRUE)

  # (a) The structured view, where those rows would carry a token.
  toks <- .nc_fit_stat_tokens(fit)
  expect_false(any(c("icc", "r2_marginal", "r2_conditional") %in% toks))
  # No pseudo-R2 of any spelling sneaks in either.
  expect_false(any(grepl("r2|pseudo", toks)))
  # The structural fit-stats that are NOT derived from the fit stay.
  expect_true(all(c("nobs", "n_groups") %in% toks))

  # And at the frame level, the source of both.
  frame <- suppressWarnings(spicy:::as_regression_frame(fit))
  expect_true(is.na(frame$info$random_effects$icc))
  expect_true(is.na(frame$info$fit_stats$r2_marginal))
  expect_true(is.na(frame$info$fit_stats$r2_conditional))
})

test_that("a converged glmmTMB keeps its ICC and R-squared", {
  fit <- .fit_glmmTMB_converged()

  out <- paste(capture.output(print(table_regression(fit))), collapse = "\n")
  expect_match(out, "ICC", fixed = TRUE)
  expect_match(out, "R²", fixed = TRUE)

  toks <- .nc_fit_stat_tokens(fit)
  expect_true(all(
    c("icc", "r2_marginal", "r2_conditional") %in% toks
  ))

  frame <- spicy:::as_regression_frame(fit)
  expect_false(is.na(frame$info$random_effects$icc))
  expect_false(is.na(frame$info$fit_stats$r2_marginal))
})


# ---- 4c. One condition surfaces, not four ------------------------------
#
# glmmTMB:::summary.glmmTMB and the Wald extractors raise anonymous
# "NaNs produced" warnings on such a fit (three of them reached the user
# before the mute), restating in the session's locale what the classed
# caveat says precisely. Only the classed warning is allowed out.

# Every condition the call raises, in order, muffled so the run is quiet.
# R's own deprecation warnings (class deprecatedWarning) are left out:
# under R-devel the engines raise them (coef() of pscl, geeglm()), and
# they are not conditions of the table.
.nc_conditions <- function(expr) {
  seen <- list()
  withCallingHandlers(
    force(expr),
    warning = function(w) {
      if (!inherits(w, "deprecatedWarning")) {
        seen[[length(seen) + 1L]] <<- w
      }
      invokeRestart("muffleWarning")
    }
  )
  seen
}

test_that("exactly one condition surfaces, and it is the classed one", {
  fit <- .fit_glmmTMB_nonconverged()
  seen <- .nc_conditions(table_regression(fit))

  expect_length(seen, 1L)
  expect_s3_class(seen[[1L]], "spicy_nonconvergence")
  # Nothing anonymous got through. Matched against base R's own string
  # in the active locale, exactly as the mute matches it, so this holds
  # in a translated session too.
  msgs <- vapply(seen, conditionMessage, character(1))
  nan_msgs <- unique(c("NaNs produced", gettext("NaNs produced", domain = "R")))
  expect_false(any(msgs %in% nan_msgs))
})

test_that("a converged glmmTMB raises no condition at all", {
  fit <- .fit_glmmTMB_converged()
  # The mute is not even armed on this path; nothing may be swallowed
  # and nothing is raised.
  expect_length(.nc_conditions(table_regression(fit)), 0L)
})


# ---- 5. The footer builder is engine-generic ---------------------------

test_that("the convergence footer builder reads any engine's note", {
  # One frame flagged out of two keeps the "Model k:" attribution -- the
  # same arm the Bayesian sampler-diagnostics note uses, now shared.
  mk <- function(note = NULL) {
    list(
      info = list(
        extras = if (is.null(note)) {
          list()
        } else {
          list(convergence_note = note)
        }
      )
    )
  }
  expect_identical(
    spicy:::build_convergence_footer_block_from_frames(
      list(mk(), mk("Model convergence problem: capped."))
    ),
    "Model 2: model convergence problem: capped."
  )
  expect_null(
    spicy:::build_convergence_footer_block_from_frames(list(mk(), mk()))
  )
})


# ---- 6. The diagnoses spicy words itself live in the registry -----------
#
# "non-positive-definite Hessian matrix" and "optimizer returned code %s"
# were spicy prose written at the criterion and poured into the footer
# through the data hole of `note_nonconvergence` -- table text living
# outside the registry, against the contract. They are keys now, and the
# criterion returns RECORDS (a kind + its datum) rather than sentences,
# which is what lets the two audiences diverge: the footer follows
# `spicy.language`, the warning does not.

test_that("the criterion returns records, not sentences", {
  fit <- .fit_glmmTMB_nonconverged()
  problems <- spicy:::.glmmTMB_convergence_problems(fit)
  expect_type(problems, "list")
  expect_identical(
    vapply(problems, function(p) p$kind, character(1)),
    c(.nc_glmmTMB_kind(fit), "hessian")
  )
  # The engine's message is DATA and is carried verbatim; the iteration
  # and evaluation limits carry nothing.
  if (.nc_glmmTMB_kind(fit) == "engine_message") {
    expect_identical(problems[[1L]]$value, fit$fit$message)
  } else {
    expect_null(problems[[1L]]$value)
  }
})

test_that("the two spicy diagnoses resolve from the registry", {
  fit <- .fit_glmmTMB_nonconverged()
  problems <- spicy:::.glmmTMB_convergence_problems(fit)
  txt <- spicy:::.convergence_problem_text(problems)
  expect_identical(
    txt,
    c(
      .nc_glmmTMB_words(fit),
      spicy:::spicy_str("note_nonconvergence_hessian")
    )
  )
  # The code arm, which no fixture reaches (glmmTMB always carries a
  # message), formats the optimizer's return code into its own key.
  expect_identical(
    spicy:::.convergence_problem_text(list(list(kind = "code", value = "7"))),
    sprintf(spicy:::spicy_str("note_nonconvergence_code"), "7")
  )
})

test_that("the footer follows the language and the condition does not", {
  fit <- .fit_glmmTMB_nonconverged()
  withr::local_options(spicy.language = "fr")

  caught <- NULL
  out <- suppressWarnings(withCallingHandlers(
    table_regression(fit),
    spicy_nonconvergence = function(w) {
      caught <<- w
      invokeRestart("muffleWarning")
    }
  ))
  rendered <- paste(capture.output(print(out)), collapse = "\n")

  # The table speaks French, through the key.
  expect_match(
    rendered,
    spicy:::spicy_str("note_nonconvergence_hessian"),
    fixed = TRUE
  )
  expect_false(grepl(
    "non-positive-definite Hessian matrix",
    rendered,
    fixed = TRUE
  ))
  # The condition stays English: it is read by developers and quoted in
  # bug reports (dev/i18n_string_census.md section 6).
  expect_match(
    conditionMessage(caught),
    "non-positive-definite Hessian matrix",
    fixed = TRUE
  )
  # The optimizer's verdict appears in both, in the language of each.
  expect_match(rendered, .nc_glmmTMB_words(fit), fixed = TRUE)
  expect_match(
    conditionMessage(caught),
    .nc_glmmTMB_words(fit, english = TRUE),
    fixed = TRUE
  )
})


# ---- 7. The builder is pure; the emission site signals ------------------
#
# The note builder used to raise the classed warning while building the
# note, so one CALL was one WARNING and asking the note what it said was
# indistinguishable from reporting the problem. It held together only
# because the frame called it exactly once. Construction and signaling
# are separate now.

test_that("building the note raises nothing, however often it is asked", {
  fit <- .fit_glmmTMB_nonconverged()
  problems <- spicy:::.glmmTMB_convergence_problems(fit)
  seen <- .nc_conditions({
    for (i in 1:3) {
      spicy:::.convergence_note(problems)
    }
  })
  expect_length(seen, 0L)
  # And it still returns the note.
  expect_type(spicy:::.convergence_note(problems), "character")
})

test_that("the signal is its own function, and still classed", {
  fit <- .fit_glmmTMB_nonconverged()
  problems <- spicy:::.glmmTMB_convergence_problems(fit)
  seen <- .nc_conditions(
    spicy:::.warn_nonconvergence(problems, "Reaction")
  )
  expect_length(seen, 1L)
  expect_s3_class(seen[[1L]], "spicy_nonconvergence")
  expect_s3_class(seen[[1L]], "spicy_caveat")
  expect_match(
    conditionMessage(seen[[1L]]),
    "Model convergence problem (outcome: Reaction)",
    fixed = TRUE
  )
})


# ---- 8. Every class that keeps a verdict -------------------------------
#
# The shared detector (R/regression_convergence.R) reads each class's own
# field. For each class: the capped fit gives exactly one condition, the
# classed one, and the note with spicy's words; its converged twin gives
# no condition and no note.

# The note the table must carry for the diagnoses `keys` (registry keys).
.nc_expected <- function(keys) {
  spicy:::spicy_fmt(
    "note_nonconvergence",
    paste(
      vapply(keys, spicy:::spicy_str, character(1)),
      collapse = spicy:::spicy_str("note_nonconvergence_sep")
    )
  )
}

.nc_render <- function(tab) {
  paste(capture.output(print(tab)), collapse = "\n")
}

.nc_pair <- function(ok, nc, keys, note = .nc_expected(keys)) {
  seen <- .nc_conditions(tab <- table_regression(nc))
  expect_length(seen, 1L)
  expect_s3_class(seen[[1L]], "spicy_nonconvergence")
  shown <- .nc_render(tab)
  expect_match(shown, note, fixed = TRUE)

  seen <- .nc_conditions(tab <- table_regression(ok))
  expect_length(seen, 0L)
  expect_false(grepl(
    "Model convergence problem",
    .nc_render(tab),
    fixed = TRUE
  ))
  invisible(shown)
}

# `nc` ended off the maximum that `ok` reached, and says that it converged: its
# table gives the distance left, in percent of a standard error. Where a search
# ends depends on the arithmetic of the platform: `nc` has a loose tolerance,
# which leaves it at three times the threshold at least.
.nc_off <- function(ok, nc) {
  expect_lt(.distance_left(ok), .MAXIMUM_REACHED / 3)
  expect_gt(.distance_left(nc), 3 * .MAXIMUM_REACHED)
  expect_length(.read_convergence_fields(nc), 0L)
  shown <- .nc_pair(
    ok,
    nc,
    note = "problem: non-zero gradient at the stopping point, up to "
  )
  # The log-likelihood left is about half the square of the distance, but for
  # the variance of a design, which is not that of the likelihood.
  if (!inherits(nc, "svyolr")) {
    left <- sub("(?s).*, up to ([0-9]+)% of a st.*", "\\1", shown, perl = TRUE)
    lost <- as.numeric(stats::logLik(ok) - stats::logLik(nc))
    expect_lt(abs(log2((as.numeric(left) / 100)^2 / 2 / lost)), 2)
  }
  invisible(shown)
}

# Fit quietly: the capped fits warn at fit time, which is not under test.
.nc_quiet <- function(expr) suppressWarnings(suppressMessages(expr))

test_that("glm, svyglm, rms::Glm and brglmFit read fit$converged", {
  skip_on_cran()
  .nc_pair(
    glm(am ~ wt, binomial, mtcars),
    .nc_quiet(glm(am ~ wt, binomial, mtcars, control = list(maxit = 1))),
    "note_nonconvergence_flag"
  )
  skip_if_not_installed("survey")
  des <- survey::svydesign(~1, data = mtcars, weights = ~1)
  .nc_pair(
    survey::svyglm(am ~ wt, des, family = quasibinomial()),
    .nc_quiet(survey::svyglm(
      am ~ wt,
      des,
      family = quasibinomial(),
      control = list(maxit = 1)
    )),
    "note_nonconvergence_flag"
  )
  skip_if_not_installed("rms")
  .nc_pair(
    rms::Glm(am ~ wt, binomial, mtcars),
    .nc_quiet(rms::Glm(
      am ~ wt,
      binomial,
      mtcars,
      control = glm.control(maxit = 1)
    )),
    "note_nonconvergence_flag"
  )
  skip_if_not_installed("brglm2")
  .nc_pair(
    glm(am ~ wt, binomial, mtcars, method = brglm2::brglmFit),
    .nc_quiet(glm(
      am ~ wt,
      binomial,
      mtcars,
      method = brglm2::brglmFit,
      control = list(maxit = 1)
    )),
    "note_nonconvergence_flag"
  )
})

test_that("glm.nb reads fit$converged and fit$th.warn", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  .nc_pair(
    MASS::glm.nb(Days ~ Sex + Age, MASS::quine),
    .nc_quiet(MASS::glm.nb(
      Days ~ Sex + Age,
      MASS::quine,
      control = glm.control(maxit = 2)
    )),
    c("note_nonconvergence_flag", "note_nonconvergence_iterations")
  )
})

test_that("rlm, polr and multinom read their iteration limit", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  .nc_pair(
    MASS::rlm(stack.loss ~ ., stackloss),
    .nc_quiet(MASS::rlm(stack.loss ~ ., stackloss, maxit = 1)),
    "note_nonconvergence_iterations"
  )
  .nc_pair(
    .nc_quiet(MASS::polr(
      Sat ~ Infl + Type + Cont,
      weights = Freq,
      data = MASS::housing,
      Hess = TRUE
    )),
    .nc_quiet(MASS::polr(
      Sat ~ Infl + Type + Cont,
      weights = Freq,
      data = MASS::housing,
      Hess = TRUE,
      control = list(maxit = 1)
    )),
    "note_nonconvergence_iterations"
  )
  skip_if_not_installed("nnet")
  .nc_pair(
    nnet::multinom(Species ~ Sepal.Length, iris, trace = FALSE),
    nnet::multinom(Species ~ Sepal.Length, iris, trace = FALSE, maxit = 1),
    "note_nonconvergence_iterations"
  )
})

test_that("glmrob reads fit$converged", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  ep <- robustbase::epilepsy
  .nc_pair(
    robustbase::glmrob(Ysum ~ Age10 + Base4, family = poisson, data = ep),
    .nc_quiet(robustbase::glmrob(
      Ysum ~ Age10 + Base4,
      family = poisson,
      data = ep,
      control = robustbase::glmrobMqle.control(maxit = 1)
    )),
    "note_nonconvergence_flag"
  )
})

test_that("svyolr reads optim()'s code", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("MASS")
  hd <- survey::svydesign(~1, data = MASS::housing, weights = ~Freq)
  .nc_pair(
    survey::svyolr(Sat ~ Infl + Type + Cont, hd),
    survey::svyolr(Sat ~ Infl + Type + Cont, hd, control = list(maxit = 1)),
    "note_nonconvergence_iterations"
  )
})

test_that("nls under warnOnly reads fit$convInfo$isConv", {
  skip_on_cran()
  d <- data.frame(
    x = 1:10,
    y = c(2.9, 5.2, 7.1, 8.9, 11.2, 12.8, 15.1, 17.2, 18.8, 21.1)
  )
  .nc_pair(
    nls(y ~ a * exp(b * x), d, start = list(a = 3, b = 0.2)),
    .nc_quiet(nls(
      y ~ a * exp(b * x),
      d,
      start = list(a = 3, b = 0.2),
      control = nls.control(maxiter = 1, warnOnly = TRUE)
    )),
    "note_nonconvergence_flag"
  )
})

test_that("clm reads its convergence code and clmm its optimizer", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  wine <- ordinal::wine
  .nc_pair(
    ordinal::clm(rating ~ temp + contact, data = wine),
    .nc_quiet(ordinal::clm(
      rating ~ temp + contact,
      data = wine,
      control = ordinal::clm.control(maxIter = 1)
    )),
    "note_nonconvergence_gradient"
  )
  .nc_pair(
    ordinal::clmm(rating ~ temp + (1 | judge), data = wine),
    ordinal::clmm(
      rating ~ temp + (1 | judge),
      data = wine,
      control = ordinal::clmm.control(iter.max = 1, eval.max = 1)
    ),
    "note_nonconvergence_flag"
  )
  # The other codes of ordinal:::conv.check(), read off the same field:
  # -2 a degenerate Hessian, -3 thresholds out of order, and a positive
  # code (an identifiability advisory) is not a failure.
  fit <- ordinal::clm(rating ~ temp + contact, data = wine)
  kinds <- function(code) {
    fit$convergence$code <- code
    vapply(spicy:::.convergence_problems(fit), `[[`, "", "kind")
  }
  expect_identical(kinds(-2L), "hessian")
  expect_identical(kinds(-3L), "flag")
  expect_identical(kinds(1L), character(0))
})

test_that("merMod names the optimizer's code and the gradient", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- .nc_quiet(lme4::lmer(
    Reaction ~ Days + (Days | Subject),
    lme4::sleepstudy,
    control = lme4::lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 10)
    )
  ))
  # The optimizer's code is data, beside spicy's words for the gradient.
  .nc_pair(
    lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy),
    fit,
    note = spicy:::spicy_fmt(
      "note_nonconvergence",
      paste(
        sprintf(
          spicy:::spicy_str("note_nonconvergence_code"),
          fit@optinfo$conv$opt
        ),
        spicy:::spicy_str("note_nonconvergence_gradient"),
        sep = "; "
      )
    )
  )
  # A Hessian code of lme4:::checkHess(), on the same field.
  fit@optinfo$conv$lme4$code <- -3L
  expect_identical(
    vapply(spicy:::.convergence_problems(fit), `[[`, "", "kind"),
    c("code", "hessian")
  )
})

test_that("a model without a fixed coefficient has no empty cell to explain", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- .nc_quiet(lme4::lmer(
    I(Reaction - 300) ~ 0 + (1 | Subject),
    lme4::sleepstudy,
    control = lme4::lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 4)
    )
  ))
  seen <- .nc_conditions(table_regression(fit))
  expect_length(seen, 1L)
  expect_s3_class(seen[[1L]], "spicy_nonconvergence")
  expect_false(inherits(seen[[1L]], "spicy_undefined_stat"))
  expect_no_match(conditionMessage(seen[[1L]]), "left empty", fixed = TRUE)
})

# Shares with some at 0 and at 1.
.nc_shares <- function() {
  set.seed(2)
  d <- data.frame(x = rnorm(90), id = rep(1:15, 6))
  mu <- plogis(0.5 * d$x)
  d$y <- pmin(pmax(1.4 * rbeta(90, 2 * mu, 2 * (1 - mu)) - 0.2, 0), 1)
  d
}

test_that("an extended-support betareg says how far its search stopped", {
  skip_on_cran()
  skip_if_not_installed("betareg", "3.2-0")
  # fit$converged is TRUE wherever the search ends. The start for the
  # precision falls back to 1, with a warning of betareg.
  d <- .nc_shares()
  fit <- function(formula, ...) {
    .nc_quiet(betareg::betareg(formula, d, dist = "xbeta", nu = 0.1, ...))
  }
  ok <- fit(y ~ x)
  nc <- fit(y ~ x, reltol = 1e-2)
  expect_true(nc$converged)
  .nc_off(ok, nc)
  expect_warning(
    table_regression(nc),
    "Center or rescale a predictor of large values",
    class = "spicy_nonconvergence"
  )

  # One standard error off, without a search, on an income in thousands and on a
  # year: the steps of betareg are too long for them, in its Hessian too.
  b <- unlist(ok$coefficients)
  slope <- b[[2L]] + sqrt(stats::vcov(ok)[2L, 2L])
  at <- fit(y ~ x, start = c(b[[1L]], slope, b[[3L]]), maxit = 0)
  se <- function(fit) sqrt(stats::vcov(fit)[2L, 2L])
  for (unit in list(c(3000, 1000), c(2015, 6))) {
    d$big <- unit[1L] + unit[2L] * d$x
    s <- slope / unit[2L]
    nc <- fit(y ~ big, start = c(b[[1L]] - unit[1L] * s, s, b[[3L]]), maxit = 0)
    expect_true(nc$converged)
    .nc_off(ok, nc)
    expect_equal(se(.fit_as_omit(nc)) * unit[2L], se(at), tolerance = 1e-3)
    expect_gt(abs(se(nc) * unit[2L] / se(at) - 1), 0.1)
  }
})

test_that("a betareg stopped on an indefinite information has no standard error", {
  skip_on_cran()
  skip_if_not_installed("betareg", "3.2-0")
  for (pkg in c("marginaleffects", "numDeriv", "statmod")) {
    skip_if_not_installed(pkg)
  }
  d <- .nc_shares()
  fit <- function(...) .nc_quiet(betareg::betareg(y ~ x, d, quad = 5, ...))
  # Nine standard errors off, without a search.
  nc <- fit(start = c(-0.37, 0.64, 1, -6), maxit = 0)
  expect_false(.is_definite(.betareg_inverse(nc)))
  expect_match(
    .nc_off(fit(), nc),
    "from the maximum; non-positive-definite Hessian matrix.",
    fixed = TRUE
  )
  seen <- .nc_conditions(
    tab <- table_regression(
      nc,
      show_columns = c("b", "se", "p", "ame", "ame_se")
    )
  )
  expect_length(seen, 1L)
  expect_s3_class(seen[[1L]], "spicy_undefined_stat")
  expect_match(
    conditionMessage(seen[[1L]]),
    "SE, CI and p are left empty.",
    fixed = TRUE
  )
  x <- broom::tidy(tab)
  expect_setequal(x$estimate_type, c("B", "ame"))
  expect_false(anyNA(x$estimate))
  expect_true(all(is.na(x$std.error)) && all(is.na(x$p.value)))
  # The robust variance needs that information: refused with the reason.
  expect_error(
    table_regression(nc, vcov = "CR1", cluster = d$id),
    "not positive definite",
    class = "spicy_unsupported_vcov"
  )
})

test_that("a betareg without a variance says so wherever its search stopped", {
  skip_on_cran()
  skip_if_not_installed("betareg", "3.2-0")
  for (pkg in c("numDeriv", "statmod")) {
    skip_if_not_installed(pkg)
  }
  d <- .nc_shares()
  at <- function(formula, start) {
    .nc_quiet(betareg::betareg(formula, d, quad = 5, start = start, maxit = 0))
  }
  # Under an indefinite information, g'Vg takes both signs: at its root, the
  # distance to the maximum is 0 where there is no maximum.
  saddle <- function(log_nu) at(y ~ x, c(-0.37, 0.64, 2, log_nu))
  form <- function(log_nu) {
    fit <- saddle(log_nu)
    g <- .fit_score(fit)
    drop(g %*% .betareg_inverse(fit) %*% g)
  }
  root <- saddle(stats::uniroot(form, c(-2, -1), tol = 1e-6)$root)
  expect_lt(.distance_left(root), .MAXIMUM_REACHED)
  expect_false(.is_definite(.betareg_inverse(root)))
  # Two predictors that are the same but for the rounding: neither an inverse
  # nor a distance. betareg() stops by itself unless it is given a start.
  d$twin <- d$x + 1e-8 * cos(seq_along(d$x))
  twins <- at(y ~ x + twin, c(-0.37, 0.64, 0, 0.75, -2.57))
  expect_true(is.na(.distance_left(twins)))
  # A beta regression, whose score is not asked.
  d$inside <- (d$y + 0.1) / 1.2
  beta <- betareg::betareg(inside ~ x, d)
  beta$vcov[] <- NA_real_

  for (fit in list(root, twins, beta)) {
    expect_true(fit$converged)
    seen <- .nc_conditions(tab <- table_regression(fit))
    expect_length(seen, 1L)
    expect_s3_class(seen[[1L]], "spicy_nonconvergence")
    expect_s3_class(seen[[1L]], "spicy_undefined_stat")
    expect_match(
      conditionMessage(seen[[1L]]),
      "SE, CI and p are left empty.",
      fixed = TRUE
    )
    expect_match(
      .nc_render(tab),
      .nc_expected("note_nonconvergence_hessian"),
      fixed = TRUE
    )
    x <- broom::tidy(tab)
    expect_false(anyNA(x$estimate))
    expect_true(all(is.na(x$std.error)) && all(is.na(x$p.value)))
  }
  expect_match(conditionMessage(seen[[1L]]), "simplify the model")
})

# These functions end their search at a step that gains little, wherever it is,
# and say that they converged. A loose tolerance `tol` ends it after a few
# steps, on every platform.
.nc_loose <- list(
  polr = function(tol) {
    MASS::polr(
      Sat ~ Infl + Type + Cont,
      data = MASS::housing,
      weights = Freq,
      control = list(reltol = tol)
    )
  },
  svyolr = function(tol) {
    survey::svyolr(
      Sat ~ Infl + Type + Cont,
      survey::svydesign(~1, data = MASS::housing, weights = ~Freq),
      control = list(reltol = tol)
    )
  },
  multinom = function(tol) {
    nnet::multinom(
      Sat ~ Infl + Type + Cont,
      data = MASS::housing,
      weights = Freq,
      reltol = tol,
      maxit = 1000,
      trace = FALSE
    )
  },
  zeroinfl = function(tol) {
    pscl::zeroinfl(
      art ~ fem + ment,
      data = pscl::bioChemists,
      dist = "negbin",
      reltol = tol
    )
  },
  hurdle = function(tol) {
    pscl::hurdle(
      art ~ fem + ment,
      data = pscl::bioChemists,
      dist = "negbin",
      reltol = tol
    )
  },
  flexsurvreg = function(tol) {
    flexsurv::flexsurvreg(
      survival::Surv(recyrs, censrec) ~ group,
      data = flexsurv::bc,
      dist = "gengamma",
      control = list(reltol = tol, maxit = 5000)
    )
  }
)

test_that("a search that ended off the maximum is said, whatever its code", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("survey")
  skip_if_not_installed("nnet")
  skip_if_not_installed("pscl")
  skip_if_not_installed("flexsurv")
  for (k in names(.nc_loose)) {
    nc <- .nc_quiet(.nc_loose[[k]](1e-2))
    .nc_off(.nc_loose[[k]](1e-10), nc)
    # More iterations would change nothing.
    expect_warning(
      table_regression(nc),
      "Center a predictor far from 0 (a year), or change the unit of one",
      class = "spicy_nonconvergence",
      fixed = TRUE
    )
  }
})

# A predictor `x` and, for `year`, the same around 2015, far from 0 for its
# spread: at the same tolerance, the search on `year` ends off the maximum that
# the one on `x` reaches.
.nc_years <- function() {
  withr::with_seed(8L, {
    d <- data.frame(x = 3 * stats::rnorm(400))
    eta <- cbind(0, 0.15 * d$x, -0.1 * d$x)
    d$nom <- factor(max.col(eta - log(-log(matrix(stats::runif(1200), 400)))))
    d$ord <- cut(0.2 * d$x + stats::rlogis(400), c(-Inf, -1, 0.5, 2, Inf))
    d$year <- 2015 + d$x
    d
  })
}

test_that("polr on a calendar year stops off the maximum", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .nc_years()
  .nc_off(
    MASS::polr(ord ~ x, d, control = list(reltol = 1e-5)),
    MASS::polr(ord ~ year, d, control = list(reltol = 1e-5))
  )
})

test_that("multinom on a calendar year stops off the maximum", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  d <- .nc_years()
  .nc_off(
    nnet::multinom(nom ~ x, d, reltol = 1e-5, trace = FALSE),
    nnet::multinom(nom ~ year, d, reltol = 1e-5, trace = FALSE)
  )
})

test_that("mlogit on a price turned into a year stops off the maximum", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  data("Fishing", package = "mlogit", envir = environment())
  price <- grep("^price", names(Fishing))
  fit <- function(at) {
    Fishing[price] <- at + 0.06 * Fishing[price]
    fi <- mlogit::dfidx(Fishing, varying = 2:9, shape = "wide", choice = "mode")
    mlogit::mlogit(mode ~ price + catch, fi, ftol = 1)
  }
  .nc_off(fit(0), fit(2015))
})

test_that("over a tenth of a standard error, the note gives the distance", {
  skip_on_cran()
  local_mocked_bindings(.distance_left = function(fit) fit)
  expect_null(.off_maximum(0.099))
  problems <- .convergence_problems(0.114)
  expect_identical(
    .convergence_problem_text(problems),
    paste0(
      "non-zero gradient at the stopping point, up to 11% of a standard error ",
      "from the maximum"
    )
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    .convergence_problem_text(problems),
    paste0(
      "gradient non nul au point d'arr\u00eat, jusqu'\u00e0 11\u00a0% d'une ",
      "erreur standard avant le maximum"
    )
  )
})

test_that("data that are no longer those of the fit give no such verdict", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  kinds <- function(fit) {
    vapply(.convergence_problems(fit), `[[`, "", "kind")
  }
  d <- iris
  fit <- nnet::multinom(Species ~ Sepal.Length, d, Hess = TRUE, trace = FALSE)
  capped <- nnet::multinom(
    Species ~ Sepal.Length,
    d,
    Hess = TRUE,
    maxit = 1,
    trace = FALSE
  )
  d <- d[order(d$Sepal.Length), ]
  # The table reads the Hessian the fit keeps, and says nothing of the search.
  expect_error(.distance_left(fit), "not those of the fit")
  expect_length(.nc_conditions(table_regression(fit)), 0L)
  expect_identical(kinds(capped), "iterations")
  # polr() keeps its model frame.
  fit <- .nc_loose$polr(1e-10)
  fit$model$Infl <- rev(fit$model$Infl)
  expect_error(.distance_left(fit), "cannot be computed|not that of the fit")
  expect_length(kinds(fit), 0L)
})

test_that("a refused fit is not asked for its distance to the maximum", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  # Its data, read again, would give the warning of as.numeric().
  d <- data.frame(
    y = gl(3, 1, 60, ordered = TRUE),
    x = c("n/a", rep_len(c("1", "2.5", "4", "3"), 59))
  )
  fit <- .nc_quiet(MASS::polr(y ~ as.numeric(x), d, model = FALSE))
  expect_no_warning(
    expect_error(table_regression(fit), class = "spicy_unsupported")
  )
})

test_that("betareg, fixest and geeglm read their flag", {
  skip_on_cran()
  skip_if_not_installed("betareg")
  data("GasolineYield", package = "betareg", envir = environment())
  .nc_pair(
    betareg::betareg(yield ~ batch + temp, GasolineYield),
    .nc_quiet(betareg::betareg(
      yield ~ batch + temp,
      GasolineYield,
      control = betareg::betareg.control(maxit = 1, fsmaxit = 0)
    )),
    "note_nonconvergence_flag"
  )
  skip_if_not_installed("fixest")
  .nc_pair(
    fixest::feglm(am ~ wt | cyl, mtcars, binomial),
    .nc_quiet(fixest::feglm(am ~ wt | cyl, mtcars, binomial, glm.iter = 1)),
    "note_nonconvergence_flag"
  )
  .nc_pair(
    fixest::feols(mpg ~ wt | cyl + gear, mtcars),
    .nc_quiet(fixest::feols(mpg ~ wt | cyl + gear, mtcars, fixef.iter = 1)),
    "note_nonconvergence_flag"
  )
  skip_if_not_installed("geepack")
  data("ohio", package = "geepack", envir = environment())
  .nc_pair(
    geepack::geeglm(
      resp ~ age + smoke,
      binomial,
      ohio,
      id = id,
      corstr = "exchangeable"
    ),
    geepack::geeglm(
      resp ~ age + smoke,
      binomial,
      ohio,
      id = id,
      corstr = "exchangeable",
      control = geepack::geese.control(maxit = 1)
    ),
    "note_nonconvergence_flag"
  )
})

test_that("gam reads its inner and its outer verdict", {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  set.seed(1)
  d <- mgcv::gamSim(1, n = 200, verbose = FALSE)
  d$b <- as.integer(d$y > stats::median(d$y))
  ok <- mgcv::gam(b ~ s(x0) + s(x1), binomial, d, method = "REML")
  .nc_pair(
    ok,
    .nc_quiet(mgcv::gam(
      b ~ s(x0) + s(x1),
      binomial,
      d,
      method = "REML",
      control = mgcv::gam.control(maxit = 1)
    )),
    "note_nonconvergence_flag"
  )
  # The outer verdict mgcv:::newton() writes, which no small fit reaches.
  kinds <- function(conv) {
    ok$outer.info$conv <- conv
    vapply(spicy:::.convergence_problems(ok), `[[`, "", "kind")
  }
  expect_identical(kinds("iteration limit reached"), "iterations")
  expect_identical(kinds("step failed"), "flag")
})

test_that("logistf, flexsurvreg and coxph read their iteration limit", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  .nc_pair(
    logistf::logistf(am ~ wt, mtcars),
    .nc_quiet(logistf::logistf(
      am ~ wt,
      mtcars,
      control = logistf::logistf.control(maxit = 1)
    )),
    "note_nonconvergence_iterations"
  )
  skip_if_not_installed("survival")
  .nc_pair(
    survival::coxph(
      survival::Surv(start, stop, event) ~ rx + number,
      survival::bladder2
    ),
    survival::coxph(
      survival::Surv(start, stop, event) ~ rx + number,
      survival::bladder2,
      control = survival::coxph.control(iter.max = 1)
    ),
    "note_nonconvergence_iterations"
  )
  skip_if_not_installed("flexsurv")
  .nc_pair(
    flexsurv::flexsurvreg(
      survival::Surv(futime, fustat) ~ age,
      data = survival::ovarian,
      dist = "weibull"
    ),
    flexsurv::flexsurvreg(
      survival::Surv(futime, fustat) ~ age,
      data = survival::ovarian,
      dist = "weibull",
      control = list(maxit = 1)
    ),
    "note_nonconvergence_iterations"
  )
})

test_that("hurdle and zeroinfl read optim()'s code", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  bc <- pscl::bioChemists
  .nc_pair(
    pscl::zeroinfl(art ~ fem + ment, bc),
    .nc_quiet(pscl::zeroinfl(
      art ~ fem + ment,
      bc,
      control = pscl::zeroinfl.control(maxit = 1, EM = FALSE)
    )),
    "note_nonconvergence_iterations"
  )
  .nc_pair(
    pscl::hurdle(art ~ fem + ment, bc),
    pscl::hurdle(
      art ~ fem + ment,
      bc,
      control = pscl::hurdle.control(maxit = 1)
    ),
    "note_nonconvergence_iterations"
  )
})

test_that("mlogit reads fit$est.stat$code", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  data("Fishing", package = "mlogit", envir = environment())
  fi <- mlogit::dfidx(Fishing, varying = 2:9, shape = "wide", choice = "mode")
  .nc_pair(
    mlogit::mlogit(mode ~ price + catch, fi),
    mlogit::mlogit(mode ~ price + catch, fi, iterlim = 1),
    "note_nonconvergence_iterations"
  )
})

test_that("selection reads maxLik's code, by method", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  data("Mroz87", package = "sampleSelection", envir = environment())
  Mroz87$kids <- (Mroz87$kids5 + Mroz87$kids618 > 0)
  f1 <- lfp ~ age + I(age^2) + faminc + kids + educ
  f2 <- wage ~ exper + I(exper^2) + educ + city
  .nc_pair(
    sampleSelection::selection(f1, f2, data = Mroz87),
    sampleSelection::selection(f1, f2, data = Mroz87, iterlim = 1),
    "note_nonconvergence_iterations"
  )
  .nc_pair(
    sampleSelection::selection(f1, f2, data = Mroz87, maxMethod = "BFGS"),
    sampleSelection::selection(
      f1,
      f2,
      data = Mroz87,
      maxMethod = "BFGS",
      iterlim = 2
    ),
    "note_nonconvergence_iterations"
  )
})

test_that("a selection fit stopped on code 3 gives one condition, no NaN", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  set.seed(4)
  n <- 300
  d <- data.frame(
    x = stats::rnorm(n),
    z = stats::rnorm(n),
    g = factor(sample(c("a", "b"), n, TRUE))
  )
  # The draws of test-regression_interactions.R, in its order.
  d$p <- stats::plogis(0.3 * d$x + stats::rnorm(n, 0, 0.5))
  d$h <- sample(1:2, n, TRUE)
  d$sel <- stats::rbinom(n, 1, stats::plogis(0.5 + d$x)) == 1
  d$ys <- d$x + stats::rnorm(n)
  fit <- sampleSelection::selection(sel ~ z * g, ys ~ x * g, data = d)
  expect_identical(fit$code, 3)
  # The six anonymous "NaNs produced" of the two summary() calls are gone:
  # one call, and its NaN warnings muted under the verdict.
  w <- testthat::capture_warnings(tab <- table_regression(fit))
  expect_length(w, 1L)
  expect_match(w, "optimizer returned code 3", fixed = TRUE)
  # The search could not improve on its last step: more iterations do not
  # help, and the warning does not advise them.
  expect_no_match(w, "iterlim", fixed = TRUE)
  expect_match(
    .nc_render(tab),
    spicy:::spicy_fmt(
      "note_nonconvergence",
      sprintf(spicy:::spicy_str("note_nonconvergence_code"), "3")
    ),
    fixed = TRUE
  )
})


# ---- 9. Once per model, named in a table of several ---------------------

test_that("two models: one warning for the one that failed, named", {
  skip_on_cran()
  ok <- glm(am ~ wt, binomial, mtcars)
  nc <- .nc_quiet(glm(am ~ hp, binomial, mtcars, control = list(maxit = 1)))
  w <- testthat::capture_warnings(tab <- table_regression(list(A = ok, B = nc)))
  expect_length(w, 1L)
  expect_match(w, "Model convergence problem (outcome: am)", fixed = TRUE)
  expect_match(
    .nc_render(tab),
    paste0(
      "B: model convergence problem: ",
      spicy:::spicy_str("note_nonconvergence_flag")
    ),
    fixed = TRUE
  )
  # Both failed: one warning each.
  w <- testthat::capture_warnings(table_regression(list(nc, nc)))
  expect_length(w, 2L)
})

test_that("the bundles name the fit that failed", {
  skip_on_cran()
  set.seed(2)
  n <- 60
  d <- data.frame(x = stats::rnorm(n), z = stats::rnorm(n))
  # Completely separated by x: glm.fit() stops at its iteration limit.
  d$y <- as.integer(d$x > 0)
  d$y2 <- stats::rbinom(n, 1, stats::plogis(d$z))
  conds <- .nc_conditions(
    tab <- table_regression_uv(d, y, c(x, z), method = "glm")
  )
  classed <- vapply(conds, inherits, NA, "spicy_nonconvergence")
  # The univariable model of x, and the multivariable model.
  expect_identical(sum(classed), 2L)
  out <- .nc_render(tab)
  expect_match(out, "Univariable: x: model convergence problem:", fixed = TRUE)
  expect_match(out, "Multivariable: model convergence problem:", fixed = TRUE)

  conds <- .nc_conditions(
    tab <- table_regression_outcomes(
      d,
      c(y, y2),
      exposure = x,
      covariates = z,
      method = "glm"
    )
  )
  expect_identical(
    sum(vapply(conds, inherits, NA, "spicy_nonconvergence")),
    1L
  )
  out <- .nc_render(tab)
  expect_match(out, "y: model convergence problem:", fixed = TRUE)
  expect_false(grepl("y2: model convergence", out, fixed = TRUE))
})


# ---- 10. In French --------------------------------------------------------

test_that("the note of any class follows the language", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  withr::local_options(spicy.language = "fr")
  fit <- MASS::polr(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE,
    control = list(maxit = 1)
  )
  w <- testthat::capture_warnings(tab <- table_regression(fit))
  # The condition stays English.
  expect_match(w, "iteration limit reached", fixed = TRUE)
  expect_match(
    .nc_render(tab),
    paste0(
      "Problème de convergence du modèle\u00A0: ",
      "limite d'itérations atteinte."
    ),
    fixed = TRUE
  )
})


# ---- 11. An object of another shape ---------------------------------------

test_that("a field of an unexpected shape gives no verdict, never an error", {
  skip_on_cran()
  # logistf's `iter` is read by name: an object whose `iter` has none.
  odd <- structure(
    list(iter = 3, control = list(maxit = 25)),
    class = "logistf"
  )
  expect_error(.read_convergence_fields(odd))
  expect_length(.convergence_problems(odd), 0L)
  expect_false(.is_nonconverged(odd))
})


# ---- 12. The fit statistics are kept, and the note says so ---------------

test_that("the note says the fit statistics come from the stopping point", {
  skip_on_cran()
  fit <- .nc_quiet(glm(am ~ wt, binomial, mtcars, control = list(maxit = 1)))
  sentence <- spicy:::spicy_str("note_nonconvergence_fit_stats")
  note <- function(...) {
    paste(
      attr(suppressWarnings(table_regression(fit, ...)), "note"),
      collapse = " "
    )
  }
  # The default rows (AIC, R2 of Tjur and McFadden) are printed, and the
  # sentence follows the note of the model.
  out <- note()
  expect_match(
    out,
    paste(.nc_expected("note_nonconvergence_flag"), sentence),
    fixed = TRUE
  )
  # Counts only: nothing computed at the stopping point is shown.
  expect_no_match(note(show_fit_stats = "nobs"), sentence, fixed = TRUE)
  expect_no_match(note(show_fit_stats = FALSE), sentence, fixed = TRUE)
  # A converged fit has no such sentence.
  ok <- glm(am ~ wt, binomial, mtcars)
  expect_no_match(
    paste(attr(table_regression(ok), "note"), collapse = " "),
    sentence,
    fixed = TRUE
  )
  # Two models: the sentence goes with the model that did not converge.
  out <- paste(
    attr(suppressWarnings(table_regression(list(ok, fit))), "note"),
    collapse = " "
  )
  expect_match(out, paste0("Model 2: model convergence problem"), fixed = TRUE)
  expect_match(out, sentence, fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(
    note(),
    "Les statistiques d'ajustement sont elles aussi calcul\u00e9es \u00e0 ce point d'arr\u00eat.",
    fixed = TRUE
  )
})

test_that("a glmmTMB whose derived statistics are blank has no such sentence", {
  fit <- .fit_glmmTMB_nonconverged()
  out <- paste(
    attr(suppressWarnings(table_regression(fit)), "note"),
    collapse = " "
  )
  expect_match(out, "Model convergence problem:", fixed = TRUE)
  expect_no_match(
    out,
    spicy:::spicy_str("note_nonconvergence_fit_stats"),
    fixed = TRUE
  )
})


# ---- 13. The PORT codes 9 and 10 of nlminb are worded --------------------

test_that("nlminb's iteration and evaluation limits are named, other messages pass", {
  skip_on_cran()
  # The messages of stats:::port_msg(), read on R 4.6.2.
  fake <- function(msg) {
    structure(
      list(
        fit = list(convergence = 1L, message = msg),
        sdr = list(pdHess = TRUE)
      ),
      class = "glmmTMB"
    )
  }
  kind <- function(msg) {
    vapply(.glmmTMB_convergence_problems(fake(msg)), `[[`, "", "kind")
  }
  expect_identical(
    kind("iteration limit reached without convergence (10)"),
    "iterations"
  )
  expect_identical(
    kind("function evaluation limit reached without convergence (9)"),
    "evaluations"
  )
  expect_identical(kind("false convergence (8)"), "engine_message")
  expect_identical(
    .convergence_problem_text(list(list(kind = "evaluations"))),
    spicy:::spicy_str("note_nonconvergence_evaluations")
  )
  # The PORT messages themselves, as stats names them.
  f <- function(p) sum((p - c(1, 2))^2) + p[1]^4
  expect_match(
    stats::nlminb(c(10, 10), f, control = list(iter.max = 2))$message,
    "without convergence (10)",
    fixed = TRUE
  )
  expect_match(
    stats::nlminb(c(10, 10), f, control = list(eval.max = 3))$message,
    "without convergence (9)",
    fixed = TRUE
  )
})

test_that("a glmmTMB capped by iter.max or eval.max says which in both languages", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  cap <- function(it, ev) {
    suppressWarnings(glmmTMB::glmmTMB(
      Reaction ~ Days + (1 | Subject),
      data = lme4::sleepstudy,
      control = glmmTMB::glmmTMBControl(
        optCtrl = list(iter.max = it, eval.max = ev)
      )
    ))
  }
  m10 <- cap(1, 100)
  skip_if_not(grepl("(10)", m10$fit$message, fixed = TRUE))
  w <- testthat::capture_warnings(tab <- table_regression(m10))
  expect_match(w, "iteration limit reached", fixed = TRUE)
  expect_no_match(.nc_render(tab), m10$fit$message, fixed = TRUE)
  expect_match(
    .nc_render(tab),
    "Model convergence problem: iteration limit reached",
    fixed = TRUE
  )
  m9 <- cap(100, 2)
  skip_if_not(grepl("(9)", m9$fit$message, fixed = TRUE))
  withr::local_options(spicy.language = "fr")
  tab <- suppressWarnings(table_regression(m9))
  expect_match(
    .nc_render(tab),
    "limite d'\u00e9valuations de la fonction atteinte",
    fixed = TRUE
  )
})


# ---- 14. The warning names the remedy of the class -----------------------

test_that("the warning gives the argument that raises the budget of the class", {
  skip_on_cran()
  fit <- .nc_quiet(glm(am ~ wt, binomial, mtcars, control = list(maxit = 1)))
  w <- testthat::capture_warnings(table_regression(fit))
  expect_match(w, "Raise `maxit` in `control = glm.control()`.", fixed = TRUE)
  # One sentence for each class the reader reads, none for the others.
  cls <- c(
    "glmmTMB",
    "merMod",
    "clm",
    "clmm",
    "polr",
    "svyolr",
    "flexsurvreg",
    "multinom",
    "hurdle",
    "zeroinfl",
    "selection",
    "mlogit",
    "logistf",
    "coxph",
    "fixest",
    "betareg",
    "rlm",
    "lmrob",
    "glmrob",
    "nls",
    "geeglm",
    "gam",
    "glm"
  )
  for (k in cls) {
    r <- .convergence_remedy(structure(list(), class = k))
    expect_type(r, "character")
    expect_length(r, 1L)
  }
  expect_null(.convergence_remedy(stats::lm(mpg ~ wt, mtcars)))
  expect_null(.convergence_remedy(NULL))
  # A budget is the remedy of a budget: none for another return code, but
  # where the sentence also names the optimizer.
  stopped <- list(.conv_problem("code", "3"))
  capped <- list(.conv_problem("code", "3"), .conv_problem("iterations"))
  for (k in c("selection", "mlogit", "polr", "zeroinfl")) {
    fit <- structure(list(), class = k)
    expect_null(.convergence_remedy(fit, stopped))
    expect_identical(
      .convergence_remedy(fit, capped),
      .convergence_remedy(fit)
    )
  }
  for (k in c("glmmTMB", "merMod")) {
    fit <- structure(list(), class = k)
    expect_identical(
      .convergence_remedy(fit, stopped),
      .convergence_remedy(fit)
    )
  }
  # The arguments the sentences name, in the installed engines.
  has <- function(pkg, fn, args) {
    if (requireNamespace(pkg, quietly = TRUE)) {
      expect_true(all(
        args %in% names(formals(utils::getFromNamespace(fn, pkg)))
      ))
    }
  }
  has("stats", "glm.control", "maxit")
  has("stats", "nls.control", "maxiter")
  has("MASS", "rlm.default", "maxit")
  has("robustbase", "lmrob.control", "max.it")
  has("robustbase", "glmrobMqle.control", "maxit")
  has("robustbase", "glmrobMT.control", "maxit")
  has("robustbase", "glmrobBY.control", "maxit")
  has("nnet", "nnet.default", "maxit")
  has("survival", "coxph.control", "iter.max")
  has("ordinal", "clm.control", "maxIter")
  has("logistf", "logistf.control", "maxit")
  has("betareg", "betareg.control", "maxit")
  has("geepack", "geese.control", "maxit")
  has("mgcv", "gam.control", "maxit")
  has("pscl", "zeroinfl.control", "maxit")
  has("pscl", "hurdle.control", "maxit")
  has("glmmTMB", "glmmTMBControl", c("optCtrl", "optimizer"))
  has("lme4", "lmerControl", c("optimizer", "optCtrl"))
  has("lme4", "glmerControl", c("optimizer", "optCtrl"))
  has("fixest", "feglm", c("glm.iter", "fixef.iter"))
})

test_that("a converged fit with a negative variance has one classed warning", {
  skip_on_cran()
  skip_if_not_installed("betareg")
  data("GasolineYield", package = "betareg", envir = environment())
  fit <- betareg::betareg(yield ~ gravity + temp, data = GasolineYield)
  diag(fit$vcov)[c("gravity", "temp")] <- -1e-3
  seen <- list()
  tab <- withCallingHandlers(
    table_regression(fit, output = "long"),
    warning = function(w) {
      # R's own deprecation warnings left out, as in .nc_conditions().
      if (!inherits(w, "deprecatedWarning")) {
        seen <<- c(seen, list(w))
      }
      invokeRestart("muffleWarning")
    }
  )
  expect_length(seen, 1L)
  expect_s3_class(seen[[1L]], "spicy_undefined_stat")
  expect_match(
    conditionMessage(seen[[1L]]),
    "Negative variance of `gravity`, `temp` (outcome: yield)",
    fixed = TRUE
  )
  tab <- as.data.frame(tab)
  gone <- tab[tab$term %in% c("gravity", "temp"), ]
  expect_identical(nrow(gone), 2L)
  expect_true(all(is.na(gone$std.error)) && all(is.na(gone$p.value)))
  # A missing standard error whose variance is not negative is not one.
  frame <- list(coefs = data.frame(std_error = NaN), info = list(dv = "mpg"))
  ok <- lm(mpg ~ wt, mtcars)
  expect_no_warning(expect_false(.warn_negative_variance(frame, ok, FALSE)))
  # Without a vcov() method, no claim either.
  none <- structure(list(), class = "none")
  expect_false(.warn_negative_variance(frame, none, TRUE))
})

test_that("an infinite variance names its coefficients, and empties their cells", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  frame <- as_regression_frame(fit)
  at <- which(frame$coefs$term == "hp")
  frame$coefs$std_error[at] <- Inf
  frame$coefs$p_value[at] <- 1
  local_mocked_bindings(as_regression_frame = function(fit, ...) frame)
  expect_warning(
    out <- as_regression_frame_validated(fit, vcov = "HC3"),
    "Infinite variance of `hp` (outcome: mpg); SE, CI and p are left empty.",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  cells <- c("std_error", "ci_lower", "ci_upper", "statistic", "p_value")
  expect_true(all(is.na(out$coefs[at, cells])))
  expect_false(anyNA(out$coefs[-at, cells]))
  expect_equal(out$coefs$estimate, unname(coef(fit)))
  frame$coefs$std_error <- Inf
  expect_warning(
    as_regression_frame_validated(fit, vcov = "HC3"),
    "Infinite variance of every coefficient (outcome: mpg)",
    fixed = TRUE
  )
})

test_that("a NaN warning that is no negative variance reaches the user", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mtcars)
  frame <- as_regression_frame(fit)
  local_mocked_bindings(
    as_regression_frame = function(fit, ...) {
      sqrt(-1)
      frame
    }
  )
  nan <- gettext("NaNs produced", domain = "R")
  expect_warning(as_regression_frame_validated(fit), nan, fixed = TRUE)
})
