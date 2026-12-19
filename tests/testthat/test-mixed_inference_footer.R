# ---------------------------------------------------------------------------
# Phase 7c8a tests: fixed-effect inference (p-values + CI) for mixed-effects
# fits. Two-part assertion:
#   (1) Behavioral -- coefs carry the right test_type / df / p_value per class.
#   (2) Footer -- the annotation line names the inference method.
# ---------------------------------------------------------------------------

# ---- 1. lmer fallback: Wald-z when lmerTest is NOT loaded --------------

test_that("lmer (no lmerTest) -> Wald-z with df = Inf, p from pnorm", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(all(fr$coefs$test_type == "z"))
  expect_true(all(!is.finite(fr$coefs$df)))
  # p-value should be 2 * pnorm(-|t|) with t = est / SE.
  for (i in seq_len(nrow(fr$coefs))) {
    stat <- fr$coefs$estimate[i] / fr$coefs$std_error[i]
    expect_equal(
      fr$coefs$p_value[i],
      2 * stats::pnorm(-abs(stat)),
      tolerance = 1e-12
    )
  }
})

test_that("lmer (no lmerTest) -> CI uses z-quantile (NOT t with naive df)", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  fr <- as_regression_frame(fit, model_id = "M1")
  z_crit <- stats::qnorm(0.975)
  for (i in seq_len(nrow(fr$coefs))) {
    expect_equal(
      fr$coefs$ci_lower[i],
      fr$coefs$estimate[i] - z_crit * fr$coefs$std_error[i],
      tolerance = 1e-12
    )
    expect_equal(
      fr$coefs$ci_upper[i],
      fr$coefs$estimate[i] + z_crit * fr$coefs$std_error[i],
      tolerance = 1e-12
    )
  }
})


# ---- 2. lmerTest path stays Satterthwaite (regression guard) ------------

test_that("lmerTest::lmer -> Satterthwaite t-test, finite df", {
  skip_if_not_installed("lmerTest")
  fit <- lmerTest::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy
  )
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(all(fr$coefs$test_type == "t"))
  expect_true(all(is.finite(fr$coefs$df)))
  # Satterthwaite df should be finite and < n (180).
  expect_true(all(fr$coefs$df < stats::nobs(fit)))
})


# ---- 3. Footer annotation: lmerModLmerTest -> Satterthwaite line --------

test_that("footer annotates lmerModLmerTest fits with Satterthwaite line", {
  skip_if_not_installed("lmerTest")
  fit <- lmerTest::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy
  )
  fr <- as_regression_frame(fit, model_id = "M1")
  out <- spicy:::build_mixed_inference_footer_block_from_frames(list(fr))
  # Pin the complete footer sentence, not just the method fragments.
  expect_identical(
    out,
    "P-values and CIs: t distribution with Satterthwaite df."
  )
})


# ---- 4. Footer annotation: lmerMod (no lmerTest) -> Wald-z line --------

test_that("footer annotates lmerMod (no lmerTest) with the Wald z method", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  fr <- as_regression_frame(fit, model_id = "M1")
  out <- spicy:::build_mixed_inference_footer_block_from_frames(list(fr))
  # Pin the complete sentence: the method, and no advice to the analyst.
  expect_identical(
    out,
    "P-values and CIs: normal distribution, large-sample approximation."
  )
})


# ---- 5. Footer annotation per class -------------------------------------

test_that("footer annotates glmer with Wald z", {
  skip_if_not_installed("lme4")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  suppressMessages(suppressWarnings(
    fit <- lme4::glmer(am ~ mpg + (1 | cyl), data = d, family = binomial)
  ))
  fr <- as_regression_frame(fit, model_id = "M1")
  out <- spicy:::build_mixed_inference_footer_block_from_frames(list(fr))
  # Pin the complete footer sentence for the glmer class.
  expect_identical(
    out,
    "P-values and CIs: normal distribution, large-sample approximation."
  )
})

test_that("footer annotates glmmTMB with Wald z", {
  skip_if_not_installed("glmmTMB")
  fit <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy
  )
  fr <- as_regression_frame(fit, model_id = "M1")
  out <- spicy:::build_mixed_inference_footer_block_from_frames(list(fr))
  # Pin the complete footer sentence for the glmmTMB class.
  expect_identical(
    out,
    "P-values and CIs: normal distribution, large-sample approximation."
  )
})

test_that("footer annotates lme with containment df", {
  skip_if_not_installed("nlme")
  fit <- nlme::lme(
    distance ~ age + Sex,
    data = nlme::Orthodont,
    random = ~ 1 | Subject
  )
  fr <- as_regression_frame(fit, model_id = "M1")
  out <- spicy:::build_mixed_inference_footer_block_from_frames(list(fr))
  # Pin the complete footer sentence for the nlme class.
  expect_identical(
    out,
    "P-values and CIs: t distribution with containment df."
  )
  # Decision 15 of 2026-12-18: the French names the rule and keeps the
  # name of the method in parentheses.
  withr::local_options(spicy.language = "fr")
  expect_identical(
    spicy:::build_mixed_inference_footer_block_from_frames(list(fr)),
    paste0(
      "Valeurs\u00A0p et IC\u00A0: loi t aux degr\u00E9s de libert\u00E9 ",
      "par inclusion (m\u00E9thode containment)."
    )
  )
})


# ---- 6. Footer is silent for non-mixed classes --------------------------

test_that("footer returns NULL for lm fits (non-mixed)", {
  fr <- as_regression_frame(lm(mpg ~ wt, data = mtcars), model_id = "M1")
  out <- spicy:::build_mixed_inference_footer_block_from_frames(list(fr))
  expect_null(out)
})

test_that("footer returns NULL for glm fits (non-mixed)", {
  fr <- as_regression_frame(
    glm(am ~ mpg, data = mtcars, family = binomial),
    model_id = "M1"
  )
  out <- spicy:::build_mixed_inference_footer_block_from_frames(list(fr))
  expect_null(out)
})

test_that("footer returns NULL for an empty frame list", {
  expect_null(spicy:::build_mixed_inference_footer_block_from_frames(list()))
})


# ---- 7. Multi-model: per-model prefix -----------------------------------

test_that("footer consolidates identical per-model lines (no 'Model k:' prefix)", {
  # When every model in the list produces the SAME annotation, the
  # builder collapses to a single line -- the per-model "Model k:"
  # prefix would just be three identical copies of the same sentence
  # and is purely noise.
  skip_if_not_installed("lme4")
  fit1 <- lme4::lmer(Reaction ~ 1 + (1 | Subject), data = lme4::sleepstudy)
  fit2 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  fr1 <- as_regression_frame(fit1, model_id = "M1")
  fr2 <- as_regression_frame(fit2, model_id = "M2")
  out <- spicy:::build_mixed_inference_footer_block_from_frames(list(fr1, fr2))
  expect_false(grepl("Model 1:", out, fixed = TRUE))
  expect_false(grepl("Model 2:", out, fixed = TRUE))
  # Pin the single consolidated sentence exactly.
  expect_identical(
    out,
    "P-values and CIs: normal distribution, large-sample approximation."
  )
})

test_that("footer prefixes per model in multi-model lists", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  fit_lmer <- lme4::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy
  )
  fit_lme <- nlme::lme(
    distance ~ age + Sex,
    data = nlme::Orthodont,
    random = ~ 1 | Subject
  )
  fr1 <- as_regression_frame(fit_lmer, model_id = "M1")
  fr2 <- as_regression_frame(fit_lme, model_id = "M2")
  out <- spicy:::build_mixed_inference_footer_block_from_frames(list(fr1, fr2))
  # Pin the full two-line block: prefixed lmer fallback + lme line.
  expect_identical(
    out,
    paste0(
      "Model 1: p-values and CIs: normal distribution, large-sample ",
      "approximation.\n",
      "Model 2: p-values and CIs: t distribution with containment df."
    )
  )
})


# ---- 8. End-to-end: line appears in table_regression() output -----------

test_that("table_regression() footer surfaces the inference annotation", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  out <- capture.output(print(table_regression(fit)))
  combined <- paste(out, collapse = "\n")
  # The full footer sentence must survive rendering as one printed line.
  expect_match(
    combined,
    "P-values and CIs: normal distribution, large-sample approximation.",
    fixed = TRUE
  )
})

test_that("orchestrator path keeps the Satterthwaite footer (default ci_method)", {
  skip_if_not_installed("lmerTest")
  # table_regression() always passes its match.arg default "wald" to the
  # frames; that request must not override the Satterthwaite regime the
  # rows actually carry (the footer used to say "Wald-z" over
  # Satterthwaite-t rows).
  fit <- lmerTest::lmer(
    Reaction ~ Days + (Days | Subject),
    data = lme4::sleepstudy
  )
  out <- table_regression(fit)
  note <- paste(attr(out, "note"), collapse = "\n")
  expect_match(
    note,
    "P-values and CIs: t distribution with Satterthwaite df.",
    fixed = TRUE
  )
  expect_false(grepl("normal distribution", note, fixed = TRUE))
})

test_that("CR* on mixed fits names the cluster-robust Satterthwaite df", {
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("clubSandwich")
  fit <- lmerTest::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy
  )
  out <- table_regression(fit, vcov = "CR2", cluster = ~Subject)
  note <- paste(attr(out, "note"), collapse = "\n")
  expect_match(
    note,
    "P-values and CIs: t distribution with cluster-robust Satterthwaite df.",
    fixed = TRUE
  )
  expect_false(grepl("with Satterthwaite df", note, fixed = TRUE))
})


# ---- 9. The subject follows the columns shown ---------------------------

test_that("the subject of the sentence: five subjects and none", {
  key <- function(p = FALSE, tests = FALSE, ci = FALSE) {
    spicy:::.inference_subject_key(list(p = p, tests = tests, ci = ci))
  }
  expect_identical(key(p = TRUE, ci = TRUE), "note_inference_p_ci")
  expect_identical(key(p = TRUE), "note_inference_p")
  expect_identical(key(ci = TRUE), "note_inference_ci")
  expect_identical(key(tests = TRUE, ci = TRUE), "note_inference_tests_ci")
  expect_identical(key(tests = TRUE), "note_inference_tests")
  # P-values name the tests already: a t column beside them adds nothing.
  expect_identical(key(p = TRUE, tests = TRUE), "note_inference_p")
  expect_null(key())
})

test_that("what the table shows: stars, t and df, intervals, AME columns", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  fr <- as_regression_frame(fit, model_id = "M1")
  shown <- function(cols, stars = FALSE) {
    unlist(spicy:::.inference_shown(fr, cols, stars))
  }
  expect_identical(
    shown(c("b", "se", "ci", "p")),
    c(p = TRUE, tests = FALSE, ci = TRUE)
  )
  # Stars on a coefficient stand for its p-value, on B as on beta.
  expect_identical(
    shown(c("b", "se"), stars = TRUE),
    c(p = TRUE, tests = FALSE, ci = FALSE)
  )
  expect_true(shown("beta", stars = TRUE)[["p"]])
  expect_false(shown("se", stars = TRUE)[["p"]])
  expect_identical(
    shown(c("b", "t")),
    c(p = FALSE, tests = TRUE, ci = FALSE)
  )
  expect_true(shown("df")[["tests"]])
  # An interval that is not a Wald interval on the same distribution is
  # outside the sentence.
  fr_prof <- fr
  fr_prof$info$ci_method <- "profile"
  expect_false(spicy:::.inference_shown(fr_prof, "ci")$ci)
  # No AME rows: the AME columns show nothing of this model.
  expect_identical(
    shown(c("ame", "ame_ci", "ame_p"), stars = TRUE),
    c(p = FALSE, tests = FALSE, ci = FALSE)
  )
  # AME rows tested on the coefficients' z: the AME columns count as
  # their coefficient twins, stars on the AME included.
  fr_ame <- fr
  ame <- fr$coefs[fr$coefs$term == "Days", , drop = FALSE]
  ame$estimate_type <- "ame"
  fr_ame$coefs <- rbind(fr$coefs, ame)
  expect_identical(
    unlist(spicy:::.inference_shown(fr_ame, c("ame_ci", "ame_df"))),
    c(p = FALSE, tests = TRUE, ci = TRUE)
  )
  expect_true(spicy:::.inference_shown(fr_ame, "ame", stars = TRUE)$p)
  # The same rows under an AME sentence of their own: they do not count.
  fr_ame$info$extras$use_ame_satterthwaite <- TRUE
  expect_identical(
    unlist(spicy:::.inference_shown(fr_ame, c("ame", "ame_ci", "ame_p"))),
    c(p = FALSE, tests = FALSE, ci = FALSE)
  )
})

test_that("the sentence follows the columns of the table", {
  skip_if_not_installed("lmerTest")
  fit <- lmerTest::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy
  )
  note <- function(...) attr(table_regression(fit, ...), "note")
  dist <- ": t distribution with Satterthwaite df."
  expect_match(
    note(show_columns = c("b", "se", "ci")),
    paste0("CIs", dist),
    fixed = TRUE
  )
  expect_false(grepl("P-values", note(show_columns = c("b", "se", "ci"))))
  expect_match(
    note(show_columns = c("b", "se", "p")),
    paste0("P-values", dist),
    fixed = TRUE
  )
  expect_match(
    note(show_columns = c("b", "se", "ci", "p")),
    paste0("P-values and CIs", dist),
    fixed = TRUE
  )
  expect_match(
    note(show_columns = c("b", "se", "t", "df")),
    paste0("Tests", dist),
    fixed = TRUE
  )
  expect_match(
    note(show_columns = c("b", "se", "t", "ci")),
    paste0("Tests and CIs", dist),
    fixed = TRUE
  )
  expect_match(
    note(show_columns = c("b", "se"), stars = TRUE),
    paste0("P-values", dist),
    fixed = TRUE
  )
  expect_false(grepl("distribution", note(show_columns = c("b", "se"))))
})

test_that("two models whose subjects differ get one sentence each", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  fr1 <- as_regression_frame(fit, model_id = "M1")
  fr2 <- fr1
  fr2$info$ci_method <- "profile"
  out <- spicy:::build_mixed_inference_footer_block_from_frames(
    list(fr1, fr2),
    show_columns = c("b", "ci", "p")
  )
  expect_identical(
    out,
    paste0(
      "Model 1: p-values and CIs: normal distribution, large-sample ",
      "approximation.\n",
      "Model 2: p-values: normal distribution, large-sample approximation."
    )
  )
  # Neither shows anything the distribution governs: no sentence.
  expect_null(spicy:::build_mixed_inference_footer_block_from_frames(
    list(fr1, fr2),
    show_columns = c("b", "se")
  ))
})

test_that("table_stack() keeps the subject of each panel", {
  skip_if_not_installed("lmerTest")
  fit <- lmerTest::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy
  )
  note <- attr(
    suppressMessages(table_stack(
      A = table_regression(fit, show_columns = c("b", "se", "ci", "p")),
      B = table_regression(fit, show_columns = c("b", "se", "ci")),
      C = table_regression(fit, show_columns = c("b", "se"))
    )),
    "note"
  )
  expect_match(
    note,
    paste(
      "\nA: p-values and CIs: t distribution with Satterthwaite df.",
      "B: CIs: t distribution with Satterthwaite df.",
      sep = "\n"
    ),
    fixed = TRUE
  )
  expect_no_match(note, "C: ", fixed = TRUE)
})

test_that("a table of AME alone keeps the sentence only where it governs them", {
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("broom")
  ss <- lme4::sleepstudy
  # A covariate that varies between subjects only.
  ss$w <- rep(rep(c(-1, 0, 1), 6), each = 10)
  d <- mtcars
  d$g <- rep(1:8, 4)
  cols <- c("ame", "ame_se", "ame_p")
  run <- function(fit, ...) {
    suppressWarnings(suppressMessages(
      table_regression(fit, show_columns = cols, ...)
    ))
  }
  # The AME have their own sentence: the coefficients' one is not said.
  gone <- list(
    glm_cr2 = run(
      glm(am ~ wt + hp, family = binomial, data = d),
      vcov = "CR2",
      cluster = ~g
    ),
    # Containment df that differ between Days, within subjects, and w,
    # between them: each AME takes the smallest df it depends on.
    lme_min_df = run(
      nlme::lme(Reaction ~ Days + w, random = ~ 1 | Subject, data = ss)
    )
  )
  for (id in names(gone)) {
    note <- attr(gone[[id]], "note")
    expect_match(note, "AME inference: ", fixed = TRUE, label = id)
    expect_no_match(note, "P-values", fixed = TRUE, label = id)
  }
  # The AME are tested on the coefficients' distribution: the sentence
  # stays, and the p-value shown is the one of the distribution it names.
  kept <- list(
    # lmerTest gives the Satterthwaite df of each AME contrast: the
    # sentence of the coefficients speaks for the AME as well.
    lmertest = list(
      run(lmerTest::lmer(Reaction ~ Days + (Days | Subject), ss)),
      "P-values: t distribution with Satterthwaite df.",
      "t"
    ),
    lme = list(
      run(nlme::lme(Reaction ~ Days, random = ~ 1 | Subject, data = ss)),
      "P-values: t distribution with containment df.",
      "t"
    ),
    glmer = list(
      run(lme4::glmer(
        am ~ wt + (1 | g),
        family = binomial,
        data = transform(d, wt = wt - mean(wt))
      )),
      "P-values: normal distribution, large-sample approximation.",
      "z"
    ),
    glmmTMB = list(
      run(glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = ss)),
      "P-values: normal distribution, large-sample approximation.",
      "z"
    ),
    df = list(
      run(lm(mpg ~ wt + hp, data = mtcars), df = 30),
      "P-values: t distribution with 30 df (set by the df argument).",
      "t30"
    )
  )
  for (id in names(kept)) {
    tb <- kept[[id]][[1L]]
    expect_match(attr(tb, "note"), kept[[id]][[2L]], fixed = TRUE, label = id)
    td <- broom::tidy(tb)
    am <- td[td$estimate_type == "ame", , drop = FALSE]
    expect_gt(nrow(am), 0L)
    stat <- abs(am$estimate / am$std.error)
    want <- switch(
      kept[[id]][[3L]],
      z = 2 * stats::pnorm(-stat),
      t = 2 * stats::pt(-stat, am$df),
      t30 = 2 * stats::pt(-stat, 30)
    )
    expect_equal(am$p.value, want, tolerance = 1e-8, label = id)
  }
  expect_true(all(is.finite(broom::tidy(kept$lme[[1L]])$df)))
})

test_that("an inference key retired for the subject is an unknown label", {
  withr::local_options(spicy.labels = list(note_pvalues_satterthwaite = "x"))
  expect_error(
    table_regression(lm(mpg ~ wt, data = mtcars)),
    "Unknown: \"note_pvalues_satterthwaite\"",
    fixed = TRUE
  )
})

# ---- 10. The AME sentences need an AME test or interval shown -----------

test_that("an AME test or interval: p, ci or df column, or stars beside ame", {
  f <- spicy:::.ame_inference_shown
  expect_true(f(c("b", "ame", "ame_p")))
  expect_true(f(c("ame", "ame_ci")))
  expect_true(f("ame_df"))
  expect_true(f(c("b", "ame"), stars = TRUE))
  expect_false(f(c("b", "se", "ame", "ame_se")))
  expect_false(f(c("b", "se", "p", "ame")))
  expect_false(f(c("b", "p"), stars = TRUE))
  expect_false(f(character(0)))
})

test_that("glm under CR2: the Satterthwaite AME sentence needs an AME test", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- mtcars
  d$g <- rep(1:8, 4)
  fit <- glm(am ~ wt + hp, family = binomial, data = d)
  note <- function(cols, stars = FALSE) {
    attr(
      suppressWarnings(table_regression(
        fit,
        vcov = "CR2",
        cluster = ~g,
        show_columns = cols,
        stars = stars
      )),
      "note"
    )
  }
  ame <- "AME inference: "
  bare <- note(c("b", "se", "ame", "ame_se"))
  expect_no_match(bare, ame, fixed = TRUE)
  # Nor does the coefficients' sentence take the AME columns in its place.
  expect_no_match(bare, "P-values|Tests|CIs:")
  expect_match(note(c("b", "se", "ame", "ame_se", "ame_p")), ame, fixed = TRUE)
  expect_match(note(c("b", "se", "ame", "ame_ci")), ame, fixed = TRUE)
  expect_match(note(c("b", "se", "ame"), stars = TRUE), ame, fixed = TRUE)
})

test_that("the smallest-df AME sentence needs an AME test", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  ss <- lme4::sleepstudy
  set.seed(3)
  ss$w <- rep(rnorm(18), each = 10)
  # A between-subject w and a within-subject Days: different containment
  # df, and each AME takes the smallest one it depends on.
  fit <- nlme::lme(Reaction ~ Days * w, random = ~ 1 | Subject, data = ss)
  note <- function(cols) {
    attr(suppressWarnings(table_regression(fit, show_columns = cols)), "note")
  }
  bare <- note(c("b", "ame"))
  expect_no_match(bare, "AME inference", fixed = TRUE)
  expect_no_match(bare, "P-values|Tests|CIs:")
  expect_match(
    note(c("b", "ame", "ame_p")),
    "AME inference: t distribution with the smallest df",
    fixed = TRUE
  )
})

test_that("the AME test of an lmerTest fit is said by the sentence of the coefficients", {
  skip_on_cran()
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  ss <- lme4::sleepstudy
  set.seed(3)
  ss$w <- rep(rnorm(18), each = 10)
  # Each AME takes the Satterthwaite df of its own contrast: no
  # "smallest df", and the sentence of the coefficients, which names
  # that distribution, appears as soon as an AME shows a test.
  fit <- lmerTest::lmer(Reaction ~ Days * w + (1 | Subject), ss)
  note <- function(cols) {
    attr(table_regression(fit, show_columns = cols), "note")
  }
  bare <- note(c("b", "ame"))
  expect_no_match(bare, "AME inference", fixed = TRUE)
  expect_no_match(bare, "P-values|Tests|CIs:")
  tested <- note(c("b", "ame", "ame_p"))
  expect_match(
    tested,
    "P-values: t distribution with Satterthwaite df.",
    fixed = TRUE
  )
  expect_no_match(tested, "AME inference", fixed = TRUE)
})
