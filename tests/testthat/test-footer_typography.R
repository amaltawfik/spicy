# ---------------------------------------------------------------------------
# The sprintf family of footers follows the table's decimal mark.
#
# Five footers used to write their numbers with a hard-coded
# `sprintf("%.Nf")`, so a table asked for commas printed "1,10" in the
# body and "= -1.72" three lines below it. They now route through
# `.footer_num()`, the sprintf twin: fixed decimals at any magnitude,
# non-finites spelled out, the mark pinned.
#
# Two invariants are pinned here, and both are load-bearing:
#   * under a point every one of these strings is BYTE-IDENTICAL to the
#     `sprintf()` form it replaces -- that is the non-regression pin;
#   * under a comma only the RENDERED numbers move; term labels, R code
#     quoted back to the reader, and integers stay exactly as they were.
#
# The one footer output that deliberately changed under a point is the
# random-effects LR-test p ("= 0.500" -> "= .500"), which joins the
# leading-zero convention every other p in the package already follows
# (decision 46, point 2). Its guards live at the bottom.
# ---------------------------------------------------------------------------

# ---- Fixtures: bare frames, so the assertions are about the strings ------

.ft_frame <- function(cls, extras) {
  list(info = list(class = cls, extras = extras))
}

.ft_thresholds <- function() {
  data.frame(
    term = c("1|2", "2|3", "3|4"),
    estimate = c(-1.3412, 1.2537, 3.4711),
    stringsAsFactors = FALSE
  )
}


# ---- 1. Ordinal cut-points ------------------------------------------------

test_that("the compact thresholds footer follows the mark", {
  fr <- .ft_frame("polr", list(thresholds = .ft_thresholds()))
  expect_identical(
    spicy:::build_ordinal_thresholds_footer_block_from_frames(list(fr)),
    nb("Thresholds: 1|2 = -1.34, 2|3 = 1.25, 3|4 = 3.47.")
  )
  # Under a comma the cut-points are separated by a semicolon, which no
  # decimal comma can be mistaken for.
  expect_identical(
    spicy:::build_ordinal_thresholds_footer_block_from_frames(
      list(fr),
      decimal_mark = ","
    ),
    nb("Thresholds: 1|2 = -1,34; 2|3 = 1,25; 3|4 = 3,47.")
  )
})

test_that("a cut-point LABEL keeps its own punctuation under a comma", {
  # `cut()` names its levels "[-2.73,-0.0666]" -- those dots are part of
  # a factor level, i.e. DATA, and the mark has no business in them.
  th <- data.frame(
    term = "[-2.73,-0.0666]|(-0.0666,0.756]",
    estimate = -1.7234,
    stringsAsFactors = FALSE
  )
  out <- spicy:::build_ordinal_thresholds_footer_block_from_frames(
    list(.ft_frame("polr", list(thresholds = th))),
    decimal_mark = ","
  )
  expect_identical(
    out,
    nb("Thresholds: [-2.73,-0.0666]|(-0.0666,0.756] = -1,72.")
  )
})


# ---- 2. Cox concordance ---------------------------------------------------

test_that("the Cox concordance footer follows the mark", {
  fr <- .ft_frame("coxph", list(concordance = list(c = 0.6041, se = 0.0312)))
  expect_identical(
    spicy:::build_survival_footer_block_from_frames(list(fr)),
    nb("Concordance C = 0.60 (SE = 0.03).")
  )
  expect_identical(
    spicy:::build_survival_footer_block_from_frames(
      list(fr),
      decimal_mark = ","
    ),
    nb("Concordance C = 0,60 (SE = 0,03).")
  )
})

test_that("a concordance without its SE follows the mark too", {
  # The engine reports C without a standard error (an rms::cph refit
  # from a stored design, a survey fit whose replicate SEs failed):
  # the shorter sentence takes the same route.
  fr <- .ft_frame("coxph", list(concordance = list(c = 0.6041, se = NA_real_)))
  expect_identical(
    spicy:::build_survival_footer_block_from_frames(list(fr)),
    nb("Concordance C = 0.60.")
  )
  expect_identical(
    spicy:::build_survival_footer_block_from_frames(
      list(fr),
      decimal_mark = ","
    ),
    nb("Concordance C = 0,60.")
  )
})


# ---- 3. Parametric survival: scale and auxiliary parameters ---------------

test_that("the survreg scale follows the mark", {
  fr <- .ft_frame(
    "survreg",
    list(distribution = "weibull", scale_parameter = 0.7512)
  )
  expect_identical(
    spicy:::build_survival_footer_block_from_frames(list(fr)),
    nb("Distribution: Weibull; scale = 0.75.")
  )
  expect_identical(
    spicy:::build_survival_footer_block_from_frames(
      list(fr),
      decimal_mark = ","
    ),
    nb("Distribution: Weibull; scale = 0,75.")
  )
})

test_that("the flexsurv auxiliary parameters follow the mark", {
  fr <- .ft_frame(
    "flexsurvreg",
    list(
      distribution = "weibull",
      aux_parameters = c(shape = 1.3312, scale = 531.0489)
    )
  )
  expect_identical(
    spicy:::build_survival_footer_block_from_frames(list(fr)),
    nb("Distribution: Weibull; shape = 1.33, scale = 531.05.")
  )
  expect_identical(
    spicy:::build_survival_footer_block_from_frames(
      list(fr),
      decimal_mark = ","
    ),
    nb("Distribution: Weibull; shape = 1,33, scale = 531,05.")
  )
})

test_that("a small flexsurv parameter keeps two significant digits, never 0.00", {
  # Gompertz shape and rate of the lung data, on a day axis: two decimals
  # wrote both "0.00". Expected values rounded by hand.
  fr <- .ft_frame(
    "flexsurvreg",
    list(
      distribution = "gompertz",
      aux_parameters = c(shape = 0.001394352, rate = 0.0002432249)
    )
  )
  expect_identical(
    spicy:::build_survival_footer_block_from_frames(list(fr)),
    nb("Distribution: Gompertz; shape = 0.0014, rate = 0.00024.")
  )
  expect_identical(
    spicy:::build_survival_footer_block_from_frames(
      list(fr),
      decimal_mark = ","
    ),
    nb("Distribution: Gompertz; shape = 0,0014, rate = 0,00024.")
  )
})

test_that("the per-model survival lines all follow the mark", {
  frames <- list(
    .ft_frame("coxph", list(concordance = list(c = 0.6041, se = 0.0312))),
    .ft_frame(
      "survreg",
      list(distribution = "weibull", scale_parameter = 0.7512)
    )
  )
  expect_identical(
    spicy:::build_survival_footer_block_from_frames(frames, decimal_mark = ","),
    paste0(
      nb("Model 1: Concordance C = 0,60 (SE = 0,03).\n"),
      nb("Model 2: Distribution: Weibull; scale = 0,75.")
    )
  )
})


# ---- 4. The Bayesian notes ------------------------------------------------
#
# These two sentences are built at FRAME BUILD time, where the mark is
# not known -- a frame is the model's data and carries no typography. So
# the frame stores the numbers beside the sentence and the footer
# replays the same producer under the table's mark. The producers are
# pure functions of a diagnostics list, which is what makes them
# testable without a sampler.

.ft_loo_diag <- function(...) {
  utils::modifyList(
    list(
      has_elpd = TRUE,
      elpd_se = 12.3456,
      has_waic = TRUE,
      waic_se = 11.9876,
      n_bad_k = 0L,
      n_k = 100L,
      k_thr = 0.7,
      n_bad_p = 0L
    ),
    list(...)
  )
}

.ft_conv_diag <- function(...) {
  utils::modifyList(
    list(
      rhat = NA_real_,
      ess = NA_integer_,
      ess_bar = 400L,
      n_div = NA_integer_,
      bfmi = NA_real_,
      div_unavailable = FALSE
    ),
    list(...)
  )
}

test_that("the predictive-accuracy SEs follow the mark", {
  d <- .ft_loo_diag()
  expect_identical(
    spicy:::.stan_loo_text(d),
    nb(
      "Predictive accuracy by PSIS-LOO / WAIC; SE(ELPD) = 12.3; SE(WAIC) = 12.0."
    )
  )
  expect_identical(
    spicy:::.stan_loo_text(d, ","),
    nb(
      "Predictive accuracy by PSIS-LOO / WAIC; SE(ELPD) = 12,3; SE(WAIC) = 12,0."
    )
  )
})

test_that("each predictive-accuracy method names itself alone", {
  expect_identical(
    spicy:::.stan_loo_text(.ft_loo_diag(has_waic = FALSE)),
    nb("Predictive accuracy by PSIS-LOO; SE(ELPD) = 12.3.")
  )
  expect_identical(
    spicy:::.stan_loo_text(.ft_loo_diag(has_elpd = FALSE)),
    nb("Predictive accuracy by WAIC; SE(WAIC) = 12.0.")
  )
})

test_that("the reliability caveats follow the mark and carry no R code", {
  d <- .ft_loo_diag(n_bad_k = 3L, n_bad_p = 2L)
  dot <- spicy:::.stan_loo_text(d)
  com <- spicy:::.stan_loo_text(d, ",")
  # The quoted THRESHOLDS are prose and follow the mark ...
  expect_match(dot, nb("(Pareto k > 0.70)"), fixed = TRUE)
  expect_match(com, nb("(Pareto k > 0,70)"), fixed = TRUE)
  expect_match(dot, nb("(p_waic > 0.4)"), fixed = TRUE)
  expect_match(com, nb("(p_waic > 0,4)"), fixed = TRUE)
  # ... and the note carries no R code: the remedies are for the
  # analyst and live in the warnings of .stan_info().
  expect_no_match(dot, "`", fixed = TRUE)
  expect_no_match(dot, "k_threshold", fixed = TRUE)
  # Counts are integers; nothing to mark.
  expect_match(com, "unreliable for 3 of 100 observations", fixed = TRUE)
})

test_that("a silent loo diagnostic produces no note", {
  expect_null(
    spicy:::.stan_loo_text(.ft_loo_diag(has_elpd = FALSE, has_waic = FALSE))
  )
  expect_null(spicy:::.stan_loo_text(NULL))
})

test_that("the sampler diagnostics follow the mark, targets included", {
  d <- .ft_conv_diag(rhat = 1.0342, ess = 120L, n_div = 5L, bfmi = 0.1234)
  expect_identical(
    spicy:::.stan_convergence_text(d),
    paste0(
      nb("Sampler diagnostics: max R-hat = 1.034 (target < 1.01); "),
      nb("min ESS = 120 (target > 400); 5 divergent transitions; "),
      nb("min E-BFMI = 0.12 (target > 0.2). Do not report as-is; "),
      "run longer or reparameterize (Vehtari et al. 2021)."
    )
  )
  expect_identical(
    spicy:::.stan_convergence_text(d, ","),
    paste0(
      nb("Sampler diagnostics: max R-hat = 1,034 (target < 1,01); "),
      nb("min ESS = 120 (target > 400); 5 divergent transitions; "),
      nb("min E-BFMI = 0,12 (target > 0,2). Do not report as-is; "),
      "run longer or reparameterize (Vehtari et al. 2021)."
    )
  )
})

test_that("a single divergent transition is singular", {
  expect_match(
    spicy:::.stan_convergence_text(.ft_conv_diag(n_div = 1L)),
    "Sampler diagnostics: 1 divergent transition.",
    fixed = TRUE
  )
  expect_match(
    spicy:::.stan_convergence_text(.ft_conv_diag(n_div = 2L)),
    "Sampler diagnostics: 2 divergent transitions.",
    fixed = TRUE
  )
})

test_that("an incomplete diagnostics set discloses the gap without warning", {
  d <- .ft_conv_diag(div_unavailable = TRUE)
  expect_identical(
    spicy:::.stan_convergence_text(d),
    paste0(
      "Sampler diagnostics: R-hat and ESS within targets; ",
      "divergent-transition count unavailable for this fit."
    )
  )
  # Nothing FAILED, so the build raises no classed warning for it.
  expect_false(spicy:::.stan_convergence_failed(d))
  expect_true(
    spicy:::.stan_convergence_failed(.ft_conv_diag(rhat = 1.05))
  )
  expect_false(spicy:::.stan_convergence_failed(NULL))
})

test_that("a clean posterior says nothing at all", {
  expect_null(spicy:::.stan_convergence_text(.ft_conv_diag()))
  expect_null(spicy:::.stan_convergence_text(NULL))
})

test_that("the Bayesian footers replay the producer under the mark", {
  fr <- list(
    info = list(
      class = "stanreg",
      extras = list(
        stan_loo = .ft_loo_diag(),
        loo_note = spicy:::.stan_loo_text(.ft_loo_diag()),
        stan_convergence = .ft_conv_diag(rhat = 1.0342),
        convergence_note = spicy:::.stan_convergence_text(
          .ft_conv_diag(rhat = 1.0342)
        )
      )
    )
  )
  expect_match(
    spicy:::build_loo_footer_block_from_frames(list(fr)),
    nb("SE(ELPD) = 12.3"),
    fixed = TRUE
  )
  expect_match(
    spicy:::build_loo_footer_block_from_frames(list(fr), decimal_mark = ","),
    nb("SE(ELPD) = 12,3"),
    fixed = TRUE
  )
  expect_match(
    spicy:::build_convergence_footer_block_from_frames(list(fr)),
    nb("max R-hat = 1.034"),
    fixed = TRUE
  )
  expect_match(
    spicy:::build_convergence_footer_block_from_frames(
      list(fr),
      decimal_mark = ","
    ),
    nb("max R-hat = 1,034"),
    fixed = TRUE
  )
})

test_that("a note with no numbers behind it passes through verbatim", {
  # glmmTMB fills the SAME extras slot with an optimizer verdict that
  # has no number in it, and no diagnostics list beside it: the string
  # is the whole truth and must survive both marks untouched.
  fr <- list(
    info = list(
      class = "glmmTMB",
      extras = list(convergence_note = "Model convergence problem: X.")
    )
  )
  expect_identical(
    spicy:::build_convergence_footer_block_from_frames(
      list(fr),
      decimal_mark = ","
    ),
    "Model convergence problem: X."
  )
  expect_identical(
    spicy:::.marked_stan_note(NULL, "kept", spicy:::.stan_loo_text, ","),
    "kept"
  )
})


# ---- 5. The quantile-regression tau: a key at the point, shown in the mark --

test_that("the rq tau is written in the mark while its prefix key stays at the point", {
  skip_if_not_installed("quantreg")
  set.seed(11)
  d <- data.frame(y = stats::rnorm(60), x = stats::rnorm(60))
  fit <- quantreg::rq(y ~ x, tau = 0.25, data = d)
  tau_sym <- intToUtf8(0x03C4)
  # `extras$title_prefix` is not only display: it is the LOOKUP KEY of
  # the language bridge and the identity the type footer dedupes models
  # on, so its spelling never depends on a rendering argument. The mark
  # is applied to the displayed title and note only, after every lookup.
  expect_identical(
    as_regression_frame(fit)$info$extras$title_prefix,
    paste0("Quantile regression (", tau_sym, " = 0.25)")
  )
  for (dm in c(".", ",")) {
    shown <- paste0("Quantile regression (", tau_sym, nb(" = 0"), dm, "25)")
    tbl <- table_regression(fit, decimal_mark = dm)
    expect_match(attr(tbl, "title"), shown, fixed = TRUE)
    expect_match(attr(tbl, "note"), paste0(shown, "."), fixed = TRUE)
  }
  # Two quantiles stay two models in the type footer, under either mark.
  fit_75 <- quantreg::rq(y ~ x, tau = 0.75, data = d)
  note <- attr(
    table_regression(list(fit, fit_75), decimal_mark = ","),
    "note"
  )
  expect_match(note, paste0("(", tau_sym, nb(" = 0,25)")), fixed = TRUE)
  expect_match(note, paste0("(", tau_sym, nb(" = 0,75)")), fixed = TRUE)
})


# ---- 6. The random-effects LR-test p joins the convention -----------------

test_that("the panel p drops its leading zero under a point", {
  # Decision 46, point 2: this line used to write "= 0.500" while every
  # p cell in the table above it wrote ".500". The sign takes a no-break
  # space before its value.
  expect_identical(spicy:::format_p_value_for_panel(0.5), "=\u00A0.500")
  expect_identical(spicy:::format_p_value_for_panel(0.0342), "=\u00A0.034")
  expect_identical(spicy:::format_p_value_for_panel(1e-5), "<\u00A0.001")
  expect_identical(spicy:::format_p_value_for_panel(NA_real_), "=\u00A0NA")
})

test_that("the panel p keeps its leading zero under a comma", {
  # The only form the SI brochure admits (BIPM 9th ed., 5.4.4).
  expect_identical(spicy:::format_p_value_for_panel(0.5, ","), "=\u00A00,500")
  expect_identical(
    spicy:::format_p_value_for_panel(0.0342, ","),
    "=\u00A00,034"
  )
  expect_identical(spicy:::format_p_value_for_panel(1e-5, ","), "<\u00A00,001")
})

test_that("an explicit p_style outranks the mark on the panel p", {
  # Same precedence as every other p in the package: a typed style wins
  # under any mark, in both directions.
  spicy:::.style_push(list(p_style = "standard"))
  withr::defer(spicy:::.style_pop())
  expect_identical(spicy:::format_p_value_for_panel(0.5), "=\u00A00.500")
  expect_identical(spicy:::format_p_value_for_panel(1e-5), "<\u00A00.001")
})

test_that("an apa p_style drops the zero even under a comma", {
  spicy:::.style_push(list(p_style = "apa"))
  withr::defer(spicy:::.style_pop())
  expect_identical(spicy:::format_p_value_for_panel(0.5, ","), "=\u00A0,500")
})

test_that("the random-effects footer sentence carries the new p", {
  # Built from codepoints: the combining macron of chi-bar-squared is
  # invisible in source and easily normalized away by an editor.
  chibar2 <- intToUtf8(c(0x03C7, 0x0304, 0x00B2))
  fr <- list(
    info = list(
      class = "lmerMod",
      random_effects = list(
        method = "REML",
        variance_components = data.frame(group = "g", term = "(Intercept)"),
        null_lrt = list(
          chi2 = 2.7714,
          df = 1L,
          p_chibar2 = 0.153,
          family_label = "linear regression"
        )
      ),
      extras = list()
    )
  )
  expect_identical(
    spicy:::.format_random_effects_for_frame(fr),
    paste0(
      "Random effects (REML): LR test vs linear regression, ",
      chibar2,
      nb("(1) = 2.77, p = .153.")
    )
  )
  expect_identical(
    spicy:::.format_random_effects_for_frame(fr, ","),
    paste0(
      "Random effects (REML): LR test vs linear regression, ",
      chibar2,
      nb("(1) = 2,77, p = 0,153.")
    )
  )
})


# ---- 8. The sprintf twin: fixed decimals at any magnitude, NA spelled ----

test_that(".footer_num never switches to scientific and spells non-finites", {
  # format_number() flips to scientific at 1e+7 and renders NA as "" --
  # both break the byte-identity these footers contracted (a flexsurv
  # scale on a seconds axis is a REAL >= 1e+7 case). The twin does what
  # sprintf did, under both marks.
  expect_identical(spicy:::.footer_num(61060822.3712, 2L), "61060822.37")
  expect_identical(spicy:::.footer_num(1e7, 2L), "10000000.00")
  expect_identical(spicy:::.footer_num(1.5e8, 2L, ","), "150000000,00")
  expect_identical(spicy:::.footer_num(NA_real_, 2L), "NA")
  expect_identical(spicy:::.footer_num(NaN, 2L), "NaN")
  expect_identical(spicy:::.footer_num(Inf, 2L), "Inf")
  expect_identical(spicy:::.footer_num(0.9, 2L), "0.90")
  expect_identical(spicy:::.footer_num(c(1.11, NA), 2L, ","), c("1,11", "NA"))
})

test_that("a huge or missing aux parameter renders as sprintf did", {
  fr <- .ft_frame(
    "flexsurvreg",
    list(
      distribution = "weibull",
      aux_parameters = c(shape = NA_real_, scale = 61060822.3712)
    )
  )
  out <- spicy:::build_survival_footer_block_from_frames(list(fr))
  expect_match(out, nb("scale = 61060822.37"), fixed = TRUE)
  expect_match(out, nb("shape = NA"), fixed = TRUE)
  expect_false(grepl("e+07", out, fixed = TRUE))
  fr2 <- .ft_frame(
    "survreg",
    list(distribution = "weibull", scale_parameter = 1e7)
  )
  expect_match(
    spicy:::build_survival_footer_block_from_frames(list(fr2)),
    nb("scale = 10000000.00"),
    fixed = TRUE
  )
})


# ---- 9. The replay survives a malformed slot, and only an ERROR falls back --

test_that("a malformed diagnostics slot falls back to the baked sentence", {
  # A foreign or future-schema frame may carry a stan_convergence list
  # missing fields; the replay must not out-error the string the frame
  # stores for exactly that case.
  baked <- "Sampler diagnostics: max R-hat = 1.031 (target < 1.01)."
  fr <- .ft_frame(
    "stanreg",
    list(
      stan_convergence = list(rhat = NA_real_),
      convergence_note = baked
    )
  )
  expect_identical(
    spicy:::build_convergence_footer_block_from_frames(list(fr)),
    baked
  )
  baked_loo <- "Predictive accuracy by PSIS-LOO; SE(ELPD) = 12.3."
  fr2 <- .ft_frame(
    "stanreg",
    list(stan_loo = list(), loo_note = baked_loo)
  )
  expect_identical(
    spicy:::build_loo_footer_block_from_frames(list(fr2)),
    baked_loo
  )
})

test_that("a QUIET well-formed slot does not resurrect a stale sentence", {
  # The fallback is for ERRORS only: a producer that legitimately has
  # nothing to say must silence the note, baked string or not.
  fr <- .ft_frame(
    "stanreg",
    list(
      stan_convergence = .ft_conv_diag(),
      convergence_note = "Sampler diagnostics: STALE."
    )
  )
  expect_null(spicy:::build_convergence_footer_block_from_frames(list(fr)))
})

test_that("the failed predicate answers FALSE, never NA, on a foreign slot", {
  expect_identical(spicy:::.stan_convergence_failed(list(a = 1)), FALSE)
  expect_identical(spicy:::.stan_convergence_failed(list()), FALSE)
  expect_identical(
    spicy:::.stan_convergence_failed(.ft_conv_diag(rhat = 1.02)),
    TRUE
  )
  expect_identical(spicy:::.stan_convergence_failed(.ft_conv_diag()), FALSE)
})
