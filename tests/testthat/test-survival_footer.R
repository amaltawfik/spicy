# ---------------------------------------------------------------------------
# Phase 7c2 tests: survival-specific footer block.
# Covers coxph / cph / survreg / flexsurvreg distinct content lines.
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_coxph_sf <- function() {
  skip_if_not_installed("survival")
  survival::coxph(
    survival::Surv(time, status) ~ age + sex,
    data = survival::lung
  )
}

.fit_cph_sf <- function() {
  skip_if_not_installed("survival")
  skip_if_not_installed("rms")
  rms::cph(survival::Surv(time, status) ~ age + sex, data = survival::lung)
}

.fit_survreg_sf <- function() {
  skip_if_not_installed("survival")
  survival::survreg(
    survival::Surv(time, status) ~ age + sex,
    data = survival::lung,
    dist = "weibull"
  )
}

.fit_flexsurv_sf <- function() {
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("survival")
  flexsurv::flexsurvreg(
    survival::Surv(time, status) ~ age + sex,
    data = survival::lung,
    dist = "weibull"
  )
}


# ---- 1. coxph: events + concordance ---------------------------------------

test_that("survival footer fires for coxph with concordance only", {
  # n / events moved to fit-stat ROWS (n_events token, 2026-07-09);
  # the footer keeps what has no row: the concordance.
  fit <- .fit_coxph_sf()
  fr <- as_regression_frame(fit, model_id = "M1")
  out <- spicy:::build_survival_footer_block_from_frames(list(fr))
  expect_match(out, nb("^Concordance C = "))
  expect_false(grepl("Events:", out, fixed = TRUE))
})

test_that("table_regression() coxph: events as fit-stat row, C in footer", {
  fit <- .fit_coxph_sf()
  out <- capture.output(print(table_regression(fit)))
  combined <- paste(out, collapse = "\n")
  # Field convention (EpiRHandbook survival ch.; Stata stcox): n AND
  # number-of-events rows.
  expect_match(grep("^ n ", out, value = TRUE), "228")
  expect_match(grep("^ Events ", out, value = TRUE), "165")
  expect_match(combined, "Concordance C", fixed = TRUE)
  expect_false(grepl("Events: 165 of 228", combined, fixed = TRUE))
})

# Phase 3 matrix – rd-core:fit-stats-nevents-cox-blank
test_that("n_events fit-stat: Cox event count, blank for non-Cox columns", {
  skip_if_not_installed("survival")
  lung2 <- survival::lung
  cx <- survival::coxph(survival::Surv(time, status) ~ age, data = lung2)
  ols <- lm(time ~ age, data = lung2)
  out <- table_regression(
    list(Cox = cx, OLS = ols),
    show_fit_stats = c("nobs", "n_events")
  )
  d <- structure(out, class = "data.frame")
  ev_row <- d[trimws(d$Variable) == "Events", , drop = FALSE]
  expect_identical(nrow(ev_row), 1L)
  # Cox column carries the event count ...
  expect_match(trimws(ev_row[["Cox: B"]]), "^165$")
  # ... every cell of the lm column group stays blank on that row
  ols_cols <- grep("^OLS: ", names(d), value = TRUE)
  expect_true(all(trimws(unlist(ev_row[, ols_cols])) == ""))
  s <- as_structured(out)
  expect_true(is.na(s$body[["OLS: B"]][s$body$Variable == "Events"]))
})


# ---- 2. cph: events surface as the n_events fit-stat --------------------

test_that("rms::cph: events move to the n_events fit-stat row", {
  # cph exposes no concordance struct, so with the Events prose gone
  # its survival footer contribution is NULL; the information lives in
  # the Events fit-stat row (fit$stats["Events"]).
  fit <- .fit_cph_sf()
  fr <- as_regression_frame(fit, model_id = "M1")
  out <- spicy:::build_survival_footer_block_from_frames(list(fr))
  expect_null(out)
  expect_identical(fr$info$fit_stats$n_events, 165L)
  df <- structure(table_regression(fit), class = "data.frame")
  ev <- df[trimws(df$Variable) == "Events", -1L, drop = FALSE]
  expect_true(any(grepl("165", unlist(ev))))
})


# ---- 3. survreg: distribution + scale ------------------------------------

test_that("survival footer fires for survreg with distribution + scale", {
  fit <- .fit_survreg_sf()
  fr <- as_regression_frame(fit, model_id = "M1")
  out <- spicy:::build_survival_footer_block_from_frames(list(fr))
  expect_match(out, "Distribution: Weibull", fixed = TRUE)
  expect_match(out, nb("scale = "), fixed = TRUE)
})

test_that("with the sigma row shown, the survreg note gives the distribution alone", {
  fit <- .fit_survreg_sf()
  tbl <- table_regression(fit, show_fit_stats = c("nobs", "sigma"))
  out <- paste(utils::capture.output(print(tbl)), collapse = "\n")
  expect_match(out, "Distribution: Weibull. ", fixed = TRUE)
  expect_no_match(out, nb("scale = "), fixed = TRUE)
  df <- as.data.frame(tbl)
  expect_equal(
    df[["B"]][df$variable == "sigma" & df$.row_role == "fit_stat"],
    unname(fit$scale),
    tolerance = 1e-12
  )
})


# ---- 4. flexsurv: distribution + aux parameters --------------------------

test_that("survival footer fires for flexsurvreg with shape + scale", {
  fit <- .fit_flexsurv_sf()
  fr <- as_regression_frame(fit, model_id = "M1")
  out <- spicy:::build_survival_footer_block_from_frames(list(fr))
  expect_match(out, "Distribution: Weibull", fixed = TRUE)
  expect_match(out, nb("shape = "), fixed = TRUE)
  expect_match(out, nb("scale = "), fixed = TRUE)
})


# ---- 5. Non-survival classes are silent ----------------------------------

test_that("survival footer is NULL for lm fits", {
  fr <- as_regression_frame(lm(mpg ~ wt, data = mtcars), model_id = "M1")
  out <- spicy:::build_survival_footer_block_from_frames(list(fr))
  expect_null(out)
})

test_that("survival footer is NULL for an empty frames list", {
  expect_null(spicy:::build_survival_footer_block_from_frames(list()))
})


# ---- 6. Multi-model with mixed survival/non-survival --------------------

test_that("survival footer skips non-survival models in mixed lists", {
  fr_cox <- as_regression_frame(.fit_coxph_sf(), model_id = "M1")
  fr_lm <- as_regression_frame(lm(mpg ~ wt, data = mtcars), model_id = "M2")
  # Only the coxph entry contributes; the function returns the cox text
  # without a "Model 1:" prefix (no multi-model context with content).
  out <- spicy:::build_survival_footer_block_from_frames(list(fr_cox, fr_lm))
  expect_match(out, nb("^Concordance C = "), fixed = FALSE)
})


# ---- 7. .surv_title_dist normalization ----------------------------------

test_that(".surv_title_dist normalizes lnorm -> 'Log-normal'", {
  expect_identical(spicy:::.surv_title_dist("lnorm"), "Log-normal")
  expect_identical(spicy:::.surv_title_dist("lognormal"), "Log-normal")
  expect_identical(spicy:::.surv_title_dist("weibull"), "Weibull")
  expect_identical(spicy:::.surv_title_dist("gengamma"), "Generalized gamma")
})


test_that("the TR header is glossed in the abbreviations footer", {
  skip_if_not_installed("survival")
  sv <- survival::survreg(
    survival::Surv(time, status) ~ age + sex,
    data = survival::lung,
    dist = "lognormal"
  )
  txt <- paste(
    capture.output(print(table_regression(sv, exponentiate = TRUE))),
    collapse = "\n"
  )
  # TR used to reach a published table with no expansion: every other
  # exponentiated header (OR, HR, IRR, ...) had its "X = ..." gloss in
  # exp_defs, TR alone was missing from the map. The definitions follow
  # the columns, TR then the interval, then the AIC row of the stub.
  expect_match(
    txt,
    paste(
      nb("TR = time ratio; CI = confidence interval;"),
      nb("AIC = Akaike information criterion.")
    ),
    fixed = TRUE
  )
})
