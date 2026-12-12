# Coverage of the notes of the Bayesian columns and fit statistics, cycle
# 0.15 (R/regression_titlefooter.R), without a Stan fit: the helpers that
# write the sentences read the tokens and the frames only, so the frames
# are built by hand, as a stanreg or brmsfit frame records them.

test_that("the R-hat and ESS columns are defined in the note", {
  skip_on_cran()
  cols <- c("b", "rhat", "ess_bulk", "ess_tail")
  items <- spicy:::build_abbreviations_footer_block_from_frames(
    cols,
    list(),
    as_items = TRUE
  )
  expect_identical(items, list("b", "rhat", "ess", "ess"))
  expect_identical(
    gsub(
      "\u00a0",
      " ",
      spicy:::build_abbreviations_footer_block_from_frames(cols, list()),
      fixed = TRUE
    ),
    "R-hat = potential scale reduction factor; ESS = effective sample size."
  )
})

test_that("the LOO and WAIC fit statistics name their concepts", {
  skip_on_cran()
  expect_identical(
    spicy:::.reg_abbrev_fit_stat("elpd_loo"),
    list("elpd", "loo")
  )
  expect_identical(spicy:::.reg_abbrev_fit_stat("looic"), list("looic"))
  expect_identical(spicy:::.reg_abbrev_fit_stat("waic"), list("waic"))
})

test_that("exponentiated HDI bounds are said to come from the exponentiated draws", {
  skip_on_cran()
  frame <- list(
    info = list(
      ci_method = "posterior_hdi",
      extras = list(
        exp_applied = TRUE,
        exp_header = "OR",
        posterior_engine = "rstanarm"
      )
    )
  )
  hdi_asym <- spicy:::spicy_fmt(
    "note_exp_ci_gloss_hdi_asym",
    spicy:::spicy_str("note_exp_ci_term")
  )
  hdi <- spicy:::spicy_fmt(
    "note_exp_ci_gloss_hdi",
    spicy:::spicy_str("note_exp_ci_term")
  )
  with_se <- spicy:::build_exponentiate_footer_block_from_frames(
    list(frame),
    show_columns = c("b", "se", "ci")
  )
  expect_match(with_se, hdi_asym, fixed = TRUE)
  expect_match(
    with_se,
    spicy:::spicy_str("note_exp_se_gloss_bayes"),
    fixed = TRUE
  )
  no_se <- spicy:::build_exponentiate_footer_block_from_frames(
    list(frame),
    show_columns = c("b", "ci")
  )
  expect_match(no_se, hdi, fixed = TRUE)
  expect_false(grepl(hdi_asym, no_se, fixed = TRUE))
})
