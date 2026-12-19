# Tests for table_regression() rendering layer (Step 10 / Layer 3).

mt <- mtcars
mt$cyl <- factor(mt$cyl)

# Phase 0c sub-step C5: migrated from extract_lm_phase1 + align_extracts
# (deleted) to as_regression_frame + align_frames. The aligned object
# shape is identical via both paths.
mk_frame_lm <- function(
  formula,
  model_id,
  data = mt,
  show_columns = c("b", "se", "ci", "p")
) {
  fit <- lm(formula, data = data)
  spicy:::as_regression_frame(
    fit,
    model_id = model_id,
    show_columns = show_columns
  )
}

mk_aligned <- function(
  formulas,
  ids,
  show_columns = c("b", "se", "ci", "p"),
  ...
) {
  frames <- Map(
    function(f, i) mk_frame_lm(f, i, show_columns = show_columns),
    formulas,
    ids
  )
  spicy:::align_frames(frames, model_ids = unlist(ids), ...)
}


# ============================================================================
# Single-model rendering
# ============================================================================

test_that("render – single model, default cols: Variable + B/SE/CI/p", {
  aligned <- mk_aligned(list(mpg ~ wt + cyl), list("M1"))
  rt <- spicy:::render_regression_table(aligned)
  expect_true("Variable" %in% names(rt))
  expect_true(all(c("B", "SE", "95% CI", "p") %in% names(rt)))
  # No model-prefix when n_models == 1
  expect_false(any(grepl("Model 1", names(rt))))
})

test_that("render – wt term renders as a labeled coefficient row", {
  aligned <- mk_aligned(list(mpg ~ wt), list("M1"))
  rt <- spicy:::render_regression_table(aligned)
  wt_row <- rt[rt$Variable == "wt", , drop = FALSE]
  expect_equal(nrow(wt_row), 1L)
  expect_match(wt_row$B, "^-") # mpg ~ wt → negative slope
  expect_true(nzchar(wt_row$SE))
  expect_match(wt_row$`95% CI`, "^\\[")
})


# ============================================================================
# Multi-model rendering
# ============================================================================

test_that("render – multi-model: column headers prefixed with model labels", {
  aligned <- mk_aligned(list(mpg ~ wt, mpg ~ wt + cyl), list("M1", "M2"))
  rt <- spicy:::render_regression_table(aligned)
  expect_true(any(grepl("Model 1: B$", names(rt))))
  expect_true(any(grepl("Model 2: B$", names(rt))))
  expect_true(any(grepl("Model 1: 95% CI", names(rt))))
})

test_that("render – custom model_labels honored in headers", {
  aligned <- mk_aligned(list(mpg ~ wt, mpg ~ wt + am), list("A", "B"))
  rt <- spicy:::render_regression_table(
    aligned,
    model_labels = c("Crude", "Adjusted")
  )
  expect_true(any(grepl("^Crude: B$", names(rt))))
  expect_true(any(grepl("^Adjusted: B$", names(rt))))
})


# ============================================================================
# Factor headers + reference rows
# ============================================================================

test_that("render – factor_layout = 'grouped' inserts factor header + indents levels", {
  aligned <- mk_aligned(list(mpg ~ wt + cyl), list("M1"))
  rt <- spicy:::render_regression_table(aligned)
  # Factor header row appears
  expect_true("cyl:" %in% rt$Variable)
  # Levels are indented (two spaces)
  level_rows <- rt$Variable[grepl("^  ", rt$Variable)]
  expect_true(any(grepl("^  4 \\(ref\\.\\)$", level_rows)))
  expect_true(any(grepl("^  6$", level_rows)))
  expect_true(any(grepl("^  8$", level_rows)))
})

test_that("render – reference rows en-dashed in stat columns", {
  aligned <- mk_aligned(list(mpg ~ wt + cyl), list("M1"))
  rt <- spicy:::render_regression_table(aligned)
  ref_row <- rt[grepl("\\(ref\\.\\)", rt$Variable), , drop = FALSE]
  expect_equal(nrow(ref_row), 1L)
  # All stat cols en-dashed (trim decimal-alignment padding before
  # comparison – render output pre-pads numeric cells for vertical
  # decimal-mark alignment by default).
  stat_cols <- setdiff(names(ref_row), "Variable")
  expect_true(all(trimws(unlist(ref_row[1, stat_cols])) == "–"))
})

test_that("render – reference_label customization", {
  aligned <- mk_aligned(list(mpg ~ cyl), list("M1"))
  rt <- spicy:::render_regression_table(
    aligned,
    reference_label = "[reference]"
  )
  expect_true(any(grepl("\\[reference\\]", rt$Variable)))
})


# ============================================================================
# Stars (Q12)
# ============================================================================

test_that("render – stars = TRUE suffixes APA stars on B for significant rows", {
  aligned <- mk_aligned(list(mpg ~ wt), list("M1"))
  rt <- spicy:::render_regression_table(aligned, stars = TRUE)
  wt_row <- rt[rt$Variable == "wt", , drop = FALSE]
  # mpg ~ wt → p < .001 → "***"
  expect_match(wt_row$B, "\\*\\*\\*$")
})

test_that("render – stars = FALSE: no stars added", {
  aligned <- mk_aligned(list(mpg ~ wt), list("M1"))
  rt <- spicy:::render_regression_table(aligned, stars = FALSE)
  wt_row <- rt[rt$Variable == "wt", , drop = FALSE]
  expect_false(grepl("\\*", wt_row$B))
})

test_that("render – stars custom thresholds applied", {
  aligned <- mk_aligned(list(mpg ~ am), list("M1")) # am: p ~ .0003
  rt <- spicy:::render_regression_table(
    aligned,
    stars = c("†" = 0.10, "*" = 0.05)
  )
  am_row <- rt[rt$Variable == "am", , drop = FALSE]
  expect_match(am_row$B, "\\*$") # p < .05 picked
})


# ============================================================================
# Intercept positioning (via align_extracts)
# ============================================================================

test_that("render – intercept_position = 'last' places intercept last", {
  aligned <- mk_aligned(
    list(mpg ~ wt + cyl),
    list("M1"),
    intercept_position = "last"
  )
  # Disable fit-stats footer so the intercept is the literal last row.
  rt <- spicy:::render_regression_table(aligned, show_fit_stats = character(0))
  intercept_idx <- which(rt$Variable == "(Intercept)")
  expect_equal(intercept_idx, nrow(rt))
})

test_that("render – show_intercept = FALSE drops intercept row", {
  aligned <- mk_aligned(
    list(mpg ~ wt + cyl),
    list("M1"),
    show_intercept = FALSE
  )
  rt <- spicy:::render_regression_table(aligned)
  expect_false("(Intercept)" %in% rt$Variable)
})


# ============================================================================
# Q19 compact rendering for partial effect sizes + AME
# ============================================================================

test_that("render – partial_eta2 + partial_eta2_ci as separate cells", {
  aligned <- mk_aligned(
    list(mpg ~ wt + cyl),
    list("M1"),
    show_columns = c("b", "partial_eta2", "partial_eta2_ci")
  )
  rt <- spicy:::render_regression_table(
    aligned,
    show_columns = c("b", "partial_eta2", "partial_eta2_ci"),
    effect_size_digits = 2L
  )
  expect_true("η²" %in% names(rt))
  expect_true("η² 95% CI" %in% names(rt))
  wt_row <- rt[rt$Variable == "wt", , drop = FALSE]
  expect_match(trimws(wt_row$`η²`), "^[0-9]+\\.[0-9]+$")
  expect_match(
    trimws(wt_row$`η² 95% CI`),
    "^\\[[0-9]+\\.[0-9]+, [0-9]+\\.[0-9]+\\]$"
  )
})

test_that("render – partial_omega2 column uses effect_size_digits", {
  aligned <- mk_aligned(
    list(mpg ~ wt + cyl),
    list("M1"),
    show_columns = c("b", "partial_omega2")
  )
  rt <- spicy:::render_regression_table(
    aligned,
    show_columns = c("b", "partial_omega2"),
    effect_size_digits = 3L
  )
  expect_true("ω²" %in% names(rt))
  # 3 decimals → exactly three digits after the dot (estimate-only,
  # no [CI] bundled since 0.12)
  wt_cell <- trimws(rt[rt$Variable == "wt", "ω²"])
  expect_match(wt_cell, "^[0-9]+\\.[0-9]{3}$")
})


# ============================================================================
# Labels
# ============================================================================

test_that("render – user-provided labels rename term column", {
  aligned <- mk_aligned(list(mpg ~ wt + cyl), list("M1"))
  rt <- spicy:::render_regression_table(
    aligned,
    labels = c("wt" = "Weight (1000 lb)", "cyl" = "Cylinders")
  )
  expect_true("Weight (1000 lb)" %in% rt$Variable)
  expect_true("Cylinders:" %in% rt$Variable)
})

test_that("render – labels also rename the intercept", {
  aligned <- mk_aligned(list(mpg ~ wt), list("M1"))
  rt <- spicy:::render_regression_table(
    aligned,
    labels = c("(Intercept)" = "Constant")
  )
  expect_true("Constant" %in% rt$Variable)
  expect_false("(Intercept)" %in% rt$Variable)
})

test_that("render – flat layout: factor reference uses <var><level> form", {
  aligned <- mk_aligned(list(mpg ~ wt + cyl), list("M1"))
  rt <- spicy:::render_regression_table(aligned, factor_layout = "flat")
  # Reference row should be "cyl4 (ref.)" – matching the coef-name
  # convention used for the dummy rows ("cyl6", "cyl8").
  expect_true(any(grepl("^cyl4 \\(ref\\.\\)$", rt$Variable)))
  # Should NOT be the orphan "4 (ref.)" (without the factor prefix).
  expect_false(any(grepl("^4 \\(ref\\.\\)$", rt$Variable)))
})


# ============================================================================
# Decimal mark (European convention)
# ============================================================================

test_that("render – decimal_mark = ',' uses comma + ';' CI separator", {
  aligned <- mk_aligned(list(mpg ~ wt), list("M1"))
  rt <- spicy:::render_regression_table(aligned, decimal_mark = ",")
  wt_row <- rt[rt$Variable == "wt", , drop = FALSE]
  expect_match(wt_row$B, ",") # decimal comma
  expect_match(wt_row$`95% CI`, ";") # CI separator switch
})

test_that("render – the CI name keeps the point, its header follows decimal_mark (decision 27)", {
  aligned <- mk_aligned(list(mpg ~ wt), list("M1"))
  rt <- spicy:::render_regression_table(
    aligned,
    ci_level = 0.975,
    decimal_mark = ","
  )
  # The NAME is programmatic -- body column, structured sub-columns,
  # col_meta keys -- and keeps the point; the header a reader sees takes
  # the table's mark.
  expect_true("97.5% CI" %in% names(rt))
  s <- attr(rt, "structured")
  expect_true("97.5% CI: LL" %in% names(s$col_meta))
  expect_false(any(grepl("97,5", names(s$col_meta), fixed = TRUE)))
  expect_identical(s$col_meta[["97.5% CI: LL"]]$display_label, "97,5% CI")
  labs <- unique(unlist(lapply(s$col_meta, function(m) m$ci_label)))
  expect_identical(labs, "97,5% CI")
  expect_identical(
    unique(vapply(s$ci_pairs, function(p) p$label, character(1))),
    "97,5% CI"
  )
  # In French the header takes the words too; the name does not move.
  rt_fr <- withr::with_options(
    list(spicy.language = "fr"),
    spicy:::render_regression_table(
      aligned,
      ci_level = 0.975,
      decimal_mark = ","
    )
  )
  expect_true("97.5% CI" %in% names(rt_fr))
  expect_identical(
    attr(rt_fr, "structured")$col_meta[["97.5% CI: LL"]]$display_label,
    "IC \u00E0 97,5\u00A0%"
  )
  # Integer coverage: byte-identical whatever the mark.
  rt95 <- spicy:::render_regression_table(aligned, decimal_mark = ",")
  expect_true("95% CI" %in% names(rt95))
  # Fractional coverage under the period: exactly the lot F spelling.
  rtdot <- spicy:::render_regression_table(aligned, ci_level = 0.975)
  expect_true("97.5% CI" %in% names(rtdot))
})


# ============================================================================
# Empty input
# ============================================================================

test_that("render – empty aligned returns empty data.frame", {
  empty <- spicy:::align_frames(list(), model_ids = character(0))
  rt <- spicy:::render_regression_table(empty)
  expect_equal(nrow(rt), 0L)
  expect_equal(names(rt), "Variable")
})


# ============================================================================
# Helper: format_stars
# ============================================================================

test_that("format_stars – applies the strictest matching threshold", {
  m <- c("***" = 0.001, "**" = 0.01, "*" = 0.05)
  expect_equal(spicy:::format_stars(0.0001, m), "***")
  expect_equal(spicy:::format_stars(0.005, m), "**")
  expect_equal(spicy:::format_stars(0.04, m), "*")
  expect_equal(spicy:::format_stars(0.5, m), "")
})

test_that("resolve_stars_thresholds – TRUE → APA preset; FALSE → NULL", {
  expect_null(spicy:::resolve_stars_thresholds(FALSE))
  expect_equal(
    spicy:::resolve_stars_thresholds(TRUE),
    c("***" = 0.001, "**" = 0.01, "*" = 0.05)
  )
})


# ---- column_labels ----------------------------------------------------------

test_that("column_labels replaces the header of its token in every engine", {
  skip_on_cran()
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  lab <- c(b = "Odds ratio", ci = "95% interval")
  tb <- table_regression(fit, exponentiate = TRUE, column_labels = lab)
  expect_true(all(c("Odds ratio", "95% interval") %in% names(tb)))
  out <- capture.output(print(tb))
  expect_true(any(grepl("Odds ratio", out, fixed = TRUE)))
  expect_true(any(grepl("95% interval", out, fixed = TRUE)))
  df <- table_regression(
    fit,
    exponentiate = TRUE,
    column_labels = lab,
    output = "data.frame"
  )
  expect_true(all(
    c("Odds ratio", "95% interval LL", "95% interval UL") %in% names(df)
  ))
  # The bounds keep their headers; the group takes the label.
  st <- as_structured(tb)
  ci_meta <- Filter(function(m) identical(m$token, "ci"), st$col_meta)
  expect_length(ci_meta, 2L)
  expect_true(all(vapply(ci_meta, `[[`, "", "ci_label") == "95% interval"))
  skip_if_not_installed("tinytable")
  tt <- table_regression(
    fit,
    exponentiate = TRUE,
    column_labels = lab,
    output = "tinytable"
  )
  # The interval's header sits in the group row above the bounds, a
  # label of one line on the bottom row, with the bounds.
  hdr_tt <- c(unlist(tt@group_data_j), tt@names)
  expect_true(all(c("Odds ratio", "95% interval") %in% hdr_tt))
  skip_if_not_installed("gt")
  g <- table_regression(
    fit,
    exponentiate = TRUE,
    column_labels = lab,
    output = "gt"
  )
  expect_true(all(
    c("Odds ratio", "95% interval") %in%
      c(
        unlist(g[["_spanners"]]$spanner_label),
        unlist(lapply(g[["_boxhead"]]$column_label, as.character))
      )
  ))
  skip_if_not_installed("flextable", "0.9.10")
  ft <- table_regression(
    fit,
    exponentiate = TRUE,
    column_labels = lab,
    output = "flextable"
  )
  hdr <- unlist(ft$header$dataset)
  expect_true(all(c("Odds ratio", "95% interval") %in% hdr))
})

test_that("column_labels drops the abbreviations its headers replace", {
  skip_on_cran()
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  plain <- table_regression(fit, exponentiate = TRUE)
  expect_match(attr(plain, "note"), "CI\u00A0=\u00A0confidence interval")
  tb <- table_regression(
    fit,
    exponentiate = TRUE,
    column_labels = c(b = "Odds ratio", ci = "Interval")
  )
  expect_no_match(attr(tb, "note"), "confidence interval", fixed = TRUE)
  # The bounds of a relabeled interval stay defined where they head columns.
  bounds <- attr(tb, "spicy_bounds_note")
  expect_match(bounds, "LL\u00A0=\u00A0lower limit")
})

test_that("column_labels: the note names a renamed quantity in full", {
  skip_on_cran()
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  note_of <- function(...) {
    gsub(
      "\u00A0",
      " ",
      attr(table_regression(fit, exponentiate = TRUE, ...), "note")
    )
  }
  plain <- note_of()
  expect_match(plain, "displayed as OR; SE on the OR scale", fixed = TRUE)
  nt <- note_of(column_labels = c(b = "Estimate"))
  expect_match(
    nt,
    "displayed as odds ratios; SE on the odds ratio scale",
    fixed = TRUE
  )
  expect_no_match(nt, "OR", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  fr <- note_of(column_labels = c(b = "Estimation"))
  expect_match(
    fr,
    "affich\u00E9s en rapports de cotes ; erreur standard sur l'\u00E9chelle des rapports de cotes",
    fixed = TRUE
  )
})

test_that("column_labels: the note cites a renamed SE, CI or AME p column by its label", {
  skip_on_cran()
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  note_of <- function(x) gsub("\u00A0", " ", attr(x, "note"))
  tr <- function(...) table_regression(fit, exponentiate = TRUE, ...)
  # Without a label, the text is unchanged.
  expect_match(
    note_of(tr()),
    "SE on the OR scale (delta method); CI bounds exponentiated (asymmetric).",
    fixed = TRUE
  )
  # A label is an argument, never a format: its "%" prints as typed.
  pct <- note_of(tr(column_labels = c(ci = "95% interval", se = "Std. err.")))
  expect_match(
    pct,
    "Std. err. on the OR scale (delta method); 95% interval bounds exponentiated",
    fixed = TRUE
  )
  md <- note_of(tr(column_labels = c(ci = "*CI* [_95_]")))
  expect_match(md, "*CI* [_95_] bounds exponentiated", fixed = TRUE)
  # A renamed AME p column opens its sentence, side by side and stacked.
  cols <- c("b", "p", "p_adj", "ame", "ame_p")
  lab <- c(ame_p = "AME p (Holm)")
  for (layout in c("columns", "stacked")) {
    x <- table_regression(
      list(fit, fit),
      layout = layout,
      p_adjust = "holm",
      show_columns = cols,
      column_labels = lab
    )
    expect_match(
      note_of(x),
      "AME p (Holm): AME p-values adjusted",
      fixed = TRUE
    )
  }
  # French writes the standard error in full, citing no header.
  withr::local_options(spicy.language = "fr")
  fr <- note_of(tr(column_labels = c(ci = "Intervalle", se = "ET")))
  expect_match(
    fr,
    "erreur standard sur l'\u00E9chelle des OR (m\u00E9thode delta) et bornes de \u00AB Intervalle \u00BB exponenti\u00E9es",
    fixed = TRUE
  )
  expect_no_match(fr, "ET", fixed = TRUE)
})

test_that("every abbreviation of the note heads a column or is defined", {
  skip_on_cran()
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  abbr <- c("CI", "SE", "OR", "AME", "AIC")
  # `exempt`: the abbreviations the style in force leaves undefined (the
  # APA, the default, exempts SE; the Lancet CI and SE).
  check_table <- function(x, abbr, exempt = character()) {
    out <- capture.output(print(x))
    header <- paste(
      out[seq_len(grep("\u253c", out)[[1L]] - 1L)],
      collapse = " "
    )
    note <- gsub("\u00A0", " ", attr(x, "note"))
    word <- function(a) paste0("(^|[^A-Za-z])", a, "s?([^A-Za-z]|$)")
    for (a in abbr[vapply(abbr, function(a) grepl(word(a), note), NA)]) {
      # "SE = 0.03" is a value, "SE = standard error" a definition.
      defined <- grepl(paste0(a, " = [[:alpha:]]"), note)
      if (a %in% exempt) {
        expect_false(defined, info = paste(a, "in:", note))
      } else {
        expect_true(
          grepl(word(a), header) || defined,
          info = paste(a, "in:", note)
        )
      }
    }
    invisible(note)
  }
  check <- function(...) {
    check_table(table_regression(fit, exponentiate = TRUE, ...), abbr)
  }
  check()
  check(column_labels = c(ci = "Interval"))
  check(column_labels = c(se = "Std. err.", ci = "95% interval"))
  check(column_labels = c(b = "Estimate", se = "Std. err."))
  # CI renamed for B stays defined for the AME interval the table shows.
  check(
    show_columns = c("b", "ci", "ame", "ame_ci"),
    column_labels = c(ci = "Interval")
  )
  check(
    p_adjust = "holm",
    show_columns = c("b", "p", "p_adj", "ame", "ame_p"),
    column_labels = c(ame_p = "AME p (Holm)")
  )

  # A renamed header no longer defines its abbreviation, but a sentence of
  # the note that employs it keeps it defined ...
  ame <- c("b", "ci", "p", "ame", "ame_ci", "ame_p")
  note <- check_table(
    table_regression(
      fit,
      show_columns = ame,
      column_labels = c(ame = "Marginal effect")
    ),
    "AME"
  )
  expect_match(note, "AME of a continuous predictor", fixed = TRUE)
  expect_match(note, "AME = average marginal effect", fixed = TRUE)
  # ... and leaves it when no sentence does.
  note <- check_table(
    table_regression(
      glm(
        am ~ cyl,
        data = transform(mtcars, cyl = factor(cyl)),
        family = binomial
      ),
      show_columns = ame,
      column_labels = c(ame = "Marginal effect")
    ),
    "AME"
  )
  expect_no_match(note, "AME", fixed = TRUE)

  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  set.seed(1)
  g <- factor(rep(1:25, length.out = 500))
  x <- rnorm(500)
  y <- rbinom(500, 1, plogis(0.5 + 0.8 * x + rnorm(25)[g]))
  gm <- lme4::glmer(y ~ x + (1 | g), family = binomial)
  note <- check_table(
    table_regression(gm, show_columns = ame, column_labels = c(ame = "ME")),
    "AME"
  )
  expect_match(note, "AME of a mixed model", fixed = TRUE)
  expect_match(note, "AME = average marginal effect", fixed = TRUE)
  # The profile intervals of the variance components: "CIs", "no SE".
  note <- check_table(
    table_regression(m, re_ci = "profile", column_labels = c(ci = "Interval")),
    c("CI", "SE"),
    exempt = "SE"
  )
  expect_match(note, "CI = confidence interval", fixed = TRUE)
  check_table(
    table_regression(
      m,
      re_ci = "profile",
      column_labels = c(ci = "Interval"),
      style = "lancet"
    ),
    c("CI", "SE"),
    exempt = c("CI", "SE")
  )
  ses <- c("b", "se", "ci", "p")
  check_table(
    table_regression(
      m,
      re_ci = "profile",
      show_columns = ses,
      column_labels = c(se = "Std. err.")
    ),
    "SE",
    exempt = "SE"
  )
  note <- check_table(
    table_regression(
      m,
      re_ci = "profile",
      show_columns = ses,
      column_labels = c(se = "Std. err."),
      style = spicy_style(abbreviations = "all")
    ),
    "SE"
  )
  expect_match(note, "SE = standard error", fixed = TRUE)
  local({
    withr::local_options(spicy.language = "fr")
    note <- check_table(
      table_regression(m, show_columns = ame, column_labels = c(ame = "EM")),
      c("AME", "IC")
    )
    expect_match(note, "AME = effet marginal moyen", fixed = TRUE)
  })

  skip_if_not_installed("lmerTest")
  mt <- lmerTest::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy
  )
  note <- check_table(
    table_regression(mt, show_columns = ame, column_labels = c(ame = "ME")),
    "AME"
  )
  expect_match(note, "Satterthwaite df", fixed = TRUE)
  # The AME takes the Satterthwaite df of its contrast, which the
  # sentence of the coefficients says: it has no sentence of its own.
  expect_no_match(note, "AME inference", fixed = TRUE)
  expect_match(note, "AME of a continuous predictor", fixed = TRUE)
  expect_match(note, "AME = average marginal effect", fixed = TRUE)

  skip_if_not_installed("ordinal")
  o <- ordinal::clm(factor(cyl) ~ wt, data = mtcars, link = "cloglog")
  note <- check_table(
    table_regression(
      o,
      exponentiate = TRUE,
      column_labels = c(b = "Hazard ratio")
    ),
    c("HR", "CI")
  )
  expect_match(note, "HR is the grouped-time hazard ratio", fixed = TRUE)
  expect_match(note, "HR = hazard ratio", fixed = TRUE)

  # The survival estimands: the renamed column defines itself, "SEs by
  # bootstrap" stays undefined under the APA.
  skip_if_not_installed("survival")
  d <- survival::lung
  cx <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  set.seed(1)
  note <- check_table(
    table_regression(
      cx,
      show_columns = c("b", "rmst", "rmst_ci"),
      tau = 500,
      boot_n = 5,
      column_labels = c(rmst = "Diff. RMST")
    ),
    c("SE", "CI"),
    exempt = "SE"
  )
  expect_match(note, "Diff. RMST = difference", fixed = TRUE)
  set.seed(1)
  note <- check_table(
    table_regression(
      cx,
      show_columns = c("b", "risk_diff"),
      at_time = 300,
      boot_n = 5,
      column_labels = c(risk_diff = "Risk diff.")
    ),
    "SE",
    exempt = "SE"
  )
  expect_match(note, "Risk diff. = difference", fixed = TRUE)
})

test_that("column_labels applies to every model of a table", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  tb <- table_regression(list(m1, m2), column_labels = c(se = "Std. err."))
  expect_true(all(
    c("Model 1: Std. err.", "Model 2: Std. err.") %in% names(tb)
  ))
})

test_that("column_labels is validated", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  bad <- list(
    "x",
    c(b = NA_character_),
    c(b = ""),
    c(b = "x", b = "y"),
    list(b = "x"),
    c(zz = "x")
  )
  for (cl in bad) {
    expect_error(
      table_regression(m1, column_labels = cl),
      class = "spicy_invalid_input"
    )
  }
  # A token the table does not show: the interval of a compact table.
  expect_error(
    table_regression(list(m1, m2), column_labels = c(ci = "x")),
    class = "spicy_invalid_input"
  )
  # Two columns of one model under one header.
  expect_error(
    table_regression(m1, column_labels = c(b = "p")),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(m1, column_labels = c(b = "X", se = "X")),
    class = "spicy_invalid_input"
  )
  expect_warning(
    table_regression(m1, show_columns = "none", column_labels = c(b = "x")),
    class = "spicy_ignored_arg"
  )
})

test_that("column_labels reaches a univariable screen and a stacked panel", {
  skip_on_cran()
  tb <- table_regression_uv(mtcars, mpg, c(wt, hp), column_labels = c(n = "N"))
  expect_true(any(grepl(": N$", names(tb))))
  st <- table_regression(
    list(A = lm(mpg ~ wt, mtcars), B = lm(mpg ~ hp, mtcars)),
    layout = "stacked",
    column_labels = c(b = "Slope")
  )
  expect_true(any(grepl("Slope", capture.output(print(st)), fixed = TRUE)))
})
