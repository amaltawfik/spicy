# table_continuous_lm() note plumbing: covariate-adjustment line +
# non-classical SE-estimator disclosure, shared between the console
# print method and every rich exporter (gt / flextable / tinytable /
# word / excel). Mirrors table_regression()'s footer doctrine: robust
# SEs are never silently labeled, and notes carry into every rich
# format.

# ---- shared note builder ----

test_that(".tclm_note_text composes lines from stored attributes", {
  x <- data.frame(a = 1)
  # Classical + unadjusted: nothing to disclose.
  expect_null(spicy:::.tclm_note_text(x))

  # Non-classical vcov alone: SE line only.
  attr(x, "vcov_type") <- "HC1"
  expect_identical(
    spicy:::.tclm_note_text(x),
    "Note. Std. errors: heteroskedasticity-robust (HC1)."
  )

  # Covariates + non-classical vcov: one paragraph, what the numbers are
  # before the inference.
  attr(x, "covariates") <- c("age", "sex")
  attr(x, "adjustment") <- "balanced"
  expect_identical(
    spicy:::.tclm_note_text(x),
    paste(
      "Note. Adjusted for age, sex (balanced).",
      "Std. errors: heteroskedasticity-robust (HC1)."
    )
  )
  # The weights open it; the missing data sit between the two kinds.
  expect_identical(
    spicy:::.tclm_note_text(
      x,
      missing_note = "Rows with missing w removed: 2.",
      weighted_by = "w"
    ),
    paste(
      "Note. Statistics weighted by w. Adjusted for age, sex (balanced).",
      "Rows with missing w removed: 2.",
      "Std. errors: heteroskedasticity-robust (HC1)."
    )
  )

  # Covariates alone: existing wording, unchanged.
  attr(x, "vcov_type") <- "classical"
  expect_identical(
    spicy:::.tclm_note_text(x),
    "Note. Adjusted for age, sex (balanced)."
  )
})

test_that(".tclm_vcov_label covers all estimator branches", {
  expect_identical(
    spicy:::.tclm_vcov_label("HC3"),
    "heteroskedasticity-robust (HC3)"
  )
  expect_identical(
    spicy:::.tclm_vcov_label("HC0"),
    "heteroskedasticity-robust (HC0)"
  )
  expect_identical(
    spicy:::.tclm_vcov_label("CR2"),
    "cluster-robust (CR2)"
  )
  expect_identical(
    spicy:::.tclm_vcov_label("CR2", NA_character_),
    "cluster-robust (CR2)"
  )
  expect_identical(
    spicy:::.tclm_vcov_label("CR2", "id"),
    "cluster-robust (CR2), clusters by id"
  )
  expect_identical(
    spicy:::.tclm_vcov_label("bootstrap"),
    "nonparametric bootstrap"
  )
  expect_identical(
    spicy:::.tclm_vcov_label("jackknife"),
    "jackknife"
  )
})

# ---- console ----

test_that("console note discloses adjustment and robust SEs together", {
  txt <- paste(
    capture.output(
      table_continuous_lm(
        sochealth,
        select = wellbeing_score,
        by = physical_activity,
        covariates = c(age, sex),
        vcov = "HC3"
      )
    ),
    collapse = "\n"
  )
  expect_match(
    txt,
    nb(
      "Note. N = 1200: No (n = 650), Yes (n = 550). Adjusted for age, sex (proportional)."
    ),
    fixed = TRUE
  )
  expect_match(
    txt,
    "Std. errors: heteroskedasticity-robust (HC3).",
    fixed = TRUE
  )
})

test_that("a classical unadjusted table names its test, and only that", {
  txt <- paste(
    capture.output(
      table_continuous_lm(
        sochealth,
        select = wellbeing_score,
        by = physical_activity
      )
    ),
    collapse = "\n"
  )
  expect_false(grepl("Std. errors:", txt, fixed = TRUE))
  expect_match(
    txt,
    nb(
      "Note. N = 1200: No (n = 650), Yes (n = 550). P-value: t-test from the linear model."
    ),
    fixed = TRUE
  )
  # Without p-values there is no test to name. The contrast keeps the
  # order of its subtraction, which its header no longer states.
  ordered <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    p_value = FALSE,
    ci = FALSE
  )
  expect_identical(
    attr(ordered, "note"),
    nb("Note. N = 1200: No (n = 650), Yes (n = 550). \u0394 = Yes \u2212 No.")
  )
  # Without the contrast, no order to give and no interval columns to
  # define: the sample size alone.
  quiet <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    p_value = FALSE,
    contrast = "none"
  )
  expect_identical(
    attr(quiet, "note"),
    nb("Note. N = 1200: No (n = 650), Yes (n = 550).")
  )
})

test_that("bootstrap SEs are disclosed in the console note", {
  set.seed(42)
  dat <- as.data.frame(
    sochealth[1:150, c("wellbeing_score", "physical_activity")]
  )
  txt <- paste(
    capture.output(
      table_continuous_lm(
        dat,
        select = wellbeing_score,
        by = physical_activity,
        vcov = "bootstrap",
        boot_n = 200
      )
    ),
    collapse = "\n"
  )
  # The disclosure now carries the valid replicate count
  # ("(200 replicates)" when every replicate converged; seed-fixed), after
  # the asymptotic test the bootstrap variance gives.
  expect_match(
    txt,
    paste(
      nb("Note. N = 150: No (n = 76), Yes (n = 74)."),
      "P-value: z-test from the linear model.",
      "Std. errors: nonparametric bootstrap ("
    ),
    fixed = TRUE
  )
  expect_match(txt, "replicates).", fixed = TRUE)
})

test_that("the note opens with the sample size, the rows with a `by` value", {
  d <- data.frame(
    g = factor(c("A", "A", "A", "B", "B", NA, "A", "B", "B", "A")),
    z = c(1, 2, 3, 4, 5, 6, 7, 8, NA, 10),
    y = c(1.2, 2.3, NA, 4.1, 5.6, 6.2, 7.7, 8.1, 9.4, 3.3),
    w = c(1, 2, 1, 1, NA, 1, 1, 2, 1, 1)
  )
  note <- function(...) attr(table_continuous_lm(d, y, ...), "note")
  # A categorical `by`: the groups, in the order of the mean columns, add
  # up to N; the complete cases of the model are in its n column.
  x <- table_continuous_lm(d, y, by = g)
  s <- attr(x, "note")
  expect_true(startsWith(
    s,
    nb(
      "Note. N = 9: A (n = 5), B (n = 4). Missing values removed: 1 for y, 1 for g."
    )
  ))
  n <- as.integer(regmatches(
    s,
    gregexpr(nb("(?<=\\(n = )[0-9]+"), s, perl = TRUE)
  )[[1L]])
  expect_identical(sum(n), 9L)
  expect_identical(
    table_continuous_lm(d, y, by = g, output = "long")$nobs[[1L]],
    8L
  )
  # A numeric `by` has no groups.
  expect_true(startsWith(note(by = z), nb("Note. N = 9. ")))
  # Under weights, rows, a row with a missing weight left out.
  expect_true(startsWith(
    note(by = g, weights = w),
    nb(
      "Note. N = 8 (unweighted): A (n = 5), B (n = 3). Statistics weighted by w."
    )
  ))
  withr::local_options(spicy.language = "fr")
  expect_true(startsWith(
    note(by = g),
    nb("Note. N = 9\u00a0: A (n = 5), B (n = 4). ")
  ))
  expect_true(startsWith(
    note(by = g, weights = w),
    nb("Note. N = 8 (non pondéré)\u00a0: A (n = 5), B (n = 3). ")
  ))
})

# ---- cluster_name attribute ----

test_that("cluster_name attr is stored and disclosed for CR vcov", {
  skip_if_not_installed("clubSandwich")
  tbl <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    vcov = "CR0",
    cluster = ~region
  )
  txt <- paste(capture.output(print(tbl)), collapse = "\n")
  expect_identical(attr(tbl, "cluster_name"), "region")
  expect_match(
    txt,
    "Std. errors: cluster-robust (CR0), clusters by region.",
    fixed = TRUE
  )
  # The coercion methods keep dropping the rendering-only attribute.
  expect_null(attr(as.data.frame(tbl), "cluster_name"))
})

test_that("a CR vcov names the Satterthwaite df of its tests", {
  skip_if_not_installed("clubSandwich")
  note_of <- function(by, vcov) {
    tbl <- table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = by,
      vcov = vcov,
      cluster = if (startsWith(vcov, "CR")) "region"
    )
    paste(capture.output(print(tbl)), collapse = "\n")
  }
  for (v in c("CR0", "CR2")) {
    expect_match(
      note_of("physical_activity", v),
      "P-value: t-test with cluster-robust Satterthwaite df.",
      fixed = TRUE
    )
  }
  expect_match(
    note_of("education", "CR2"),
    "approximate Hotelling's T² F-test, cluster-robust df.",
    fixed = TRUE
  )
  expect_match(
    note_of("physical_activity", "HC3"),
    "P-value: t-test from the linear model.",
    fixed = TRUE
  )
})

test_that("cluster_name attr is NA for an anonymous cluster vector", {
  skip_if_not_installed("clubSandwich")
  cl <- sochealth$region
  # suppressWarnings: the pre-existing name-detection probe
  # (detect_weights_column_name -> tidyselect::eval_select) emits a
  # once-per-session "external vector in selections" deprecation
  # warning for raw-vector clusters; unrelated to the behavior under
  # test here (the NA fallback).
  tbl <- suppressWarnings(table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    vcov = "CR2",
    cluster = cl
  ))
  txt <- paste(capture.output(print(tbl)), collapse = "\n")
  expect_identical(attr(tbl, "cluster_name"), NA_character_)
  expect_match(txt, "Std. errors: cluster-robust (CR2).", fixed = TRUE)
  expect_false(grepl("clusters by", txt, fixed = TRUE))
})

test_that("cluster_name attr resolves string and bare-column forms", {
  skip_if_not_installed("clubSandwich")
  out_string <- capture.output(
    tbl_string <- table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = physical_activity,
      vcov = "CR0",
      cluster = "region"
    )
  )
  expect_identical(attr(tbl_string, "cluster_name"), "region")

  out_bare <- capture.output(
    tbl_bare <- table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = physical_activity,
      vcov = "CR0",
      cluster = region
    )
  )
  expect_identical(attr(tbl_bare, "cluster_name"), "region")
})

# ---- gt ----

test_that("gt output stashes the note and prints it in rendered HTML", {
  skip_if_not_installed("gt")
  skip_if_not_installed("knitr")
  g <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    covariates = c(age, sex),
    vcov = "HC3",
    output = "gt"
  )
  expect_s3_class(g, "spicy_gt")
  note <- attr(g, "spicy_note")
  expect_match(note, "Adjusted for age, sex (proportional).", fixed = TRUE)
  expect_match(note, "heteroskedasticity-robust (HC3)", fixed = TRUE)
  # The display methods print the note in the table, as its source notes.
  html <- as.character(knit_print.spicy_gt(g))
  expect_match(html, "<td class=\"gt_sourcenote\"", fixed = TRUE)
  expect_match(html, "Adjusted for age, sex (proportional).", fixed = TRUE)
  expect_match(
    html,
    "Std. errors: heteroskedasticity-robust (HC3).",
    fixed = TRUE
  )
})

test_that("an effect size shown alone names its test, a comparison or a slope", {
  set.seed(11)
  d <- data.frame(
    y = stats::rnorm(90),
    g2 = factor(rep(c("a", "b"), 45)),
    x = stats::rnorm(90)
  )
  note_of <- function(...) {
    attr(
      table_continuous_lm(d, y, ci = FALSE, p_value = FALSE, ...),
      "note"
    )
  }
  expect_match(
    note_of(by = g2, effect_size = "hedges_g"),
    nb("(n = 45). Group comparison: t-test from the linear model."),
    fixed = TRUE
  )
  expect_match(
    note_of(by = x, effect_size = "f2"),
    nb("Note. N = 90. Slope test: t-test from the linear model."),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    note_of(by = g2, effect_size = "hedges_g"),
    "Comparaison des groupes\u00a0: test t issu du mod\u00e8le lin\u00e9aire.",
    fixed = TRUE
  )
  expect_match(
    note_of(by = x, effect_size = "f2"),
    "Test de la pente\u00a0: test t issu du mod\u00e8le lin\u00e9aire.",
    fixed = TRUE
  )
})

test_that("gt HTML without a note takes the spicy header rules, without a note", {
  skip_if_not_installed("gt")
  g <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    note = FALSE,
    output = "gt"
  )
  html <- as.character(knit_print.spicy_gt(g))
  expect_match(
    gsub("\\s+", " ", html),
    ".gt_col_heading { border-bottom: 1px solid #333333 !important;",
    fixed = TRUE
  )
  expect_no_match(html, "<td class=\"gt_sourcenote\"", fixed = TRUE)
})

test_that("gt output without a note keeps the spicy_gt class", {
  skip_if_not_installed("gt")
  # `note = FALSE`: no note. The class stays, so that the LaTeX of the table
  # takes the minus sign and the Unicode mapping of the family (section 19
  # of dev/decisions/2026-10-23-sorties-publiables-fr.md).
  g <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    p_value = FALSE,
    contrast = "none",
    note = FALSE,
    output = "gt"
  )
  expect_s3_class(g, "spicy_gt")
  expect_s3_class(g, "gt_tbl")
  expect_null(attr(g, "spicy_note"))
})

# ---- flextable ----

test_that("flextable output adds the note footer and HTML note div", {
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("knitr")
  ft <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    covariates = c(age, sex),
    vcov = "HC3",
    output = "flextable"
  )
  expect_s3_class(ft, "spicy_flextable")
  expect_match(
    attr(ft, "spicy_note"),
    "Adjusted for age, sex (proportional).",
    fixed = TRUE
  )
  # Footer paragraph: italic "Note." chunk + regular remainder (same
  # two-chunk split as table_regression()'s flextable footer).
  foot_cell <- ft$footer$content$data[[1, 1]]
  expect_identical(nrow(foot_cell), 2L)
  expect_identical(foot_cell$txt[[1L]], "Note.")
  expect_true(foot_cell$italic[[1L]])
  expect_match(
    foot_cell$txt[[2L]],
    "Adjusted for age, sex (proportional).",
    fixed = TRUE
  )
  expect_match(
    foot_cell$txt[[2L]],
    "Std. errors: heteroskedasticity-robust (HC3).",
    fixed = TRUE
  )
  # knit-rendered HTML strips the tfoot and re-injects the note div.
  html <- as.character(knit_print.spicy_flextable(ft))
  expect_match(html, "spicy-ft-note", fixed = TRUE)
  expect_match(html, "Adjusted for age, sex (proportional).", fixed = TRUE)
})

test_that("flextable output without a note is wrapped, note attr absent", {
  skip_if_not_installed("flextable", "0.9.10")
  # `note = FALSE`: no note.
  ft <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    p_value = FALSE,
    contrast = "none",
    note = FALSE,
    output = "flextable"
  )
  # Since the pandoc xmlns workaround the wrapper class is
  # unconditional (knit_print must reach every flextable, note or
  # not); only the spicy_note attribute is note-dependent.
  expect_true(inherits(ft, "spicy_flextable"))
  expect_null(attr(ft, "spicy_note"))
  # No footer row was added.
  expect_identical(flextable::nrow_part(ft, part = "footer"), 0L)
})

# ---- tinytable ----

test_that("tinytable HTML output sets the note div in the <tfoot>", {
  skip_if_not_installed("tinytable")
  tt <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    covariates = c(age, sex),
    vcov = "HC3",
    output = "tinytable"
  )
  html <- tinytable::save_tt(tt, output = "html")
  expect_match(html, "spicy-tt-note", fixed = TRUE)
  expect_match(html, "Adjusted for age, sex (proportional).", fixed = TRUE)
  expect_match(
    html,
    "Std. errors: heteroskedasticity-robust (HC3).",
    fixed = TRUE
  )
  # The note stays in the table, in the <tfoot> cell.
  expect_match(html, "<tfoot><tr><td [^>]*><div class=\"spicy-tt-note\"")
})

test_that("tinytable output without a note renders no note div", {
  skip_if_not_installed("tinytable")
  # `note = FALSE`: no note.
  tt <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    p_value = FALSE,
    contrast = "none",
    note = FALSE,
    output = "tinytable"
  )
  html <- tinytable::save_tt(tt, output = "html")
  expect_false(grepl("spicy-tt-note", html, fixed = TRUE))
  expect_match(html, "<table", fixed = TRUE)
})

# ---- word ----

test_that("word output carries the note into the docx", {
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  path <- withr::local_tempfile(fileext = ".docx")
  table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    covariates = c(age, sex),
    vcov = "HC3",
    output = "word",
    word_path = path
  )
  docx_txt <- paste(
    officer::docx_summary(officer::read_docx(path))$text,
    collapse = " "
  )
  expect_match(
    docx_txt,
    "Adjusted for age, sex (proportional).",
    fixed = TRUE
  )
  expect_match(
    docx_txt,
    "Std. errors: heteroskedasticity-robust (HC3).",
    fixed = TRUE
  )
})

# ---- excel ----

test_that("excel output writes the note lines below the table", {
  skip_if_not_installed("openxlsx2")
  path <- withr::local_tempfile(fileext = ".xlsx")
  table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    covariates = c(age, sex),
    vcov = "HC3",
    output = "excel",
    excel_path = path
  )
  wb <- openxlsx2::wb_load(path)
  cells <- openxlsx2::wb_to_df(wb, sheet = 1, col_names = FALSE)
  all_txt <- paste(
    stats::na.omit(unlist(lapply(cells, as.character))),
    collapse = " "
  )
  expect_match(
    all_txt,
    nb(
      "Note. N = 1200: No (n = 650), Yes (n = 550). Adjusted for age, sex (proportional)."
    ),
    fixed = TRUE
  )
  expect_match(
    all_txt,
    "Std. errors: heteroskedasticity-robust (HC3).",
    fixed = TRUE
  )
})


# ---- bootstrap replicate disclosure (boot_n_valid, 2026-07-09) ------------

test_that("bootstrap note reports the valid replicate count", {
  set.seed(4)
  out <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    vcov = "bootstrap",
    boot_n = 200,
    output = "long"
  )
  expect_true("boot_n_valid" %in% names(out))
  expect_true(all(out$boot_n_valid <= 200L, na.rm = TRUE))
  expect_true(any(is.finite(out$boot_n_valid)))
  set.seed(4)
  tbl <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    vcov = "bootstrap",
    boot_n = 200
  )
  note <- attr(tbl, "note")
  expect_match(note, "nonparametric bootstrap (200 replicates).", fixed = TRUE)
})

test_that("classical fits carry an all-NA boot_n_valid and no SE note", {
  # `boot_n_valid` is a column of the long frame; the displayed table
  # (`output = "data.frame"`) has none.
  out <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = physical_activity,
    output = "long"
  )
  expect_true("boot_n_valid" %in% names(out))
  expect_true(all(is.na(out$boot_n_valid)))
  # The note names the test, and no standard-error estimator, gives the
  # order of the difference, then defines the interval headers.
  expect_identical(
    attr(out, "note"),
    paste(
      nb("Note. N = 1200: No (n = 650), Yes (n = 550)."),
      "P-value: t-test from the linear model.",
      nb("\u0394 = Yes \u2212 No."),
      nb("CI = confidence interval; LL = lower limit; UL = upper limit.")
    )
  )
})

test_that(".tclm_vcov_label ranges heterogeneous replicate counts", {
  expect_identical(
    spicy:::.tclm_vcov_label("bootstrap", boot_valid = c(198L, 200L)),
    "nonparametric bootstrap (198\u2013200 replicates)"
  )
  expect_identical(
    spicy:::.tclm_vcov_label("bootstrap", boot_valid = NULL),
    "nonparametric bootstrap"
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    spicy:::.tclm_vcov_label("bootstrap", boot_valid = c(198L, 200L)),
    "bootstrap non param\u00E9trique (198-200 r\u00E9plications)"
  )
})

test_that("the note names the cluster column by its label", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  d <- sochealth
  attr(d$region, "label") <- "Canton"
  se_note <- function(...) {
    tbl <- table_continuous_lm(
      d,
      select = bmi,
      by = sex,
      vcov = "CR1",
      ...
    )
    note <- attr(tbl, "note")
    expect_match(note, "cluster-robust (CR1)", fixed = TRUE)
    note
  }
  has <- function(note, name) {
    expect_match(note, paste0("clusters by ", name, "."), fixed = TRUE)
  }
  has(se_note(cluster = region), "region")
  has(se_note(cluster = region, labels = TRUE), "Canton")
  has(se_note(cluster = ~region, labels = TRUE), "Canton")
  has(se_note(cluster = "region", labels = FALSE), "region")
  # A name of `labels` that is the cluster column is known.
  expect_no_warning(
    note <- se_note(cluster = region, labels = c(region = "Place")),
    class = "spicy_unknown_name"
  )
  has(note, "Place")
  has(
    se_note(cluster = region, labels = TRUE, note_labels = c(region = "Site")),
    "Site"
  )
  # A vector is no column: no name to label.
  expect_no_match(
    se_note(cluster = d$region, labels = TRUE),
    "clusters by",
    fixed = TRUE
  )
})
