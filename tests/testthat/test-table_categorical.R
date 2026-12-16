collect_warnings <- function(expr) {
  warnings <- character()
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = warnings)
}

test_that("table_categorical returns expected long raw structure", {
  skip_on_cran()
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B", "A", "B")),
    v1 = c("Oui", "Non", "Oui", "Non", "Oui", "Non"),
    v2 = c("Oui", "Oui", "Non", "Non", "Oui", "Non")
  )

  out <- table_categorical(
    data = df,
    select = c(v1, v2),
    by = grp,
    labels = c(v1 = "Var 1", v2 = "Var 2"),
    include_total = TRUE,
    simulate_p = FALSE,
    output = "long"
  )

  expect_s3_class(out, "data.frame")
  # The long measure column has a stable name; the measure it holds is
  # a key in `es_type`. 2x2 + 2x2 -> auto rule picks phi (was
  # cramer_v before 0.11.0; see NEWS).
  expect_true(all(
    c(
      "variable",
      "level",
      ".row_role",
      "group",
      ".group_role",
      "total",
      "n",
      "pct",
      "p.value",
      "es_value",
      "es_type"
    ) %in%
      names(out)
  ))
  expect_identical(unique(out$es_type), "phi")
  expect_true(nrow(out) > 0)
})

test_that("table_categorical accepts weights as column name or numeric vector", {
  df <- data.frame(
    grp = c("A", "A", "B", "B", "A", "B"),
    v1 = c("Oui", "Non", "Oui", "Non", "Oui", "Non"),
    w = c(1, 2, 1, 3, 2, 1)
  )

  out_col <- table_categorical(
    data = df,
    select = "v1",
    by = "grp",
    labels = c(v1 = "Var 1"),
    weights = "w",
    simulate_p = FALSE,
    output = "long"
  )

  out_vec <- table_categorical(
    data = df,
    select = "v1",
    by = "grp",
    labels = c(v1 = "Var 1"),
    weights = df$w,
    simulate_p = FALSE,
    output = "long"
  )

  expect_equal(out_col$n, out_vec$n)
  expect_equal(out_col$pct, out_vec$pct)
})

test_that("table_categorical accepts weights as an unquoted column name", {
  skip_on_cran()
  df <- data.frame(
    grp = c("A", "A", "B", "B", "A", "B"),
    v1 = c("Oui", "Non", "Oui", "Non", "Oui", "Non"),
    w = c(1, 2, 1, 3, 2, 1)
  )

  expect_no_warning(
    out_bare <- table_categorical(
      data = df,
      select = "v1",
      by = "grp",
      labels = c(v1 = "Var 1"),
      weights = w,
      simulate_p = FALSE,
      output = "long"
    )
  )

  out_char <- table_categorical(
    data = df,
    select = "v1",
    by = "grp",
    labels = c(v1 = "Var 1"),
    weights = "w",
    simulate_p = FALSE,
    output = "long"
  )

  expect_equal(out_bare$n, out_char$n)
  expect_equal(out_bare$pct, out_char$pct)
})

test_that("the rows a missing weight removes are said in the note, not warned", {
  skip_on_cran()
  d <- sochealth
  d$weight[3L] <- NA
  # A warning came from every internal cross_tab() or freq() call: three
  # for one variable under `by`, five for two. The note says it once, as
  # in the other tables that take `weights`.
  sentence <- "Rows with missing weight removed: 1."
  one_way <- expect_no_warning(
    table_categorical(d, select = c(smoking, education), weights = weight)
  )
  expect_match(attr(one_way, "note"), sentence, fixed = TRUE)
  grouped <- expect_no_warning(
    table_categorical(
      d,
      select = c(smoking, education),
      by = sex,
      weights = weight
    )
  )
  expect_match(attr(grouped, "note"), sentence, fixed = TRUE)
  # Whatever `drop_na`: the rows leave the table either way.
  kept <- table_categorical(
    d,
    select = smoking,
    by = sex,
    weights = weight,
    drop_na = TRUE
  )
  expect_match(attr(kept, "note"), sentence, fixed = TRUE)
  # Counted out of the table: the weighted total is that of the rows left.
  long <- table_categorical(
    d,
    select = smoking,
    weights = weight,
    output = "long"
  )
  expect_equal(sum(long$n), sum(d$weight, na.rm = TRUE), tolerance = 1e-8)
})

test_that("table_categorical accepts tidyselect-style select and unquoted by", {
  df <- data.frame(
    grp = c("A", "A", "B", "B"),
    v1 = c("Oui", "Non", "Oui", "Non"),
    v2 = c("Oui", "Oui", "Non", "Non")
  )

  out <- table_categorical(
    data = df,
    select = tidyselect::starts_with("v"),
    by = grp,
    output = "data.frame"
  )

  expect_true(all(c("v1", "v2") %in% out$variable))
})

test_that("table_categorical accepts by as a character object", {
  skip_on_cran()
  df <- data.frame(
    grp = c("A", "A", "B", "B"),
    v1 = c("Oui", "Non", "Oui", "Non")
  )

  by_col <- "grp"
  expect_no_warning(
    out <- table_categorical(
      data = df,
      select = "v1",
      by = by_col,
      output = "data.frame"
    )
  )

  expect_true("A n" %in% names(out))
  expect_true("B %" %in% names(out))
})

test_that("table_categorical validates by and select branches", {
  df <- data.frame(
    grp = c("A", "A", "B", "B"),
    v1 = c("Oui", "Non", "Oui", "Non"),
    v2 = c("x", "y", "x", "y")
  )

  expect_error(
    table_categorical(df, select = "v1", by = c(grp, v2)),
    "by"
  )

  expect_error(
    table_categorical(df, select = tidyselect::starts_with("zzz"), by = grp),
    "select"
  )
})

test_that("table_categorical works without by in long raw output", {
  skip_on_cran()
  df <- data.frame(
    v1 = c("Oui", "Non", "Oui", NA),
    v2 = c("A", "A", "B", "B")
  )

  out <- table_categorical(
    data = df,
    select = c(v1, v2),
    drop_na = FALSE,
    output = "long"
  )

  expect_true(all(c("variable", "level", "n", "pct") %in% names(out)))
  expect_false("group" %in% names(out))
  expect_true(any(grepl("Missing", out$level)))
})

test_that("a level displayed beside the missing row is refused, with both ways out", {
  skip_on_cran()
  df <- data.frame(v1 = c("(Missing)", NA, "Yes"))
  err <- expect_error(
    table_categorical(df, select = v1, output = "long"),
    class = "spicy_label_collision"
  )
  expect_s3_class(err, "spicy_invalid_input")
  msg <- conditionMessage(err)
  expect_match(msg, "The level \"(Missing)\" of `v1`", fixed = TRUE)
  expect_match(msg, "Rename the level", fixed = TRUE)
  expect_match(msg, "row_missing_level = \"(Not stated)\"", fixed = TRUE)

  # Way out 1: rename the level.
  renamed <- data.frame(v1 = c("(Coded missing)", NA, "Yes"))
  out <- table_categorical(renamed, select = v1, output = "long")
  expect_identical(out$level, c("(Coded missing)", "Yes", "(Missing)"))

  # Way out 2: give the missing row another label. Each row keeps its own
  # count, the level its place, the row of missing values the last one.
  withr::local_options(
    spicy.labels = list(row_missing_level = "(Not stated)")
  )
  dx <- data.frame(
    x = factor(
      c("(Missing)", "(Missing)", "(Missing)", "Yes", "Yes", NA),
      levels = c("(Missing)", "Yes")
    )
  )
  out <- table_categorical(dx, select = x, output = "long")
  expect_identical(out$level, c("(Missing)", "Yes", "(Not stated)"))
  expect_identical(out$n, c(3, 2, 1))
  s <- as_structured(table_categorical(dx, select = x))
  expect_identical(
    s$body$.row_role,
    c("factor_header", "level", "level", "missing")
  )
})

test_that("the refusal fires only when both rows are displayed", {
  skip_on_cran()
  # A declared level nobody holds is not displayed: no error, and the row
  # of missing values keeps its label (the declared level used to make
  # the table crash on a duplicated factor level, then rename the row).
  dx <- data.frame(
    x = factor(c("A", "B", NA), levels = c("A", "B", "(Missing)"))
  )
  lg <- table_categorical(dx, select = x, output = "long")
  expect_identical(lg$level, c("A", "B", "(Missing)"))
  expect_identical(lg$n, c(1, 1, 1))
  lg2 <- table_categorical(dx, select = x, drop_na = TRUE, output = "long")
  expect_identical(lg2$level, c("A", "B"))
  # The same declared level and an observed one, grouped: the same.
  grouped <- table_categorical(
    data.frame(
      x = factor(c("A", "B", NA, "A"), levels = c("A", "(Missing)", "B")),
      g = c("u", "v", "u", "v")
    ),
    select = x,
    by = g,
    output = "long"
  )
  expect_identical(
    unique(grouped$level),
    c("A", "B", "(Missing)")
  )

  # A level "(Missing)" with no missing value: no row is added.
  lv <- table_categorical(
    data.frame(x = c("(Missing)", "A", "A")),
    select = x,
    output = "long"
  )
  expect_identical(lv$level, c("(Missing)", "A"))
  # `drop_na = TRUE` adds no row either.
  expect_identical(
    table_categorical(
      data.frame(x = c("(Missing)", NA, "A")),
      select = x,
      drop_na = TRUE,
      output = "long"
    )$level,
    c("(Missing)", "A")
  )
})

test_that("each variable is judged on its own rows", {
  skip_on_cran()
  # `x1` displays a level "(Missing)" and has no missing value; `x2` gets
  # the row of missing values. Two blocks, no collision: the typed view
  # calls the first a level and the second the missing row, and the test
  # of `x1` keeps its level.
  d <- data.frame(
    x1 = c("(Missing)", "A", "A", "(Missing)"),
    x2 = c("B", NA, "C", "C"),
    g = c("u", "v", "u", "v")
  )
  tbl <- table_categorical(d, select = c(x1, x2), by = g)
  s <- as_structured(tbl)
  roles <- s$body$.row_role[!is.na(s$body$.level)]
  expect_identical(
    roles[s$body$.level[!is.na(s$body$.level)] == "(Missing)"],
    c("level", "missing")
  )
  lg <- table_categorical(d, select = c(x1, x2), by = g, output = "long")
  expect_identical(unique(lg$level[lg$variable == "x1"]), c("(Missing)", "A"))
  expect_identical(
    unique(lg$level[lg$variable == "x2"]),
    c("B", "C", "(Missing)")
  )
  # The test of `x1` reads its two levels: a 2 x 2 table.
  expect_identical(lg$test_type[lg$variable == "x1"][[1L]], "fisher_exact")
})

test_that("a `by` level displayed beside the missing column is refused", {
  skip_on_cran()
  # Every level of `by` is displayed, a declared one nobody holds
  # included (a zero column), so a declared "(Missing)" collides too.
  db <- data.frame(
    x = factor(c("A", "B", "A", "B")),
    g = factor(c("u", "v", NA, "u"), levels = c("u", "v", "(Missing)"))
  )
  err <- expect_error(
    table_categorical(db, select = x, by = g),
    class = "spicy_label_collision"
  )
  msg <- conditionMessage(err)
  expect_match(msg, "The level \"(Missing)\" of `g`", fixed = TRUE)
  expect_match(msg, "the column spicy adds for missing values", fixed = TRUE)
  expect_match(msg, "row_missing_level", fixed = TRUE)
  # `drop_na = TRUE` adds no column: no error.
  lgb2 <- table_categorical(
    db,
    select = x,
    by = g,
    drop_na = TRUE,
    output = "long"
  )
  expect_identical(lgb2$n[lgb2$level == "A" & lgb2$group == "(Missing)"], 0)
  # Way out: another label for the column of missing values.
  withr::local_options(
    spicy.labels = list(row_missing_level = "(Not stated)")
  )
  lgb <- table_categorical(db, select = x, by = g, output = "long")
  expect_identical(lgb$n[lgb$level == "A" & lgb$group == "(Not stated)"], 1)
  expect_identical(lgb$n[lgb$level == "A" & lgb$group == "(Missing)"], 0)
})

test_that("a one-way variable with no observed value keeps its one row", {
  skip_on_cran()
  # No level to show: one row for the variable, its cells undefined, in
  # place of the silent drop of 0.13.0.
  df <- data.frame(v1 = c(NA, NA))

  out_long <- table_categorical(
    data = df,
    select = v1,
    drop_na = TRUE,
    output = "long"
  )
  out_wide <- table_categorical(
    data = df,
    select = v1,
    drop_na = TRUE,
    output = "data.frame"
  )

  expect_equal(nrow(out_long), 1L)
  expect_true(is.na(out_long$level) && is.na(out_long$n))
  expect_equal(nrow(out_wide), 1L)
  expect_named(out_wide, c("variable", "label", "level", ".row_role", "n", "%"))
  expect_identical(attr(out_wide, "note"), nb("Note. N = 2. No data for v1."))
})

test_that("a grouped variable with no observed value keeps its one row", {
  skip_on_cran()
  df <- data.frame(
    grp = c("A", "B"),
    v1 = c(NA, NA)
  )

  out_long <- table_categorical(
    data = df,
    select = v1,
    by = grp,
    drop_na = TRUE,
    output = "long"
  )
  out_wide <- table_categorical(
    data = df,
    select = v1,
    by = grp,
    drop_na = TRUE,
    output = "data.frame"
  )

  # One row per group and the margin, every count undefined.
  expect_equal(nrow(out_long), 3L)
  expect_true(all(is.na(out_long$n)))
  expect_equal(nrow(out_wide), 1L)
  expect_true("variable" %in% names(out_wide))
  # The column of the measure is shown, headed by its symbol, which the
  # note defines.
  expect_identical(
    attr(out_wide, "note"),
    paste(
      nb(
        "Note. N = 2: A (n = 1), B (n = 1). Percentages are column percentages."
      ),
      nb("No data for v1 in A and B. V = Cram\u00e9r's V.")
    )
  )
})

test_that("table_categorical warns about ignored grouped options without by", {
  skip_on_cran()
  df <- data.frame(v1 = c("Oui", "Non", "Oui"))

  res <- collect_warnings(
    table_categorical(
      data = df,
      select = "v1",
      include_total = FALSE,
      correct = TRUE,
      simulate_p = TRUE,
      assoc_measure = "phi",
      assoc_ci = TRUE,
      output = "long"
    )
  )

  expect_true(any(grepl("include_total", res$warnings)))
  expect_true(any(grepl("correct", res$warnings)))
  expect_true(any(grepl("simulate_p", res$warnings)))
  expect_true(any(grepl("assoc_measure", res$warnings)))
  expect_true(any(grepl("assoc_ci", res$warnings)))
  expect_s3_class(res$value, "data.frame")
})

test_that("table_categorical default output renders ASCII and returns styled object", {
  # Assigning is silent (decision 47): the ASCII rendering comes from
  # the print method, which is what the auto-print of a bare call
  # dispatches to.
  out <- table_categorical(
    sochealth,
    select = smoking,
    output = "default"
  )
  printed <- capture.output(print(out))

  expect_true(length(printed) > 0)
  expect_s3_class(out, "spicy_categorical_table")
})

test_that("table_categorical returns visibly and is silent when assigned", {
  skip_on_cran()
  # A bare call renders (capture.output() evaluates as at top level, so
  # the visible return auto-prints); an assignment writes nothing.
  expect_visible(table_categorical(sochealth, select = smoking))
  bare <- capture.output(table_categorical(sochealth, select = smoking))
  expect_true(length(bare) > 0)

  assigned <- capture.output(
    tc <- table_categorical(sochealth, select = smoking)
  )
  expect_identical(assigned, character(0))
  expect_s3_class(tc, "spicy_categorical_table")
  expect_identical(capture.output(print(tc)), bare)

  # Same on the by-group branch (the second `output == "default"`
  # return of the function).
  expect_visible(table_categorical(sochealth, select = smoking, by = sex))
  bare_by <- capture.output(
    table_categorical(sochealth, select = smoking, by = sex)
  )
  expect_true(length(bare_by) > 0)
  assigned_by <- capture.output(
    tb <- table_categorical(sochealth, select = smoking, by = sex)
  )
  expect_identical(assigned_by, character(0))
  expect_identical(capture.output(print(tb)), bare_by)
})

test_that("table_categorical output = 'data.frame' returns the displayed table", {
  out <- table_categorical(
    sochealth,
    select = smoking,
    output = "data.frame"
  )

  expect_s3_class(out, "data.frame")
  expect_named(out, c("variable", "label", "level", ".row_role", "n", "%"))
})

test_that("table_categorical validates weights and simulate_B", {
  skip_on_cran()
  df <- data.frame(
    grp = c("A", "A", "B", "B"),
    v1 = c("Oui", "Non", "Oui", "Non")
  )

  expect_error(
    table_categorical(
      data = df,
      select = "v1",
      by = "grp",
      labels = c(v1 = "Var 1"),
      weights = c(1, 2),
      output = "long"
    ),
    "Numeric `weights` must have length `nrow(data)`.",
    fixed = TRUE
  )

  expect_error(
    table_categorical(
      data = df,
      select = "v1",
      by = "grp",
      labels = c(v1 = "Var 1"),
      simulate_B = 0,
      output = "long"
    ),
    "`simulate_B` must be a positive integer.",
    fixed = TRUE
  )

  # The weight values are checked here, as in the other tables: a NaN,
  # once dropped like a missing weight, and a negative weight.
  expect_error(
    table_categorical(df, select = v1, by = grp, weights = c(NaN, 1, 1, 1)),
    "`weights` must contain only finite values.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical(df, select = v1, by = grp, weights = c(-1, 1, 1, 1)),
    "`weights` must be non-negative.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("table_categorical keeps missing values as explicit levels when drop_na is FALSE", {
  skip_on_cran()
  df <- data.frame(
    grp = c("A", "A", "B", NA),
    v1 = c("Oui", NA, "Non", "Oui"),
    stringsAsFactors = FALSE
  )

  out_keep <- table_categorical(
    data = df,
    select = "v1",
    by = "grp",
    labels = c(v1 = "Var 1"),
    drop_na = FALSE,
    simulate_p = FALSE,
    output = "long"
  )

  out_drop <- table_categorical(
    data = df,
    select = "v1",
    by = "grp",
    labels = c(v1 = "Var 1"),
    drop_na = TRUE,
    simulate_p = FALSE,
    output = "long"
  )

  expect_true(any(grepl("^\\(Missing", out_keep$level)))
  expect_true(any(grepl("^\\(Missing", out_keep$group)))
  expect_false(any(grepl("^\\(Missing", out_drop$level)))
  expect_false(any(grepl("^\\(Missing", out_drop$group)))
})

test_that("table_categorical returns tinytable object when requested", {
  skip_on_cran()
  skip_if_not_installed("tinytable")

  df <- data.frame(
    grp = c("A", "A", "B", "B", "A", "B"),
    v1 = c("Oui", "Non", "Oui", "Non", "Oui", "Non")
  )

  tt <- table_categorical(
    data = df,
    select = "v1",
    by = "grp",
    labels = c(v1 = "Var 1"),
    simulate_p = FALSE,
    output = "tinytable"
  )

  expect_true(methods::is(tt, "tinytable"))
})

test_that("table_categorical returns one-way rendered objects when requested", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  skip_if_not_installed("openxlsx2")
  skip_if_not_installed("clipr")

  tt <- table_categorical(
    sochealth,
    select = smoking,
    output = "tinytable"
  )
  expect_true(methods::is(tt, "tinytable"))

  gt_tbl <- table_categorical(
    sochealth,
    select = smoking,
    output = "gt"
  )
  expect_s3_class(gt_tbl, "gt_tbl")

  ft <- table_categorical(
    sochealth,
    select = smoking,
    output = "flextable"
  )
  expect_s3_class(ft, "flextable")

  tmp_xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp_xlsx), add = TRUE)
  expect_invisible(
    table_categorical(
      sochealth,
      select = smoking,
      output = "excel",
      excel_path = tmp_xlsx
    )
  )
  expect_true(file.exists(tmp_xlsx))

  tmp_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp_docx), add = TRUE)
  expect_identical(
    table_categorical(
      sochealth,
      select = smoking,
      output = "word",
      word_path = tmp_docx
    ),
    invisible(tmp_docx)
  )
  expect_true(file.exists(tmp_docx))

  # Never the real clipboard, and clipr_available too: under
  # R CMD check the session is non-interactive with no CLIPR_ALLOW,
  # so the pre-flight would refuse before write_clip is reached.
  clip_text <- NULL
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(x, ...) {
      clip_text <<- x
      invisible(NULL)
    },
    .package = "clipr"
  )

  expect_message(
    txt <- table_categorical(
      sochealth,
      select = smoking,
      output = "clipboard"
    ),
    "copied to clipboard",
    class = "spicy_info"
  )
  expect_type(txt, "character")
  expect_identical(txt, invisible(txt))
  expect_match(clip_text, "Variable")
})

test_that("table_categorical returns gt object when requested", {
  skip_if_not_installed("gt")

  df <- data.frame(
    grp = c("A", "A", "B", "B", "A", "B"),
    v1 = c("Oui", "Non", "Oui", "Non", "Oui", "Non")
  )

  gt_tbl <- table_categorical(
    data = df,
    select = "v1",
    by = "grp",
    labels = c(v1 = "Var 1"),
    simulate_p = FALSE,
    output = "gt"
  )

  expect_s3_class(gt_tbl, "gt_tbl")
})

# ---- Dynamic association measure column ----------------------------------

test_that("table_categorical default column is Cramer's V", {
  skip_on_cran()
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B", "A", "B")),
    v1 = c("Oui", "Non", "Oui", "Non", "Oui", "Non")
  )
  out <- table_categorical(
    df,
    "v1",
    "grp",
    labels = c(v1 = "Var 1"),
    output = "long"
  )
  # 2x2 -> auto rule now picks phi (see NEWS for 0.11.0).
  expect_true("es_value" %in% names(out))
  expect_identical(unique(out$es_type), "phi")
  # The data.frame output names the column by the symbol of the measure.
  wide <- table_categorical(
    df,
    "v1",
    "grp",
    labels = c(v1 = "Var 1"),
    output = "data.frame"
  )
  expect_true("\u03c6" %in% names(wide))
})

test_that("table_categorical auto-rule picks Phi for 2x2, Cramer's V otherwise (mixed -> Effect size header)", {
  skip_on_cran()
  # smoking: binary, education: 4-cat nominal, sex: binary
  # auto-rule: smoking -> phi (2x2), education -> cramer_v (not 2x2)
  out <- table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    output = "long"
  )
  # Long: one stable column, the per-row measure keys beside it.
  expect_true("es_value" %in% names(out))
  expect_setequal(unique(out$es_type), c("phi", "cramer_v"))
  # The long output's column names do not depend on the measure at all,
  # so a negative membership on the measure over `names(out)` could not
  # fail at any setting. The data.frame output is where a measure names a
  # column -- single-measure tables carry the measure's symbol, as their
  # header, and only the mixed case collapses to the generic header -- so
  # that is where both halves of this assertion belong.
  expect_true(
    "\u03c6" %in%
      names(
        table_categorical(
          sochealth,
          select = smoking,
          by = sex,
          output = "data.frame"
        )
      )
  )
  expect_true(
    "V" %in%
      names(
        table_categorical(
          sochealth,
          select = smoking,
          by = education,
          output = "data.frame"
        )
      )
  )
  # Wide: the mixed case collapses to the generic header.
  wide <- table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    output = "data.frame"
  )
  expect_false(any(c("\u03c6", "V") %in% names(wide)))
  expect_true("Effect size" %in% names(wide))
})

test_that("table_categorical accepts a named per-variable `assoc_measure`", {
  skip_on_cran()
  # Same data, but explicit override per variable
  out_default <- table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    output = "default"
  )
  # The note lists display labels: the column names by default. The
  # attribute is the statistics part of the note, without its "Note.":
  # the test, then the measure of each variable.
  expect_match(
    attr(out_default, "assoc_note"),
    "test\\. Phi: smoking\\. Cram\u00e9r's V: education\\.$"
  )

  # Force uniform Cramer's V via single-string -> no measure note: the
  # header shows the symbol, which the abbreviations of the note define.
  out_uniform <- table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    assoc_measure = "cramer_v",
    output = "default"
  )
  expect_identical(
    attr(out_uniform, "assoc_note"),
    "P-values: Pearson chi-squared test."
  )
  expect_identical(attr(out_uniform, "abbrev_note"), nb("V = Cram\u00e9r's V."))
})

test_that("table_categorical accepts unnamed positional `assoc_measure` and validates length", {
  skip_on_cran()
  # Positional, length matches select -> works
  out <- table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    assoc_measure = c("phi", "cramer_v"),
    output = "long"
  )
  expect_true("es_value" %in% names(out))
  expect_setequal(unique(out$es_type), c("phi", "cramer_v"))

  # Length mismatch (positional vec longer than select) -> actionable error.
  # NB: length-1 unnamed is treated as a uniform single-string application,
  # not as a positional vector, so we use length 3 vs select 2 here.
  expect_error(
    table_categorical(
      sochealth,
      select = c(smoking, education),
      by = sex,
      assoc_measure = c("phi", "cramer_v", "tau_b"),
      output = "long"
    ),
    "Unnamed `assoc_measure` has length 3 but `select` chose 2 variables"
  )
})

test_that("table_categorical errors when `assoc_measure = 'phi'` requested on non-2x2", {
  skip_on_cran()
  expect_error(
    table_categorical(
      sochealth,
      select = education,
      by = sex,
      assoc_measure = "phi"
    ),
    "requires a 2x2 table"
  )

  # Same via named per-variable form
  expect_error(
    table_categorical(
      sochealth,
      select = c(smoking, education),
      by = sex,
      assoc_measure = c(education = "phi")
    ),
    "education.+requires a 2x2 table"
  )
})

test_that("table_categorical rejects unknown `assoc_measure` values and bad keys", {
  skip_on_cran()
  expect_error(
    table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      assoc_measure = "not_a_measure"
    ),
    "is not one of"
  )
  expect_error(
    table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      assoc_measure = c(no_such_var = "phi")
    ),
    "keys not found in `select`"
  )
})

test_that("the assoc_measure errors name table_categorical()", {
  skip_on_cran()
  called <- function(class, ...) {
    err <- expect_error(
      table_categorical(sochealth, by = sex, ...),
      class = class
    )
    rlang::call_name(conditionCall(err))
  }
  expect_identical(
    called("spicy_invalid_input", select = smoking, assoc_measure = "zzz"),
    "table_categorical"
  )
  expect_identical(
    called(
      "spicy_invalid_input",
      select = smoking,
      assoc_measure = list(smoking = "zzz")
    ),
    "table_categorical"
  )
  expect_identical(
    called("spicy_unsupported", select = education, assoc_measure = "phi"),
    "table_categorical"
  )
})

test_that("table_categorical drops association column when assoc_measure is none", {
  skip_on_cran()
  out_long <- table_categorical(
    sochealth,
    select = smoking,
    by = education,
    assoc_measure = "none",
    output = "long"
  )

  out_wide <- table_categorical(
    sochealth,
    select = smoking,
    by = education,
    assoc_measure = "none",
    output = "data.frame"
  )

  expect_false("V" %in% names(out_long))
  expect_false("V" %in% names(out_wide))
  # The long output keeps its measure columns, empty (stable schema).
  expect_true(all(is.na(out_long$es_value)))
  expect_true(all(is.na(out_long$es_type)))
  expect_true("p.value" %in% names(out_long))
  expect_true("p" %in% names(out_wide))
})

test_that("table_categorical uses dynamic column name with assoc_measure = 'gamma'", {
  skip_on_cran()
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B", "A", "B")),
    v1 = c("Oui", "Non", "Oui", "Non", "Oui", "Non")
  )
  out <- table_categorical(
    df,
    "v1",
    "grp",
    labels = c(v1 = "Var 1"),
    assoc_measure = "gamma",
    output = "long"
  )
  expect_identical(unique(out$es_type), "gamma")
  # As above: the long output never names a column after the measure,
  # so the exclusion has to be asserted on the data.frame, where the
  # default measure WOULD have produced "V". The positive control is the
  # same table's own column name.
  expect_true(
    "V" %in%
      names(
        table_categorical(
          sochealth,
          select = smoking,
          by = education,
          output = "data.frame"
        )
      )
  )
  wide <- table_categorical(
    df,
    "v1",
    "grp",
    labels = c(v1 = "Var 1"),
    assoc_measure = "gamma",
    output = "data.frame"
  )
  expect_false("V" %in% names(wide))
  expect_true("\u03b3" %in% names(wide))
})

test_that("a single measure heads and names its column with its symbol", {
  skip_on_cran()
  set.seed(5)
  d <- data.frame(
    g = factor(rep(c("A", "B"), 30L)),
    x = factor(sample(c("no", "yes"), 60L, TRUE)),
    y = factor(sample(c("lo", "mid", "hi"), 60L, TRUE))
  )
  symbols <- c(
    cramer_v = "V",
    phi = "\u03c6",
    tau_b = "\u03c4b",
    gamma = "\u03b3"
  )
  one <- function(m, ...) {
    table_categorical(d, select = x, by = g, assoc_measure = m, ...)
  }
  for (m in names(symbols)) {
    tbl <- one(m)
    sym <- symbols[[m]]
    # The symbol heads the column and names it, in the typed view and the
    # data frames; the long output keeps the measure as a value.
    s <- as_structured(tbl)
    expect_identical(s$col_meta[[sym]]$display_label, sym, info = m)
    expect_true(sym %in% names(s$body), info = m)
    expect_true(sym %in% names(as.data.frame(tbl)), info = m)
    expect_identical(
      names(one(m, output = "data.frame")),
      names(as.data.frame(tbl)),
      info = m
    )
    long <- one(m, output = "long")
    expect_identical(unique(long$es_type), m, info = m)
    expect_false(sym %in% names(long), info = m)
    # One measure needs no sentence naming it: the header shows it.
    expect_no_match(
      attr(tbl, "note"),
      paste0(.assoc_label(m), ": "),
      fixed = TRUE,
      info = m
    )
  }
  # Mixed measures keep the generic header, as their column name too, and
  # the sentence naming each measure.
  mixed <- table_categorical(d, select = c(x, y), by = g)
  expect_identical(
    as_structured(mixed)$col_meta[["Effect size"]]$display_label,
    "Effect size"
  )
  expect_true("Effect size" %in% names(as.data.frame(mixed)))
  expect_match(attr(mixed, "note"), "Phi: x. Cram\u00e9r's V: y.", fixed = TRUE)
  # A measure with no symbol keeps its name over the column.
  expect_identical(
    as_structured(one("lambda"))$col_meta[["Lambda"]]$display_label,
    "Lambda"
  )
  # The note defines the symbol as any symbol, by the rule in force. The
  # default (APA) defines V and leaves the Greek letters undefined.
  expect_match(
    attr(one("cramer_v"), "note"),
    nb("V = Cram\u00e9r's V."),
    fixed = TRUE
  )
  expect_no_match(attr(one("phi"), "note"), nb("\u03c6 = "), fixed = TRUE)
  # "all" defines the Greek letters too.
  withr::with_options(
    list(spicy.style = spicy_style(abbreviations = "all")),
    {
      expect_match(
        attr(one("phi"), "note"),
        nb("\u03c6 = phi coefficient."),
        fixed = TRUE
      )
      expect_match(
        attr(one("tau_b"), "note"),
        nb("\u03c4b = Kendall's tau-b."),
        fixed = TRUE
      )
      expect_match(
        attr(one("gamma"), "note"),
        nb("\u03b3 = Goodman-Kruskal gamma."),
        fixed = TRUE
      )
    }
  )
  # "none" defines none of them.
  withr::with_options(
    list(spicy.style = spicy_style(abbreviations = "none")),
    for (m in names(symbols)) {
      expect_no_match(
        attr(one(m), "note"),
        nb(paste0(symbols[[m]], " = ")),
        fixed = TRUE,
        info = m
      )
    }
  )
  # The Lancet in its own form, the French by the French name.
  withr::with_options(
    list(spicy.style = "lancet"),
    expect_match(
      attr(one("cramer_v"), "note"),
      "V=Cram\u00e9r's V.",
      fixed = TRUE
    )
  )
  withr::with_options(
    list(spicy.language = "fr"),
    expect_match(
      attr(one("cramer_v"), "note"),
      nb("V = V de Cram\u00e9r."),
      fixed = TRUE
    )
  )
})

test_that("assoc_ci adds CI columns in the data.frame output", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    "smoking",
    "education",
    output = "data.frame",
    assoc_ci = TRUE
  )
  # Named as printed, in the convention of the interval columns of the
  # other tables.
  expect_true("95% CI LL" %in% names(out))
  expect_true("95% CI UL" %in% names(out))
  expect_false(any(c("CI lower", "CI upper") %in% names(out)))
  expect_true(is.numeric(out[["95% CI LL"]]))
  # The bounds sit on the header row, beside the measure, as printed.
  hdr <- out$.row_role == "factor_header"
  expect_true(all(!is.na(out[["95% CI LL"]][hdr])))
  expect_true(all(is.na(out[["95% CI LL"]][!hdr])))
})

test_that("assoc_ci = FALSE omits CI columns in the data.frame output", {
  skip_on_cran()
  # Positive control: the two bound headers ARE column names with
  # `assoc_ci = TRUE`, so the negatives below keep biting if either is
  # renamed instead of silently ceasing to match.
  with_ci <- table_categorical(
    sochealth,
    "smoking",
    "education",
    output = "data.frame",
    assoc_ci = TRUE
  )
  expect_true(all(c("95% CI LL", "95% CI UL") %in% names(with_ci)))

  out <- table_categorical(
    sochealth,
    "smoking",
    "education",
    output = "data.frame",
    assoc_ci = FALSE
  )
  expect_false("95% CI LL" %in% names(out))
  expect_false("95% CI UL" %in% names(out))
})

test_that("the association CI label ignores decimal_mark at its integer coverage", {
  skip_on_cran()
  # Decision 27 witness, categorical family: the association interval is
  # pinned at 95% upstream, an integer percentage with no decimal point,
  # so the label is byte-identical under any mark.
  s_of <- function(mk) {
    as_structured(table_categorical(
      sochealth,
      "smoking",
      "education",
      assoc_ci = TRUE,
      decimal_mark = mk
    ))
  }
  lab_of <- function(s) {
    unique(unlist(lapply(s$col_meta, function(m) m$ci_label)))
  }
  expect_identical(lab_of(s_of(",")), "95% CI")
  expect_identical(lab_of(s_of(",")), lab_of(s_of(".")))
})

test_that("assoc_ci fills the CI columns of the long output", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    "smoking",
    "education",
    output = "long",
    assoc_ci = TRUE
  )
  expect_true("es_ci_lower" %in% names(out))
  expect_true("es_ci_upper" %in% names(out))
  expect_true(is.numeric(out$es_ci_lower))
  expect_false(anyNA(out$es_ci_lower))
  # Without assoc_ci the columns stay, empty.
  off <- table_categorical(sochealth, "smoking", "education", output = "long")
  expect_true(all(is.na(off$es_ci_lower) & is.na(off$es_ci_upper)))
})

test_that("assoc_ci shows inline CI in rendered formats", {
  skip_on_cran()
  skip_if_not_installed("gt")
  gt_out <- table_categorical(
    sochealth,
    "smoking",
    "education",
    output = "gt",
    assoc_ci = TRUE
  )
  dat <- gt_out[["_data"]]
  expect_match(dat$assoc_col[1], "\\[")
  # Positive control: the bound is a real column on the data.frame route
  # ("95% CI LL"), so the negative is about the gt route inlining the
  # interval -- not about a column that has quietly been renamed. The gt
  # frame carries the engines' frozen key, "CI lower", when it carries one.
  expect_true(
    "95% CI LL" %in%
      names(
        table_categorical(
          sochealth,
          "smoking",
          "education",
          output = "data.frame",
          assoc_ci = TRUE
        )
      )
  )
  expect_false(any(c("CI lower", "95% CI LL") %in% names(dat)))
  # The header of the merged cell states the level of the interval; a
  # label of one line, on the bottom row of the header.
  labels <- vapply(
    gt_out[["_boxhead"]]$column_label,
    function(z) paste(as.character(z), collapse = ""),
    character(1)
  )
  expect_true(any(endsWith(labels, " [95% CI]")))
})

test_that("the console shows the association interval as the rich engines do", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("broom")
  # One cell, ".52 [.21, .74]", under "V [95% CI]": the console printed the
  # bounds in two columns of their own, the rich engines in the cell.
  for (mk in c(".", ",")) {
    args <- list(
      mtcars,
      "cyl",
      "am",
      assoc_ci = TRUE,
      smd = TRUE,
      decimal_mark = mk
    )
    tbl <- do.call(table_categorical, args)
    tt <- do.call(table_categorical, c(args, output = "tinytable"))
    cell <- grep("[", unlist(tt@data[1L, ]), fixed = TRUE, value = TRUE)
    expect_identical(
      unname(cell),
      if (mk == ".") ".52 [.21, .74]" else "0,52 [0,21; 0,74]"
    )
    out <- capture.output(print(tbl))
    hdr <- out[grepl("Variable", out, fixed = TRUE)]
    expect_match(hdr, "V [95% CI]", fixed = TRUE, info = mk)
    expect_false(grepl("LL", hdr, fixed = TRUE), info = mk)
    expect_true(any(grepl(cell, out, fixed = TRUE)), info = mk)
    # The machine outputs keep the bounds apart, under their names.
    expect_true(all(c("95% CI LL", "95% CI UL") %in% names(as.data.frame(tbl))))
    expect_true(all(
      c("CI lower", "CI upper") %in% names(as_structured(tbl)$body)
    ))
    expect_true(all(
      c("es_ci_lower", "es_ci_upper") %in% names(broom::glance(tbl))
    ))
  }
})

test_that("the note defines LL and UL only where the bounds head columns", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("openxlsx2")
  skip_if_not_installed("clipr")
  clip <- NULL
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(x, ...) {
      clip <<- x
      invisible(NULL)
    },
    .package = "clipr"
  )
  xlsx <- withr::local_tempfile(fileext = ".xlsx")
  ends <- list(
    en = c(
      cell = "V = Cramér's V; CI = confidence interval.",
      bounds = paste0(
        "V = Cramér's V; CI = confidence interval; ",
        "LL = lower limit; UL = upper limit."
      )
    ),
    fr = c(
      cell = "V = V de Cramér ; IC = intervalle de confiance.",
      bounds = paste0(
        "V = V de Cramér ; IC = intervalle de confiance ; ",
        "LI = limite inférieure ; LS = limite supérieure."
      )
    )
  )
  ends$fr <- gsub(" ;", "\u00a0;", ends$fr, fixed = TRUE)
  ends <- lapply(ends, nb)
  for (lang in names(ends)) {
    withr::local_options(spicy.language = lang)
    build <- function(output, ...) {
      suppressMessages(table_categorical(
        mtcars,
        "cyl",
        "am",
        assoc_ci = TRUE,
        output = output,
        ...
      ))
    }
    cell <- ends[[lang]][["cell"]]
    bounds <- ends[[lang]][["bounds"]]
    # The interval in the measure's cell: CI alone.
    x <- build("default")
    expect_true(endsWith(attr(x, "note"), cell), info = lang)
    out <- capture.output(print(x))
    expect_identical(out[[length(out)]], attr(x, "note"), info = lang)
    expect_identical(unlist(build("tinytable")@notes), attr(x, "note"))
    # gt holds the note as escaped Markdown.
    gt_note <- gsub(
      "\\",
      "",
      paste(unlist(build("gt")[["_source_notes"]]), collapse = ""),
      fixed = TRUE
    )
    expect_true(endsWith(gt_note, cell), info = lang)
    ch <- flextable::information_data_chunk(build("flextable"))
    expect_identical(
      paste(ch$txt[ch$.part == "footer"], collapse = ""),
      attr(x, "note"),
      info = lang
    )
    # The data frames carry the note print() shows.
    expect_identical(attr(as.data.frame(x), "note"), attr(x, "note"))
    expect_identical(attr(build("long"), "note"), attr(x, "note"))
    # The bounds in two columns: CI, LL and UL.
    build("excel", excel_path = xlsx)
    sheet <- as.matrix(openxlsx2::read_xlsx(xlsx, col_names = FALSE))
    expect_true(endsWith(sheet[nrow(sheet), 1L], bounds), info = lang)
    build("clipboard")
    clip_lines <- strsplit(paste(clip, collapse = "\n"), "\n", fixed = TRUE)
    expect_true(
      endsWith(trimws(utils::tail(clip_lines[[1L]], 1L)), bounds),
      info = lang
    )
    expect_identical(
      sub(bounds, "", sheet[nrow(sheet), 1L], fixed = TRUE),
      sub(cell, "", attr(x, "note"), fixed = TRUE),
      info = lang
    )
  }
})
# ---- levels_keep ---------------------------------------------------------

test_that("table_categorical levels_keep filters and reorders levels", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    "smoking",
    "education",
    levels_keep = c("Yes"),
    output = "data.frame"
  )
  expect_identical(out$level[!is.na(out$level)], "Yes")
})

test_that("table_categorical levels_keep with (Missing)", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    "income_group",
    "education",
    drop_na = FALSE,
    levels_keep = c("Low", "High", "(Missing)"),
    output = "data.frame"
  )
  lvls <- out$level[!is.na(out$level) & out$level != ""]
  expect_equal(lvls, c("Low", "High", "(Missing)"))
})

test_that("table_categorical levels_keep no-match warns and names the levels", {
  skip_on_cran()
  # Labelled column: internal level strings are the "[code] label"
  # display form, so the bare label text can never match -- the
  # variable used to vanish silently (audit finding
  # levels-keep-labelled-silent-empty).
  d <- data.frame(i = 1:20)
  d$smoke <- labelled::labelled(
    rep(c(1, 2), 10),
    labels = c(Smoker = 1, `Non-smoker` = 2),
    label = "Smoking"
  )
  cnd <- testthat::capture_warning(
    table_categorical(
      d,
      select = smoke,
      levels_keep = c("Smoker", "Non-smoker"),
      output = "data.frame"
    )
  )
  expect_s3_class(cnd, "spicy_no_selection")
  expect_match(conditionMessage(cnd), "smoke", fixed = TRUE)
  expect_match(
    conditionMessage(cnd),
    "\"[1] Smoker\", \"[2] Non-smoker\"",
    fixed = TRUE
  )
})

test_that("table_categorical levels_keep no-match keeps the matching variable", {
  skip_on_cran()
  # Multi-variable select: only the variable with zero matches is
  # dropped (with a warning); the matching one still renders.
  df <- data.frame(
    a = factor(c("x", "y", "x", "y")),
    b = factor(c("p", "q", "p", "q"))
  )
  expect_warning(
    out <- table_categorical(
      df,
      select = c(a, b),
      levels_keep = c("x", "y"),
      output = "data.frame"
    ),
    class = "spicy_no_selection"
  )
  expect_identical(unique(out$variable), "a")
  expect_identical(out$level[out$.row_role != "factor_header"], c("x", "y"))
})

test_that("table_categorical grouped levels_keep no-match warns per variable", {
  skip_on_cran()
  df <- data.frame(
    grp = factor(c("A", "B", "A", "B")),
    v = factor(c("x", "y", "x", "y"))
  )
  cnd <- testthat::capture_warning(
    table_categorical(
      df,
      select = v,
      by = grp,
      levels_keep = c("bogus"),
      output = "long"
    )
  )
  expect_s3_class(cnd, "spicy_no_selection")
  expect_match(conditionMessage(cnd), "\"x\", \"y\"", fixed = TRUE)
})

test_that("levels_keep takes a named list, one entry per variable", {
  skip_on_cran()
  # Read as one vector for every variable, the list kept "Yes" in
  # `education` too, which has no such level, and dropped it with a
  # warning. Per variable, as in table_categorical_svy().
  for (by_arg in list(NULL, "sex")) {
    expect_no_warning(
      out <- table_categorical(
        sochealth,
        select = c(smoking, education),
        by = !!by_arg,
        levels_keep = list(smoking = "Yes"),
        output = "long"
      )
    )
    expect_identical(unique(out$level[out$variable == "smoking"]), "Yes")
    expect_setequal(
      unique(out$level[out$variable == "education"]),
      levels(sochealth$education)
    )
  }
  # The order of the list is the display order, variable by variable.
  out <- table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    levels_keep = list(
      education = c("Tertiary", "Lower secondary"),
      smoking = c("Yes", "No")
    ),
    output = "long"
  )
  expect_identical(
    unique(out$level[out$variable == "education"]),
    c("Tertiary", "Lower secondary")
  )
  expect_identical(unique(out$level[out$variable == "smoking"]), c("Yes", "No"))
  printed <- table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    levels_keep = list(education = "Tertiary")
  )
  expect_identical(
    as_structured(printed)$body$.level[
      as_structured(printed)$body$.variable == "education"
    ],
    c(NA, "Tertiary")
  )
})

test_that("levels_keep refuses a list it cannot read, as the survey twin does", {
  skip_on_cran()
  expect_error(
    table_categorical(
      sochealth,
      select = smoking,
      levels_keep = list(education = "Tertiary")
    ),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical(
      sochealth,
      select = smoking,
      levels_keep = list(smoking = "Maybe")
    ),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical(sochealth, select = smoking, levels_keep = list("Yes")),
    class = "spicy_invalid_input"
  )
})

test_that(".warn_levels_keep_no_match truncates long level listings", {
  skip_on_cran()
  cnd <- testthat::capture_warning(
    .warn_levels_keep_no_match("v", as.character(1:12))
  )
  expect_s3_class(cnd, "spicy_no_selection")
  expect_match(conditionMessage(cnd), "\"10\", ...", fixed = TRUE)
  expect_no_match(conditionMessage(cnd), "\"11\"", fixed = TRUE)

  # Defensive degenerate input: nothing available to list.
  cnd_none <- testthat::capture_warning(
    .warn_levels_keep_no_match("v", NA_character_)
  )
  expect_match(conditionMessage(cnd_none), "(none)", fixed = TRUE)
})
# ---- blank_na_wide -------------------------------------------------------

test_that("table_categorical blank_na_wide replaces NA with empty strings", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    "smoking",
    "education",
    output = "data.frame",
    blank_na_wide = TRUE
  )
  # Every column turns to text, its empty cells to "".
  expect_true(all(vapply(out, is.character, logical(1))))
  expect_false(anyNA(out))
  expect_identical(out$p[out$.row_role == "level"], rep("", 2L))
})

# ---- Validation errors ---------------------------------------------------

test_that("table_categorical validates data argument", {
  skip_on_cran()
  expect_error(
    table_categorical("not_df", "v1", "grp"),
    "`data` must be a data.frame"
  )
})

test_that("table_categorical validates select", {
  skip_on_cran()
  df <- data.frame(g = 1, v = 1)
  expect_error(
    table_categorical(df, character(0), "g"),
    class = "spicy_invalid_input"
  )
  err <- expect_error(
    table_categorical(df, "missing", "g"),
    class = "spicy_missing_column"
  )
  expect_match(conditionMessage(err), "missing", fixed = TRUE)
})

test_that("table_categorical validates by", {
  skip_on_cran()
  df <- data.frame(g = 1, v = 1)
  expect_error(
    table_categorical(df, "v", "missing"),
    class = "spicy_missing_column"
  )
})

test_that("table_categorical rejects unnamed labels vectors", {
  skip_on_cran()
  df <- data.frame(g = c("A", "B"), v = c("x", "y"))
  expect_error(
    table_categorical(df, "v", "g", labels = c("a", "b")),
    class = "spicy_invalid_input"
  )
})

test_that("table_categorical validates boolean arguments", {
  skip_on_cran()
  df <- data.frame(g = c("A", "B"), v = c("x", "y"))
  expect_error(
    table_categorical(df, "v", "g", include_total = NA),
    "`include_total` must be"
  )
  expect_error(
    table_categorical(df, "v", "g", drop_na = "yes"),
    "`drop_na` must be"
  )
  expect_error(
    table_categorical(df, "v", "g", rescale = NA),
    "`rescale` must be"
  )
  expect_error(
    table_categorical(df, "v", "g", correct = NA),
    "`correct` must be"
  )
  expect_error(
    table_categorical(df, "v", "g", simulate_p = NA),
    "`simulate_p` must be"
  )
  expect_error(
    table_categorical(df, "v", "g", blank_na_wide = NA),
    "`blank_na_wide` must be"
  )
  expect_error(
    table_categorical(df, "v", "g", add_multilevel_header = NA),
    "`add_multilevel_header` must be"
  )
})

test_that("table_categorical validates decimal_mark", {
  skip_on_cran()
  df <- data.frame(g = c("A", "B"), v = c("x", "y"))
  expect_error(
    table_categorical(df, "v", "g", decimal_mark = "--"),
    "`decimal_mark` must be"
  )
})

test_that("table_categorical validates weights type", {
  skip_on_cran()
  df <- data.frame(g = c("A", "B"), v = c("x", "y"))
  expect_error(
    table_categorical(df, "v", "g", weights = TRUE),
    "`weights` must be NULL"
  )
})

test_that("table_categorical validates weights column name", {
  skip_on_cran()
  df <- data.frame(g = c("A", "B"), v = c("x", "y"))
  expect_error(
    table_categorical(df, "v", "g", weights = "nonexistent"),
    "column name in `data`"
  )
})

test_that("table_categorical warns when rescale = TRUE without weights", {
  skip_on_cran()
  df <- data.frame(g = c("A", "B"), v = c("x", "y"))
  expect_warning(
    table_categorical(df, "v", "g", rescale = TRUE, output = "data.frame"),
    class = "spicy_ignored_arg"
  )
  # A `rescale` read from the option was not typed: no warning.
  withr::local_options(spicy.rescale = TRUE)
  expect_no_warning(
    table_categorical(df, "v", "g", output = "data.frame")
  )
})

test_that("table_categorical honors options(spicy.rescale)", {
  skip_on_cran()
  df <- data.frame(v = rep(c("a", "b"), 5), w = rep(2, 10))
  withr::local_options(spicy.rescale = TRUE)
  out <- table_categorical(df, "v", weights = "w", output = "data.frame")
  expect_equal(sum(out$n, na.rm = TRUE), 10)
})

test_that("explicit rescale overrides options(spicy.rescale)", {
  skip_on_cran()
  df <- data.frame(v = rep(c("a", "b"), 5), w = rep(2, 10))
  withr::local_options(spicy.rescale = TRUE)
  out <- table_categorical(
    df,
    "v",
    weights = "w",
    rescale = FALSE,
    output = "data.frame"
  )
  expect_equal(sum(out$n, na.rm = TRUE), 20)
})

test_that("table_categorical rejects p_digits < 1 with a classed error", {
  skip_on_cran()
  df <- data.frame(g = c("A", "B"), v = c("x", "y"))
  expect_error(
    table_categorical(df, "v", "g", p_digits = 0, output = "long"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical(df, "v", "g", p_digits = 0, output = "long"),
    "positive whole number"
  )
  # percent_digits / effect_size_digits keep their >= 0 bound: 0 is
  # legitimate.
  expect_silent(
    table_categorical(
      df,
      "v",
      "g",
      percent_digits = 0,
      effect_size_digits = 0,
      output = "long"
    )
  )
})

# ---- Multiple select -----------------------------------------------------

test_that("table_categorical handles multiple select in wide output", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    c(smoking, physical_activity),
    education,
    output = "data.frame"
  )
  expect_true(all(c("smoking", "physical_activity") %in% out$variable))
})

# ---- include_total = FALSE -----------------------------------------------

test_that("table_categorical include_total = FALSE omits Total column", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    "smoking",
    "education",
    include_total = FALSE,
    output = "data.frame"
  )
  expect_false(any(grepl("^Total", names(out))))
})

# ---- Flextable output ----------------------------------------------------

test_that("table_categorical returns flextable object when requested", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  ft <- table_categorical(
    sochealth,
    "smoking",
    "education",
    output = "flextable"
  )
  expect_s3_class(ft, "flextable")
})

test_that("table_categorical grouped word and clipboard outputs work", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  skip_if_not_installed("clipr")

  tmp_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp_docx), add = TRUE)
  path <- table_categorical(
    sochealth,
    "smoking",
    "education",
    output = "word",
    word_path = tmp_docx
  )
  expect_identical(path, invisible(tmp_docx))
  expect_true(file.exists(tmp_docx))

  # Never the real clipboard; clipr_available mocked too so the
  # pre-flight passes in the non-interactive R CMD check session.
  clip_text <- NULL
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(x, ...) {
      clip_text <<- x
      invisible(NULL)
    },
    .package = "clipr"
  )

  txt <- suppressMessages(table_categorical(
    sochealth,
    "smoking",
    "education",
    output = "clipboard",
    assoc_ci = TRUE
  ))
  expect_type(txt, "character")
  expect_match(clip_text, "Cram\u00e9r's V")
  # The bounds state the level of the interval, as in the other tables.
  expect_match(clip_text, "95% CI LL", fixed = TRUE)
  expect_match(clip_text, "95% CI UL", fixed = TRUE)
})

test_that("table_categorical requires file paths for word and excel outputs", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  skip_if_not_installed("openxlsx2")

  expect_error(
    table_categorical(sochealth, "smoking", output = "word"),
    "word_path"
  )
  expect_error(
    table_categorical(sochealth, "smoking", output = "excel"),
    "excel_path"
  )
})

# ---- Excel output --------------------------------------------------------

test_that("table_categorical writes excel file", {
  skip_if_not_installed("openxlsx2")
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  table_categorical(
    sochealth,
    "smoking",
    "education",
    output = "excel",
    excel_path = tmp
  )
  expect_true(file.exists(tmp))
})

# ---- assoc_measure = "none" ----------------------------------------------

test_that("table_categorical assoc_measure = 'none' empties the association columns", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    "smoking",
    "education",
    assoc_measure = "none",
    output = "long"
  )
  # The long output names its association columns `es_value` / `es_type`
  # whatever the measure is, and keeps them whether or not a measure was
  # asked for (a stable schema): `"none"` leaves them NA. Positive
  # control: the same call minus `assoc_measure` fills them.
  kept <- table_categorical(
    sochealth,
    "smoking",
    "education",
    output = "long"
  )
  expect_identical(names(out), names(kept))
  expect_false(anyNA(kept$es_value) || anyNA(kept$es_type))
  expect_true(all(is.na(out$es_value) & is.na(out$es_type)))
})
test_that("table_categorical with assoc_ci includes CI columns in raw long", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    "smoking",
    "education",
    assoc_ci = TRUE,
    output = "long"
  )
  expect_true(all(c("es_ci_lower", "es_ci_upper") %in% names(out)))
  expect_true(all(out$es_ci_lower <= out$es_value))
  expect_true(all(out$es_ci_upper >= out$es_value))
})

test_that("table_categorical simulate_p works in long output", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    "smoking",
    "education",
    simulate_p = TRUE,
    output = "long"
  )
  expect_s3_class(out, "data.frame")
  expect_true(nrow(out) > 0)
})

test_that("table_categorical with drop_na = FALSE includes Missing level", {
  skip_on_cran()
  df <- sochealth
  df$smoking[1:5] <- NA
  out <- table_categorical(
    df,
    "smoking",
    "education",
    drop_na = FALSE,
    output = "long"
  )
  expect_true(any(grepl("Missing", out$level)))
})

# ---- Digit validation ----------------------------------------------------

test_that("table_categorical rejects invalid digit arguments", {
  skip_on_cran()
  df <- data.frame(
    grp = c("A", "B", "A", "B"),
    v1 = c("x", "y", "x", "y")
  )

  expect_error(
    table_categorical(df, "v1", "grp", percent_digits = -1, output = "long"),
    "percent_digits"
  )
  expect_error(
    table_categorical(df, "v1", "grp", p_digits = "a", output = "long"),
    "p_digits"
  )
  expect_error(
    table_categorical(
      df,
      "v1",
      "grp",
      effect_size_digits = NA,
      output = "long"
    ),
    "effect_size_digits"
  )
  # The name of 0.13.0 is refused with the new one.
  err <- expect_error(
    table_categorical(df, "v1", "grp", v_digits = 3, output = "long"),
    class = "spicy_defunct"
  )
  expect_match(conditionMessage(err), "effect_size_digits = 3", fixed = TRUE)
})

# ---- Level ordering ------------------------------------------------------

test_that("table_categorical preserves factor level order in row variables", {
  skip_on_cran()
  df <- data.frame(
    grp = c("A", "A", "B", "B", "A", "B"),
    v1 = factor(
      c("Low", "High", "Medium", "Low", "High", "Medium"),
      levels = c("Low", "Medium", "High")
    )
  )
  out <- table_categorical(
    df,
    "v1",
    "grp",
    include_total = FALSE,
    output = "long"
  )
  lvs <- unique(out$level)
  expect_equal(lvs, c("Low", "Medium", "High"))
})

test_that("table_categorical places (Missing) at end when drop_na = FALSE", {
  skip_on_cran()
  df <- data.frame(
    grp = c("A", "A", "B", "B", "A", "B"),
    v1 = factor(
      c("Yes", NA, "No", "Yes", NA, "No"),
      levels = c("Yes", "No")
    )
  )
  out <- table_categorical(
    df,
    "v1",
    "grp",
    drop_na = FALSE,
    include_total = FALSE,
    output = "long"
  )
  lvs <- unique(out$level)
  expect_equal(lvs, c("Yes", "No", "(Missing)"))
})

test_that("table_categorical rescale warning includes call. = FALSE", {
  skip_on_cran()
  df <- data.frame(
    grp = c("A", "B", "A", "B"),
    v1 = c("x", "y", "x", "y")
  )
  w <- tryCatch(
    table_categorical(
      df,
      "v1",
      "grp",
      rescale = TRUE,
      output = "long"
    ),
    warning = function(w) w
  )
  # Spicy classed warnings inherit from `rlang_warning` (a wider class
  # than base `simpleWarning`); `expect_s3_class` matches either.
  expect_s3_class(w, "warning")
  expect_null(w$call)
})

# ---- empty data: refused, with or without `by` ----

test_that("empty data is refused, with or without `by`", {
  skip_on_cran()
  df <- data.frame(
    x = factor(levels = c("a", "b")),
    g = factor(levels = c("A", "B")),
    stringsAsFactors = FALSE
  )
  # A factor keeps its levels on data with no rows: there is still nothing
  # to tabulate, and no table of zero rows is returned.
  expect_error(
    table_categorical(df, select = "x", by = "g", output = "data.frame"),
    class = "spicy_invalid_data"
  )
  expect_error(
    table_categorical(df, select = "x", output = "data.frame"),
    class = "spicy_invalid_data"
  )
})

test_that("table_categorical gt output omits association header when assoc_measure = 'none'", {
  skip_on_cran()
  skip_if_not_installed("gt")

  gt_tbl <- table_categorical(
    sochealth,
    "smoking",
    "education",
    assoc_measure = "none",
    output = "gt"
  )

  boxhead <- gt_tbl[["_boxhead"]]
  spanners <- gt_tbl[["_spanners"]]

  expect_false(any(boxhead$column_label == "Cram\u00e9r's V"))
  expect_false(any(boxhead$var == "assoc_col"))
  expect_false(any(spanners$spanner_id == "spn_assoc"))
  expect_false(any(spanners$spanner_label == "Cram\u00e9r's V"))
})

# --- Coverage tests: uncovered paths ---

test_that("table_categorical errors when select matches no columns", {
  skip_on_cran()
  df <- data.frame(a = 1:3, b = 4:6)
  expect_error(
    table_categorical(df, select = c(nonexistent_col)),
    "select"
  )
})

test_that("table_categorical one-way with weights", {
  skip_on_cran()
  df <- data.frame(
    x = factor(c("A", "B", "A", "B", "A")),
    w = c(2, 1, 3, 1, 2)
  )
  out <- table_categorical(df, select = x, weights = w, output = "data.frame")
  expect_s3_class(out, "data.frame")
  expect_true(all(c("variable", "level", "n", "%") %in% names(out)))
  # Weighted n should reflect weights (the header row carries no count).
  expect_equal(sum(out$n, na.rm = TRUE), sum(df$w))
})

test_that("table_categorical one-way with levels_keep filters levels", {
  skip_on_cran()
  df <- data.frame(
    x = factor(c("A", "B", "C", "A", "B"), levels = c("A", "B", "C"))
  )
  out <- table_categorical(
    df,
    select = x,
    levels_keep = c("B", "A"),
    output = "data.frame"
  )
  expect_equal(out$level[out$.row_role == "level"], c("B", "A"))
})

test_that("table_categorical one-way with levels_keep and long output", {
  skip_on_cran()
  df <- data.frame(
    x = factor(c("A", "B", "C", "A", "B"), levels = c("A", "B", "C"))
  )
  out <- table_categorical(
    df,
    select = x,
    levels_keep = c("B", "C"),
    output = "long"
  )
  expect_true(all(out$level %in% c("B", "C")))
})

test_that("table_categorical one-way with decimal_mark comma", {
  skip_on_cran()
  df <- data.frame(x = factor(c("A", "B", "A", "B", "A")))
  out <- table_categorical(
    df,
    select = x,
    decimal_mark = ",",
    output = "default"
  )
  disp <- attr(out, "display_df")
  # Percentages should use comma as decimal separator
  pct_col <- disp[["%"]]
  expect_true(any(grepl(",", pct_col)))
})

test_that("table_categorical one-way with blank_na_wide", {
  skip_on_cran()
  df <- data.frame(
    x = factor(c("A", NA, "B", NA)),
    y = factor(c("C", "D", NA, NA))
  )
  out <- table_categorical(
    df,
    select = c(x, y),
    drop_na = TRUE,
    blank_na_wide = TRUE,
    output = "data.frame"
  )
  expect_s3_class(out, "data.frame")
})

test_that("a one-way factor with no observed value shows its declared levels", {
  skip_on_cran()
  df <- data.frame(x = factor(c(NA, NA, NA), levels = c("a", "b")))
  out_wide <- table_categorical(
    df,
    select = x,
    drop_na = TRUE,
    output = "data.frame"
  )
  # The header row and the two declared levels, the counts NA.
  expect_identical(out_wide$level, c(NA, "a", "b"))
  expect_true(all(is.na(out_wide$n)))
  out_long <- table_categorical(df, select = x, drop_na = TRUE, output = "long")
  expect_identical(out_long$level, c("a", "b"))
  expect_true(all(is.na(out_long$n) & is.na(out_long$pct)))
})

test_that("table_categorical grouped default output returns a styled object", {
  skip_on_cran()
  out <- table_categorical(
    data = sochealth,
    select = smoking,
    by = sex
  )
  expect_s3_class(out, "spicy_categorical_table")
  expect_equal(attr(out, "group_var"), "sex")
})

test_that("table_categorical grouped with levels_keep filters levels", {
  skip_on_cran()
  out <- table_categorical(
    data = sochealth,
    select = smoking,
    by = sex,
    levels_keep = c("Yes"),
    output = "data.frame"
  )
  out_long <- table_categorical(
    data = sochealth,
    select = smoking,
    by = sex,
    levels_keep = c("Yes"),
    output = "long"
  )
  expect_true(all(out_long$level == "Yes"))
})

test_that("table_categorical grouped with assoc_measure = none", {
  skip_on_cran()
  out <- table_categorical(
    data = sochealth,
    select = smoking,
    by = sex,
    assoc_measure = "none",
    output = "long"
  )
  # No association measure: the stable columns stay, empty. The
  # positive control is the same call with the default measure.
  kept <- table_categorical(
    data = sochealth,
    select = smoking,
    by = sex,
    output = "long"
  )
  expect_identical(names(out), names(kept))
  expect_identical(unique(kept$es_type), "phi")
  expect_true(all(is.na(out$es_value) & is.na(out$es_type)))
})

test_that("a grouped variable with no observed value and no level is one row", {
  skip_on_cran()
  df <- data.frame(
    grp = factor(c("A", "B")),
    v = factor(c(NA, NA))
  )
  out_wide <- table_categorical(
    df,
    select = v,
    by = grp,
    drop_na = TRUE,
    output = "data.frame"
  )
  expect_equal(nrow(out_wide), 1L)
  expect_true(all(is.na(out_wide[c("A n", "A %", "B n", "Total n")])))
  out_long <- table_categorical(
    df,
    select = v,
    by = grp,
    drop_na = TRUE,
    output = "long"
  )
  expect_identical(out_long$group, c("A", "B", "Total"))
  expect_true(all(is.na(out_long$n)))
})

test_that("table_categorical one-way weighted with rescale", {
  skip_on_cran()
  df <- data.frame(
    x = factor(c("A", "B", "A", "B", "A")),
    w = c(10, 5, 10, 5, 10)
  )
  out <- table_categorical(
    df,
    select = x,
    weights = w,
    rescale = TRUE,
    output = "data.frame"
  )
  # After rescaling, total n should equal nrow(df)
  expect_equal(sum(out$n, na.rm = TRUE), nrow(df), tolerance = 0.01)
})

test_that("a look-alike of the missing label is a level like any other", {
  skip_on_cran()
  # Only the label itself collides: "(Missing_1)", which the table used to
  # give its own row on a collision, is now an ordinary level.
  df <- data.frame(
    x = factor(
      c("(Missing_1)", "(missing)", NA, "B"),
      levels = c("(Missing_1)", "(missing)", "B")
    )
  )
  out <- table_categorical(df, select = x, output = "long")
  expect_identical(out$level, c("(Missing_1)", "(missing)", "B", "(Missing)"))
  expect_equal(length(unique(out$level)), nrow(out))
})

test_that("table_categorical grouped with levels_keep and default output", {
  skip_on_cran()
  out <- table_categorical(
    data = sochealth,
    select = smoking,
    by = sex,
    levels_keep = c("Yes")
  )
  expect_s3_class(out, "spicy_categorical_table")
  disp <- attr(out, "display_df")
  # Only "Yes" level should appear in indented rows
  indented <- disp$Variable[startsWith(disp$Variable, "  ")]
  expect_true(all(trimws(indented) == "Yes"))
})

test_that("table_categorical grouped empty via levels_keep with non-matching levels", {
  skip_on_cran()
  df <- data.frame(
    grp = factor(c("A", "B", "A", "B")),
    v = factor(c("x", "y", "x", "y"))
  )
  expect_warning(
    out <- table_categorical(
      df,
      select = v,
      by = grp,
      levels_keep = c("nonexistent"),
      output = "data.frame"
    ),
    class = "spicy_no_selection"
  )
  expect_equal(nrow(out), 0L)
  expect_warning(
    out_long <- table_categorical(
      df,
      select = v,
      by = grp,
      levels_keep = c("nonexistent"),
      output = "long"
    ),
    class = "spicy_no_selection"
  )
  expect_equal(nrow(out_long), 0L)
  # Also with assoc_measure = "none" to cover L1196
  expect_warning(
    out_none <- table_categorical(
      df,
      select = v,
      by = grp,
      levels_keep = c("nonexistent"),
      assoc_measure = "none",
      output = "long"
    ),
    class = "spicy_no_selection"
  )
  expect_equal(nrow(out_none), 0L)
})

test_that("table_categorical grouped with assoc_measure = none and default output", {
  skip_on_cran()
  out <- table_categorical(
    data = sochealth,
    select = smoking,
    by = sex,
    assoc_measure = "none"
  )
  expect_s3_class(out, "spicy_categorical_table")
})

test_that("table_categorical one-way with levels_keep that filters some levels", {
  skip_on_cran()
  df <- data.frame(
    x = factor(c("A", "B", "C", "D"), levels = c("A", "B", "C", "D")),
    y = factor(c("P", "Q", "P", "Q"))
  )
  out <- table_categorical(
    df,
    select = c(x, y),
    levels_keep = c("A", "C", "P"),
    output = "data.frame"
  )
  # Should only have matching levels
  expect_identical(
    out$level[out$.row_role != "factor_header"],
    c("A", "C", "P")
  )
})

test_that("table_categorical grouped with decimal_mark comma and default output", {
  skip_on_cran()
  out <- table_categorical(
    data = sochealth,
    select = smoking,
    by = sex,
    decimal_mark = ","
  )
  expect_s3_class(out, "spicy_categorical_table")
  disp <- attr(out, "display_df")
  # p-value and percentage columns should use comma
  p_col <- disp$p
  non_empty_p <- p_col[nzchar(p_col)]
  if (length(non_empty_p) > 0) {
    expect_true(any(grepl(",", non_empty_p)) || any(grepl("<", non_empty_p)))
  }
})

test_that("table_categorical grouped tinytable with assoc_measure = none", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  tt <- table_categorical(
    data = sochealth,
    select = smoking,
    by = sex,
    assoc_measure = "none",
    output = "tinytable"
  )
  expect_true(inherits(tt, "tinytable"))
})

test_that("table_categorical grouped excel with assoc_ci", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  path <- table_categorical(
    data = sochealth,
    select = smoking,
    by = sex,
    assoc_ci = TRUE,
    output = "excel",
    excel_path = tmp
  )
  expect_true(file.exists(path))
})

test_that("table_categorical grouped excel with assoc_measure = none", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  path <- table_categorical(
    data = sochealth,
    select = smoking,
    by = sex,
    assoc_measure = "none",
    output = "excel",
    excel_path = tmp
  )
  expect_true(file.exists(path))
})

test_that("table_categorical one-way all-NA keeps the variable, undefined", {
  skip_on_cran()
  df <- data.frame(x = factor(c(NA, NA, NA)))
  out <- table_categorical(df, select = x, drop_na = TRUE, output = "default")
  expect_s3_class(out, "spicy_categorical_table")
  expect_equal(nrow(out), 1L)
  expect_identical(
    attr(out, "display_df")$n,
    spicy:::spicy_str("cell_undefined")
  )
})

test_that("table_categorical grouped all-NA keeps the variable, undefined", {
  skip_on_cran()
  df <- data.frame(
    grp = factor(c("A", "B", "A")),
    v = factor(c(NA, NA, NA))
  )
  out <- table_categorical(
    df,
    select = v,
    by = grp,
    drop_na = TRUE,
    output = "default"
  )
  expect_s3_class(out, "spicy_categorical_table")
  expect_equal(nrow(attr(out, "display_df")), 1L)
})

test_that("table_categorical one-way levels_keep with no match returns empty", {
  skip_on_cran()
  df <- data.frame(x = factor(c("A", "B"), levels = c("A", "B", "C")))
  expect_warning(
    out <- table_categorical(
      df,
      select = x,
      levels_keep = c("nonexistent"),
      output = "data.frame"
    ),
    class = "spicy_no_selection"
  )
  expect_equal(nrow(out), 0L)
  # levels_keep includes "C", a declared level with 0 obs: it is shown
  # with a count of 0 (issue #12); partial matches keep their intersect
  # semantics with no warning
  expect_silent(
    out2 <- table_categorical(
      df,
      select = x,
      levels_keep = c("A", "C"),
      output = "data.frame"
    )
  )
  # The header row of `x`, then its two kept levels.
  expect_identical(out2$.row_role, c("factor_header", "level", "level"))
  expect_identical(out2$level[2:3], c("A", "C"))
  expect_identical(out2$n[2:3], c(1, 0))
  # Also test default output path (covers make_report_wide_oneway empty path)
  expect_warning(
    out3 <- table_categorical(
      df,
      select = x,
      levels_keep = c("nonexistent"),
      output = "default"
    ),
    class = "spicy_no_selection"
  )
  expect_s3_class(out3, "spicy_categorical_table")
})

test_that("table_categorical errors for missing tinytable package", {
  skip_on_cran()
  local_mocked_bindings(
    requireNamespace = function(pkg, ...) {
      if (pkg == "tinytable") {
        return(FALSE)
      }
      TRUE
    },
    .package = "base"
  )
  expect_error(
    table_categorical(sochealth, select = smoking, output = "tinytable"),
    "tinytable"
  )
})

test_that("table_categorical errors for missing gt package", {
  skip_on_cran()
  local_mocked_bindings(
    requireNamespace = function(pkg, ...) {
      if (pkg == "gt") {
        return(FALSE)
      }
      TRUE
    },
    .package = "base"
  )
  expect_error(
    table_categorical(sochealth, select = smoking, output = "gt"),
    "gt"
  )
})

test_that("table_categorical errors for missing flextable package", {
  skip_on_cran()
  local_mocked_bindings(
    requireNamespace = function(pkg, ...) {
      if (pkg == "flextable") {
        return(FALSE)
      }
      TRUE
    },
    .package = "base"
  )
  expect_error(
    table_categorical(sochealth, select = smoking, output = "flextable"),
    "flextable",
    class = "spicy_missing_pkg"
  )
})

test_that("table_categorical errors for missing openxlsx2 package", {
  skip_on_cran()
  local_mocked_bindings(
    requireNamespace = function(pkg, ...) {
      if (pkg == "openxlsx2") {
        return(FALSE)
      }
      TRUE
    },
    .package = "base"
  )
  expect_error(
    table_categorical(
      sochealth,
      select = smoking,
      output = "excel",
      excel_path = tempfile(fileext = ".xlsx")
    ),
    "openxlsx2"
  )
})

test_that("table_categorical errors for missing clipr package", {
  skip_on_cran()
  local_mocked_bindings(
    requireNamespace = function(pkg, ...) {
      if (pkg == "clipr") {
        return(FALSE)
      }
      TRUE
    },
    .package = "base"
  )
  expect_error(
    table_categorical(sochealth, select = smoking, output = "clipboard"),
    "clipr"
  )
})

test_that("table_categorical one-way word output errors for missing officer package", {
  skip_on_cran()
  skip("Cannot mock officer requireNamespace without recursion")
})

test_that("table_categorical word output errors when word_path is missing", {
  skip_on_cran()
  expect_error(
    table_categorical(sochealth, select = smoking, by = sex, output = "word"),
    "word_path"
  )
})

test_that("table_categorical excel output errors when excel_path is missing", {
  skip_on_cran()
  expect_error(
    table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      output = "excel"
    ),
    "excel_path"
  )
})

test_that("table_categorical grouped errors for missing tinytable", {
  skip_on_cran()
  local_mocked_bindings(
    requireNamespace = function(pkg, ...) {
      if (pkg == "tinytable") {
        return(FALSE)
      }
      TRUE
    },
    .package = "base"
  )
  expect_error(
    table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      output = "tinytable"
    ),
    "tinytable"
  )
})

test_that("table_categorical grouped errors for missing gt", {
  skip_on_cran()
  local_mocked_bindings(
    requireNamespace = function(pkg, ...) {
      if (pkg == "gt") {
        return(FALSE)
      }
      TRUE
    },
    .package = "base"
  )
  expect_error(
    table_categorical(sochealth, select = smoking, by = sex, output = "gt"),
    "gt"
  )
})

test_that("table_categorical grouped errors for missing flextable", {
  skip_on_cran()
  local_mocked_bindings(
    requireNamespace = function(pkg, ...) {
      if (pkg == "flextable") {
        return(FALSE)
      }
      TRUE
    },
    .package = "base"
  )
  expect_error(
    table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      output = "flextable"
    ),
    "flextable",
    class = "spicy_missing_pkg"
  )
})

test_that("table_categorical grouped errors for missing openxlsx2", {
  skip_on_cran()
  local_mocked_bindings(
    requireNamespace = function(pkg, ...) {
      if (pkg == "openxlsx2") {
        return(FALSE)
      }
      TRUE
    },
    .package = "base"
  )
  expect_error(
    table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      output = "excel",
      excel_path = tempfile(fileext = ".xlsx")
    ),
    "openxlsx2"
  )
})

test_that("table_categorical grouped errors for missing clipr", {
  skip_on_cran()
  local_mocked_bindings(
    requireNamespace = function(pkg, ...) {
      if (pkg == "clipr") {
        return(FALSE)
      }
      TRUE
    },
    .package = "base"
  )
  expect_error(
    table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      output = "clipboard"
    ),
    "clipr"
  )
})

test_that("table_categorical grouped word errors for missing officer", {
  skip_on_cran()
  skip("Cannot mock officer requireNamespace without recursion")
})

# ---- harmonization with table_continuous() / _lm() (Phase 2) -------------

test_that("align argument validates and is stored as attribute", {
  skip_on_cran()
  for (a in c("decimal", "center", "right")) {
    out <- table_categorical(sochealth, select = smoking, by = sex, align = a)
    expect_equal(attr(out, "align"), a)
  }
  expect_error(
    table_categorical(sochealth, select = smoking, by = sex, align = "bogus"),
    "`align` must be one of",
    class = "spicy_invalid_input"
  )
})

test_that("align defaults to 'decimal' on the printed object", {
  skip_on_cran()
  out <- table_categorical(sochealth, select = smoking, by = sex)
  expect_equal(attr(out, "align"), "decimal")
  out_ow <- table_categorical(sochealth, select = smoking)
  expect_equal(attr(out_ow, "align"), "decimal")
})

test_that("align = 'decimal' produces gt and tinytable outputs", {
  skip_on_cran()
  skip_if_not_installed("gt")
  skip_if_not_installed("tinytable")
  out_gt <- table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    output = "gt",
    align = "decimal"
  )
  expect_s3_class(out_gt, "gt_tbl")

  out_tt <- table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    output = "tinytable",
    align = "decimal"
  )
  expect_true(inherits(out_tt, "tinytable"))
})

test_that("align = 'center' / 'right' all render gt + tinytable", {
  skip_on_cran()
  skip_if_not_installed("gt")
  skip_if_not_installed("tinytable")
  for (a in c("center", "right")) {
    expect_s3_class(
      table_categorical(
        sochealth,
        select = smoking,
        by = sex,
        output = "gt",
        align = a
      ),
      "gt_tbl"
    )
    expect_true(inherits(
      table_categorical(
        sochealth,
        select = smoking,
        by = sex,
        output = "tinytable",
        align = a
      ),
      "tinytable"
    ))
  }
})

test_that("align = 'decimal' / 'center' / 'right' all render flextable", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  for (a in c("decimal", "center", "right")) {
    expect_s3_class(
      table_categorical(
        sochealth,
        select = smoking,
        by = sex,
        output = "flextable",
        align = a
      ),
      "flextable"
    )
    expect_s3_class(
      table_categorical(
        sochealth,
        select = smoking,
        output = "flextable",
        align = a
      ),
      "flextable"
    )
  }
})

test_that("align flows to word output (cross-tab + oneway)", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  for (a in c("decimal", "center")) {
    tmp <- tempfile(fileext = ".docx")
    on.exit(unlink(tmp), add = TRUE)
    res <- table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      output = "word",
      word_path = tmp,
      align = a
    )
    expect_equal(res, tmp)
    expect_true(file.exists(tmp))

    tmp2 <- tempfile(fileext = ".docx")
    on.exit(unlink(tmp2), add = TRUE)
    res2 <- table_categorical(
      sochealth,
      select = smoking,
      output = "word",
      word_path = tmp2,
      align = a
    )
    expect_equal(res2, tmp2)
    expect_true(file.exists(tmp2))
  }
})

test_that("align flows to excel output (cross-tab + oneway, all values)", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  for (a in c("decimal", "center", "right")) {
    tmp <- tempfile(fileext = ".xlsx")
    on.exit(unlink(tmp), add = TRUE)
    res <- table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      output = "excel",
      excel_path = tmp,
      align = a
    )
    expect_equal(res, tmp)
    expect_true(file.exists(tmp))
  }
})

test_that("align = 'decimal' pads numeric clipboard cells (oneway + cross-tab)", {
  skip_on_cran()
  skip_if_not_installed("clipr")
  captured <- new.env()
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(text, ...) {
      captured$text <- text
      invisible(text)
    },
    .package = "clipr"
  )

  # Oneway: the payload is the same text whatever `align` asks for.
  # Alignment is a fixed-width-rendering concern; a delimited payload
  # is parsed, and the U+2007 pad character is not whitespace to a
  # parser (a padded number would paste as text).
  table_categorical(
    sochealth,
    select = smoking,
    output = "clipboard",
    align = "decimal"
  )
  txt_dec <- captured$text
  table_categorical(
    sochealth,
    select = smoking,
    output = "clipboard",
    align = "center"
  )
  txt_center <- captured$text
  expect_identical(txt_dec, txt_center)
  expect_false(grepl("\u2007", txt_dec, fixed = TRUE))

  # Cross-tab: p / association cells travel as the plain strings the
  # console prints -- no Excel text formula (`="..."`), which is
  # meaningless in a text editor or a word processor, and no padding.
  table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    output = "clipboard",
    align = "decimal"
  )
  txt_ct_dec <- captured$text
  cells <- unlist(strsplit(txt_ct_dec, "[\t\n]"))
  expect_false(any(grepl("=\"", cells, fixed = TRUE)))
  expect_false(any(grepl("\u2007", cells, fixed = TRUE)))
  expect_true(".713" %in% cells)
  # Cells that carry nothing are empty, not runs of padding.
  expect_true(any(!nzchar(cells)))
})

test_that("clipboard payload carries the console title and notes", {
  skip_on_cran()
  skip_if_not_installed("clipr")
  captured <- new.env()
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(text, ...) {
      captured$text <- text
      invisible(text)
    },
    .package = "clipr"
  )

  d <- sochealth
  d$smoking[1:40] <- NA

  table_categorical(
    d,
    select = c(smoking, education),
    by = sex,
    drop_na = TRUE,
    output = "clipboard"
  )
  lines <- strsplit(captured$text, "\n", fixed = TRUE)[[1L]]
  cells <- strsplit(lines, "\t", fixed = TRUE)

  # Title on the first row, the note on the last one, one paragraph:
  # what left the table, the test, then which measure each row's effect
  # size is.
  expect_identical(cells[[1L]][1L], "Categorical table by sex")
  expect_match(
    lines[length(lines)],
    paste0(
      nb("^Note\\. N = 1200: Female \\(n = 620\\), Male \\(n = 580\\)\\. "),
      "Percentages are column percentages\\. ",
      "Missing values removed: 65 for smoking\\. ",
      "P-values: Pearson chi-squared test\\. ",
      "Phi: smoking\\. Cram\u00e9r's V: education\\."
    )
  )
  # Title / note rows are padded to the full grid, so every line of
  # the payload holds the same number of fields (trailing empty
  # fields make delimiter counting the honest measure here).
  n_delims <- vapply(
    gregexpr("\t", lines, fixed = TRUE),
    length,
    integer(1)
  )
  expect_length(unique(n_delims), 1L)

  # One-way tables name themselves too.
  table_categorical(sochealth, select = smoking, output = "clipboard")
  first_line <- strsplit(captured$text, "\n", fixed = TRUE)[[1L]][1L]
  expect_identical(
    strsplit(first_line, "\t", fixed = TRUE)[[1L]][1L],
    "Categorical table"
  )
})


# ---- broom S3 methods -----------------------------------------------------

test_that("as.data.frame() strips spicy classes and rendering attrs", {
  skip_on_cran()
  out <- table_categorical(sochealth, select = smoking, by = sex)
  df <- as.data.frame(out)
  expect_true(inherits(df, "data.frame"))
  expect_false("spicy_categorical_table" %in% class(df))
  expect_false("spicy_table" %in% class(df))
  expect_null(attr(df, "display_df"))
  expect_null(attr(df, "long_data"))
  expect_null(attr(df, "align"))
  # Only the note and the direction and base of the percentages ride along
  # (no `group_var` any more), and the frame is the `output = "data.frame"`
  # of the same call.
  expect_null(attr(df, "group_var"))
  expect_identical(
    setdiff(names(attributes(df)), c("names", "row.names", "class")),
    c("note", "percent", "percent_base")
  )
  expect_identical(
    df,
    table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      output = "data.frame"
    )
  )
})

test_that("as_tibble() returns a tbl_df", {
  skip_on_cran()
  skip_if_not_installed("tibble")
  out <- table_categorical(sochealth, select = smoking, by = sex)
  tb <- tibble::as_tibble(out)
  expect_s3_class(tb, "tbl_df")
})

test_that("tidy() returns long-format with broom-conventional columns (cross-tab)", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    select = c(smoking, physical_activity),
    by = sex
  )
  td <- broom::tidy(out)
  expect_identical(
    names(td),
    c(
      "variable",
      "label",
      "level",
      ".row_role",
      "group",
      ".group_role",
      "total",
      "n",
      "proportion"
    )
  )
  # The row of missing values has no share under the default base, the
  # observed values (`percent_base = "valid"`).
  expect_true(all(is.na(td$proportion[td$.row_role == "missing"])))
  shares <- td$proportion[td$.row_role != "missing"]
  expect_true(all(shares >= 0 & shares <= 1))
  # `variable` carries the column names, `label` the labels displayed:
  # the column names too by default.
  expect_equal(unique(td$variable), c("smoking", "physical_activity"))
  expect_equal(unique(td$label), c("smoking", "physical_activity"))
  # Real groups appear, and the "Total" margin too, flagged by `total`.
  expect_setequal(unique(td$group), c("Female", "Male", "Total"))
  expect_setequal(unique(td$group[!td$total]), c("Female", "Male"))
  expect_identical(unique(td$group[td$total]), "Total")
  # `.group_role` is the role of `group`: the margin is "total".
  expect_identical(td$.group_role, ifelse(td$total, "total", "group"))
})

test_that("tidy() returns an NA group column without by", {
  skip_on_cran()
  out <- table_categorical(sochealth, select = smoking)
  td <- broom::tidy(out)
  expect_identical(
    names(td),
    c(
      "variable",
      "label",
      "level",
      ".row_role",
      "group",
      ".group_role",
      "total",
      "n",
      "proportion"
    )
  )
  expect_true(all(is.na(td$group)))
  expect_true(all(is.na(td$.group_role)))
  expect_false(any(td$total))
  expect_identical(td$.row_role, c("level", "level", "missing"))
})

test_that("the long output, tidy() and glance() name the column and the label", {
  skip_on_cran()
  # `variable` is the column name whatever `labels` says, `label` the label
  # the rows display: code can tell which column a row comes from.
  build <- function(labels, by = TRUE, output = "default") {
    if (by) {
      table_categorical(
        sochealth,
        select = c(smoking, physical_activity),
        by = sex,
        labels = labels,
        output = output
      )
    } else {
      table_categorical(
        sochealth,
        select = c(smoking, physical_activity),
        labels = labels,
        output = output
      )
    }
  }
  for (by in c(TRUE, FALSE)) {
    for (lab in list(FALSE, TRUE)) {
      shown <- if (isTRUE(lab)) {
        c(
          attr(sochealth$smoking, "label"),
          attr(sochealth$physical_activity, "label")
        )
      } else {
        c("smoking", "physical_activity")
      }
      lg <- build(lab, by, "long")
      expect_identical(names(lg)[1:3], c("variable", "label", "level"))
      expect_identical(unique(lg$variable), c("smoking", "physical_activity"))
      expect_identical(unique(lg$label), shown)
      expect_false(".variable" %in% names(lg))
      tbl <- build(lab, by)
      td <- broom::tidy(tbl)
      expect_identical(unique(td$variable), c("smoking", "physical_activity"))
      expect_identical(unique(td$label), shown)
      gl <- broom::glance(tbl)
      expect_identical(gl$variable, c("smoking", "physical_activity"))
      expect_identical(gl$label, shown)
      expect_false(".variable" %in% names(attr(tbl, "long_data")))
    }
  }
})

test_that("glance() returns chi-squared test + association measure (cross-tab)", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    select = c(smoking, physical_activity),
    by = sex
  )
  gl <- broom::glance(out)
  expect_identical(
    names(gl),
    c(
      "variable",
      "label",
      "test_type",
      "statistic",
      "df",
      "p.value",
      "es_type",
      "es_value",
      "es_ci_lower",
      "es_ci_upper",
      "smd_type",
      "smd_value",
      "nobs",
      "nobs_valid",
      "weighted_nobs",
      "weighted_nobs_valid"
    )
  )
  expect_equal(nrow(gl), 2L)
  expect_true(all(gl$test_type == "chi_squared"))
  expect_true(all(is.finite(gl$statistic)))
  expect_true(all(gl$df >= 1L))
  expect_true(all(gl$p.value >= 0 & gl$p.value <= 1))
  # smoking and physical_activity are both binary, sex is binary -> 2x2
  # auto-rule picks Phi (see NEWS for 0.11.0). `es_type` is the key of
  # the measure, as in the long output.
  expect_true(all(gl$es_type == "phi"))
  # No SMD asked for: its columns are there, empty.
  expect_true(all(is.na(gl$smd_type) & is.na(gl$smd_value)))
})

test_that("glance() gives each variable the key of its own measure", {
  skip_on_cran()
  out <- table_categorical(sochealth, select = c(smoking, education), by = sex)
  gl <- broom::glance(out)
  long <- table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    output = "long"
  )
  expect_identical(gl$es_type, c("phi", "cramer_v"))
  expect_identical(
    gl$es_type,
    vapply(
      gl$variable,
      function(v) long$es_type[long$variable == v][[1L]],
      character(1),
      USE.NAMES = FALSE
    )
  )
  # The column header of a mixed table names no measure: "Effect size".
  expect_false(any(gl$es_type == "Effect size"))
})

test_that("glance() returns NA test/ES, populated nobs without by", {
  skip_on_cran()
  out <- table_categorical(sochealth, select = smoking)
  gl <- broom::glance(out)
  expect_equal(nrow(gl), 1L)
  expect_true(is.na(gl$test_type))
  expect_true(is.na(gl$statistic))
  expect_true(is.na(gl$p.value))
  # Default drop_na = FALSE (0.13.0): the tabulated sample includes the
  # displayed "(Missing)" level, so nobs is the full 1200; opting
  # into drop_na = TRUE recovers the observed-only 1175.
  expect_equal(gl$nobs, 1200L)
  out_cc <- table_categorical(sochealth, select = smoking, drop_na = TRUE)
  expect_equal(broom::glance(out_cc)$nobs, 1175L)
})

test_that("a row whose variable asked for no measure has no es_type", {
  skip_on_cran()
  # The only route to the NA arm: a mixed vector where one variable opts
  # out. Its rows still sit in the shared `es_value` column -- empty --
  # but they name no measure.
  out <- table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    labels = c(smoking = "Smoking", education = "Education"),
    assoc_measure = c(smoking = "none", education = "cramer_v"),
    output = "long"
  )
  expect_true(all(c("es_value", "es_type") %in% names(out)))
  expect_true(all(is.na(out$es_type[out$label == "Smoking"])))
  expect_true(all(is.na(out$es_value[out$variable == "smoking"])))
  expect_identical(
    unique(out$es_type[out$label == "Education"]),
    "cramer_v"
  )
  expect_false(any(is.na(out$es_value[out$variable == "education"])))
})

test_that("print() survives a typed view that outlived its display frame", {
  skip_on_cran()
  # The shape guard on `display_labels`, not merely `is.null(structured)`:
  # here the typed view is PRESENT while `display_df` is gone, so the
  # printer falls back to the raw wide frame -- which carries `Level`,
  # `Chi2` and `df` the typed view does not. Handing that frame the typed
  # labels aborts in spicy_print_table(); reverting the guard to
  # `is.null(s)` alone fails this test.
  out <- table_categorical(sochealth, select = smoking, by = education)
  degraded <- out
  attr(degraded, "display_df") <- NULL
  expect_no_error(txt <- capture.output(print(degraded)))
  expect_true(any(grepl("Chi2", txt, fixed = TRUE)))
})

test_that("an empty display cell does not break the width decision", {
  skip_on_cran()
  # The width decision measures printed width, so a missing cell is two
  # columns wide, not an NA that turns `if (width > console)` into an
  # error.
  out <- table_categorical(
    sochealth,
    select = smoking,
    by = education,
    align = "right"
  )
  dd <- attr(out, "display_df")
  dd[[2L]][1L] <- NA_character_
  attr(out, "display_df") <- dd
  expect_no_error(capture.output(print(out)))
})

test_that("glance() names the measure column from the typed view", {
  skip_on_cran()
  out <- table_categorical(sochealth, select = smoking, by = education)
  expect_identical(broom::glance(out)$es_type, "cramer_v")
  expect_equal(
    broom::glance(out)$es_value,
    out[["V"]][!is.na(out[["V"]])][[1L]]
  )
  # Stripped of its typed view, the exclusion rule answers the same.
  bare <- out
  attr(bare, "structured") <- NULL
  expect_identical(broom::glance(bare)$es_type, "cramer_v")
  expect_equal(broom::glance(bare)$es_value, broom::glance(out)$es_value)
  # A table with no measure has no assoc column to find on either route.
  none <- table_categorical(
    sochealth,
    select = smoking,
    by = education,
    assoc_measure = "none"
  )
  expect_true(is.na(broom::glance(none)$es_type))
})

test_that("glance() picks up assoc CIs when assoc_ci = TRUE", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    assoc_ci = TRUE
  )
  gl <- broom::glance(out)
  expect_true(is.finite(gl$es_ci_lower))
  expect_true(is.finite(gl$es_ci_upper))
  expect_true(gl$es_ci_lower <= gl$es_value)
  expect_true(gl$es_ci_upper >= gl$es_value)
})

test_that("glance() reports no interval when assoc_ci = FALSE", {
  skip_on_cran()
  # The attached long data carries the bounds whatever `assoc_ci` says,
  # and glance() used to publish them for a table that showed none.
  skip_if_not_installed("broom")
  off <- broom::glance(table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    assoc_ci = FALSE
  ))
  on <- broom::glance(table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    assoc_ci = TRUE
  ))
  expect_true(is.finite(off$es_value))
  expect_true(is.na(off$es_ci_lower))
  expect_true(is.na(off$es_ci_upper))
  expect_true(is.finite(on$es_ci_lower))
  expect_true(is.finite(on$es_ci_upper))
  expect_identical(off$es_value, on$es_value)
})

# ---- audit fixes (nobs / Total margin / p_digits threshold) --------------

test_that("glance() nobs excludes the synthetic 'Total' group", {
  skip_on_cran()
  # smoking x sex with include_total = TRUE (default) should not
  # double-count: the underlying analytic sample is the count of
  # observations with non-NA smoking (1175 in sochealth), NOT
  # 2 * 1175 (which is what summing across Female + Male + Total
  # would give).
  out <- table_categorical(sochealth, select = smoking, by = sex)
  gl <- broom::glance(out)
  # Displayed sample under the drop_na = FALSE default: 1200 (incl. the
  # "(Missing)" level) -- and NOT 2 * 1200, which is what summing across
  # Female + Male + Total would give.
  expect_equal(gl$nobs, nrow(sochealth))
  out_cc <- table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    drop_na = TRUE
  )
  expect_equal(broom::glance(out_cc)$nobs, sum(!is.na(sochealth$smoking)))

  # Triple group setting with iris: 150 observations, three Species
  # plus a Total marginal -> nobs must remain 150, not 4 * 50.
  iris2 <- iris
  iris2$pet_size <- factor(iris2$Petal.Length > 4, labels = c("small", "large"))
  out_iris <- table_categorical(iris2, select = pet_size, by = Species)
  gl_iris <- broom::glance(out_iris)
  expect_equal(gl_iris$nobs, 150L)
})

test_that("glance() nobs stays correct when include_total = FALSE", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    include_total = FALSE
  )
  gl <- broom::glance(out)
  expect_equal(gl$nobs, nrow(sochealth))
  out_cc <- table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    include_total = FALSE,
    drop_na = TRUE
  )
  expect_equal(broom::glance(out_cc)$nobs, sum(!is.na(sochealth$smoking)))
})

test_that("tidy() keeps the synthetic 'Total' group, flagged by `total`", {
  skip_on_cran()
  out <- table_categorical(sochealth, select = smoking, by = sex)
  td <- broom::tidy(out)
  expect_true("Total" %in% td$group)
  expect_identical(td$total, td$group == "Total")
  expect_setequal(unique(td$group[!td$total]), c("Female", "Male"))
  # The margin rows are the sums of the group rows, level by level.
  real <- td[!td$total, ]
  expect_equal(
    td$n[td$total],
    as.vector(tapply(real$n, factor(real$level, unique(real$level)), sum))
  )
})

test_that("tidy() respects include_total = FALSE without spurious Total rows", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    include_total = FALSE
  )
  td <- broom::tidy(out)
  # Positive control: "Total" IS a group of the long view when the
  # margin is kept, so this negative cannot go quiet the day the margin
  # label is renamed.
  expect_true(
    "Total" %in%
      table_categorical(
        sochealth,
        select = smoking,
        by = sex,
        output = "long"
      )$group
  )
  expect_false("Total" %in% td$group)
  expect_false(any(td$total))
  expect_setequal(unique(td$group), c("Female", "Male"))
})

test_that("p_digits drives the small-p threshold in table_categorical()", {
  skip_on_cran()
  # With a strong association, the chi-squared p-value falls well
  # below 1e-4. p_digits = 4 -> the rendered p column should show
  # `<.0001`, not `<.001` (which would be the legacy hardcoded
  # threshold). Use the wide raw `data.frame` output and inspect the
  # rendered display via the same code path the printed and gt
  # outputs use.
  out_default <- table_categorical(
    sochealth,
    select = smoking,
    by = education
  )
  out_p4 <- table_categorical(
    sochealth,
    select = smoking,
    by = education,
    p_digits = 4
  )
  # Both objects expose `display_df` as an attribute; the `p` column
  # is rendered in the report-wide form.
  disp_default <- attr(out_default, "display_df")
  disp_p4 <- attr(out_p4, "display_df")
  p_default <- disp_default[["p"]][nzchar(disp_default[["p"]])]
  p_p4 <- disp_p4[["p"]][nzchar(disp_p4[["p"]])]
  # Default: any small p prints as `<.001`
  expect_true(any(grepl("^<\\.001$", p_default)))
  # p_digits = 4: same small p prints as `<.0001`
  expect_true(any(grepl("^<\\.0001$", p_p4)))
})

test_that("p_digits = 4 respects decimal_mark = ','", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    select = smoking,
    by = education,
    p_digits = 4,
    decimal_mark = ","
  )
  disp <- attr(out, "display_df")
  p_col <- disp[["p"]][nzchar(disp[["p"]])]
  expect_true(any(grepl("^<0,0001$", p_col)))
})

test_that("table_categorical does not over-truncate p in (10^-p_digits, 0.001)", {
  skip_on_cran()
  # Regression: parse_stats() previously hardcoded `p_op = "<"` for any
  # p < 0.001, which caused fmt_p() to render "<.0001" for a true p
  # like 0.000108 even though that value is *greater* than the
  # p_digits = 4 threshold. The correct rendering is the rounded
  # numeric form (".0001"), reserving "<.0001" for p < 1e-4.
  set.seed(1)
  n <- 60
  df <- tibble::tibble(
    x = factor(c(rep("A", n), rep("B", n))),
    y = factor(c(rep("yes", 50), rep("no", 10), rep("yes", 30), rep("no", 30)))
  )
  ct <- cross_tab(df, x, y)
  p <- attr(ct, "p_value")
  expect_true(p > 1e-4 && p < 1e-3) # sanity: p sits in the bug zone
  out <- table_categorical(df, select = y, by = x, p_digits = 4)
  disp <- attr(out, "display_df")
  p_col <- disp[["p"]][nzchar(disp[["p"]])]
  # The rendered p must NOT be "<.0001" -- the true p > 1e-4.
  expect_false(any(grepl("^<\\.0001$", p_col)))
  # It should be the four-decimal rounded form, e.g. ".0001".
  expect_true(any(grepl("^\\.0001$", p_col)))
})

# ---- labels: column names by default, the attribute on request ------------

test_that("labels rejects the legacy positional character vector", {
  skip_on_cran()
  err <- tryCatch(
    table_categorical(
      sochealth,
      select = c(smoking, physical_activity),
      labels = c("Current smoker", "Physical activity"),
      output = "long"
    ),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(
    paste(conditionMessage(err), collapse = "\n"),
    "a named character vector"
  )
})

test_that("labels rejects partially named vectors", {
  skip_on_cran()
  expect_error(
    table_categorical(
      sochealth,
      select = c(smoking, physical_activity),
      labels = c(smoking = "Current smoker", "Physical activity"),
      output = "long"
    ),
    class = "spicy_invalid_input"
  )
})

test_that("labels: names by default, the label attribute under TRUE", {
  df <- data.frame(
    smk = structure(
      c("No", "Yes", "No", "Yes"),
      label = "Current smoker"
    ),
    act = c("Low", "High", "Low", "High"),
    na_lab = structure(c("a", "b", "a", "b"), label = NA_character_),
    empty = structure(c("u", "v", "u", "v"), label = ""),
    stringsAsFactors = FALSE
  )
  rows <- function(...) {
    out <- table_categorical(
      df,
      select = c(smk, act, na_lab, empty),
      output = "long",
      ...
    )
    # `variable` keeps the column names whatever `labels` says.
    expect_identical(unique(out$variable), c("smk", "act", "na_lab", "empty"))
    unique(out$label)
  }
  expect_identical(rows(), c("smk", "act", "na_lab", "empty"))
  # No attribute, an NA one and an empty one fall back to the name.
  expect_identical(
    rows(labels = TRUE),
    c("Current smoker", "act", "na_lab", "empty")
  )
  # A named vector sets the columns it names; the others follow the
  # option (names when unset); a name matching no column warns and is
  # left out.
  expect_warning(
    expect_identical(
      rows(labels = c(smk = "Override", bogus = "X")),
      c("Override", "act", "na_lab", "empty")
    ),
    class = "spicy_unknown_name"
  )
  withr::local_options(spicy.var_labels = TRUE)
  expect_identical(rows(), c("Current smoker", "act", "na_lab", "empty"))
  expect_identical(
    rows(labels = c(act = "Activity")),
    c("Current smoker", "Activity", "na_lab", "empty")
  )
  expect_identical(rows(labels = FALSE), c("smk", "act", "na_lab", "empty"))
})

test_that("labels refuses every other form with one classed error", {
  skip_on_cran()
  bad <- list(NULL, NA, c(TRUE, FALSE), 123, list(smoking = "Smoker"), mean)
  for (b in bad) {
    expect_error(
      table_categorical(sochealth, select = smoking, labels = b),
      class = "spicy_invalid_input"
    )
  }
  withr::local_options(spicy.var_labels = "yes")
  err <- expect_error(
    table_categorical(sochealth, select = smoking),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "spicy.var_labels", fixed = TRUE)
  expect_error(
    table_categorical(sochealth, select = smoking, labels = c(smoking = "S")),
    class = "spicy_invalid_input"
  )
  # TRUE and FALSE typed in the call win over the option.
  out <- table_categorical(
    sochealth,
    select = smoking,
    labels = TRUE,
    output = "long"
  )
  expect_identical(unique(out$label), "Current smoker")
  expect_identical(unique(out$variable), "smoking")
})

test_that("labels accepts a named character vector keyed by column name", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    select = c(smoking, physical_activity),
    labels = c(
      smoking = "Current smoker",
      physical_activity = "Physical activity"
    ),
    output = "long"
  )
  expect_setequal(
    unique(out$label),
    c("Current smoker", "Physical activity")
  )
})

test_that("named labels relabel a subset; the others keep their names", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    select = c(smoking, physical_activity),
    labels = c(smoking = "CS only"),
    output = "long"
  )
  expect_setequal(unique(out$label), c("CS only", "physical_activity"))
})

test_that("named labels with unknown names warn and are left out", {
  skip_on_cran()
  expect_warning(
    out <- table_categorical(
      sochealth,
      select = smoking,
      labels = c(bogus = "X"),
      output = "long"
    ),
    class = "spicy_unknown_name"
  )
  expect_identical(unique(out$label), "smoking")
})

test_that("non-character labels rejected at boundary", {
  skip_on_cran()
  expect_error(
    table_categorical(sochealth, select = smoking, labels = 123),
    class = "spicy_invalid_input"
  )
})

test_that("the by title and the missing-values notes follow labels", {
  skip_on_cran()
  d <- sochealth
  d$sex_na <- d$sex
  d$sex_na[1:40] <- NA
  build <- function(...) {
    table_categorical(d, select = smoking, by = sex_na, drop_na = TRUE, ...)
  }
  check <- function(out, by, row) {
    expect_identical(attr(out, "group_label"), by)
    expect_match(
      attr(out, "note"),
      sprintf(
        ". Missing values removed: 25 for %s, 40 for %s.",
        row,
        by
      ),
      fixed = TRUE
    )
  }
  check(build(), "sex_na", "smoking")
  check(build(labels = TRUE), "Sex", "Current smoker")
  check(
    build(labels = c(sex_na = "Gender", smoking = "Smoker")),
    "Gender",
    "Smoker"
  )
  withr::local_options(spicy.var_labels = TRUE)
  check(build(labels = c(smoking = "Smoker")), "Sex", "Smoker")
  check(build(labels = FALSE), "sex_na", "smoking")
})

test_that("var_labels() renames on the attribute base, whatever the option", {
  skip_on_cran()
  build <- function() {
    table_categorical(
      sochealth,
      select = c(smoking, physical_activity),
      by = sex,
      labels = var_labels(smoking = "Fumeur")
    )
  }
  check <- function(out) {
    expect_identical(attr(out, "group_label"), "Sex")
    expect_identical(
      unique(as.data.frame(out)$label),
      c("Fumeur", "Regular physical activity")
    )
  }
  check(build())
  withr::local_options(spicy.var_labels = FALSE)
  check(build())
})

test_that("two variables showing one label keep a block each", {
  skip_on_cran()
  # Rows are keyed by column name: the factor of labels failed with
  # "factor level [2] is duplicated", in every output.
  build <- function(...) {
    table_categorical(
      sochealth,
      select = c(smoking, physical_activity),
      ...
    )
  }
  same <- c(smoking = "Same", physical_activity = "Same")
  ref <- build(by = sex, output = "long")
  lg <- build(by = sex, labels = same, output = "long")
  expect_identical(lg$label, rep("Same", nrow(ref)))
  expect_identical(lg$variable, ref$variable)
  expect_identical(lg$level, ref$level)
  expect_identical(lg$n, ref$n)
  expect_identical(lg$p.value, ref$p.value)
  df <- build(by = sex, labels = same, output = "data.frame")
  expect_identical(df$label, rep("Same", 7L))
  expect_identical(
    df$variable,
    rep(c("smoking", "physical_activity"), c(4L, 3L))
  )
  expect_identical(
    df$level,
    c(NA, "No", "Yes", "(Missing)", NA, "No", "Yes")
  )
  one <- build(labels = same, output = "long")
  expect_identical(one$n, build(output = "long")$n)
  # A label equal to another selected column's name.
  expect_identical(
    build(labels = c(smoking = "physical_activity"), output = "long")$n,
    build(output = "long")$n
  )
  adj <- build(by = sex, labels = same, p_adjust = "holm", output = "long")
  expect_match(attr(adj, "note"), "Adjusted for 2 tests", fixed = TRUE)
  # A column named twice is tabulated once.
  expect_identical(
    table_categorical(sochealth, select = c("smoking", "smoking"))$n,
    table_categorical(sochealth, select = "smoking")$n
  )

  tbl <- build(by = sex, labels = same)
  expect_identical(
    attr(tbl, "display_df")$Variable,
    c("Same", "  No", "  Yes", "  (Missing)", "Same", "  No", "  Yes")
  )
  body <- as_structured(tbl)$body
  expect_identical(
    body$.variable[body$.row_role == "factor_header"],
    c("smoking", "physical_activity")
  )
  msg <- conditionMessage(expect_error(
    inline(tbl, "Same", "Yes"),
    class = "spicy_invalid_input"
  ))
  expect_match(
    msg,
    "\"smoking\": the variable shown as \"Same\".",
    fixed = TRUE
  )
  expect_match(
    msg,
    "\"physical_activity\": the variable shown as \"Same\".",
    fixed = TRUE
  )
  plain <- build(by = sex)
  expect_identical(
    inline(tbl, smoking, "Yes", model = "Female"),
    inline(plain, smoking, "Yes", model = "Female")
  )
  expect_identical(
    inline(tbl, physical_activity, "Yes", model = "Female"),
    inline(plain, physical_activity, "Yes", model = "Female")
  )
  expect_identical(
    inline(tbl, physical_activity, column = "p"),
    inline(plain, physical_activity, column = "p")
  )

  skip_if_not_installed("flextable", "0.9.10")
  ft <- build(by = sex, labels = same, output = "flextable")
  expect_identical(sum(ft$body$dataset[[1L]] == "Same"), 2L)
})

test_that("glance() gives each variable a row, whatever the labels", {
  skip_on_cran()
  skip_if_not_installed("broom")
  build <- function(...) {
    table_categorical(
      sochealth,
      select = c(smoking, physical_activity),
      by = sex,
      ...
    )
  }
  plain <- build()
  gp <- broom::glance(plain)
  long <- attr(plain, "long_data")
  expect_identical(gp$variable, c("smoking", "physical_activity"))
  expect_identical(
    gp$p.value,
    long$p[match(gp$variable, long$variable)]
  )
  # One label shown by two variables: a row each, in the order of
  # `select`. The rows were merged, with the first p-value and the sum of
  # both counts.
  gs <- broom::glance(build(
    labels = c(smoking = "Same", physical_activity = "Same")
  ))
  expect_identical(gs$label, c("Same", "Same"))
  expect_identical(gs$variable, gp$variable)
  expect_identical(gs$p.value, gp$p.value)
  expect_identical(gs$nobs, gp$nobs)
  expect_false(anyNA(gs$nobs))
})

test_that("glance() follows the order of select, as the table and tidy() do", {
  skip_on_cran()
  skip_if_not_installed("broom")
  # Alphabetical by label, glance() used to list physical_activity first
  # and education before both.
  tbl <- table_categorical(
    sochealth,
    select = c(smoking, physical_activity, education),
    by = sex,
    labels = c(smoking = "Zz smoking", education = "Aa education")
  )
  gl <- broom::glance(tbl)
  expect_identical(gl$variable, c("smoking", "physical_activity", "education"))
  expect_identical(
    gl$label,
    c("Zz smoking", "physical_activity", "Aa education")
  )
  expect_identical(unique(broom::tidy(tbl)$variable), gl$variable)
  body <- as_structured(tbl)$body
  expect_identical(
    body$.variable[body$.row_role == "factor_header"],
    gl$variable
  )
  # Without `by`, the same order.
  one <- broom::glance(table_categorical(
    sochealth,
    select = c(smoking, physical_activity, education)
  ))
  expect_identical(one$variable, c("smoking", "physical_activity", "education"))
})

# ---- select: optional, defaults to eligible categorical columns -----------

test_that("select-less call tabulates every eligible categorical column", {
  skip_on_cran()
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B")),
    fct = factor(c("x", "y", "x", "y")),
    chr = c("u", "v", "u", "v"),
    lgl = c(TRUE, FALSE, TRUE, FALSE),
    num = c(1.5, 2.5, 3.5, 4.5),
    stringsAsFactors = FALSE
  )
  out <- table_categorical(df, output = "long")
  # factor / character / logical columns are in; numeric is out.
  expect_setequal(unique(out$variable), c("grp", "fct", "chr", "lgl"))

  # With `by`, the grouping column is excluded from the rows.
  out_by <- table_categorical(df, by = grp, output = "long")
  expect_setequal(unique(out_by$variable), c("fct", "chr", "lgl"))
})

test_that("select-less call keeps labelled (haven-style) columns", {
  skip_on_cran()
  df <- data.frame(x = 1:4)
  df$lab <- labelled::labelled(
    c(1, 2, 1, 2),
    labels = c(Low = 1, High = 2)
  )
  out <- table_categorical(df, output = "long")
  expect_identical(unique(out$variable), "lab")
})

test_that("select-less call with no eligible column is an error", {
  skip_on_cran()
  df <- data.frame(a = 1:4, b = rnorm(4))
  err <- expect_error(table_categorical(df), class = "spicy_invalid_input")
  expect_match(conditionMessage(err), "categorical column", fixed = TRUE)
})

test_that("explicit select is taken verbatim, numeric columns included", {
  skip_on_cran()
  df <- data.frame(num = c(1, 2, 1, 2))
  out <- table_categorical(df, select = num, output = "long")
  expect_setequal(unique(out$level), c("1", "2"))
})


# ---- drop_na default flip + disclosure (0.13.0, EpiRHandbook batch) -------

test_that("default drop_na = FALSE shows the (Missing) level", {
  skip_on_cran()
  out <- table_categorical(sochealth, select = income_group)
  df <- as.data.frame(attr(out, "display_df"))
  expect_true(any(grepl("(Missing)", df$Variable, fixed = TRUE)))
  # No removal to disclose under the default: the note gives the sample
  # size alone.
  expect_identical(attr(out, "note"), nb("Note. N = 1200."))
})

test_that("drop_na = TRUE discloses removals in the note", {
  skip_on_cran()
  out <- table_categorical(
    sochealth,
    select = c(income_group, smoking),
    labels = TRUE,
    drop_na = TRUE
  )
  note <- attr(out, "note")
  # Each variable is named by its row label (here its `label` attribute).
  expect_identical(
    note,
    paste(
      nb("Note. N = 1200. Missing values removed:"),
      "18 for Household income group, 25 for Current smoker."
    )
  )
  # The whole note is `note`: the part it was assembled from is no
  # attribute of its own any more.
  expect_null(attr(out, "missing_note"))
  printed <- paste(
    capture.output(print(out)),
    collapse = "
"
  )
  expect_match(
    printed,
    "Missing values removed: 18 for Household income group",
    fixed = TRUE
  )
  relabelled <- table_categorical(
    sochealth,
    select = smoking,
    labels = c(smoking = "Smoker"),
    drop_na = TRUE
  )
  expect_identical(
    attr(relabelled, "note"),
    nb("Note. N = 1200. Missing values removed: 25 for Smoker.")
  )
})

test_that("the by title names the grouping variable by its label", {
  skip_on_cran()
  title_has <- function(out, text) {
    any(grepl(text, capture.output(print(out)), fixed = TRUE))
  }
  out <- table_categorical(sochealth, select = smoking, by = sex)
  expect_true(title_has(out, "Categorical table by sex"))
  out <- table_categorical(sochealth, select = smoking, by = sex, labels = TRUE)
  expect_true(title_has(out, "Categorical table by Sex"))
  d <- sochealth
  attr(d$sex, "label") <- NULL
  plain <- table_categorical(d, select = smoking, by = sex, labels = TRUE)
  expect_true(title_has(plain, "Categorical table by sex"))
})

test_that("drop_na = TRUE with by-NAs discloses both removals", {
  skip_on_cran()
  d <- sochealth
  d$sex_na <- d$sex
  d$sex_na[1:40] <- NA
  out <- table_categorical(d, select = smoking, by = sex_na, drop_na = TRUE)
  expect_match(
    attr(out, "note"),
    ". Missing values removed: 25 for smoking, 40 for sex_na.",
    fixed = TRUE
  )
  expect_null(attr(out, "missing_note"))
})

test_that("association stats ignore the (Missing) display level", {
  skip_on_cran()
  # Show the missing, test the observed (gtsummary / SPSS convention):
  # the chi-square / Phi / p must be IDENTICAL whether the missing are
  # displayed (default) or dropped (drop_na = TRUE).
  d <- sochealth
  d$sex_na <- d$sex
  d$sex_na[1:40] <- NA
  gl_show <- broom::glance(
    table_categorical(d, select = smoking, by = sex_na)
  )
  gl_drop <- broom::glance(
    table_categorical(d, select = smoking, by = sex_na, drop_na = TRUE)
  )
  expect_equal(gl_show$statistic, gl_drop$statistic, tolerance = 1e-12)
  expect_equal(gl_show$p.value, gl_drop$p.value, tolerance = 1e-12)
  expect_false(anyNA(gl_show$es_value))
  expect_equal(gl_show$es_value, gl_drop$es_value, tolerance = 1e-12)
  # And the displayed table nevertheless carries the (Missing) column.
  df <- as.data.frame(table_categorical(d, select = smoking, by = sex_na))
  expect_true(any(grepl("(Missing)", names(df), fixed = TRUE)))
})


test_that("drop_na = TRUE disclosure note names the dropped counts", {
  skip_on_cran()
  # The published contract (NEWS 0.13 dev): opting back into silent-drop
  # is DISCLOSED -- a reader can always see what left the table.
  df <- data.frame(
    v1 = factor(c("a", "b", NA, "a", NA)),
    grp = factor(c("A", "B", "A", NA, "B"))
  )
  out <- table_categorical(df, select = v1, drop_na = TRUE, output = "default")
  expect_identical(
    attr(out, "note"),
    nb("Note. N = 5. Missing values removed: 2 for v1.")
  )
  printed <- paste(capture.output(print(out)), collapse = "\n")
  expect_match(printed, "Missing values removed: 2 for v1.", fixed = TRUE)

  out_by <- table_categorical(
    df,
    select = v1,
    by = grp,
    drop_na = TRUE,
    output = "default"
  )
  note <- attr(out_by, "note")
  expect_match(
    note,
    "Missing values removed: 2 for v1, 1 for grp.",
    fixed = TRUE
  )

  # Nothing dropped -> no removal sentence, the sample size alone.
  df_full <- data.frame(v1 = factor(c("a", "b", "a")))
  out_full <- table_categorical(
    df_full,
    select = v1,
    drop_na = TRUE,
    output = "default"
  )
  expect_identical(attr(out_full, "note"), nb("Note. N = 3."))
})

test_that("the note opens with \"Note.\" once, drop_na disclosure first or not", {
  skip_on_cran()
  by_sex <- function(...) {
    table_categorical(
      sochealth,
      select = c(smoking, education),
      by = sex,
      ...
    )
  }
  # drop_na = TRUE: the prefix opens the note once, never between its
  # parts (issue #11). The note is one paragraph: the sample size and the
  # direction of the percentages, the missing data, the test, then the
  # measures.
  tbl <- by_sex(drop_na = TRUE)
  printed <- utils::capture.output(print(tbl))
  expect_identical(sum(grepl("Note.", printed, fixed = TRUE)), 1L)
  whole <- nb(paste(
    "Note. N = 1200: Female (n = 620), Male (n = 580).",
    "Percentages are column percentages.",
    "Missing values removed: 25 for smoking.",
    "P-values: Pearson chi-squared test.",
    "Phi: smoking. Cram\u00e9r's V: education."
  ))
  expect_identical(printed[grepl("Note.", printed, fixed = TRUE)], whole)
  expect_identical(attr(tbl, "note"), whole)
  # The part attributes go without the prefix; the assembled note is what
  # every engine carries.
  expect_false(grepl("Note.", attr(tbl, "assoc_note"), fixed = TRUE))
  skip_if_not_installed("gt")
  expect_identical(
    attr(by_sex(drop_na = TRUE, output = "gt"), "spicy_note"),
    whole
  )
  # Without drop_na, the statistics follow the direction of the
  # percentages.
  printed <- utils::capture.output(print(by_sex()))
  expect_true(
    paste(
      nb("Note. N = 1200: Female (n = 620), Male (n = 580)."),
      "Percentages are column percentages.",
      "P-values: Pearson chi-squared test. Phi: smoking. Cram\u00e9r's V: education."
    ) %in%
      printed
  )
  # One-way, drop_na alone: the sample size, then the removal.
  printed <- utils::capture.output(print(
    table_categorical(sochealth, select = smoking, drop_na = TRUE)
  ))
  expect_identical(sum(grepl("Note.", printed, fixed = TRUE)), 1L)
  expect_true(
    nb("Note. N = 1200. Missing values removed: 25 for smoking.") %in% printed
  )
  expect_true(
    nb("Note. N = 1200.") %in%
      utils::capture.output(print(table_categorical(
        sochealth,
        select = smoking
      )))
  )
  withr::local_options(spicy.language = "fr")
  printed <- utils::capture.output(print(by_sex(drop_na = TRUE)))
  expect_identical(sum(grepl("Note.", printed, fixed = TRUE)), 1L)
  expect_true(any(startsWith(
    printed,
    paste0(
      nb("Note. N = 1200\u00a0: Female (n = 620), Male (n = 580). "),
      "Pourcentages en colonne. ",
      "Valeurs manquantes retir\u00e9es\u00a0: 25 pour smoking. "
    )
  )))
})

# ---- no data in a group: not a missing answer -------------------------------

# `physical_activity` is not asked in the Tertiary group: every value is
# missing there. `extra_na` adds missing answers in the other groups.
.nd_data <- function(extra_na = 0L) {
  d <- as.data.frame(sochealth)
  d$physical_activity[d$education == "Tertiary"] <- NA
  if (extra_na > 0L) {
    asked <- which(d$education != "Tertiary")
    d$physical_activity[asked[seq_len(extra_na)]] <- NA
  }
  d
}

test_that("a group with no data shows the undefined mark, NA in the machine outputs", {
  skip_on_cran()
  d <- .nd_data()
  mark <- spicy:::spicy_str("cell_undefined")
  tbl <- table_categorical(d, c(smoking, physical_activity), by = education)
  disp <- attr(tbl, "display_df")
  rows <- disp$Variable %in% c("  No", "  Yes") & seq_len(nrow(disp)) > 4L
  expect_identical(unique(disp[["Tertiary n"]][rows]), mark)
  expect_identical(unique(disp[["Tertiary %"]][rows]), mark)
  # Not a missing answer: no `(Missing)` row, the margin over the groups
  # that have data.
  long <- table_categorical(
    d,
    physical_activity,
    by = education,
    output = "long"
  )
  expect_false("(Missing)" %in% long$level)
  tert <- long$group == "Tertiary"
  expect_true(all(is.na(long$n[tert]) & is.na(long$pct[tert])))
  asked <- d[d$education != "Tertiary", ]
  expect_equal(
    long$n[long$group == "Total"],
    as.numeric(table(asked$physical_activity))
  )
  expect_equal(sum(long$pct[long$group == "Total"]), 100)
  tidy_t <- broom::tidy(tbl)
  expect_true(all(is.na(tidy_t$n[
    tidy_t$variable == "physical_activity" & tidy_t$group == "Tertiary"
  ])))
  expect_identical(
    broom::glance(tbl)$nobs[[2L]],
    sum(!is.na(asked$physical_activity))
  )
  # The typed view: NA in the body, undefined, with the mark.
  s <- as_structured(tbl)
  hit <- s$body$.variable == "physical_activity" & s$body$.row_role == "level"
  expect_true(all(is.na(s$body[["Tertiary n"]][hit])))
  expect_true(all(s$cell_status[["Tertiary n"]][hit] == "undefined"))
  expect_true(all(s$col_meta[["Tertiary %"]]$display_cells[hit] == mark))
  expect_true(all(is.na(as.data.frame(tbl)[["Tertiary n"]][hit])))
})

test_that("a group with no data leaves the comparison of the other groups", {
  skip_on_cran()
  d <- .nd_data()
  gl <- broom::glance(table_categorical(d, physical_activity, by = education))
  asked <- d[d$education != "Tertiary", ]
  ref <- suppressWarnings(stats::chisq.test(
    table(asked$physical_activity, droplevels(asked$education)),
    correct = FALSE
  ))
  expect_equal(gl$statistic, unname(ref$statistic), tolerance = 1e-10)
  expect_equal(gl$p.value, ref$p.value, tolerance = 1e-10)
  expect_identical(gl$df, 1L)
})

test_that("the missing answers of a variable leave out its groups with no data", {
  skip_on_cran()
  d <- .nd_data(extra_na = 7L)
  out <- table_categorical(
    d,
    c(smoking, physical_activity),
    by = education,
    drop_na = TRUE
  )
  expect_match(
    attr(out, "note"),
    paste(
      "Percentages are column percentages.",
      "Missing values removed: 25 for smoking, 7 for physical_activity.",
      "No data for physical_activity in Tertiary."
    ),
    fixed = TRUE
  )
  # Under drop_na = FALSE, the `(Missing)` row counts the missing answers,
  # and the group with no data shows the mark there too.
  long <- table_categorical(
    d,
    physical_activity,
    by = education,
    output = "long"
  )
  miss <- long[long$level == "(Missing)", ]
  expect_true(is.na(miss$n[miss$group == "Tertiary"]))
  expect_identical(miss$n[miss$group == "Total"], 7)
})

test_that("a variable with no data keeps its levels when `by` has missing values", {
  skip_on_cran()
  mark <- spicy:::spicy_str("cell_undefined")
  d <- data.frame(
    z = factor(rep(NA, 10), levels = c("u", "v")),
    g = factor(rep(c("G1", "G2"), each = 5)),
    w = rep(c(1, 2), 5)
  )
  d$g_na <- d$g
  d$g_na[c(5L, 10L)] <- NA
  for (rescale in c(FALSE, TRUE)) {
    ref <- attr(
      table_categorical(d, z, by = g, weights = w, rescale = rescale),
      "display_df"
    )
    out <- attr(
      table_categorical(d, z, by = g_na, weights = w, rescale = rescale),
      "display_df"
    )
    # The table of the same call without missing values in `by`, and the
    # mark in the column of those missing values.
    expect_identical(out[names(ref)], ref)
    expect_identical(
      c(out[["(Missing) n"]][-1L], out[["(Missing) %"]][-1L]),
      rep(mark, 4L)
    )
  }
  # Data in one group: the table is unchanged.
  d$z[1:2] <- "u"
  out <- attr(
    table_categorical(d, z, by = g_na, weights = w, rescale = TRUE),
    "display_df"
  )
  expect_identical(
    out,
    data.frame(
      Variable = c("z", "  u", "  (Missing)"),
      `G1 n` = c("", "2", "2"),
      `G1 %` = c("", "100.0", ""),
      `G2 n` = c("", mark, mark),
      `G2 %` = c("", mark, mark),
      `(Missing) n` = c("", "0", "2"),
      `(Missing) %` = c("", mark, ""),
      `Total n` = c("", "2", "4"),
      `Total %` = c("", "100.0", ""),
      p = c(mark, "", ""),
      V = c(mark, "", ""),
      check.names = FALSE
    )
  )
})

test_that("with fewer than two groups with data, the variable is not compared", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  d$physical_activity[d$sex == "Male"] <- NA
  expect_no_warning(
    tbl <- table_categorical(
      d,
      c(smoking, physical_activity),
      by = sex,
      smd = TRUE
    )
  )
  gl <- broom::glance(tbl)
  expect_true(is.na(gl$p.value[[2L]]) && is.na(gl$test_type[[2L]]))
  expect_true(is.na(gl$es_value[[2L]]) && is.na(gl$smd_value[[2L]]))
  # The p, the measure and the SMD cells show the mark, the undefined
  # cell of the typed view: the comparison applies and cannot run. They
  # were blank, the cell of a statistic not requested.
  mark <- spicy:::spicy_str("cell_undefined")
  disp <- attr(tbl, "display_df")
  pa <- disp$Variable == "physical_activity"
  expect_identical(disp$p[pa], mark)
  expect_identical(disp[["\u03c6"]][pa], mark)
  expect_identical(disp$SMD[pa], mark)
  s <- as_structured(tbl)
  for (nm in c("p", "\u03c6", "SMD")) {
    expect_identical(s$cell_status[[nm]][pa], "undefined", info = nm)
    expect_identical(
      s$cell_status[[nm]][disp$Variable == "smoking"],
      "",
      info = nm
    )
  }
  expect_error(
    inline(tbl, physical_activity, column = "p"),
    class = "spicy_invalid_input"
  )
  # The note names no test for it: alone, the table names none.
  alone <- table_categorical(d, physical_activity, by = sex)
  expect_identical(
    attr(alone, "note"),
    paste(
      nb("Note. N = 1200: Female (n = 620), Male (n = 580)."),
      "Percentages are column percentages.",
      "No data for physical_activity in Male."
    )
  )
})

test_that("a variable with nothing to compare has undefined cells and no measure in the note", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  d$smoking[d$sex == "Male"] <- NA
  d$constf <- factor("a", levels = c("a", "b"))
  tbl <- table_categorical(
    d,
    c(smoking, constf, education),
    by = sex,
    assoc_ci = TRUE
  )
  mark <- spicy:::spicy_str("cell_undefined")
  disp <- attr(tbl, "display_df")
  s <- as_structured(tbl)
  untested <- disp$Variable %in% c("smoking", "constf")
  # education alone carries a measure: the column is named by it.
  stat_cols <- c(
    "p",
    "V",
    spicy:::.CAT_KEY_CI_LL,
    spicy:::.CAT_KEY_CI_UL
  )
  for (nm in stat_cols) {
    expect_identical(
      s$cell_status[[nm]][untested],
      rep("undefined", 2L),
      info = nm
    )
  }
  # The console shows the interval in the measure's cell: the mark alone.
  for (nm in c("p", "V")) {
    expect_identical(disp[[nm]][untested], rep(mark, 2L), info = nm)
  }
  expect_false(any(stat_cols[3:4] %in% names(disp)))
  # The tested variable keeps its numbers. The header names its measure,
  # so the note says no "Cramer's V: education." (it named "Phi: smoking."
  # and "Cramer's V: constf").
  expect_false(any(disp$p[disp$Variable == "education"] == mark))
  expect_false(grepl(
    "Cram\u00e9r's V: education.",
    attr(tbl, "note"),
    fixed = TRUE
  ))
  expect_match(attr(tbl, "note"), nb("V = Cram\u00e9r's V"), fixed = TRUE)
  expect_false(grepl("Phi", attr(tbl, "note"), fixed = TRUE))
  expect_false(grepl("constf", attr(tbl, "note"), fixed = TRUE))
  # The rendered engines keep the mark alone, with no interval beside it.
  skip_if_not_installed("gt")
  body <- as.data.frame(
    table_categorical(
      d,
      c(smoking, education),
      by = sex,
      assoc_ci = TRUE,
      output = "gt"
    )[["_data"]]
  )
  expect_false(any(grepl(paste0(mark, " ["), unlist(body), fixed = TRUE)))
})

test_that("a measure the variable asked none of stays blank", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  d$smoking[d$sex == "Male"] <- NA
  tbl <- table_categorical(
    d,
    c(smoking, education, region),
    by = sex,
    assoc_measure = c(education = "none")
  )
  disp <- attr(tbl, "display_df")
  s <- as_structured(tbl)
  edu <- disp$Variable == "education"
  # region alone carries a measure: the column is named by it.
  expect_identical(disp[["V"]][edu], "")
  expect_identical(s$cell_status[["V"]][edu], "")
  expect_identical(
    s$cell_status[["V"]][disp$Variable == "smoking"],
    "undefined"
  )
})

test_that("the no-data sentence follows the language, the label and the order", {
  skip_on_cran()
  d <- .nd_data()
  d$alcohol <- d$smoking
  d$alcohol[d$education == "Lower secondary"] <- NA
  d$tobacco <- d$alcohol
  out <- table_categorical(
    d,
    c(alcohol, physical_activity, tobacco),
    by = education,
    labels = c(physical_activity = "Physical activity")
  )
  # One sentence per set of groups, in the order the rows first meet it:
  # the variables with no data in the same groups share it.
  expect_match(
    attr(out, "note"),
    paste(
      "Percentages are column percentages.",
      "No data for alcohol and tobacco in Lower secondary.",
      "No data for Physical activity in Tertiary."
    ),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  fr <- attr(table_categorical(d, physical_activity, by = education), "note")
  expect_match(fr, "en colonne. Aucune donn", fixed = TRUE)
  expect_match(
    fr,
    nb("pour physical_activity dans Tertiary. Valeur p"),
    fixed = TRUE
  )
})

test_that("without by, a variable with no observed value keeps its levels", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  d$physical_activity <- factor(NA, levels = c("No", "Yes"))
  mark <- spicy:::spicy_str("cell_undefined")
  for (dn in c(FALSE, TRUE)) {
    tbl <- table_categorical(d, c(smoking, physical_activity), drop_na = dn)
    disp <- attr(tbl, "display_df")
    pa <- which(disp$Variable == "physical_activity")
    expect_identical(disp$Variable[pa + 1:2], c("  No", "  Yes"))
    expect_identical(disp$n[pa + 1:2], c(mark, mark))
    # Not counted as missing, and no `(Missing)` row.
    expect_false(any(grepl(
      "physical_activity (",
      attr(tbl, "note"),
      fixed = TRUE
    )))
    expect_identical(nrow(disp), pa + 2L)
    expect_match(
      attr(tbl, "note"),
      "No data for physical_activity.",
      fixed = TRUE
    )
  }
})

test_that("the note names no association measure for a variable with no value", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  d$empty <- factor(NA, levels = c("a", "b", "c"))
  # smoking takes phi, education and empty Cramer's V, so the column takes
  # the generic header and the note says which measure each variable
  # carries: empty, with no value at all, carries none.
  tbl <- table_categorical(d, c(smoking, education, empty), by = sex)
  expect_identical(
    attr(tbl, "note"),
    paste(
      nb("Note. N = 1200: Female (n = 620), Male (n = 580)."),
      "Percentages are column percentages.",
      "No data for empty in Female and Male.",
      "P-values: Pearson chi-squared test.",
      "Phi: smoking. Cram\u00e9r's V: education."
    )
  )
  # One measure left: the header names it, the note says no list.
  tbl2 <- table_categorical(d, c(smoking, empty), by = sex)
  expect_true("\u03c6" %in% names(attr(tbl2, "display_df")))
  expect_false(grepl("Phi: smoking", attr(tbl2, "note"), fixed = TRUE))
  expect_false(grepl("Cram\u00e9r", attr(tbl2, "note"), fixed = TRUE))
  expect_identical(
    spicy:::.assoc_note_apa(
      c(a = "phi", b = "cramer_v", c = "cramer_v"),
      c("A", "B", "C"),
      no_value = "c"
    ),
    "Phi: A. Cram\u00e9r's V: B."
  )
})

test_that("the default object carries the title the console prints", {
  skip_on_cran()
  by_tbl <- table_categorical(sochealth, smoking, by = sex, labels = TRUE)
  expect_identical(attr(by_tbl, "title"), "Categorical table by Sex")
  expect_identical(
    attr(by_tbl, "title"),
    utils::capture.output(print(by_tbl))[[1L]]
  )
  expect_identical(
    attr(table_categorical(sochealth, smoking), "title"),
    "Categorical table"
  )
})

test_that("a weighted table says so after its sample size and percentages", {
  skip_on_cran()
  w <- table_categorical(sochealth, smoking, by = sex, weights = weight)
  what <- nb(paste(
    "N = 1200 (unweighted): Female (n = 620), Male (n = 580).",
    "Percentages are column percentages.",
    "Statistics weighted by weight."
  ))
  expect_true(startsWith(attr(w, "note"), paste("Note.", what, "P-value:")))
  expect_identical(attr(w, "what_note"), what)
  # print() rebuilds the same note from its parts.
  printed <- utils::capture.output(print(w))
  expect_true(attr(w, "note") %in% printed)
  one <- table_categorical(sochealth, smoking, weights = sochealth$weight)
  expect_identical(
    attr(one, "note"),
    paste(
      nb("Note. N = 1200 (unweighted)."),
      "Statistics weighted by weights."
    )
  )
  expect_identical(
    attr(table_categorical(sochealth, smoking, by = sex), "what_note"),
    paste(
      nb("N = 1200: Female (n = 620), Male (n = 580)."),
      "Percentages are column percentages."
    )
  )
})

test_that("the Excel sheet writes the mark in the cells of a group with no data", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  table_categorical(
    .nd_data(),
    physical_activity,
    by = education,
    output = "excel",
    excel_path = tmp
  )
  m <- as.matrix(openxlsx2::read_xlsx(
    tmp,
    col_names = FALSE,
    skip_empty_rows = FALSE
  ))
  mark <- spicy:::spicy_str("cell_undefined")
  tert <- which(m[3L, ] == "Tertiary")
  # The level rows, their label indented.
  body <- which(endsWith(m[, 1L], "No") | endsWith(m[, 1L], "Yes"))
  expect_length(body, 2L)
  expect_true(all(m[body, c(tert, tert + 1L)] == mark))
  # The other groups keep their counts (Upper secondary n here).
  expect_equal(as.numeric(m[body, tert - 2L]), c(310, 229))
})

# ---- audit Phase 2: level order, labels, margins, full precision ----------

test_that("ordinal measures respect the declared order under default drop_na", {
  skip_on_cran()
  # PSPP 2.0 oracle (CROSSTABS /STATISTICS=BTAU on education x
  # self_rated_health): tau-b = .2045524, chi2 = 73.2444141. The
  # pre-fix as.character() round-trip re-sorted both ordered factors
  # alphabetically and returned 0.0200 for the same table.
  out <- table_categorical(
    sochealth,
    select = education,
    by = self_rated_health,
    output = "long"
  )
  expect_equal(unique(out$es_value), 0.2045524108, tolerance = 1e-9)
  expect_identical(unique(out$es_type), "tau_b")
  expect_equal(unique(out$statistic), 73.2444140723, tolerance = 1e-9)
})

test_that("ordinal measures are drop_na-invariant on NA-free ordered data", {
  skip_on_cran()
  # Ordinal order != alphabetical order in BOTH variables; with no NA
  # anywhere, drop_na = FALSE and drop_na = TRUE tabulate the same
  # cells, so all four order-sensitive measures must agree exactly.
  d <- data.frame(
    xo = factor(
      rep(c("Low", "Low", "Mid", "Mid", "High", "High"), 5),
      levels = c("Low", "Mid", "High"),
      ordered = TRUE
    ),
    yo = factor(
      rep(c("Worse", "Same", "Same", "Better", "Better", "Better"), 5),
      levels = c("Worse", "Same", "Better"),
      ordered = TRUE
    )
  )
  for (m in c("tau_b", "tau_c", "gamma", "somers_d")) {
    l_show <- table_categorical(
      d,
      select = xo,
      by = yo,
      assoc_measure = m,
      output = "long"
    )
    l_drop <- table_categorical(
      d,
      select = xo,
      by = yo,
      assoc_measure = m,
      drop_na = TRUE,
      output = "long"
    )
    expect_false(anyNA(l_show$es_value))
    expect_identical(unique(l_show$es_value), unique(l_drop$es_value))
    expect_identical(unique(l_show$es_type), m)
  }
  # And the auto tau-b matches the integer-rank oracle.
  l_auto <- table_categorical(d, select = xo, by = yo, output = "long")
  expect_equal(
    unique(l_auto$es_value),
    stats::cor(as.integer(d$xo), as.integer(d$yo), method = "kendall"),
    tolerance = 1e-12
  )
})

test_that("the long output and glance() carry the statistic and df; the data.frame the p", {
  skip_on_cran()
  wd <- table_categorical(
    sochealth,
    select = smoking,
    by = education,
    output = "data.frame"
  )
  lg <- table_categorical(
    sochealth,
    select = smoking,
    by = education,
    output = "long"
  )
  # The displayed table prints no statistic and no df: its header row
  # carries the p-value of the long output.
  expect_false(any(c("Chi2", "df", "test_type") %in% names(wd)))
  expect_equal(wd$p[wd$.row_role == "factor_header"], unique(lg$p.value))
  # Complete-case oracle: chisq.test on the observed 2x3 table.
  oracle <- suppressWarnings(stats::chisq.test(
    table(sochealth$smoking, sochealth$education),
    correct = FALSE
  ))
  expect_equal(
    unique(lg$statistic),
    as.numeric(oracle$statistic),
    tolerance = 1e-9
  )
  expect_equal(unique(lg$df), as.numeric(oracle$parameter))
  skip_if_not_installed("broom")
  gl <- broom::glance(table_categorical(
    sochealth,
    select = smoking,
    by = education
  ))
  expect_equal(unique(lg$statistic), gl$statistic)
  expect_equal(unique(lg$df), gl$df)
})

test_that("ignored `correct` warns once, with the tested-table dimensions", {
  skip_on_cran()
  # smoking has NAs, so the internal display passes see a 3x3 table
  # with the (Missing) column; the warning must fire once, from the
  # complete-case stats pass, with the 3x2 dimensions actually tested.
  cnds <- list()
  withCallingHandlers(
    invisible(table_categorical(
      sochealth,
      select = education,
      by = smoking,
      correct = TRUE,
      output = "data.frame"
    )),
    spicy_ignored_arg = function(w) {
      cnds[[length(cnds) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  expect_length(cnds, 1L)
  expect_s3_class(cnds[[1L]], "spicy_ignored_arg")
  expect_match(conditionMessage(cnds[[1L]]), "3x2", fixed = TRUE)
})

test_that("weighted grouped table is exact in machine outputs, coherent on display", {
  skip_on_cran()
  d <- data.frame(
    x = factor(c("A", "A", "B", "C", NA, NA, "C", "A")),
    g = factor(c("g1", "g1", "g2", "g2", "g1", NA, "g2", "g1")),
    w = c(1.5, 2, 0.5, 1, 2, 1, 3, 0.25)
  )
  # `test = "chisq"`: the point is the weighted counts, and the exact test
  # has no counts to condition on in this fractional table.
  lg <- table_categorical(
    d,
    select = x,
    by = g,
    weights = w,
    test = "chisq",
    output = "long"
  )
  # Exact weighted counts (oracle xtabs), Total included.
  a <- lg[lg$level == "A", ]
  expect_identical(a$n[a$group == "g1"], 3.75)
  expect_identical(a$n[a$group == "Total"], 3.75)
  # The observed values of g1 are all A; with its missing value in the
  # base (`percent_base = "total"`), A is 3.75 of 5.75.
  expect_equal(a$pct[a$group == "g1"], 100, tolerance = 1e-12)
  lg_total <- table_categorical(
    d,
    select = x,
    by = g,
    weights = w,
    test = "chisq",
    percent_base = "total",
    output = "long"
  )
  expect_equal(
    lg_total$pct[lg_total$level == "A" & lg_total$group == "g1"],
    3.75 / 5.75 * 100,
    tolerance = 1e-12
  )
  b <- lg[lg$level == "B", ]
  expect_identical(b$n[b$group == "g2"], 0.5)
  # Display: the SPSS convention -- integers everywhere, cells and
  # Total from the same fmt_n, so displayed rows sum.
  out <- table_categorical(d, select = x, by = g, weights = w, test = "chisq")
  disp <- attr(out, "display_df")
  ra <- disp[trimws(disp$Variable) == "A", ]
  expect_identical(ra[["g1 n"]], "4")
  expect_identical(ra[["Total n"]], "4")
  rb <- disp[trimws(disp$Variable) == "B", ]
  expect_identical(rb[["g2 n"]], "0")
  expect_identical(rb[["Total n"]], "0")
})

test_that("weighted real-data counts match the xtabs oracle exactly", {
  skip_on_cran()
  lg <- table_categorical(
    sochealth,
    select = education,
    by = sex,
    weights = weight,
    output = "long"
  )
  oracle <- stats::xtabs(weight ~ education + sex, data = sochealth)
  low_f <- lg$n[lg$level == "Lower secondary" & lg$group == "Female"]
  low_m <- lg$n[lg$level == "Lower secondary" & lg$group == "Male"]
  low_t <- lg$n[lg$level == "Lower secondary" & lg$group == "Total"]
  expect_equal(
    low_f,
    oracle["Lower secondary", "Female"],
    tolerance = 1e-9,
    ignore_attr = TRUE
  )
  expect_equal(
    low_m,
    oracle["Lower secondary", "Male"],
    tolerance = 1e-9,
    ignore_attr = TRUE
  )
  expect_equal(low_t, low_f + low_m, tolerance = 1e-12)
  # Full-precision column percent (oracle prop.table), not 1-decimal.
  pct_f <- lg$pct[lg$level == "Lower secondary" & lg$group == "Female"]
  expect_equal(
    pct_f,
    100 * prop.table(oracle, 2)["Lower secondary", "Female"],
    tolerance = 1e-9,
    ignore_attr = TRUE
  )
})

test_that("labelled columns display value labels under the drop_na default", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- data.frame(id = 1:10)
  d$xl <- haven::labelled_spss(
    c(1, 2, 1, 3, 9, 9, 2, 1, NA, 8),
    labels = c(Agree = 1, Neutral = 2, Disagree = 3, DK = 8, Refusal = 9),
    na_values = c(8, 9)
  )
  lg <- table_categorical(d, select = xl, output = "long")
  expect_identical(
    lg$level,
    c("[1] Agree", "[2] Neutral", "[3] Disagree", "(Missing)")
  )
  expect_identical(lg$n, c(3, 2, 1, 4))
  # Same rendering with a grouping variable.
  d$g <- factor(rep(c("a", "b"), 5))
  lg2 <- table_categorical(d, select = xl, by = g, output = "long")
  expect_identical(
    unique(lg2$level),
    c("[1] Agree", "[2] Neutral", "[3] Disagree", "(Missing)")
  )
})

test_that("a by level displayed beside the margin is refused, with both ways out", {
  skip_on_cran()
  d1 <- data.frame(
    x = factor(c("A", "B", "A", "B", "A")),
    g = factor(c("Total", "Total", "g2", "g2", "Total"))
  )
  err <- expect_error(
    table_categorical(d1, select = x, by = g),
    class = "spicy_label_collision"
  )
  expect_s3_class(err, "spicy_invalid_input")
  msg <- conditionMessage(err)
  expect_match(msg, "The level \"Total\" of `g`", fixed = TRUE)
  expect_match(msg, "the margin column spicy adds", fixed = TRUE)
  expect_match(msg, "header_margin_total = \"All\"", fixed = TRUE)
  # The warning that announced "Total_1" is gone with the rename.
  expect_no_warning(
    try(table_categorical(d1, select = x, by = g), silent = TRUE),
    class = "spicy_renamed_column"
  )

  # Way out 1: rename the level.
  d2 <- d1
  levels(d2$g)[levels(d2$g) == "Total"] <- "Group 1"
  wd <- table_categorical(d2, select = x, by = g, output = "data.frame")
  expect_identical(wd[["Total n"]][wd$.row_role == "level"], c(3, 2))

  # Way out 2: give the margin another label. The user's "Total" group
  # keeps its counts and its key; the margin is displayed under its new
  # label, and its KEY, which the machine outputs name, is the first free
  # "Total_<i>".
  withr::local_options(spicy.labels = list(header_margin_total = "All"))
  lg <- table_categorical(d1, select = x, by = g, output = "long")
  expect_identical(lg$n[lg$level == "A" & lg$group == "Total"], 2)
  expect_identical(lg$n[lg$level == "B" & lg$group == "Total"], 1)
  expect_identical(lg$n[lg$level == "A" & lg$group == "Total_1"], 3)
  expect_identical(lg$n[lg$level == "B" & lg$group == "Total_1"], 2)
  wd <- table_categorical(d1, select = x, by = g, output = "data.frame")
  expect_true(all(c("Total n", "Total_1 n") %in% names(wd)))
  expect_identical(wd[["Total_1 n"]][wd$.row_role == "level"], c(3, 2))
  tbl <- table_categorical(d1, select = x, by = g)
  expect_identical(attr(tbl, "total_group"), "Total_1")
  s <- as_structured(tbl)
  expect_identical(s$col_meta[["Total_1 n"]]$display_label, "All n")
  expect_true(isTRUE(s$col_meta[["Total_1 n"]]$total))
  expect_identical(s$col_meta[["Total n"]]$display_label, "Total n")
  expect_null(s$col_meta[["Total n"]]$total)
  printed <- utils::capture.output(print(tbl))
  # The margin heads its columns under its label, after the user's group.
  spanner <- printed[[grep("^ Variable ", printed)[[1L]] - 2L]]
  expect_match(spanner, " Total .* All +$")
  expect_false(any(grepl("Total_1", printed, fixed = TRUE)))
  # tidy() flags the margin by its key, never the user's group.
  td <- broom::tidy(tbl)
  expect_setequal(unique(td$group), c("g2", "Total", "Total_1"))
  expect_identical(unique(td$group[td$total]), "Total_1")
  expect_setequal(unique(td$group[!td$total]), c("g2", "Total"))
  expect_identical(sum(td$n[!td$total]), 5L)
  expect_identical(broom::glance(tbl)$nobs, 5L)
})

test_that("a declared-but-unobserved 'Total' by level is a displayed group", {
  skip_on_cran()
  # Audit phase 2 delta, R7: cross_tab() renames its margin only on an
  # OBSERVED collision, so with a declared-only "Total" level the last
  # column is literally named "Total" and the name-based group read
  # used to hand the margin counts to the user's zero-observation
  # group -- the margin appeared twice, once under each key. A declared
  # level is a zero column of the table, so it collides like any other.
  d1 <- data.frame(
    x = factor(c("A", "B", "A", "B", "A")),
    g = factor(c("g1", "g1", "g2", "g2", "g1"), levels = c("g1", "g2", "Total"))
  )
  expect_error(
    table_categorical(d1, select = x, by = g),
    class = "spicy_label_collision"
  )
  withr::with_options(list(spicy.labels = list(header_margin_total = "All")), {
    lg <- table_categorical(d1, select = x, by = g, output = "long")
    # The declared-but-unobserved user group is a zero group...
    expect_identical(lg$n[lg$level == "A" & lg$group == "Total"], 0)
    expect_identical(lg$n[lg$level == "B" & lg$group == "Total"], 0)
    # ...and the true margin lives under its own key only.
    expect_identical(lg$n[lg$level == "A" & lg$group == "Total_1"], 3)
    expect_identical(lg$n[lg$level == "B" & lg$group == "Total_1"], 2)
    wd <- table_categorical(d1, select = x, by = g, output = "data.frame")
    lv <- wd$.row_role == "level"
    expect_identical(wd[["Total n"]][lv], c(0, 0))
    expect_identical(wd[["Total_1 n"]][lv], c(3, 2))
  })
  # No margin displayed -> no collision, zero group intact.
  lg2 <- table_categorical(
    d1,
    select = x,
    by = g,
    include_total = FALSE,
    output = "long"
  )
  expect_setequal(unique(lg2$group), c("g1", "g2", "Total"))
  expect_identical(lg2$n[lg2$level == "A" & lg2$group == "Total"], 0)
})

test_that("include_total = FALSE keeps a user group named 'Total'", {
  skip_on_cran()
  d1 <- data.frame(
    x = factor(c("A", "B", "A", "B", "A")),
    g = factor(c("Total", "Total", "g2", "g2", "Total"))
  )
  expect_no_warning(
    lg <- table_categorical(
      d1,
      select = x,
      by = g,
      include_total = FALSE,
      output = "long"
    )
  )
  expect_setequal(unique(lg$group), c("g2", "Total"))
  expect_identical(lg$n[lg$level == "A" & lg$group == "Total"], 2)
  # tidy() keeps it, and does not take it for the margin.
  td <- broom::tidy(table_categorical(
    d1,
    select = x,
    by = g,
    include_total = FALSE
  ))
  expect_setequal(unique(td$group), c("g2", "Total"))
  expect_false(any(td$total))
})

test_that("the margin and the missing column cannot share one label", {
  skip_on_cran()
  # Two labels spicy adds, set alike through options(spicy.labels): the
  # reader could not tell the margin from the missing values of `by`.
  d <- data.frame(x = c("A", "B", "A", "B"), g = c("u", NA, "v", "u"))
  withr::local_options(spicy.labels = list(row_missing_level = "Total"))
  err <- expect_error(
    table_categorical(d, select = x, by = g),
    class = "spicy_label_collision"
  )
  expect_match(conditionMessage(err), "header_margin_total", fixed = TRUE)
  expect_s3_class(
    table_categorical(d, select = x, by = g, include_total = FALSE),
    "spicy_categorical_table"
  )
})

test_that("percent_digits >= 2 renders true decimals with by", {
  skip_on_cran()
  d <- data.frame(
    x = factor(c("A", "A", "B", "C", NA, NA, "C", "A")),
    g = factor(c("g1", "g1", "g2", "g2", "g1", NA, "g2", "g1"))
  )
  out <- table_categorical(d, select = x, by = g, percent_digits = 2)
  disp <- attr(out, "display_df")
  rb <- disp[trimws(disp$Variable) == "B", ]
  rc <- disp[trimws(disp$Variable) == "C", ]
  expect_identical(rb[["g2 %"]], "33.33")
  expect_identical(rc[["g2 %"]], "66.67")
})

test_that("percent = \"row\" gives row shares and leaves the statistics alone", {
  skip_on_cran()
  set.seed(14)
  n <- 120
  d <- data.frame(
    g = factor(sample(c("A", "B"), n, replace = TRUE)),
    x = factor(
      sample(c("low", "mid", "high"), n, replace = TRUE),
      levels = c("low", "mid", "high")
    ),
    y = factor(ifelse(rbinom(n, 1, 0.4) == 1, "yes", "no"))
  )
  d$y[sample(n, 8)] <- NA
  col <- table_categorical(d, c(x, y), by = g, assoc_ci = TRUE, output = "long")
  row <- table_categorical(
    d,
    c(x, y),
    by = g,
    percent = "row",
    assoc_ci = TRUE,
    output = "long"
  )
  rx <- row[row$variable == "x" & !row$total, ]
  expect_equal(
    rx$pct,
    100 * as.vector(t(prop.table(table(d$x, d$g), margin = 1)))
  )
  expect_identical(row$pct[row$total], rep(100, 6))
  stats <- c(
    "variable",
    "level",
    "group",
    "n",
    "test_type",
    "statistic",
    "df",
    "p.value",
    "es_type",
    "es_value",
    "es_ci_lower",
    "es_ci_upper"
  )
  expect_false(anyNA(row$p.value))
  expect_identical(row[stats], col[stats])
  smd <- function(percent) {
    table_categorical(
      d,
      y,
      by = g,
      smd = TRUE,
      percent = percent,
      output = "long"
    )$smd_value
  }
  expect_false(anyNA(smd("row")))
  expect_identical(smd("row"), smd("column"))
  expect_identical(attr(row, "percent"), "row")
  expect_identical(attr(col, "percent"), "column")

  tbl <- table_categorical(d, x, by = g, percent = "r")
  expect_identical(attr(tbl, "percent"), "row")
  expect_identical(attr(as.data.frame(tbl), "percent"), "row")
  expect_identical(attr(table_categorical(d, x, by = g), "percent"), "column")
  expect_identical(
    inline(tbl, x, "low", "pct", model = "A"),
    sprintf("%.1f", 100 * prop.table(table(d$x, d$g), 1)["low", "A"])
  )
  # The note says the direction in both cases, after the sample size.
  expect_identical(
    attr(tbl, "note"),
    paste(
      nb("Note. N = 120: A (n = 57), B (n = 63)."),
      "Percentages are row percentages.",
      nb("P-value: Pearson chi-squared test. V = Cram\u00e9r's V.")
    )
  )
  expect_identical(
    attr(table_categorical(d, x, by = g), "note"),
    paste(
      nb("Note. N = 120: A (n = 57), B (n = 63)."),
      "Percentages are column percentages.",
      nb("P-value: Pearson chi-squared test. V = Cram\u00e9r's V.")
    )
  )
  fr <- withr::with_options(
    list(spicy.language = "fr"),
    vapply(
      c("row", "column"),
      function(p) attr(table_categorical(d, x, by = g, percent = p), "note"),
      character(1)
    )
  )
  expect_true(startsWith(
    fr[["row"]],
    nb("Note. N = 120\u00a0: A (n = 57), B (n = 63). Pourcentages en ligne. ")
  ))
  expect_true(startsWith(
    fr[["column"]],
    nb("Note. N = 120\u00a0: A (n = 57), B (n = 63). Pourcentages en colonne. ")
  ))

  expect_warning(
    one <- table_categorical(d, x, percent = "row"),
    class = "spicy_ignored_arg"
  )
  expect_identical(attr(one, "percent"), "column")
  # One distribution per variable without `by`: no direction to say.
  expect_identical(attr(one, "note"), nb("Note. N = 120."))
})

test_that("total_row closes each variable with its total, in both directions", {
  skip_on_cran()
  set.seed(15)
  n <- 90L
  d <- data.frame(
    g = factor(sample(c("A", "B"), n, replace = TRUE)),
    x = factor(
      sample(c("low", "mid", "high"), n, replace = TRUE),
      levels = c("low", "mid", "high")
    ),
    y = factor(ifelse(rbinom(n, 1, 0.3) == 1, "yes", "no"))
  )
  d$y[sample(n, 5)] <- NA
  long <- function(...) {
    table_categorical(d, c(x, y), by = g, output = "long", ...)
  }
  col <- long(total_row = TRUE)
  expect_identical(
    unique(col$.row_role[col$variable == "y"]),
    c("level", "missing", "total")
  )
  tot <- col[col$.row_role == "total", ]
  expect_true(all(tot$total))
  expect_equal(tot$n, rep(c(as.vector(table(d$g)), n), 2))
  expect_identical(tot$pct, rep(100, 6))
  # Under row percentages the Total row gives the share of each group, on
  # the observed values of the variable by default (`y` has missing
  # values), on every row under `percent_base = "total"`.
  share <- function(g) c(100 * as.vector(prop.table(table(g))), 100)
  rtot <- long(total_row = TRUE, percent = "row")
  rtot <- rtot[rtot$.row_role == "total", ]
  expect_equal(rtot$pct, c(share(d$g), share(d$g[!is.na(d$y)])))
  rtot_all <- long(total_row = TRUE, percent = "row", percent_base = "total")
  rtot_all <- rtot_all[rtot_all$.row_role == "total", ]
  expect_equal(rtot_all$pct, rep(share(d$g), 2))
  dropped <- table_categorical(
    d,
    y,
    by = g,
    total_row = TRUE,
    drop_na = TRUE,
    output = "long"
  )
  expect_equal(
    dropped$n[dropped$.row_role == "total"],
    c(as.vector(table(d$g[!is.na(d$y)])), sum(!is.na(d$y)))
  )
  expect_equal(col[col$.row_role != "total", ], long(), ignore_attr = TRUE)

  tbl <- table_categorical(d, x, by = g, total_row = TRUE, percent = "row")
  expect_identical(
    as.data.frame(tbl)$.row_role,
    c("factor_header", "level", "level", "level", "total")
  )
  expect_identical(
    inline(tbl, x, "Total", "pct", model = "A"),
    sprintf("%.1f", 100 * mean(d$g == "A"))
  )
  # A rule above the Total row, one more than the table without it.
  rules <- function(x) sum(grepl("┼", utils::capture.output(print(x))))
  expect_identical(
    rules(tbl),
    rules(table_categorical(d, x, by = g, percent = "row")) + 1L
  )

  expect_no_warning(one <- table_categorical(d, y, total_row = TRUE))
  expect_identical(
    as.data.frame(one)$.row_role,
    c("factor_header", "level", "level", "missing", "total")
  )
  expect_identical(inline(one, y, "Total", "n"), as.character(n))

  d$z <- factor(ifelse(d$x == "low", "Total", "Other"))
  expect_error(
    table_categorical(d, z, by = g, total_row = TRUE),
    class = "spicy_label_collision"
  )
  expect_s3_class(table_categorical(d, z, by = g), "spicy_categorical_table")

  skip_if_not_installed("broom")
  expect_identical(broom::tidy(one)$total, c(FALSE, FALSE, FALSE, TRUE))
  expect_identical(broom::glance(tbl)$nobs, n)
})

test_that("row percentages and the Total row reach the Typst cells and the note", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  set.seed(14)
  d <- data.frame(
    group = factor(sample(c("A", "B"), 80, replace = TRUE)),
    level = factor(
      sample(c("low", "mid", "high"), 80, replace = TRUE),
      levels = c("low", "mid", "high")
    )
  )
  tt <- table_categorical(
    d,
    level,
    by = group,
    percent = "row",
    total_row = TRUE,
    output = "tinytable"
  )
  expect_snapshot(cat(tinytable::save_tt(tt, output = "typst"), sep = "\n"))
})

test_that("a declared-but-unobserved by level is a zero column in wide and long", {
  skip_on_cran()
  # Audit phase 2, finding 29: the wide output used to carry NA cells
  # under the empty group's columns while the long output omitted the
  # group entirely.
  d <- data.frame(
    x = factor(c("a", "b", "a", "a", "b", "b", "a", "b", "a", "b")),
    g = factor(rep(c("m", "f"), 5), levels = c("m", "f", "ghost"))
  )
  wide <- table_categorical(d, select = x, by = g, output = "data.frame")
  lv <- wide$.row_role == "level"
  expect_equal(wide[["ghost n"]][lv], c(0, 0))
  expect_equal(wide[["ghost %"]][lv], c(0, 0))
  long <- table_categorical(d, select = x, by = g, output = "long")
  ghost <- long[long$group == "ghost", ]
  expect_equal(nrow(ghost), 2L)
  expect_equal(ghost$n, c(0, 0))
  expect_equal(ghost$pct, c(0, 0))
  # Observed cells and the margin are unchanged (oracle table()).
  expect_equal(
    long$n[long$group == "m" & long$level == "a"],
    unname(table(d$x, d$g)["a", "m"])
  )
  expect_equal(long$n[long$group == "Total" & long$level == "a"], 5)
  # Same contract under drop_na = TRUE.
  wide_dn <- table_categorical(
    d,
    select = x,
    by = g,
    drop_na = TRUE,
    output = "data.frame"
  )
  expect_equal(wide_dn[["ghost n"]][wide_dn$.row_role == "level"], c(0, 0))
})

test_that("user_na = FALSE surfaces phi's hard error instead of a silent NA", {
  skip_on_cran()
  # Audit phase 2, finding 31: with declared na_values kept as valid
  # codes, the table is 3x2; phi's documented spicy_unsupported error
  # used to be swallowed into an all-NA column.
  skip_if_not_installed("haven")
  d <- data.frame(g = factor(rep(c("u", "v"), 5)))
  d$xs <- haven::labelled_spss(
    c(1, 2, 1, 9, 1, 2, 2, 1, 9, 2),
    labels = c(Low = 1, High = 2, Refused = 9),
    na_values = 9
  )
  expect_error(
    table_categorical(
      d,
      select = xs,
      by = g,
      user_na = FALSE,
      assoc_measure = "phi",
      output = "long"
    ),
    class = "spicy_unsupported"
  )
  # auto now dispatches on the levels the table actually has (3x2 ->
  # Cramer's V), instead of choosing phi from the 2 non-declared codes.
  auto <- table_categorical(
    d,
    select = xs,
    by = g,
    user_na = FALSE,
    output = "long"
  )
  expect_identical(unique(auto$es_type), "cramer_v")
  expect_false(any(is.na(auto$es_value)))
  # With user_na = TRUE the table is a true 2x2: phi works and is
  # exact against the chi-squared oracle.
  ok <- table_categorical(
    d,
    select = xs,
    by = g,
    assoc_measure = "phi",
    output = "long"
  )
  codes <- as.numeric(unclass(d$xs))
  keep <- codes != 9
  chi <- suppressWarnings(
    stats::chisq.test(
      table(codes[keep], as.character(d$g)[keep]),
      correct = FALSE
    )
  )
  expect_identical(unique(ok$es_type), "phi")
  expect_equal(
    ok$es_value[1],
    unname(sqrt(chi$statistic / sum(keep))),
    tolerance = 1e-10
  )
})

test_that("table_categorical() rejects bit64::integer64 columns", {
  skip_on_cran()
  # Manually classed vector: inherits() is all the guard needs, and
  # this is the shape a bare integer64 column has when bit64 is not
  # loaded (raw int64 bit patterns in a double payload).
  i64 <- structure(
    c(4.94e-324, 9.88e-324, 1.48e-323, 1.98e-323),
    class = "integer64"
  )
  d <- data.frame(g = factor(c("a", "b", "a", "b")))
  d$code <- i64
  expect_error(
    table_categorical(d, select = code),
    "integer64",
    class = "spicy_invalid_data"
  )
  expect_error(
    table_categorical(d, select = g, by = code),
    class = "spicy_invalid_data"
  )
  expect_error(
    table_categorical(d, select = g, weights = code),
    class = "spicy_invalid_data"
  )
  # Several such columns are named in one message.
  d$code2 <- i64
  expect_error(
    table_categorical(d, select = c(code, code2)),
    "columns `code`, `code2` are bit64::integer64",
    class = "spicy_invalid_data"
  )
  d$code2 <- NULL
  # The select-less default excludes integer64 columns via the
  # categorical-eligibility filter, so the call still works.
  res <- table_categorical(d, output = "data.frame")
  expect_s3_class(res, "data.frame")
  expect_identical(unique(res$variable), "g")
  expect_false(any(grepl("code", res$variable, fixed = TRUE)))
})


# Phase 3 matrix – vignettes-news:align-auto-removed and
# critic:pkgrd-broom-columns-stabilising (lot T4)

test_that("align = 'auto' is removed from table_categorical", {
  skip_on_cran()
  expect_error(
    table_categorical(mtcars, select = "cyl", align = "auto"),
    class = "spicy_invalid_input"
  )
})

test_that("tidy/glance column sets are frozen (stabilizing contract)", {
  skip_if_not_installed("broom")
  out <- table_categorical(mtcars, select = "cyl", by = "am")
  expect_identical(
    names(broom::tidy(out)),
    c(
      "variable",
      "label",
      "level",
      ".row_role",
      "group",
      ".group_role",
      "total",
      "n",
      "proportion"
    )
  )
  expect_identical(
    names(broom::glance(out)),
    c(
      "variable",
      "label",
      "test_type",
      "statistic",
      "df",
      "p.value",
      "es_type",
      "es_value",
      "es_ci_lower",
      "es_ci_upper",
      "smd_type",
      "smd_value",
      "nobs",
      "nobs_valid",
      "weighted_nobs",
      "weighted_nobs_valid"
    )
  )
})

test_that("each variable keeps its own level order in multi-variable tables", {
  skip_on_cran()
  # dev/bug_missing_order_multivar.md: the global level factor imposed
  # the FIRST variable's ordering on every later block -- "(Missing)"
  # jumped to the head from the second variable on, and homonymous
  # levels were reordered. Ordering is now per variable.
  d <- data.frame(
    a = factor(c("x", "y", NA, "x", "y", "x")),
    s = factor(c("F", "M", "F", NA, NA, "F")),
    e = factor(c("O", "N", NA, "O", "O", "N"))
  )
  out <- table_categorical(
    d,
    select = c(a, s, e),
    drop_na = FALSE,
    output = "data.frame"
  )
  # The "(Missing)" row closes the block of its own variable.
  missing_last <- function(df) {
    blocks <- split(
      seq_len(nrow(df)),
      factor(df$variable, unique(df$variable))
    )
    for (b in blocks) {
      m <- which(df$level[b] == "(Missing)")
      expect_length(m, 1L)
      expect_identical(m, length(b))
    }
  }
  missing_last(out)
  # Homonymous levels with opposite declared orders stay per-variable.
  d2 <- data.frame(
    u = factor(c("Oui", "Non", "Oui"), levels = c("Oui", "Non")),
    v = factor(c("Non", "Oui", "Non"), levels = c("Non", "Oui"))
  )
  o2 <- table_categorical(d2, select = c(u, v), output = "data.frame")
  expect_identical(
    o2$level[o2$.row_role == "level"],
    c("Oui", "Non", "Non", "Oui")
  )
  # The by path orders identically.
  outb <- table_categorical(
    d,
    select = c(a, s),
    by = e,
    drop_na = FALSE,
    output = "data.frame"
  )
  missing_last(outb)
})

test_that("spicy tinytables keep tinytable's format finalizers alive", {
  skip_on_cran()
  # dev/theme_empty_efface_les_finaliseurs.md: theme_empty() wiped
  # lazy_finalize, killing options(tinytable_typst_multipage) -- and
  # any future format hook -- on every spicy table. .spicy_tt_bare()
  # strips appearance slots only.
  skip_if_not_installed("tinytable")
  op <- options(tinytable_typst_multipage = TRUE)
  on.exit(options(op), add = TRUE)
  x <- table_categorical(sochealth, select = smoking, output = "tinytable")
  expect_match(
    tinytable::save_tt(x, output = "typst"),
    "breakable: true",
    fixed = TRUE
  )
  y <- table_regression(
    lm(wellbeing_score ~ age, sochealth),
    output = "tinytable"
  )
  expect_match(
    tinytable::save_tt(y, output = "typst"),
    "breakable: true",
    fixed = TRUE
  )
})

# ---- the disclosure reaches every output route ---------------------------
# dev/notes_perdues_hors_console.md: the drop_na ledger was built and
# then read by print() alone, so a Quarto report with `warning: false`
# showed a table computed on fewer people than it announced.

test_that("the missing disclosure reaches tinytable, one-way and by", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  d <- sochealth
  d$sex_na <- d$sex
  d$sex_na[1:40] <- NA

  x <- table_categorical(
    d,
    select = c(income_group, smoking),
    drop_na = TRUE,
    output = "tinytable"
  )
  expect_identical(
    paste(unlist(x@notes), collapse = " "),
    nb(
      "Note. N = 1200. Missing values removed: 18 for income_group, 25 for smoking."
    )
  )
  # And it survives rendering, not just the slot.
  expect_match(
    tinytable::save_tt(x, output = "html"),
    "Missing values removed",
    fixed = TRUE
  )

  x_by <- table_categorical(
    d,
    select = smoking,
    by = sex_na,
    drop_na = TRUE,
    output = "tinytable"
  )
  note <- paste(unlist(x_by@notes), collapse = " ")
  expect_match(
    note,
    "Missing values removed: 25 for smoking, 40 for sex_na.",
    fixed = TRUE
  )

  # Nothing removed -> no removal sentence, the sample size alone.
  clean <- table_categorical(
    data.frame(v = factor(c("a", "b", "a"))),
    select = v,
    drop_na = TRUE,
    output = "tinytable"
  )
  expect_identical(
    paste(unlist(clean@notes), collapse = " "),
    nb("Note. N = 3.")
  )
})

test_that("the missing disclosure reaches gt, one-way and by", {
  skip_on_cran()
  skip_if_not_installed("gt")
  d <- sochealth
  d$sex_na <- d$sex
  d$sex_na[1:40] <- NA

  g <- table_categorical(
    d,
    select = c(income_group, smoking),
    drop_na = TRUE,
    output = "gt"
  )
  expect_s3_class(g, "spicy_gt")
  expect_identical(
    attr(g, "spicy_note"),
    nb(
      "Note. N = 1200. Missing values removed: 18 for income_group, 25 for smoking."
    )
  )

  g_by <- table_categorical(
    d,
    select = smoking,
    by = sex_na,
    drop_na = TRUE,
    output = "gt"
  )
  expect_match(
    attr(g_by, "spicy_note"),
    "Missing values removed: 25 for smoking, 40 for sex_na.",
    fixed = TRUE
  )

  # Nothing removed -> the sample size alone.
  clean <- table_categorical(
    data.frame(v = factor(c("a", "b", "a"))),
    select = v,
    drop_na = TRUE,
    output = "gt"
  )
  expect_s3_class(clean, "spicy_gt")
  expect_identical(attr(clean, "spicy_note"), nb("Note. N = 3."))
})

test_that("the missing disclosure reaches flextable, one-way and by", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("htmltools")
  d <- sochealth
  d$sex_na <- d$sex
  d$sex_na[1:40] <- NA

  f <- table_categorical(
    d,
    select = c(income_group, smoking),
    drop_na = TRUE,
    output = "flextable"
  )
  expect_identical(nrow(f$footer$dataset), 1L)
  expect_match(
    as.character(flextable::htmltools_value(f)),
    "Missing values removed: 18 for income_group, 25 for smoking.",
    fixed = TRUE
  )

  f_by <- table_categorical(
    d,
    select = smoking,
    by = sex_na,
    drop_na = TRUE,
    output = "flextable"
  )
  expect_match(
    as.character(flextable::htmltools_value(f_by)),
    "Missing values removed: 25 for smoking, 40 for sex_na.",
    fixed = TRUE
  )

  # Nothing removed -> the sample size alone, one footer row.
  clean <- table_categorical(
    data.frame(v = factor(c("a", "b", "a"))),
    select = v,
    drop_na = TRUE,
    output = "flextable"
  )
  expect_identical(nrow(clean$footer$dataset), 1L)
})

test_that("the missing disclosure rides along on output = 'data.frame'", {
  skip_on_cran()
  d <- sochealth
  d$sex_na <- d$sex
  d$sex_na[1:40] <- NA

  out <- table_categorical(
    d,
    select = c(income_group, smoking),
    drop_na = TRUE,
    output = "data.frame"
  )
  expect_identical(
    attr(out, "note"),
    nb(
      "Note. N = 1200. Missing values removed: 18 for income_group, 25 for smoking."
    )
  )
  expect_null(attr(out, "missing_note"))

  out_by <- table_categorical(
    d,
    select = smoking,
    by = sex_na,
    drop_na = TRUE,
    output = "data.frame"
  )
  expect_match(
    attr(out_by, "note"),
    "Missing values removed: 25 for smoking, 40 for sex_na.",
    fixed = TRUE
  )

  clean <- table_categorical(
    data.frame(v = factor(c("a", "b", "a"))),
    select = v,
    drop_na = TRUE,
    output = "data.frame"
  )
  expect_identical(attr(clean, "note"), nb("Note. N = 3."))
})


test_that("the association CI separator follows the decimal mark", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  d <- transform(mtcars, vs = factor(vs), am = factor(am))
  tt <- table_categorical(
    d,
    vs,
    by = am,
    assoc_measure = "cramer_v",
    assoc_ci = TRUE,
    decimal_mark = ",",
    output = "tinytable"
  )
  cells <- unlist(tt@data)
  merged <- grep("[[]", cells, value = TRUE)
  expect_true(length(merged) >= 1L)
  # Bounds separated by '; ' under a comma mark -- the site used to
  # hardcode ', ', printing the ambiguous `0,45 [0,31, 0,59]`.
  expect_true(any(grepl("; ", merged, fixed = TRUE)))
  expect_false(any(grepl("[0-9], [0-9]", merged)))
})


# ---- gt: the group-column CSS selector escapes its ids -------------------

test_that("a quote in a `by` level no longer breaks the gt render", {
  skip_on_cran()
  skip_if_not_installed("gt")
  d <- data.frame(
    sex = factor(rep(c("F", "M"), 20)),
    grp = factor(rep(c('a"b', "plain"), each = 20)),
    stringsAsFactors = FALSE
  )
  g <- table_categorical(d, select = sex, by = grp, output = "gt")
  # The APA intermediate rule is addressed by a `th[id="..."]` attribute
  # selector built from the group columns, which are named after the
  # `by` levels. Unescaped, the quote closed the CSS string and gt's
  # sass compiler aborted the whole render.
  html <- expect_no_error(
    as.character(gt::as_raw_html(g, inline_css = FALSE))
  )
  # The rule reaches the quote-bearing column. The quote never gets as
  # far as the selector any more: `.gt_safe_ids()` takes it out of the
  # gt id before the table is built (register n. 73), so both sides of
  # the match read the sanitized id. The `by` level itself is untouched
  # -- it is the spanner LABEL, which gt escapes.
  expect_true(grepl("th[id=\"a_b_n\"]", html, fixed = TRUE))
  expect_true(grepl('scope="col" id="a_b_n"', html, fixed = TRUE))
  expect_true(grepl(">a\"b<", html, fixed = TRUE))
})

test_that(".css_escape_string leaves an ordinary label untouched", {
  skip_on_cran()
  expect_identical(
    spicy:::.css_escape_string(c("plain_n", "Total_pct", "\u00e9t\u00e9_n")),
    c("plain_n", "Total_pct", "\u00e9t\u00e9_n")
  )
  expect_identical(spicy:::.css_escape_string('a"b'), 'a\\"b')
  expect_identical(spicy:::.css_escape_string("a\\b"), "a\\\\b")
  expect_identical(spicy:::.css_escape_string("a\nb"), "a\\00000Ab")
})


# ---- by with no non-missing level -----------------------------------------

test_that("an all-missing `by` is refused instead of growing phantom columns", {
  skip_on_cran()
  d <- data.frame(
    x = factor(rep(c("a", "b"), 10)),
    g = rep(NA_character_, 20),
    stringsAsFactors = FALSE
  )
  err <- tryCatch(
    table_categorical(
      d,
      select = x,
      by = g,
      drop_na = TRUE,
      include_total = FALSE
    ),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_data")
  msg <- conditionMessage(err)
  expect_match(
    msg,
    "`by` (`g`) has no observed non-missing level.",
    fixed = TRUE
  )
  expect_match(msg, "drop_na = FALSE", fixed = TRUE)
  # Same refusal with the margin on: the margin is not a group.
  expect_error(
    table_categorical(d, select = x, by = g, drop_na = TRUE),
    class = "spicy_invalid_data"
  )
  # A factor with no levels left takes the same route.
  d_f <- d
  d_f$g <- factor(d$g)
  expect_error(
    table_categorical(
      d_f,
      select = x,
      by = g,
      drop_na = TRUE,
      include_total = FALSE
    ),
    class = "spicy_invalid_data"
  )

  # The remedy the message names really works, and the columns it
  # produces are named -- the defect was `paste0(character(0), " n")`
  # returning " n", so the table grew a ' n' / ' %' pair with no rows.
  keep <- suppressWarnings(
    table_categorical(d, select = x, by = g, drop_na = FALSE)
  )
  expect_true(all(nzchar(trimws(names(keep)))))
  expect_identical(nrow(keep), 2L)
})

test_that("the refusal states the reason the DATA gives, not a generic one", {
  skip_on_cran()
  # Zero rows: nothing is missing `by`, there is simply nothing -- and
  # `drop_na = FALSE` is NOT a remedy here (it raises the same error),
  # so the message must not offer it.
  d0 <- data.frame(
    x = factor(character(0), levels = c("a", "b")),
    g = character(0),
    stringsAsFactors = FALSE
  )
  err0 <- tryCatch(
    table_categorical(d0, select = x, by = g, drop_na = TRUE),
    error = function(e) e
  )
  expect_s3_class(err0, "spicy_invalid_data")
  msg0 <- conditionMessage(err0)
  expect_match(msg0, "`data` has no rows.", fixed = TRUE)
  expect_false(grepl("Every observation is missing it.", msg0, fixed = TRUE))
  expect_false(grepl("drop_na = FALSE", msg0, fixed = TRUE))
  # And it really is not a remedy.
  expect_error(
    table_categorical(d0, select = x, by = g, drop_na = FALSE),
    class = "spicy_invalid_data"
  )
})

# ---- p_adjust ---------------------------------------------------------------

test_that("p_adjust adjusts the one test of each variable, together", {
  skip_on_cran()
  raw <- table_categorical(mtcars, c(cyl, gear, vs), by = am, output = "long")
  raw_p <- raw$p.value[!duplicated(raw$variable)]
  expect_length(raw_p, 3L)
  for (method in c("holm", "BH", "bonferroni")) {
    adj <- table_categorical(
      mtcars,
      c(cyl, gear, vs),
      by = am,
      p_adjust = method,
      output = "long"
    )
    expect_equal(
      adj$p.value[!duplicated(adj$variable)],
      stats::p.adjust(raw_p, method = method)
    )
    # Every row of a variable carries its variable's adjusted p-value.
    expect_equal(
      adj$p.value,
      stats::p.adjust(raw_p, method = method)[match(
        adj$variable,
        unique(adj$variable)
      )]
    )
    expect_identical(adj$p_unadjusted, raw$p.value)
  }
})

test_that("p_adjust: the displayed p, the object and the note agree", {
  skip_on_cran()
  raw <- table_categorical(mtcars, c(cyl, gear, vs), by = am)
  tbl <- table_categorical(mtcars, c(cyl, gear, vs), by = am, p_adjust = "holm")
  raw_p <- raw$p[!duplicated(raw$Variable)]
  adj_p <- stats::p.adjust(raw_p, method = "holm")

  # The display formats the adjusted value, "<.001" included.
  shown <- attr(tbl, "display_df")$p
  expect_identical(
    shown[nzchar(trimws(shown))],
    vapply(adj_p, format_p_value, character(1), decimal_mark = ".")
  )
  # The wide frame keeps the raw value beside the adjusted one.
  expect_identical(tbl$p_unadjusted, raw$p)
  expect_identical(names(tbl)[match("p", names(tbl)) + 1L], "p_unadjusted")

  # The typed view: adjusted cells, raw values, method and family size.
  # The family is every displayed test, and nothing else.
  s <- as_structured(tbl)
  meta <- s$col_meta$p
  tested <- !is.na(s$body$p)
  expect_equal(s$body$p[tested], adj_p)
  expect_equal(meta$p_unadjusted[tested], raw_p)
  expect_true(all(is.na(meta$p_unadjusted[!tested])))
  expect_identical(meta$p_adjust, "holm")
  expect_identical(meta$p_adjust_m, sum(tested))
  expect_identical(meta$p_adjust_m, 3L)

  # The adjustment follows the test, whose "P-values:" is its subject.
  expect_match(
    attr(tbl, "assoc_note"),
    "(cyl, gear). Adjusted for 3 tests (Holm method).",
    fixed = TRUE
  )
})

test_that("p_adjust finds the raw p-values of labelled variables", {
  skip_on_cran()
  raw <- table_categorical(mtcars, c(cyl, gear), by = am)
  tbl <- table_categorical(
    mtcars,
    c(cyl, gear),
    by = am,
    labels = c(cyl = "Cylinders", gear = "Gears"),
    p_adjust = "holm"
  )
  s <- as_structured(tbl)
  tested <- !is.na(s$body$p)
  expect_identical(s$body$.variable[tested], c("cyl", "gear"))
  expect_equal(
    s$col_meta$p$p_unadjusted[tested],
    raw$p[!duplicated(raw$Variable)]
  )
})

test_that("p_adjust = \"none\" leaves the table as it was", {
  skip_on_cran()
  a <- table_categorical(mtcars, c(cyl, gear), by = am)
  b <- table_categorical(mtcars, c(cyl, gear), by = am, p_adjust = "none")
  expect_identical(a, b)
  expect_false("p_unadjusted" %in% names(a))
  expect_null(as_structured(a)$col_meta$p$p_adjust)
})

test_that("p_adjust needs `by`, and validates its method", {
  skip_on_cran()
  expect_error(
    table_categorical(mtcars, c(cyl, gear), p_adjust = "holm"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical(mtcars, c(cyl, gear), by = am, p_adjust = "tukey"),
    class = "spicy_invalid_input"
  )
  # "none" without `by` is the default, not a request.
  expect_no_error(table_categorical(mtcars, c(cyl, gear), p_adjust = "none"))
})

test_that("p_adjust: the note reaches the gt and flextable engines", {
  skip_on_cran()
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  note <- "Adjusted for 3 tests (Benjamini-Hochberg method)."
  g <- table_categorical(
    mtcars,
    c(cyl, gear, vs),
    by = am,
    p_adjust = "BH",
    output = "gt"
  )
  expect_match(attr(g, "spicy_note"), note, fixed = TRUE)
  # The whole statistics note, as the other routes print it: before,
  # the gt route dropped the measure note of a mixed table.
  expect_match(
    attr(g, "spicy_note"),
    "Cram\u00e9r's V: cyl, gear. Phi: vs.",
    fixed = TRUE
  )
  ft <- table_categorical(
    mtcars,
    c(cyl, gear, vs),
    by = am,
    p_adjust = "BH",
    output = "flextable"
  )
  # The footer is a paragraph: an italic "Note." chunk, then the rest.
  expect_match(
    paste(ft$footer$content$data[[1L, 1L]]$txt, collapse = ""),
    note,
    fixed = TRUE
  )
})

test_that("the adjustment follows the test sentence, its subject, in both languages", {
  skip_on_cran()
  set.seed(5)
  d <- data.frame(
    g = factor(sample(c("a", "b"), 200, TRUE)),
    x = factor(sample(c("u", "v"), 200, TRUE)),
    y = factor(sample(c("p", "q", "r"), 200, TRUE))
  )
  note <- function(...) attr(table_categorical(d, by = g, ...), "note")
  # One test: the singular, before Yates' correction, which the adjustment
  # does not describe.
  expect_match(
    note(select = x, correct = TRUE, p_adjust = "holm"),
    paste(
      "P-value: Pearson chi-squared test. Adjusted for 1 test (Holm method).",
      "Yates continuity correction applied."
    ),
    fixed = TRUE
  )
  expect_match(
    note(select = c(x, y), p_adjust = "bonferroni"),
    "P-values: Pearson chi-squared test. Adjusted for 2 tests (Bonferroni method).",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    note(select = x, p_adjust = "holm"),
    paste(
      nb("Valeur p\u00a0: test du khi-deux de Pearson."),
      "Ajustée pour 1 test (méthode de Holm)."
    ),
    fixed = TRUE
  )
  expect_match(
    note(select = c(x, y), p_adjust = "bonferroni"),
    paste(
      nb("Valeurs p\u00a0: test du khi-deux de Pearson."),
      "Ajustées pour 2 tests (méthode de Bonferroni)."
    ),
    fixed = TRUE
  )
})

test_that("p_adjust under holm is pinned, in English and in French", {
  skip_on_cran()
  withr::local_options(width = 100)
  expect_snapshot(print(table_categorical(
    mtcars,
    c(cyl, gear, vs),
    by = am,
    p_adjust = "holm"
  )))
  withr::local_options(spicy.language = "fr")
  expect_snapshot(print(table_categorical(
    mtcars,
    c(cyl, gear, vs),
    by = am,
    p_adjust = "holm"
  )))
})

# ---- p_value (issue #9) ------------------------------------------------------

.pv_tbl <- function(...) {
  table_categorical(sochealth, c(smoking, education), by = sex, ...)
}

test_that("p_value defaults to the test with `by`, as in the siblings", {
  skip_on_cran()
  ref <- .pv_tbl()
  expect_true(all(c("Chi2", "df", "p") %in% names(ref)))
  expect_identical(.pv_tbl(p_value = TRUE), ref)
  expect_true(all(
    c("test_type", "statistic", "df", "p.value") %in%
      names(.pv_tbl(output = "long"))
  ))
  expect_true("p" %in% names(.pv_tbl(output = "data.frame")))
  expect_true("p" %in% names(as_structured(ref)$col_meta))
})

test_that("p_value = FALSE: the data frames are the default minus the test", {
  skip_on_cran()
  ref <- .pv_tbl(output = "data.frame")
  out <- .pv_tbl(p_value = FALSE, output = "data.frame")
  # The displayed table prints the test as its `p` column alone.
  expect_identical(names(out), setdiff(names(ref), "p"))
  # The note loses the test too.
  expect_identical(
    attr(out, "note"),
    paste(
      nb("Note. N = 1200: Female (n = 620), Male (n = 580)."),
      "Percentages are column percentages.",
      "Phi: smoking. Cram\u00e9r's V: education."
    )
  )
  expect_identical(
    structure(out, note = NULL, percent = NULL, percent_base = NULL),
    ref[names(out)]
  )

  ref_l <- .pv_tbl(output = "long")
  out_l <- .pv_tbl(p_value = FALSE, output = "long")
  expect_identical(
    names(out_l),
    setdiff(names(ref_l), c("test_type", "statistic", "df", "p.value"))
  )
  expect_identical(attr(out_l, "note"), attr(out, "note"))
  expect_identical(
    structure(out_l, note = NULL, percent = NULL, percent_base = NULL),
    ref_l[names(out_l)]
  )
})

test_that("p_value = FALSE: the console table, its typed view and glance()", {
  skip_on_cran()
  ref <- .pv_tbl()
  tbl <- .pv_tbl(p_value = FALSE)
  expect_false(any(c("test_type", "Chi2", "df", "p") %in% names(tbl)))
  expect_false(any(
    c("test_type", "chi2", "df", "p", "p_op") %in%
      names(attr(tbl, "long_data"))
  ))

  disp <- attr(tbl, "display_df")
  expect_identical(disp, attr(ref, "display_df")[names(disp)])
  expect_identical(setdiff(names(attr(ref, "display_df")), names(disp)), "p")

  s <- as_structured(tbl)
  s_ref <- as_structured(ref)
  expect_false("p" %in% names(s$col_meta))
  expect_false("p" %in% names(s$body))
  expect_false("p" %in% vapply(s$col_meta, `[[`, "", "token"))
  expect_identical(s$spanners, s_ref$spanners)
  expect_identical(s$body$.row_role, s_ref$body$.row_role)

  # The measure note is the measure's: it stays. The sentence naming the
  # test leaves with the test (it comes first, an inference before the
  # definitions).
  measure_note <- "Phi: smoking. Cram\u00e9r's V: education."
  expect_identical(attr(tbl, "assoc_note"), measure_note)
  expect_identical(
    attr(ref, "assoc_note"),
    paste("P-values: Pearson chi-squared test.", measure_note)
  )
  printed <- utils::capture.output(print(tbl))
  at <- grep("Variable", printed, fixed = TRUE)[[1L]]
  header <- printed[[at]]
  expect_match(printed[[at - 2L]], "^ +Female +Male +Total +$")
  expect_match(header, "%", fixed = TRUE)
  expect_false(grepl("\\bp\\b", header))

  gl <- broom::glance(tbl)
  expect_true(all(is.na(gl$test_type)))
  expect_true(all(is.na(gl$statistic)))
  expect_true(all(is.na(gl$p.value)))
  expect_length(gl$es_value, 2L)
  expect_false(anyNA(gl$es_value))
})

test_that("p_value = FALSE removes the p column from every rendered engine", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  skip_if_not_installed("openxlsx2")

  tt <- .pv_tbl(p_value = FALSE, output = "tinytable")
  expect_identical(
    ncol(tt@data),
    ncol(.pv_tbl(output = "tinytable")@data) - 1L
  )
  md <- strsplit(tinytable::save_tt(tt, output = "markdown"), "\n")[[1L]]
  # The groups head the top row, the labels of one line the bottom one.
  head <- paste(
    md[seq_len(which(grepl("Variable", md, fixed = TRUE))[[1L]])],
    collapse = "\n"
  )
  expect_match(head, "Female", fixed = TRUE)
  expect_match(head, "Total", fixed = TRUE)
  expect_false(grepl("| p ", head, fixed = TRUE))

  g <- .pv_tbl(p_value = FALSE, output = "gt")
  g_ref <- .pv_tbl(output = "gt")
  expect_false("p" %in% names(g[["_data"]]))
  expect_false("spn_p" %in% g[["_spanners"]]$spanner_id)
  expect_identical(
    setdiff(g_ref[["_spanners"]]$spanner_id, g[["_spanners"]]$spanner_id),
    "spn_p"
  )
  expect_identical(
    attr(g, "spicy_note"),
    sub(
      " P-values: Pearson chi-squared test.",
      "",
      attr(g_ref, "spicy_note"),
      fixed = TRUE
    )
  )

  ft <- .pv_tbl(p_value = FALSE, output = "flextable")
  expect_identical(
    ft$col_keys,
    setdiff(.pv_tbl(output = "flextable")$col_keys, "p")
  )
  ft_top <- unlist(ft$header$dataset[1L, ], use.names = FALSE)
  expect_false("p" %in% ft_top)
  expect_true(all(c("Female", "Male", "Total") %in% ft_top))

  docx <- tempfile(fileext = ".docx")
  xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(c(docx, xlsx)), add = TRUE)
  .pv_tbl(p_value = FALSE, output = "word", word_path = docx)
  cells <- officer::docx_summary(officer::read_docx(docx))
  cells <- cells[cells$content_type == "table cell", ]
  wd_top <- trimws(cells$text[cells$row_id == min(cells$row_id)])
  expect_false("p" %in% wd_top)
  expect_true(all(c("Female", "Male", "Total") %in% wd_top))

  .pv_tbl(p_value = FALSE, output = "excel", excel_path = xlsx)
  grid <- as.matrix(openxlsx2::wb_to_df(
    openxlsx2::wb_load(xlsx),
    col_names = FALSE
  ))
  xl_top <- grid[3L, ]
  expect_false("p" %in% xl_top)
  expect_true(all(c("Female", "Male", "Total") %in% xl_top))
  expect_identical(ncol(grid), 8L)

  clip <- NULL
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(x, ...) {
      clip <<- x
      invisible(NULL)
    },
    .package = "clipr"
  )
  suppressMessages(.pv_tbl(p_value = FALSE, output = "clipboard"))
  clip_top <- strsplit(strsplit(clip, "\n", fixed = TRUE)[[1L]][[2L]], "\t")[[
    1L
  ]]
  expect_false("p" %in% clip_top)
  expect_true(all(c("Female", "Male", "Total") %in% clip_top))
})

test_that("p_value = FALSE with assoc_measure = \"none\": a purely descriptive table", {
  skip_on_cran()
  tbl <- .pv_tbl(p_value = FALSE, assoc_measure = "none")
  s <- as_structured(tbl)
  expect_identical(
    unique(vapply(s$col_meta, `[[`, "", "token")),
    c("n", "pct")
  )
  # No measure, so no measure note either.
  expect_null(attr(tbl, "assoc_note"))
  expect_identical(
    names(.pv_tbl(
      p_value = FALSE,
      assoc_measure = "none",
      output = "data.frame"
    )),
    c(
      "variable",
      "label",
      "level",
      ".row_role",
      "Female n",
      "Female %",
      "Male n",
      "Male %",
      "Total n",
      "Total %"
    )
  )
  # The long output keeps its stable measure and SMD columns, all empty.
  lg <- .pv_tbl(p_value = FALSE, assoc_measure = "none", output = "long")
  es_smd <- c(
    "es_type",
    "es_value",
    "es_ci_lower",
    "es_ci_upper",
    "smd_type",
    "smd_value"
  )
  expect_identical(
    names(lg),
    c(
      "variable",
      "label",
      "level",
      ".row_role",
      "group",
      ".group_role",
      "total",
      "n",
      "pct",
      es_smd
    )
  )
  expect_true(all(is.na(lg[es_smd])))
  withr::local_options(width = 100)
  expect_snapshot(print(tbl))
})

test_that("a descriptive table leaves the engines no statistic column", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("openxlsx2")
  tt <- .pv_tbl(p_value = FALSE, assoc_measure = "none", output = "tinytable")
  expect_identical(ncol(tt@data), 7L)
  g <- .pv_tbl(p_value = FALSE, assoc_measure = "none", output = "gt")
  # No test and no measure: the note says what the numbers are, no more.
  expect_identical(
    attr(g, "spicy_note"),
    paste(
      nb("Note. N = 1200: Female (n = 620), Male (n = 580)."),
      "Percentages are column percentages."
    )
  )
  expect_identical(
    g[["_spanners"]]$spanner_id,
    c("spn_variable", paste0("spn_", c("Female", "Male", "Total"), "_n"))
  )
  ft <- .pv_tbl(p_value = FALSE, assoc_measure = "none", output = "flextable")
  expect_identical(nrow(ft$footer$dataset), 1L)
  # With no statistic left, the count of text columns taken from the
  # right is zero: the sheet stops at the last percentage (column G)
  # instead of styling an empty column beyond it.
  xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(xlsx), add = TRUE)
  .pv_tbl(
    p_value = FALSE,
    assoc_measure = "none",
    output = "excel",
    excel_path = xlsx
  )
  wb <- openxlsx2::wb_load(xlsx)
  expect_false(any(grepl("^H", wb$worksheets[[1L]]$sheet_data$cc$r)))
  expect_identical(ncol(openxlsx2::wb_to_df(wb, col_names = FALSE)), 7L)
})

test_that("p_value = FALSE keeps the SMD, which has its own switch", {
  skip_on_cran()
  # The multinomial SMD of `smoking` (three levels) needs MASS, a
  # suggestion: the no-Suggests check mode must skip, not fail.
  skip_if_not_installed("MASS")
  tbl <- .pv_tbl(p_value = FALSE, smd = TRUE)
  ref <- .pv_tbl(smd = TRUE)
  expect_false("p" %in% names(tbl))
  expect_identical(tbl$SMD, ref$SMD)
  long <- .pv_tbl(p_value = FALSE, smd = TRUE, output = "long")
  expect_true(all(c("smd_value", "smd_type") %in% names(long)))
  expect_false(anyNA(long$smd_value))
  expect_false("p.value" %in% names(long))
  expect_identical(
    as_structured(tbl)$col_meta$SMD,
    as_structured(ref)$col_meta$SMD
  )
})

test_that("p_adjust is refused when p_value = FALSE removes the p column", {
  skip_on_cran()
  expect_error(
    .pv_tbl(p_value = FALSE, p_adjust = "holm"),
    class = "spicy_invalid_input"
  )
  expect_no_error(.pv_tbl(p_value = FALSE, p_adjust = "none"))
})

test_that("p_value without `by` is ignored, with a warning when TRUE", {
  skip_on_cran()
  ref <- table_categorical(sochealth, c(smoking, education))
  expect_warning(
    out <- table_categorical(sochealth, c(smoking, education), p_value = TRUE),
    class = "spicy_ignored_arg"
  )
  expect_identical(out, ref)
  expect_no_warning(
    out <- table_categorical(sochealth, c(smoking, education), p_value = FALSE)
  )
  expect_identical(out, ref)
})

test_that("p_value is validated", {
  skip_on_cran()
  for (bad in list(NA, "no", c(TRUE, FALSE), 1)) {
    expect_error(.pv_tbl(p_value = bad), class = "spicy_invalid_input")
  }
})

test_that("correct and simulate_p are ignored without the test", {
  skip_on_cran()
  ref <- .pv_tbl(p_value = FALSE)
  expect_warning(
    out <- .pv_tbl(p_value = FALSE, correct = TRUE),
    "`correct` is ignored",
    class = "spicy_ignored_arg"
  )
  expect_identical(out, ref)
  # No Monte Carlo draw for a p-value nobody sees: the session's RNG is
  # where it was.
  set.seed(1)
  expect_warning(
    out <- .pv_tbl(p_value = FALSE, simulate_p = TRUE),
    "`simulate_p` is ignored",
    class = "spicy_ignored_arg"
  )
  after <- stats::runif(1L)
  set.seed(1)
  expect_identical(stats::runif(1L), after)
  expect_identical(out, ref)
})

# ---- test: chi-squared or Fisher's exact test (decision of 2026-10-18) ------------
#
# Oracle: gtsummary 2.6.1, not a dependency, run once on 2026-10-18:
#   tbl_summary(d[c(vars, by)], by = all_of(by), missing = "no") |> add_p()
# reading `test_name` and `p.value` of the label rows, with the label
# attributes of sochealth removed. Its rule (R/assign_tests.R, lines
# 330-357): "chisq.test.no.correct" when every expected count is at least
# 5, "fisher.test" otherwise. Every p-value below agreed with spicy's to
# the last digit printed (15 significant).

.gts_sh <- function(rows = NULL) {
  d <- as.data.frame(sochealth)
  if (is.null(rows)) d else d[rows, ]
}

.first_rows <- function(long) long[!duplicated(long$variable), ]

test_that("test = \"auto\": dense tables take the chi-squared test, as in gtsummary", {
  skip_on_cran()
  out <- .first_rows(table_categorical(
    .gts_sh(),
    c(smoking, education, physical_activity),
    by = sex,
    output = "long"
  ))
  expect_identical(out$test_type, rep("chi_squared", 3L))
  expect_equal(
    out$p.value,
    c(0.712519570026406, 0.343778176322083, 0.831676321336384),
    tolerance = 1e-10
  )
  # The chi-squared of chisq.test(correct = FALSE), complete cases.
  sh <- .gts_sh()
  ref <- stats::chisq.test(table(sh$smoking, sh$sex), correct = FALSE)
  expect_equal(out$statistic[[1L]], unname(ref$statistic), tolerance = 1e-12)
  expect_equal(out$p.value[[1L]], ref$p.value, tolerance = 1e-12)
})

test_that("test = \"auto\": an expected count below 5 takes Fisher's exact test, as in gtsummary", {
  skip_on_cran()
  d <- .gts_sh(1:40)
  tbl <- table_categorical(
    d,
    c(smoking, dentist_12m, physical_activity),
    by = sex
  )
  out <- .first_rows(table_categorical(
    d,
    c(smoking, dentist_12m, physical_activity),
    by = sex,
    output = "long"
  ))
  # Minimum expected counts: 3.6 (smoking), 5.85, 8.55.
  expect_identical(
    out$test_type,
    c("fisher_exact", "chi_squared", "chi_squared")
  )
  expect_equal(
    out$p.value,
    c(0.257949447423132, 0.564090263272185, 0.726308097640108),
    tolerance = 1e-10
  )
  expect_equal(
    out$p.value[[1L]],
    stats::fisher.test(table(d$smoking, d$sex))$p.value,
    tolerance = 1e-12
  )
  # A Fisher row has no chi-squared statistic and no degrees of freedom;
  # its association measure is unchanged.
  expect_true(is.na(out$statistic[[1L]]) && is.na(out$df[[1L]]))
  ref <- .first_rows(table_categorical(
    d,
    c(smoking, dentist_12m, physical_activity),
    by = sex,
    test = "chisq",
    output = "long"
  ))
  expect_false(anyNA(out$es_value))
  expect_identical(out$es_value, ref$es_value)
  # The note names the test of every variable, the chi-squared first.
  expect_identical(
    attr(tbl, "assoc_note"),
    paste(
      "P-values: Pearson chi-squared test (dentist_12m,",
      "physical_activity); Fisher exact test (smoking)."
    )
  )
  # The displayed table prints the p-value alone, on each header row; the
  # test type is the long output's (above), the typed view's and glance()'s.
  wide <- table_categorical(
    d,
    c(smoking, dentist_12m, physical_activity),
    by = sex,
    output = "data.frame"
  )
  expect_identical(
    intersect(names(wide), c("test_type", "Chi2", "df", "p")),
    "p"
  )
  expect_identical(
    wide$p[wide$.row_role == "factor_header"],
    out$p.value
  )
  # The typed view and glance() carry the same.
  s <- as_structured(tbl)
  hdr <- s$body$.row_role == "factor_header"
  expect_identical(
    s$col_meta$p$test_type[hdr],
    c("fisher_exact", "chi_squared", "chi_squared")
  )
  expect_true(all(is.na(s$col_meta$p$test_type[!hdr])))
  skip_if_not_installed("broom")
  gl <- broom::glance(tbl)
  expect_identical(gl$test_type[gl$variable == "smoking"], "fisher_exact")
  expect_true(is.na(gl$statistic[gl$variable == "smoking"]))
  expect_identical(gl$test_type[gl$variable == "dentist_12m"], "chi_squared")
})

test_that("Fisher's exact test of an r x c table reproduces gtsummary", {
  skip_on_cran()
  d <- .gts_sh(1:100)
  out <- .first_rows(table_categorical(
    d,
    c(self_rated_health, employment_status),
    by = education,
    output = "long"
  ))
  # 4 x 3 tables, minimum expected counts 1.40 and 1.68.
  expect_identical(out$test_type, rep("fisher_exact", 2L))
  expect_equal(
    out$p.value,
    c(0.1666469610989, 0.0490952340252815),
    tolerance = 1e-10
  )
  expect_equal(
    out$p.value[[1L]],
    stats::fisher.test(table(d$self_rated_health, d$education))$p.value,
    tolerance = 1e-12
  )
  # A 3 x 4 table.
  out34 <- .first_rows(table_categorical(
    d,
    bmi_category,
    by = age_group,
    output = "long"
  ))
  expect_identical(out34$test_type, "fisher_exact")
  expect_equal(out34$p.value, 0.601196474720587, tolerance = 1e-10)
})

test_that("a table the exact enumeration cannot handle takes the Monte Carlo test", {
  skip_on_cran()
  d <- .gts_sh(1:300)
  d$sex_age <- interaction(d$sex, d$age_group, sep = " ")
  tab <- table(d$region, d$sex_age)
  # A 6 x 8 table, minimum expected count 3.28: FEXACT gives up.
  expect_error(stats::fisher.test(tab))
  set.seed(20261018)
  tbl <- table_categorical(d, region, by = sex_age)
  set.seed(20261018)
  long <- table_categorical(d, region, by = sex_age, output = "long")
  expect_identical(unique(long$test_type), "fisher_exact_mc")
  expect_true(all(is.na(long$statistic)))
  # The same draws as a direct call under the same seed, and within
  # Monte Carlo error of a 100 000-replicate estimate (0.3036).
  set.seed(20261018)
  direct <- stats::fisher.test(tab, simulate.p.value = TRUE, B = 2000)$p.value
  expect_identical(long$p.value[[1L]], direct)
  set.seed(1)
  big <- stats::fisher.test(tab, simulate.p.value = TRUE, B = 1e5)$p.value
  expect_lt(abs(long$p.value[[1L]] - big), 4 * sqrt(big * (1 - big) / 2000))
  expect_identical(
    attr(tbl, "assoc_note"),
    "P-value: Fisher exact test (Monte Carlo, 2000 replicates)."
  )
  # `simulate_B` sets the replicates, and the note says how many.
  set.seed(5)
  b500 <- table_categorical(d, region, by = sex_age, simulate_B = 500)
  set.seed(5)
  expect_identical(
    b500$p[[1L]],
    stats::fisher.test(tab, simulate.p.value = TRUE, B = 500)$p.value
  )
  expect_match(
    attr(b500, "assoc_note"),
    "(Monte Carlo, 500 replicates)",
    fixed = TRUE
  )
})

test_that("test = \"chisq\" gives the 0.13.0 p-values, test = \"fisher\" tests every variable exactly", {
  skip_on_cran()
  d <- .gts_sh(1:40)
  vars <- c("smoking", "dentist_12m", "physical_activity")
  chisq <- .first_rows(table_categorical(
    d,
    vars,
    by = sex,
    test = "chisq",
    output = "long"
  ))
  fisher <- .first_rows(table_categorical(
    d,
    vars,
    by = sex,
    test = "fisher",
    output = "long"
  ))
  expect_identical(chisq$test_type, rep("chi_squared", 3L))
  expect_identical(fisher$test_type, rep("fisher_exact", 3L))
  for (j in seq_along(vars)) {
    tab <- table(d[[vars[[j]]]], d$sex)
    expect_equal(
      chisq$p.value[[j]],
      suppressWarnings(stats::chisq.test(tab, correct = FALSE))$p.value,
      tolerance = 1e-12
    )
    expect_equal(
      fisher$p.value[[j]],
      stats::fisher.test(tab)$p.value,
      tolerance = 1e-12
    )
  }
  expect_identical(
    attr(table_categorical(d, vars, by = sex, test = "fisher"), "assoc_note"),
    "P-values: Fisher exact test."
  )
  expect_error(
    table_categorical(d, smoking, by = sex, test = "exact"),
    class = "spicy_invalid_input"
  )
})

test_that("p_adjust adjusts the p-values the tests produced", {
  skip_on_cran()
  d <- .gts_sh(1:40)
  out <- .first_rows(table_categorical(
    d,
    c(smoking, dentist_12m, physical_activity),
    by = sex,
    p_adjust = "holm",
    output = "long"
  ))
  expect_equal(out$p_unadjusted[[1L]], 0.257949447423132, tolerance = 1e-10)
  expect_equal(out$p.value, stats::p.adjust(out$p_unadjusted, "holm"))
})

test_that("correct and simulate_p reach only the variables the chi-squared tests", {
  skip_on_cran()
  d <- .gts_sh(1:40)
  vars <- c("smoking", "dentist_12m", "physical_activity")
  # Yates on the two chi-squared 2 x 2 tables; smoking keeps its exact p.
  expect_no_warning(
    yates <- table_categorical(d, vars, by = sex, correct = TRUE)
  )
  long <- .first_rows(table_categorical(
    d,
    vars,
    by = sex,
    correct = TRUE,
    output = "long"
  ))
  expect_equal(long$p.value[[1L]], 0.257949447423132, tolerance = 1e-10)
  expect_equal(
    long$p.value[[2L]],
    stats::chisq.test(table(d$dentist_12m, d$sex), correct = TRUE)$p.value,
    tolerance = 1e-12
  )
  expect_match(
    attr(yates, "assoc_note"),
    "Fisher exact test (smoking). Yates continuity correction applied.",
    fixed = TRUE
  )
  # A simulated chi-squared is named as such; inside the list, where the
  # variables follow in parentheses, the qualifier takes a comma.
  set.seed(2)
  sim <- table_categorical(d, vars, by = sex, simulate_p = TRUE)
  expect_match(
    attr(sim, "assoc_note"),
    "Pearson chi-squared test, simulated (dentist_12m, physical_activity)",
    fixed = TRUE
  )
  # Alone, it keeps cross_tab()'s wording.
  set.seed(2)
  expect_identical(
    attr(
      table_categorical(d, dentist_12m, by = sex, simulate_p = TRUE),
      "assoc_note"
    ),
    "P-value: Pearson chi-squared test (simulated)."
  )
  # Under test = "fisher" neither reaches a variable.
  ref <- table_categorical(d, vars, by = sex, test = "fisher")
  expect_warning(
    out <- table_categorical(
      d,
      vars,
      by = sex,
      test = "fisher",
      correct = TRUE
    ),
    "`correct` is ignored when `test = \"fisher\"`",
    class = "spicy_ignored_arg"
  )
  expect_identical(out, ref)
  expect_warning(
    table_categorical(d, vars, by = sex, test = "fisher", simulate_p = TRUE),
    "`simulate_p` is ignored when `test = \"fisher\"`",
    class = "spicy_ignored_arg"
  )
})

test_that("test is ignored without `by` or without the p column", {
  skip_on_cran()
  ref <- table_categorical(sochealth, c(smoking, education))
  expect_warning(
    out <- table_categorical(sochealth, c(smoking, education), test = "fisher"),
    "`test` is ignored when `by` is not used",
    class = "spicy_ignored_arg"
  )
  expect_identical(out, ref)
  expect_no_warning(table_categorical(
    sochealth,
    c(smoking, education),
    test = "auto"
  ))
  expect_warning(
    out <- .pv_tbl(p_value = FALSE, test = "fisher"),
    "`test` is ignored when `p_value = FALSE`",
    class = "spicy_ignored_arg"
  )
  expect_identical(out, .pv_tbl(p_value = FALSE))
})

test_that("Fisher's exact test runs on whole-number weights and not on fractional ones", {
  skip_on_cran()
  d <- data.frame(
    x = factor(c("a", "a", "b", "b", "a", "b")),
    g = factor(c("u", "v", "u", "v", "v", "u")),
    w = c(5, 1, 1, 6, 2, 1)
  )
  # Frequency weights: the weighted table is the table of counts.
  out <- .first_rows(table_categorical(
    d,
    x,
    by = g,
    weights = w,
    output = "long"
  ))
  expanded <- d[rep(seq_len(nrow(d)), d$w), ]
  expect_identical(out$test_type, "fisher_exact")
  expect_equal(
    out$p.value,
    stats::fisher.test(table(expanded$x, expanded$g))$p.value,
    tolerance = 1e-12
  )
  # Fractional weights: "auto" keeps the chi-squared, with a warning, and
  # "fisher" is an error.
  d$w <- d$w / 3
  expect_warning(
    frac <- table_categorical(d, x, by = g, weights = w, output = "long"),
    class = "spicy_fallback"
  )
  expect_identical(unique(frac$test_type), "chi_squared")
  expect_false(anyNA(frac$p.value))
  expect_equal(
    frac$p.value,
    table_categorical(
      d,
      x,
      by = g,
      weights = w,
      test = "chisq",
      output = "long"
    )$p.value
  )
  expect_error(
    table_categorical(d, x, by = g, weights = w, test = "fisher"),
    class = "spicy_unsupported"
  )
})

test_that("the test reads the observed table: no (Missing) level, no empty level", {
  skip_on_cran()
  d <- .gts_sh(1:40)
  # drop_na = FALSE shows a (Missing) level; the test is the complete
  # cases' all the same.
  d$smoking[1:3] <- NA
  shown <- .first_rows(table_categorical(d, smoking, by = sex, output = "long"))
  cc <- d[!is.na(d$smoking), ]
  expect_identical(shown$test_type, "fisher_exact")
  expect_equal(
    shown$p.value,
    stats::fisher.test(table(cc$smoking, cc$sex))$p.value,
    tolerance = 1e-12
  )
  # A declared level nobody holds has no expected count to be small: the
  # dense table keeps the chi-squared (gtsummary's table() keeps the empty
  # row and would take the exact test).
  sh <- .gts_sh()
  sh$sex <- factor(sh$sex, levels = c("Female", "Male", "Other"))
  dense <- .first_rows(table_categorical(
    sh,
    smoking,
    by = sex,
    output = "long"
  ))
  expect_identical(dense$test_type, "chi_squared")
  expect_equal(dense$p.value, 0.712519570026406, tolerance = 1e-10)
})

test_that("a variable with nothing to test carries no test type", {
  skip_on_cran()
  d <- data.frame(
    x = factor(c("a", "a", "a", "a")),
    y = factor(c("a", "b", "a", "b")),
    g = factor(c("u", "v", "u", "v"))
  )
  out <- .first_rows(table_categorical(d, c(x, y), by = g, output = "long"))
  expect_true(is.na(out$test_type[[1L]]) && is.na(out$p.value[[1L]]))
  expect_identical(out$test_type[[2L]], "fisher_exact")
  # One test ran: the note names it alone, with no list of variables, after
  # the one p-value the table shows.
  expect_match(
    attr(table_categorical(d, c(x, y), by = g), "assoc_note"),
    "P-value: Fisher exact test.",
    fixed = TRUE
  )
  # No test ran: no sentence, and no test type in the typed view.
  none <- table_categorical(d, x, by = g)
  expect_null(attr(none, "assoc_note"))
  expect_true(all(is.na(as_structured(none)$col_meta$p$test_type)))
})

test_that("the test helpers read the table cross_tab() tests", {
  skip_on_cran()
  set.seed(3)
  d <- data.frame(
    x = factor(sample(c("a", "b", "c"), 200, replace = TRUE)),
    g = factor(sample(c("u", "v"), 200, replace = TRUE)),
    w = stats::runif(200, 0.2, 3)
  )
  d$w[c(2, 9)] <- NA
  tab <- spicy:::.cat_test_table(d$x, d$g, d$w, rescale = TRUE)
  ct <- suppressWarnings(spicy::cross_tab(
    d$x,
    d$g,
    weights = d$w,
    rescale = TRUE
  ))
  expect_equal(
    unname(suppressWarnings(stats::chisq.test(tab, correct = FALSE))$statistic),
    attr(ct, "chi2"),
    tolerance = 1e-12
  )
  expect_equal(sum(tab), 198)
  expect_identical(spicy:::.cat_resolve_test(tab, "chisq"), "chisq")
  expect_identical(spicy:::.cat_resolve_test(tab, "fisher"), "fisher")
  expect_identical(
    spicy:::.cat_resolve_test(matrix(c(5, 5, 5, 5), 2), "auto"),
    "chisq"
  )
  expect_identical(
    spicy:::.cat_resolve_test(matrix(c(5, 5, 5, 4), 2), "auto"),
    "fisher"
  )
})

test_that("the note names the tests in French", {
  withr::local_options(spicy.language = "fr")
  d <- .gts_sh(1:40)
  expect_identical(
    attr(
      table_categorical(
        d,
        c(smoking, dentist_12m, physical_activity),
        by = sex
      ),
      "assoc_note"
    ),
    paste0(
      nb("Valeurs p\u00a0: test du khi-deux de Pearson "),
      "(dentist_12m, physical_activity)\u00a0; test exact de Fisher (smoking)."
    )
  )
  d300 <- .gts_sh(1:300)
  d300$sex_age <- interaction(d300$sex, d300$age_group, sep = " ")
  set.seed(1)
  expect_identical(
    attr(table_categorical(d300, region, by = sex_age), "assoc_note"),
    nb(
      "Valeur p\u00a0: test exact de Fisher (Monte-Carlo, 2000 r\u00e9plications)."
    )
  )
})

test_that("the note names the test after the p-values, singular for one", {
  skip_on_cran()
  set.seed(11)
  d <- data.frame(
    g = factor(rep(c("A", "B"), 40L)),
    x = factor(sample(c("no", "yes"), 80L, TRUE)),
    y = factor(sample(c("lo", "mid", "hi"), 80L, TRUE)),
    k = factor(rep("same", 80L))
  )
  note <- function(...) {
    attr(
      suppressWarnings(table_categorical(
        d,
        by = g,
        assoc_measure = "none",
        ...
      )),
      "note"
    )
  }
  # The sample size and the direction of the percentages come first.
  lead <- nb(
    "Note. N = 80: A (n = 40), B (n = 40). Percentages are column percentages. "
  )
  expect_identical(
    note(select = c(x, y)),
    paste0(lead, "P-values: Pearson chi-squared test.")
  )
  expect_identical(
    note(select = x),
    paste0(lead, "P-value: Pearson chi-squared test.")
  )
  # A variable without a test shows no p-value: one p-value in the table.
  expect_identical(
    note(select = c(x, k)),
    paste0(lead, "P-value: Pearson chi-squared test.")
  )
  # The list of the tests, and its separator, are unchanged.
  expect_identical(
    note(select = c(x, y), test = "midp"),
    paste0(
      lead,
      "P-values: Pearson chi-squared test (y); Fisher mid-p test (x)."
    )
  )
  withr::local_options(spicy.language = "fr")
  lead <- nb(
    "Note. N = 80\u00a0: A (n = 40), B (n = 40). Pourcentages en colonne. "
  )
  expect_identical(
    note(select = c(x, y)),
    paste0(lead, nb("Valeurs p\u00a0: test du khi-deux de Pearson."))
  )
  expect_identical(
    note(select = x),
    paste0(lead, nb("Valeur p\u00a0: test du khi-deux de Pearson."))
  )
  expect_identical(
    note(select = c(x, y), test = "midp"),
    paste0(
      lead,
      nb("Valeurs p\u00a0: test du khi-deux de Pearson (y)\u00a0; "),
      "test mid-p de Fisher (x)."
    )
  )
})

test_that("the Monte Carlo exact test takes a comma inside a list of tests", {
  skip_on_cran()
  # The 20 x 2 table of x overflows FEXACT; y's does not.
  k <- c(6, 5, 7, 4, 6, 8, 5, 6, 7, 3, 6, 5, 4, 7, 6, 5, 8, 6, 5, 4)
  d <- data.frame(
    g = factor(rep(sprintf("g%02d", 1:20), each = 200L)),
    x = factor(unlist(lapply(k, function(m) {
      c(rep("yes", m), rep("no", 200 - m))
    }))),
    y = factor(rep(c("yes", "no"), 2000L))
  )
  set.seed(9)
  expect_identical(
    attr(table_categorical(d, c(x, y), by = g, test = "fisher"), "assoc_note"),
    paste(
      "P-values: Fisher exact test (y); Fisher exact test, Monte",
      "Carlo with 2000 replicates (x)."
    )
  )
  withr::local_options(spicy.language = "fr")
  set.seed(9)
  expect_identical(
    attr(table_categorical(d, c(x, y), by = g, test = "fisher"), "assoc_note"),
    paste0(
      nb("Valeurs p\u00a0: test exact de Fisher (y)\u00a0; test "),
      "exact de Fisher, Monte-Carlo avec 2000 r\u00e9plications (x)."
    )
  )
})

# smoking takes Fisher's exact test, the two others the chi-squared; smoking
# loses one value, dentist_12m two.
.comma_label_tbl <- function(label) {
  d <- .gts_sh(1:40)
  d$smoking[3] <- NA
  d$dentist_12m[1:2] <- NA
  table_categorical(
    d,
    c(smoking, dentist_12m, physical_activity),
    by = sex,
    drop_na = TRUE,
    labels = c(dentist_12m = label)
  )
}

test_that("a label with a comma turns its list in a note to semicolons", {
  skip_on_cran()
  assoc <- function() {
    attr(
      table_categorical(
        .gts_sh(),
        c(smoking, education, self_rated_health),
        by = sex,
        labels = c(education = "Education, highest level")
      ),
      "assoc_note"
    )
  }
  out <- .comma_label_tbl("Dentist, past 12 months")
  expect_identical(
    attr(out, "assoc_note"),
    paste(
      "P-values: Pearson chi-squared test (Dentist, past 12 months;",
      "physical_activity); Fisher exact test (smoking)."
    )
  )
  expect_match(
    attr(out, "note"),
    "Missing values removed: 1 for smoking; 2 for Dentist, past 12 months.",
    fixed = TRUE
  )
  expect_match(
    assoc(),
    "Phi: smoking. Cram\u00e9r's V: Education, highest level; self_rated_health.",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  out <- .comma_label_tbl("Dentist, past 12 months")
  expect_identical(
    attr(out, "assoc_note"),
    paste0(
      nb("Valeurs p\u00a0: test du khi-deux de Pearson (Dentist, "),
      "past 12 months\u00a0; physical_activity)\u00a0; test exact de Fisher ",
      "(smoking)."
    )
  )
  expect_match(
    attr(out, "note"),
    paste0(
      "Valeurs manquantes retir\u00e9es\u00a0: 1 pour smoking\u00a0; 2 pour ",
      "Dentist, past 12 months."
    ),
    fixed = TRUE
  )
  expect_match(
    assoc(),
    paste0(
      "Phi\u00a0: smoking. V de Cram\u00e9r\u00a0: Education, ",
      "highest level\u00a0; self_rated_health."
    ),
    fixed = TRUE
  )
})

test_that("labels without a comma keep the comma join in the notes", {
  skip_on_cran()
  out <- .comma_label_tbl("Dentist in the past 12 months")
  expect_identical(
    attr(out, "assoc_note"),
    paste(
      "P-values: Pearson chi-squared test (Dentist in the past 12",
      "months, physical_activity); Fisher exact test (smoking)."
    )
  )
  expect_match(
    attr(out, "note"),
    "Missing values removed: 1 for smoking, 2 for Dentist in the past 12 months.",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  out <- .comma_label_tbl("Dentist in the past 12 months")
  expect_identical(
    attr(out, "assoc_note"),
    paste0(
      nb("Valeurs p\u00a0: test du khi-deux de Pearson (Dentist "),
      "in the past 12 months, physical_activity)\u00a0; test exact de Fisher ",
      "(smoking)."
    )
  )
  expect_match(
    attr(out, "note"),
    paste0(
      "Valeurs manquantes retir\u00e9es\u00a0: 1 pour smoking, 2 pour Dentist ",
      "in the past 12 months."
    ),
    fixed = TRUE
  )
})

# ---- test = "midp" and "n1": the tests of a 2 x 2 table ---------------------------
#
# Complement of the decision of 2026-10-18. Oracles: the research memo of
# that day, its values reproduced in base R and against exact2x2, epitools,
# DescTools (the N-1 statistic, to 1e-12) and contingencytables, none of them
# a dependency. The mid-p is the probability-ordered one, ties at half weight
# (Fagerland, Lydersen & Laake 2017, Eq. 1.12 and section 4.4.6; Lydersen,
# Fagerland & Laake 2009, Eq. 12); the N-1 statistic is Pearson's times
# (N - 1) / N (Campbell 2007).

# A data frame whose table of `g` (rows) by `x` (columns) is a b / c d.
.mp_2x2 <- function(a, b, c, d) {
  data.frame(
    g = factor(rep(c("g1", "g1", "g2", "g2"), c(a, b, c, d)), c("g1", "g2")),
    x = factor(
      rep(c("yes", "no", "yes", "no"), c(a, b, c, d)),
      c("yes", "no")
    )
  )
}

# The test row of that table under `test`.
.mp_row <- function(v, test) {
  table_categorical(
    .mp_2x2(v[[1L]], v[[2L]], v[[3L]], v[[4L]]),
    x,
    by = g,
    test = test,
    output = "long"
  )[1L, ]
}

# A binary variable, a dense and a sparse three-level one, two groups of 30.
.mp_mixed <- function() {
  data.frame(
    g = factor(rep(c("a", "b"), each = 30L)),
    x = factor(rep(c("yes", "no", "yes", "no"), c(12, 18, 5, 25))),
    z = factor(rep(c("u", "v", "w", "u", "v", "w"), c(10, 10, 10, 8, 12, 10))),
    w = factor(rep(c("r", "s", "t", "r", "s", "t"), c(1, 2, 27, 0, 3, 27)))
  )
}

test_that("test = \"midp\" reproduces the published Fisher mid-p values", {
  skip_on_cran()
  pins <- list(
    # Fagerland et al. 2017: tea (p. 100), epinephrine (Table 4.12), GADA
    # (p. 102), CHRNA4 (Table 4.15); the last two have unequal margins.
    list(c(3, 1, 1, 3), 0.2571428571),
    list(c(1, 33, 7, 27), 0.02965625843),
    list(c(9, 4, 4, 10), 0.03914177672),
    list(c(0, 16, 15, 57), 0.0446596912),
    # Campbell 2007, Table I(b), and a dense table.
    list(c(4, 16, 1, 21), 0.1118332887),
    list(c(30, 20, 18, 32), 0.01805544078),
    # The observed table is the most probable one.
    list(c(5, 5, 5, 5), 0.8281408993)
  )
  for (pin in pins) {
    out <- .mp_row(pin[[1L]], "midp")
    info <- paste(pin[[1L]], collapse = " ")
    expect_identical(out$test_type, "fisher_midp", info = info)
    expect_equal(out$p.value, pin[[2L]], tolerance = 1e-9, info = info)
    # An exact test: no chi-squared statistic, no degrees of freedom.
    expect_true(is.na(out$statistic) && is.na(out$df), info = info)
  }
  expect_identical(
    attr(
      table_categorical(.mp_2x2(3, 1, 1, 3), x, by = g, test = "midp"),
      "assoc_note"
    ),
    "P-value: Fisher mid-p test."
  )
})

test_that("the mid-p reads ties within fisher.test()'s tolerance: a table and its mirror agree", {
  skip_on_cran()
  # 2 36 / 8 30 and its mirror are as probable as each other. An exact
  # comparison gave 0.0680 and 0.0320 in contingencytables 3.1.0; 3.1.1 agrees.
  p <- .mp_row(c(2, 36, 8, 30), "midp")$p.value
  expect_equal(p, 0.0499865594, tolerance = 1e-9)
  expect_identical(.mp_row(c(8, 30, 2, 36), "midp")$p.value, p)
  # Transposed: the groups as the variable, the variable as the groups.
  tr <- table_categorical(
    .mp_2x2(2, 36, 8, 30),
    g,
    by = x,
    test = "midp",
    output = "long"
  )
  expect_equal(tr$p.value[[1L]], p, tolerance = 1e-12)
  for (v in list(c(9, 4, 4, 10), c(0, 16, 15, 57), c(4, 16, 1, 21))) {
    tab <- matrix(v, 2L, byrow = TRUE)
    ref <- spicy:::.cat_midp_p(tab)
    expect_equal(spicy:::.cat_midp_p(t(tab)), ref, tolerance = 1e-12)
    expect_equal(spicy:::.cat_midp_p(tab[2:1, ]), ref, tolerance = 1e-12)
  }
})

test_that("the central mid-p coincides at equal margins and nowhere else", {
  skip_on_cran()
  # Twice the smaller one-sided mid-p (exact2x2, epitools; Agresti 2019,
  # p. 49): documented, not computed by spicy.
  central <- function(v) {
    tab <- matrix(v, 2L, byrow = TRUE)
    m <- sum(tab[, 1L])
    n <- sum(tab[, 2L])
    k <- sum(tab[1L, ])
    a <- tab[1L, 1L]
    f <- stats::dhyper(a, m, n, k)
    lower <- stats::phyper(a, m, n, k) - 0.5 * f
    upper <- stats::phyper(a - 1, m, n, k, lower.tail = FALSE) - 0.5 * f
    min(1, 2 * min(lower, upper))
  }
  # Equal row totals: tea, epinephrine, the dense table, the tie table.
  equal <- list(
    c(3, 1, 1, 3),
    c(1, 33, 7, 27),
    c(30, 20, 18, 32),
    c(2, 36, 8, 30)
  )
  for (v in equal) {
    expect_equal(.mp_row(v, "midp")$p.value, central(v), tolerance = 1e-12)
  }
  # Unequal margins: GADA 0.0391 against 0.0468, CHRNA4 0.0447 against
  # 0.0364.
  expect_equal(central(c(9, 4, 4, 10)), 0.04678786338, tolerance = 1e-9)
  expect_equal(central(c(0, 16, 15, 57)), 0.03641394686, tolerance = 1e-9)
  expect_gt(
    abs(.mp_row(c(9, 4, 4, 10), "midp")$p.value - 0.04678786338),
    0.007
  )
  expect_gt(
    abs(.mp_row(c(0, 16, 15, 57), "midp")$p.value - 0.03641394686),
    0.008
  )
  # Equal margins, the most probable table: 0.828 against 1.
  expect_equal(central(c(5, 5, 5, 5)), 1, tolerance = 1e-12)
  expect_equal(
    .mp_row(c(5, 5, 5, 5), "midp")$p.value,
    0.8281408993,
    tolerance = 1e-9
  )
})

test_that("test = \"n1\" is the N-1 chi-squared of Campbell (2007)", {
  skip_on_cran()
  # Campbell's Table I(b): X2 = 2.3858, N-1 p = 0.1270 (Busing et al. 2016).
  out <- .mp_row(c(4, 16, 1, 21), "n1")
  expect_identical(out$test_type, "n1_chi_squared")
  expect_equal(out$statistic, 2.329041769, tolerance = 1e-9)
  expect_identical(out$df, 1)
  expect_equal(out$p.value, 0.1269800217, tolerance = 1e-9)
  expect_equal(
    .mp_row(c(30, 20, 18, 32), "n1")$p.value,
    0.0168537629,
    tolerance = 1e-9
  )
  expect_equal(
    .mp_row(c(9, 4, 4, 10), "n1")$p.value,
    0.03815109231,
    tolerance = 1e-9
  )
  # Pearson's statistic times (N - 1) / N, and the Mantel-Haenszel form
  # (n11 - E)^2 / V of a single 2 x 2 table.
  tab <- matrix(c(4, 16, 1, 21), 2L, byrow = TRUE)
  pearson <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
  expect_equal(
    out$statistic,
    unname(pearson$statistic) * 41 / 42,
    tolerance = 1e-12
  )
  r <- rowSums(tab)
  s <- colSums(tab)
  n <- sum(tab)
  mh <- (tab[1L, 1L] - r[[1L]] * s[[1L]] / n)^2 /
    (prod(r, s) / (n^2 * (n - 1)))
  expect_equal(out$statistic, mh, tolerance = 1e-12)
  expect_identical(
    attr(
      table_categorical(.mp_2x2(4, 16, 1, 21), x, by = g, test = "n1"),
      "assoc_note"
    ),
    "P-value: N\u22121 chi-squared test."
  )
})

test_that("Campbell's rule sends a table with an expected count below 1 to Fisher's exact test", {
  skip_on_cran()
  # 2 1 / 1 20: smallest expected count 0.375.
  out <- .mp_row(c(2, 1, 1, 20), "n1")
  expect_identical(out$test_type, "fisher_exact")
  expect_equal(out$p.value, 0.03162055336, tolerance = 1e-9)
  expect_true(is.na(out$statistic) && is.na(out$df))
  # One table, two variables: x's smallest expected count is 2.38, y's
  # 0.95. Each takes its test, and the note names both.
  d <- .mp_2x2(4, 16, 1, 21)
  d$y <- factor(rep(c("yes", "no", "no"), c(2, 18, 22)), c("yes", "no"))
  tbl <- table_categorical(d, c(x, y), by = g, test = "n1")
  long <- .first_rows(table_categorical(
    d,
    c(x, y),
    by = g,
    test = "n1",
    output = "long"
  ))
  expect_identical(long$test_type, c("n1_chi_squared", "fisher_exact"))
  expect_equal(
    long$p.value[[2L]],
    stats::fisher.test(table(d$y, d$g))$p.value,
    tolerance = 1e-12
  )
  expect_identical(
    attr(tbl, "assoc_note"),
    "P-values: N\u22121 chi-squared test (x); Fisher exact test (y)."
  )
  # The rule at its boundary: an expected count of exactly 1 keeps the
  # N-1 test.
  expect_identical(
    spicy:::.cat_resolve_test(matrix(c(1, 1, 9, 9), 2L), "n1"),
    "n1"
  )
  expect_identical(
    spicy:::.cat_resolve_test(matrix(c(1, 0, 9, 10), 2L), "n1"),
    "fisher"
  )
})

test_that("midp and n1 test 2 x 2 tables only; a larger table follows auto", {
  skip_on_cran()
  d <- .mp_mixed()
  auto <- .first_rows(table_categorical(
    d,
    c(x, z, w),
    by = g,
    output = "long"
  ))
  # z is dense (expected counts 9 to 11), w sparse (0.5).
  expect_identical(
    auto$test_type,
    c("chi_squared", "chi_squared", "fisher_exact")
  )
  midp <- .first_rows(table_categorical(
    d,
    c(x, z, w),
    by = g,
    test = "midp",
    output = "long"
  ))
  n1 <- .first_rows(table_categorical(
    d,
    c(x, z, w),
    by = g,
    test = "n1",
    output = "long"
  ))
  expect_identical(
    midp$test_type,
    c("fisher_midp", "chi_squared", "fisher_exact")
  )
  expect_identical(
    n1$test_type,
    c("n1_chi_squared", "chi_squared", "fisher_exact")
  )
  expect_false(anyNA(auto$p.value))
  expect_identical(midp$p.value[2:3], auto$p.value[2:3])
  expect_identical(n1$p.value[2:3], auto$p.value[2:3])
  # The note names the test of each variable (the measure, Phi or
  # Cramer's V, would add a sentence of its own).
  expect_identical(
    attr(
      table_categorical(
        d,
        c(x, z, w),
        by = g,
        test = "midp",
        assoc_measure = "none"
      ),
      "assoc_note"
    ),
    paste(
      "P-values: Pearson chi-squared test (z); Fisher exact test",
      "(w); Fisher mid-p test (x)."
    )
  )
  expect_identical(
    attr(
      table_categorical(
        d,
        c(x, z),
        by = g,
        test = "n1",
        assoc_measure = "none"
      ),
      "assoc_note"
    ),
    "P-values: Pearson chi-squared test (z); N\u22121 chi-squared test (x)."
  )
  # A binary variable by three groups is not 2 x 2 either.
  d3 <- data.frame(
    g = factor(rep(c("a", "b", "c"), each = 20L)),
    x = factor(rep(c("yes", "no"), 30L))
  )
  three <- table_categorical(d3, x, by = g, test = "midp", output = "long")
  expect_identical(unique(three$test_type), "chi_squared")
  expect_false(anyNA(three$p.value))
  expect_identical(
    three$p.value,
    table_categorical(d3, x, by = g, output = "long")$p.value
  )
})

test_that("a table with an empty row or column gets no test under midp and n1", {
  skip_on_cran()
  # x is observed at one level: its table has an empty row.
  d <- data.frame(
    g = factor(rep(c("a", "b"), each = 5L)),
    x = factor(rep("yes", 10L), levels = c("yes", "no")),
    y = factor(rep(c("yes", "no"), 5L))
  )
  for (tt in c("midp", "n1")) {
    out <- .first_rows(table_categorical(
      d,
      c(x, y),
      by = g,
      test = tt,
      output = "long"
    ))
    expect_true(
      is.na(out$p.value[[1L]]) && is.na(out$test_type[[1L]]),
      info = tt
    )
    expect_false(is.na(out$p.value[[2L]]), info = tt)
  }
  # The helper refuses such a table whatever the test: the mid-p would
  # report 0.5 there, and Fisher's exact test 1.
  tab <- matrix(c(0, 0, 5, 7), 2L)
  for (kind in c("midp", "n1", "fisher")) {
    res <- spicy:::.cat_run_test(tab, kind, 2000L)
    expect_true(is.na(res$p) && is.na(res$type), info = kind)
  }
})

test_that("p_adjust adjusts the mid-p values", {
  skip_on_cran()
  d <- .mp_2x2(9, 4, 4, 10)
  # A second variable on the same 13 + 14 respondents.
  d$y <- factor(rep(c("yes", "no", "yes", "no"), c(3, 10, 1, 13)))
  out <- .first_rows(table_categorical(
    d,
    c(x, y),
    by = g,
    test = "midp",
    p_adjust = "holm",
    output = "long"
  ))
  expect_equal(out$p_unadjusted[[1L]], 0.03914177672, tolerance = 1e-9)
  expect_equal(out$p.value, stats::p.adjust(out$p_unadjusted, "holm"))
  expect_true(out$p.value[[1L]] > out$p_unadjusted[[1L]])
  expect_match(
    attr(
      table_categorical(d, c(x, y), by = g, test = "midp", p_adjust = "holm"),
      "assoc_note"
    ),
    "P-values: Fisher mid-p test. Adjusted for 2 tests (Holm method).",
    fixed = TRUE
  )
})

test_that("correct is ignored under midp and n1; simulate_p reaches a larger table", {
  skip_on_cran()
  d <- .mp_mixed()
  for (tt in c("midp", "n1")) {
    ref <- table_categorical(d, c(x, z), by = g, test = tt)
    expect_warning(
      out <- table_categorical(d, c(x, z), by = g, test = tt, correct = TRUE),
      sprintf("`correct` is ignored when `test = \"%s\"`", tt),
      class = "spicy_ignored_arg"
    )
    expect_identical(out, ref)
  }
  # The Monte Carlo p-value of the chi-squared still reaches z, named with
  # a comma inside the list.
  set.seed(4)
  sim <- table_categorical(
    d,
    c(x, z),
    by = g,
    test = "midp",
    simulate_p = TRUE,
    assoc_measure = "none"
  )
  expect_identical(
    attr(sim, "assoc_note"),
    paste(
      "P-values: Pearson chi-squared test, simulated (z); Fisher",
      "mid-p test (x)."
    )
  )
})

test_that("the mid-p needs counts; under weights Campbell's rule gives way to the N-1 test", {
  skip_on_cran()
  d <- data.frame(
    x = factor(c("a", "a", "b", "b", "a", "b")),
    g = factor(c("u", "v", "u", "v", "v", "u")),
    w = c(5, 1, 1, 6, 2, 1)
  )
  # Frequency weights: the mid-p of the expanded data.
  expanded <- d[rep(seq_len(nrow(d)), d$w), ]
  weighted <- table_categorical(
    d,
    x,
    by = g,
    weights = w,
    test = "midp",
    output = "long"
  )
  expect_false(anyNA(weighted$p.value))
  expect_equal(
    weighted$p.value,
    table_categorical(
      expanded,
      x,
      by = g,
      test = "midp",
      output = "long"
    )$p.value,
    tolerance = 1e-12
  )
  # Fractional weights: the mid-p has no counts to condition on.
  d$w <- d$w / 3
  expect_error(
    table_categorical(d, x, by = g, weights = w, test = "midp"),
    class = "spicy_unsupported"
  )
  # Fractional weights and a smallest expected count of 0.76: Fisher's
  # exact test is out of reach, so the N-1 test stays, with a warning.
  f <- data.frame(
    x = factor(c("a", "a", "b", "b")),
    g = factor(c("u", "v", "u", "v")),
    w = c(2.5, 0.2, 0.3, 7)
  )
  expect_warning(
    out <- table_categorical(
      f,
      x,
      by = g,
      weights = w,
      test = "n1",
      output = "long"
    ),
    "N-1 chi-squared test although an expected count is below 1",
    class = "spicy_fallback"
  )
  tab <- matrix(c(2.5, 0.3, 0.2, 7), 2L)
  x2 <- unname(
    suppressWarnings(stats::chisq.test(tab, correct = FALSE))$statistic
  )
  expect_identical(unique(out$test_type), "n1_chi_squared")
  expect_equal(unique(out$statistic), x2 * 9 / 10, tolerance = 1e-12)
})

test_that("the notes name the 2 x 2 tests in French", {
  skip_on_cran()
  withr::local_options(spicy.language = "fr")
  d <- .mp_2x2(4, 16, 1, 21)
  d$y <- factor(rep(c("yes", "no", "no"), c(2, 18, 22)), c("yes", "no"))
  expect_identical(
    attr(table_categorical(d, c(x, y), by = g, test = "n1"), "assoc_note"),
    paste0(
      nb("Valeurs p\u00a0: test du khi-deux N\u22121 (x)\u00a0; "),
      "test exact de Fisher (y)."
    )
  )
  expect_identical(
    attr(
      table_categorical(.mp_2x2(3, 1, 1, 3), x, by = g, test = "midp"),
      "assoc_note"
    ),
    nb("Valeur p\u00a0: test mid-p de Fisher.")
  )
  set.seed(4)
  expect_identical(
    attr(
      table_categorical(
        .mp_mixed(),
        c(x, z),
        by = g,
        test = "midp",
        simulate_p = TRUE,
        assoc_measure = "none"
      ),
      "assoc_note"
    ),
    paste0(
      nb("Valeurs p\u00a0: test du khi-deux de Pearson, "),
      "simul\u00e9 (z)\u00a0; test mid-p de Fisher (x)."
    )
  )
})

# ---- a label that closes its own sentence ---------------------------------

test_that("a sentence ending on a label with its own mark closes once", {
  skip_on_cran()
  # The helper: "?." and "!." keep the label's mark, ".." one point, at a
  # sentence end only; an ellipsis keeps its three points.
  expect_identical(
    .note_end_marks("Phi: Do you smoke?. V: Level!. W: approx.. End."),
    "Phi: Do you smoke? V: Level! W: approx. End."
  )
  expect_identical(
    .note_end_marks("Wait... then (Is it?). Done?."),
    "Wait... then (Is it?). Done?"
  )
  set.seed(4)
  n <- 60
  d <- data.frame(
    smoke = factor(sample(c("no", "yes"), n, TRUE)),
    educ = factor(sample(c("low", "mid", "high"), n, TRUE)),
    sex = factor(sample(c("F", "M"), n, TRUE))
  )
  labs <- c(smoke = "Do you smoke?", educ = "Highest level!")
  for (lang in c("en", "fr")) {
    withr::local_options(spicy.language = lang)
    note <- attr(
      table_categorical(d, c(smoke, educ), by = sex, labels = labs),
      "note"
    )
    # Each association item ends on the label's own mark, the no-break
    # space of the French colon in place.
    for (item in list(
      c("phi", "Do you smoke?"),
      c("cramer_v", "Highest level!")
    )) {
      expect_match(
        note,
        sub(
          "[.]$",
          "",
          spicy_fmt(
            "note_assoc_measure_item",
            .assoc_label(item[[1L]]),
            item[[2L]]
          )
        ),
        fixed = TRUE,
        info = lang
      )
    }
    expect_no_match(note, "?.", fixed = TRUE)
    expect_no_match(note, "!.", fixed = TRUE)
    # "No data for X." with a label that ends on a point of its own.
    d0 <- d
    d0$late <- factor(NA, levels = c("a", "b"))
    none <- attr(
      table_categorical(
        d0,
        c(smoke, late),
        labels = c(late = "Score, approx."),
        drop_na = TRUE
      ),
      "note"
    )
    expect_match(none, spicy_fmt("note_no_data", "Score, approx"), fixed = TRUE)
    expect_no_match(none, "approx..", fixed = TRUE)
  }
  # The user's words are printed as typed.
  typed <- table_categorical(
    d,
    c(smoke, educ),
    by = sex,
    labels = labs,
    note_add = "Data: survey.."
  )
  expect_true(endsWith(attr(typed, "note"), "Data: survey.."))
  expect_identical(
    attr(table_categorical(d, smoke, note = "Source.."), "note"),
    "Note. Source.."
  )
})

# ---- The sample size, the base of the percentages, the Total rule ---------
#
# Decisions of 2026-10-28 (dev/decisions/2026-10-28-note-effectif.md): the
# note opens on N, under `by` with the n of each group column, then says
# the direction of the percentages under `by`; `percent_base = "valid"`
# (the default) computes the percentages on the observed values, the
# `(Missing)` row keeping its count and no percentage, with no sentence;
# a thin rule sits above each Total row.

.ss_data <- function() {
  set.seed(42)
  n <- 60L
  d <- data.frame(
    g = factor(sample(c("Women", "Men"), n, TRUE), levels = c("Women", "Men")),
    g3 = factor(sample(c("a", "b", "c"), n, TRUE)),
    x = factor(
      sample(c("no", "yes"), n, TRUE, prob = c(0.6, 0.4)),
      levels = c("no", "yes")
    ),
    y = factor(sample(c("lo", "mid", "hi"), n, TRUE), c("lo", "mid", "hi")),
    w = round(stats::runif(n, 0.5, 2), 2)
  )
  d$x[c(3L, 11L, 25L, 40L, 52L, 58L)] <- NA
  d$g_na <- d$g
  d$g_na[c(7L, 19L)] <- NA
  d
}

.ss_note <- function(x) attr(x, "note", exact = TRUE)

# The note of a table with `by`, with no test and no measure to name.
.ss_by <- function(d, ...) {
  .ss_note(table_categorical(
    d,
    ...,
    p_value = FALSE,
    assoc_measure = "none"
  ))
}

test_that("the note opens on the sample size, without by", {
  skip_on_cran()
  d <- .ss_data()
  expect_identical(.ss_note(table_categorical(d, y)), nb("Note. N = 60."))
  # The `(Missing)` row shows the base itself: no sentence for it.
  shown <- table_categorical(d, x)
  expect_identical(.ss_note(shown), nb("Note. N = 60."))
  expect_true(.ss_note(shown) %in% utils::capture.output(print(shown)))
  # One N per table: the missing values of a variable are in its
  # `(Missing)` row, or in the note under `drop_na = TRUE`.
  expect_identical(
    .ss_note(table_categorical(d, c(x, y), drop_na = TRUE)),
    nb("Note. N = 60. Missing values removed: 6 for x.")
  )
  # A Total row gives the base of each variable; the sentence stays.
  expect_identical(
    .ss_note(table_categorical(d, y, total_row = TRUE)),
    nb("Note. N = 60.")
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(.ss_note(table_categorical(d, y)), nb("Note. N = 60."))
  expect_identical(
    .ss_note(table_categorical(d, x, by = g, p_value = FALSE)),
    sprintf(
      nb(
        "Note. N = 60\u00a0: Women (n = %d), Men (n = %d). Pourcentages en colonne."
      ),
      sum(d$g == "Women"),
      sum(d$g == "Men")
    )
  )
})

test_that("under by, the note gives N and the n of each group column", {
  skip_on_cran()
  d <- .ss_data()
  n_of <- function(g) as.vector(table(g, useNA = "ifany"))
  two <- table_categorical(
    d,
    y,
    by = g,
    p_value = FALSE,
    assoc_measure = "none"
  )
  expect_identical(
    .ss_note(two),
    sprintf(
      paste(
        nb("Note. N = 60: Women (n = %d), Men (n = %d)."),
        "Percentages are column percentages."
      ),
      n_of(d$g)[[1L]],
      n_of(d$g)[[2L]]
    )
  )
  # First in the console as in the attribute, before the test.
  printed <- utils::capture.output(print(table_categorical(d, y, by = g)))
  expect_true(any(startsWith(printed, nb("Note. N = 60: Women (n = "))))
  # Three groups, in the order of their columns; the n add up to N.
  three <- .ss_by(d, y, by = g3)
  n3 <- as.integer(regmatches(
    three,
    gregexpr(nb("(?<=n = )[0-9]+"), three, perl = TRUE)
  )[[1L]])
  expect_identical(n3, n_of(d$g3))
  expect_identical(sum(n3), 60L)
  expect_true(startsWith(three, nb("Note. N = 60: a (n = ")))
  # The column of missing `by` values is a group of the sentence.
  expect_identical(
    .ss_by(d, y, by = g_na),
    sprintf(
      paste(
        nb("Note. N = 60: Women (n = %d), Men (n = %d), (Missing) (n = 2)."),
        "Percentages are column percentages."
      ),
      sum(d$g_na %in% "Women"),
      sum(d$g_na %in% "Men")
    )
  )
  # Under `drop_na = TRUE` a row missing `by` leaves the table and N; the
  # missing-values sentence counts it.
  expect_identical(
    .ss_by(d, y, by = g_na, drop_na = TRUE),
    sprintf(
      paste(
        nb("Note. N = 58: Women (n = %d), Men (n = %d)."),
        "Percentages are column percentages.",
        "Missing values removed: 2 for g_na."
      ),
      sum(d$g_na %in% "Women"),
      sum(d$g_na %in% "Men")
    )
  )
  # A group label with a comma turns the list to semicolons.
  d$gc <- factor(
    ifelse(d$g == "Women", "Women, adult", "Men"),
    levels = c("Women, adult", "Men")
  )
  expect_match(
    .ss_by(d, y, by = gc),
    sprintf(
      nb("N = 60: Women, adult (n = %d); Men (n = %d)."),
      n_of(d$g)[[1L]],
      n_of(d$g)[[2L]]
    ),
    fixed = TRUE
  )
  # The Total row leaves the sentence as it is.
  expect_identical(.ss_by(d, y, by = g, total_row = TRUE), .ss_note(two))
  withr::local_options(spicy.language = "fr")
  expect_identical(
    .ss_by(d, y, by = g_na),
    sprintf(
      paste(
        nb(
          "Note. N = 60\u00a0: Women (n = %d), Men (n = %d), (Manquant) (n = 2)."
        ),
        "Pourcentages en colonne."
      ),
      sum(d$g_na %in% "Women"),
      sum(d$g_na %in% "Men")
    )
  )
  expect_match(
    .ss_by(d, y, by = g, percent = "row"),
    "). Pourcentages en ligne.",
    fixed = TRUE
  )
})

test_that("a weighted table gives its unweighted N, rows with a weight", {
  skip_on_cran()
  d <- .ss_data()
  expect_identical(
    .ss_note(table_categorical(d, y, weights = w)),
    nb("Note. N = 60 (unweighted). Statistics weighted by w.")
  )
  expect_identical(
    .ss_by(d, y, by = g, weights = w),
    sprintf(
      paste(
        nb("Note. N = 60 (unweighted): Women (n = %d), Men (n = %d)."),
        "Percentages are column percentages. Statistics weighted by w."
      ),
      sum(d$g == "Women"),
      sum(d$g == "Men")
    )
  )
  # A row of zero weight is in no cell, so it is not in N either, as
  # nobs() counts a weighted fit; the weighted counts do not move.
  d0 <- d
  d0$w[d0$g == "Men"][1:2] <- 0
  d0$w[d0$g == "Women"][1] <- 0
  expect_identical(
    .ss_by(d0, y, by = g, weights = w),
    sprintf(
      paste(
        nb("Note. N = 57 (unweighted): Women (n = %d), Men (n = %d)."),
        "Percentages are column percentages. Statistics weighted by w."
      ),
      sum(d$g == "Women") - 1L,
      sum(d$g == "Men") - 2L
    )
  )
  expect_identical(
    .ss_note(table_categorical(d0, y, weights = w)),
    nb("Note. N = 57 (unweighted). Statistics weighted by w.")
  )
  kept <- d0[d0$w > 0, ]
  expect_identical(
    table_categorical(d0, y, by = g, weights = w, output = "long")$n,
    table_categorical(kept, y, by = g, weights = w, output = "long")$n
  )
  # A row with no weight leaves the table, and N with it.
  d$w[d$g == "Men"][1:3] <- NA
  expect_identical(
    .ss_by(d, y, by = g, weights = w),
    sprintf(
      paste(
        nb("Note. N = 57 (unweighted): Women (n = %d), Men (n = %d)."),
        "Percentages are column percentages. Statistics weighted by w.",
        "Rows with missing w removed: 3."
      ),
      sum(d$g == "Women"),
      sum(d$g == "Men") - 3L
    )
  )
  withr::local_options(spicy.language = "fr")
  expect_true(startsWith(
    .ss_by(d, y, by = g, weights = w),
    nb("Note. N = 57 (non pond\u00e9r\u00e9)\u00a0: Women (n = ")
  ))
  expect_true(startsWith(
    .ss_note(table_categorical(d, y, weights = w)),
    nb("Note. N = 57 (non pond\u00e9r\u00e9). ")
  ))
})

test_that("glance() counts rows under weights, and sums their weights apart", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .ss_data()
  d$w[c(1L, 2L, 30L)] <- 0
  d$w[5L] <- NA
  kept <- d[!is.na(d$w) & d$w > 0, ]
  q <- function(e) suppressWarnings(e)
  for (args in list(
    list(select = quote(c(x, y))),
    list(select = quote(c(x, y)), drop_na = TRUE),
    list(select = quote(c(x, y)), by = quote(g_na)),
    list(select = quote(c(x, y)), by = quote(g_na), drop_na = TRUE),
    list(select = quote(c(x, y)), by = quote(g), levels_keep = c("yes", "hi"))
  )) {
    gw <- broom::glance(q(do.call(
      table_categorical,
      c(list(d), args, list(weights = quote(w)))
    )))
    # The rows of the unweighted table of the rows of positive weight.
    gu <- broom::glance(q(do.call(table_categorical, c(list(kept), args))))
    expect_identical(gw$nobs, gu$nobs)
    # Their weighted count, the sum of the weighted counts of the cells,
    # those `levels_keep` hides included.
    lw <- q(do.call(
      table_categorical,
      c(
        list(d),
        args[names(args) != "levels_keep"],
        list(weights = quote(w), output = "long")
      )
    ))
    if (!is.null(lw$total)) {
      lw <- lw[!lw$total, ]
    }
    expect_equal(
      gw$weighted_nobs,
      as.numeric(tapply(lw$n, lw$variable, sum, na.rm = TRUE)[gw$variable])
    )
    expect_true(all(is.na(gu$weighted_nobs)))
  }
  # Without `by`, the N of the note.
  gw <- broom::glance(table_categorical(d, y, weights = w))
  expect_identical(gw$nobs, nrow(kept))
  expect_equal(gw$weighted_nobs, sum(kept$w))
})

test_that("glance() counts the rows with an observed value in `nobs_valid`", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .ss_data()
  d$w[c(1L, 2L, 30L)] <- 0
  d$w[5L] <- NA
  kept <- d[!is.na(d$w) & d$w > 0, ]
  q <- function(e) suppressWarnings(e)
  obs <- !is.na(kept$x)
  # `nobs` counts the `(Missing)` row whatever the base, `nobs_valid` not.
  for (pb in c("valid", "total")) {
    g <- broom::glance(table_categorical(kept, c(x, y), percent_base = pb))
    expect_identical(g$nobs, rep(nrow(kept), 2L))
    expect_identical(g$nobs_valid, c(sum(obs), nrow(kept)))
    expect_true(all(is.na(g$weighted_nobs_valid)))
  }
  # Under `by`, the column of missing `by` values counts, as in `nobs`.
  g <- broom::glance(q(table_categorical(kept, x, by = g_na)))
  expect_identical(c(g$nobs, g$nobs_valid), c(nrow(kept), sum(obs)))
  # Under `drop_na = TRUE`, the rows of `nobs`.
  g <- broom::glance(q(table_categorical(kept, x, by = g_na, drop_na = TRUE)))
  expect_identical(g$nobs, sum(obs & !is.na(kept$g_na)))
  expect_identical(g$nobs_valid, g$nobs)
  # `levels_keep` changes what the table shows, not what it counts.
  g <- broom::glance(table_categorical(
    kept,
    x,
    levels_keep = c("yes", "(Missing)")
  ))
  expect_identical(c(g$nobs, g$nobs_valid), c(nrow(kept), sum(obs)))
  # Under `weights`, rows of positive weight, and their weights.
  g <- broom::glance(q(table_categorical(d, c(x, y), by = g_na, weights = w)))
  expect_identical(g$nobs_valid, c(sum(obs), nrow(kept)))
  expect_equal(g$weighted_nobs_valid, c(sum(kept$w[obs]), sum(kept$w)))
  expect_equal(g$weighted_nobs, rep(sum(kept$w), 2L))
  expect_identical(
    names(g)[grepl("nobs", names(g))],
    c("nobs", "nobs_valid", "weighted_nobs", "weighted_nobs_valid")
  )
})

test_that("glance() counts are the bases of the percentages, whatever `levels_keep`", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .ss_data()
  d$w[c(1L, 2L, 30L)] <- 0
  d$w[5L] <- NA
  kept <- d[!is.na(d$w) & d$w > 0, ]
  obs <- !is.na(kept$x)
  q <- function(e) suppressWarnings(e)
  for (keep in list(NULL, "yes", "(Missing)", c("yes", "(Missing)"))) {
    for (dn in c(FALSE, TRUE)) {
      # Without missing values shown, `"(Missing)"` alone keeps no level.
      if (dn && identical(keep, "(Missing)")) {
        next
      }
      for (pb in c("valid", "total")) {
        for (by in c(FALSE, TRUE)) {
          for (wt in c(FALSE, TRUE)) {
            args <- list(
              if (wt) d else kept,
              quote(x),
              percent_base = pb,
              drop_na = dn,
              levels_keep = keep
            )
            if (by) {
              args$by <- quote(g_na)
            }
            if (wt) {
              args$weights <- quote(w)
            }
            info <- paste(c(keep, dn, pb, by, wt), collapse = " ")
            tbl <- q(do.call(table_categorical, args))
            g <- broom::glance(tbl)
            # Direct counts: the rows the table holds, those observed.
            rows <- if (dn) {
              obs & (!by | !is.na(kept$g_na))
            } else {
              rep(TRUE, nrow(kept))
            }
            expect_identical(g$nobs, sum(rows), info = info)
            expect_identical(g$nobs_valid, sum(rows & obs), info = info)
            if (wt) {
              expect_equal(g$weighted_nobs, sum(kept$w[rows]), info = info)
              expect_equal(
                g$weighted_nobs_valid,
                sum(kept$w[rows & obs]),
                info = info
              )
            }
            # Each level shown: its count over the base is its proportion,
            # in the unit of the count (weighted under `weights`), on the
            # margin under `by`.
            td <- broom::tidy(tbl)
            td <- td[!td$.row_role %in% "missing" | pb == "total", ]
            if (by) {
              td <- td[td$total, ]
            }
            base <- if (wt) {
              if (pb == "valid") g$weighted_nobs_valid else g$weighted_nobs
            } else {
              if (pb == "valid") g$nobs_valid else g$nobs
            }
            expect_equal(td$n / base, td$proportion, info = info)
          }
        }
      }
    }
  }
  # An object without its counts reads the levels its long frame shows.
  tbl <- table_categorical(kept, x)
  attr(tbl, "glance_counts") <- NULL
  expect_identical(
    c(broom::glance(tbl)$nobs, broom::glance(tbl)$nobs_valid),
    c(nrow(kept), sum(obs))
  )
})

test_that("the sample size goes with the note the table builds", {
  skip_on_cran()
  d <- .ss_data()
  expect_identical(
    .ss_note(table_categorical(d, y, note = "Source: survey.")),
    "Note. Source: survey."
  )
  expect_null(.ss_note(table_categorical(d, y, note = FALSE)))
  expect_identical(
    .ss_note(table_categorical(d, y, note_add = "Source: survey.")),
    nb("Note. N = 60. Source: survey.")
  )
  # table_multiresponse() gives its base in a row of the table: its note
  # has no sample-size sentence.
  d$q1 <- as.integer(d$x == "yes")
  d$q2 <- as.integer(d$y == "hi")
  mr <- table_multiresponse(d, c(q1, q2), counted = 1)
  expect_false(grepl(nb("N = "), .ss_note(mr), fixed = TRUE))
})

test_that("percent_base = \"valid\" puts the percentages on the observed values", {
  skip_on_cran()
  d <- .ss_data()
  v <- table_categorical(d, x, output = "long")
  expect_equal(
    v$pct[v$.row_role == "level"],
    100 * as.vector(prop.table(table(d$x)))
  )
  expect_true(is.na(v$pct[v$.row_role == "missing"]))
  expect_identical(v$n[v$.row_role == "missing"], 6)
  # "total": every row in the base, the numbers of 0.13.0.
  tot <- table_categorical(d, x, percent_base = "total", output = "long")
  expect_equal(
    tot$pct,
    100 * as.vector(prop.table(table(d$x, useNA = "ifany")))
  )
  expect_identical(tot$n, v$n)
  # The display: a blank percentage cell on the `(Missing)` row, outside
  # the base (a cell that does not apply, not the dash of a value that
  # cannot be computed), NA in the data frame.
  disp <- attr(table_categorical(d, x), "display_df")
  expect_identical(disp[["%"]][disp$Variable == "  (Missing)"], "")
  s <- as_structured(table_categorical(d, x))
  miss <- s$body$.row_role == "missing"
  expect_true(is.na(s$body[["%"]][miss]))
  expect_false(identical(s$cell_status[["%"]][miss], "undefined"))
  df <- table_categorical(d, x, output = "data.frame")
  expect_true(is.na(df[["%"]][df$.row_role == "missing"]))
  expect_identical(df$n[df$.row_role == "missing"], 6)
  # The base is recorded beside the direction, on every machine output.
  for (o in list(table_categorical(d, x), df, v)) {
    expect_identical(attr(o, "percent_base"), "valid")
  }
  expect_identical(attr(tot, "percent_base"), "total")
  expect_identical(
    attr(table_categorical(d, x, percent_base = "t"), "percent_base"),
    "total"
  )
  expect_error(
    table_categorical(d, x, percent_base = "observed"),
    class = "spicy_invalid_input"
  )
  # The base takes no sentence: the table shows it, under both values.
  expect_identical(.ss_note(table_categorical(d, x)), nb("Note. N = 60."))
  expect_identical(
    .ss_note(table_categorical(d, x, percent_base = "total")),
    nb("Note. N = 60.")
  )
  # Under "total", the `(Missing)` row keeps its percentage.
  disp_t <- attr(table_categorical(d, x, percent_base = "total"), "display_df")
  expect_identical(disp_t[["%"]][disp_t$Variable == "  (Missing)"], "10.0")
  # `drop_na = TRUE` takes the missing values out of every base already.
  expect_identical(
    table_categorical(d, x, drop_na = TRUE, output = "long")$pct,
    table_categorical(
      d,
      x,
      drop_na = TRUE,
      percent_base = "total",
      output = "long"
    )$pct
  )
  # A `(Missing)` row `levels_keep` hides still leaves its values out of
  # the base.
  kept <- table_categorical(d, x, levels_keep = c("no", "yes"))
  expect_equal(sum(as.data.frame(kept)[["%"]], na.rm = TRUE), 100)
})

test_that("under by, the base is the observed values of each column", {
  skip_on_cran()
  d <- .ss_data()
  long <- table_categorical(d, x, by = g_na, output = "long")
  tot <- table_categorical(
    d,
    x,
    by = g_na,
    percent_base = "total",
    output = "long"
  )
  in_group <- list(
    Women = d$g_na %in% "Women",
    Men = d$g_na %in% "Men",
    "(Missing)" = is.na(d$g_na),
    Total = rep(TRUE, nrow(d))
  )
  for (gr in names(in_group)) {
    rows <- in_group[[gr]]
    lv <- long[long$group == gr & long$.row_role == "level", ]
    expect_equal(
      lv$pct,
      100 * as.vector(prop.table(table(d$x[rows]))),
      info = gr
    )
    expect_equal(sum(lv$pct), 100, info = gr)
    all_rows <- tot[tot$group == gr, ]
    expect_equal(
      all_rows$pct,
      100 * as.vector(prop.table(table(d$x[rows], useNA = "always"))),
      info = gr
    )
  }
  expect_true(all(is.na(long$pct[long$.row_role == "missing"])))
  expect_identical(long$n, tot$n)
  # The test and the measure run on the observed values under both bases.
  expect_false(anyNA(long$p.value))
  expect_identical(long$p.value, tot$p.value)
  expect_identical(long$es_value, tot$es_value)
  expect_identical(attr(long, "percent_base"), "valid")
  expect_identical(attr(tot, "percent_base"), "total")
  # The `(Missing)` row: a count in every column, no percentage.
  disp <- attr(table_categorical(d, x, by = g_na), "display_df")
  miss <- disp$Variable == "  (Missing)"
  for (gr in names(in_group)) {
    expect_identical(disp[[paste(gr, "%")]][miss], "", info = gr)
    expect_true(nzchar(disp[[paste(gr, "n")]][miss]), info = gr)
  }
  # The note: N and the direction; the base takes no sentence.
  expect_identical(
    .ss_by(d, x, by = g),
    sprintf(
      paste(
        nb("Note. N = 60: Women (n = %d), Men (n = %d)."),
        "Percentages are column percentages."
      ),
      sum(d$g == "Women"),
      sum(d$g == "Men")
    )
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    .ss_by(d, x, by = g),
    "Pourcentages en colonne.",
    fixed = TRUE
  )
})

test_that("row percentages keep their rows; only the Total row moves", {
  skip_on_cran()
  d <- .ss_data()
  rv <- table_categorical(
    d,
    x,
    by = g,
    percent = "row",
    total_row = TRUE,
    output = "long"
  )
  rt <- table_categorical(
    d,
    x,
    by = g,
    percent = "row",
    total_row = TRUE,
    percent_base = "total",
    output = "long"
  )
  body <- rv$.row_role != "total"
  expect_identical(rv$pct[body], rt$pct[body])
  # The `(Missing)` row is its own base: its shares are defined.
  expect_false(anyNA(rv$pct[rv$.row_role == "missing"]))
  share <- function(g) c(100 * as.vector(prop.table(table(g))), 100)
  expect_equal(rv$pct[!body], share(d$g[!is.na(d$x)]))
  expect_equal(rt$pct[!body], share(d$g))
  # Its row percentages are shown, under both bases.
  disp <- attr(
    table_categorical(d, x, by = g, percent = "row", total_row = TRUE),
    "display_df"
  )
  miss <- disp$Variable == "  (Missing)"
  expect_true(all(nzchar(unlist(disp[miss, c("Women %", "Men %")]))))
})

test_that("the Total row closes the observed base, weighted or not", {
  skip_on_cran()
  d <- .ss_data()
  check <- function(long) {
    for (gr in unique(long$group)) {
      s <- long[long$group %in% gr, ]
      expect_equal(sum(s$pct[s$.row_role == "level"]), 100, info = gr)
      expect_identical(s$pct[s$.row_role == "total"], 100, info = gr)
      expect_equal(
        s$n[s$.row_role == "total"],
        sum(s$n[s$.row_role != "total"]),
        info = gr
      )
    }
  }
  check(table_categorical(d, x, by = g_na, total_row = TRUE, output = "long"))
  check(table_categorical(
    d,
    x,
    by = g_na,
    total_row = TRUE,
    weights = w,
    output = "long"
  ))
  check(table_categorical(d, x, total_row = TRUE, weights = w, output = "long"))
  # The note: N, the direction, the weights, then the rest.
  expect_identical(
    .ss_by(d, x, by = g_na, total_row = TRUE, weights = w),
    sprintf(
      paste(
        nb("Note. N = 60 (unweighted): Women (n = %d), Men (n = %d),"),
        nb("(Missing) (n = 2). Percentages are column percentages."),
        "Statistics weighted by w."
      ),
      sum(d$g_na %in% "Women"),
      sum(d$g_na %in% "Men")
    )
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    .ss_by(d, x, by = g_na, total_row = TRUE, weights = w),
    paste(
      nb("(Manquant) (n = 2). Pourcentages en colonne."),
      "Statistiques pond\u00e9r\u00e9es par w."
    ),
    fixed = TRUE
  )
})

test_that("a column with no observed value has no base, an empty one keeps 0", {
  skip_on_cran()
  # The rows missing `by` all miss `x`: their column has no observed value,
  # so its percentages are undefined. "c" is declared and holds no row.
  d <- data.frame(
    x = factor(c("a", "b", "a", "b", NA, NA)),
    g = factor(c("A", "A", "B", "B", NA, NA), levels = c("A", "B", "c"))
  )
  long <- table_categorical(
    d,
    x,
    by = g,
    total_row = TRUE,
    p_value = FALSE,
    assoc_measure = "none",
    output = "long"
  )
  miss_col <- long[long$group == "(Missing)", ]
  expect_true(all(is.na(miss_col$pct)))
  expect_identical(miss_col$n, c(0, 0, 2, 2))
  expect_identical(long$pct[long$group == "c"], c(0, 0, NA, 0))
  expect_identical(long$pct[long$group == "A"], c(50, 50, NA, 100))
  row <- table_categorical(
    d,
    x,
    by = g,
    percent = "row",
    total_row = TRUE,
    p_value = FALSE,
    assoc_measure = "none",
    output = "long"
  )
  expect_equal(
    row$pct[row$.row_role == "total"],
    c(50, 50, 0, 0, 100)
  )
})

test_that("a thin rule sits above each Total row on the console", {
  skip_on_cran()
  d <- .ss_data()
  one <- table_categorical(d, x, total_row = TRUE)
  expect_snapshot(print(one))
  both <- table_categorical(
    d,
    c(x, y),
    by = g,
    total_row = TRUE,
    p_value = FALSE,
    assoc_measure = "none"
  )
  expect_snapshot(print(both))
  printed <- utils::capture.output(print(both))
  at <- which(startsWith(trimws(printed), "Total "))
  expect_length(at, 2L)
  expect_true(all(startsWith(printed[at - 1L], "\u2500")))
  # The light rule still parts the two variables.
  expect_true(any(startsWith(printed, "\u254c")))
})

test_that("the engines draw the rule above the Total row", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("openxlsx2")
  d <- .ss_data()
  build <- function(by, output, ...) {
    if (by) {
      table_categorical(d, x, by = g, total_row = TRUE, output = output, ...)
    } else {
      table_categorical(d, x, total_row = TRUE, output = output, ...)
    }
  }
  # x: its header row, two levels, the `(Missing)` row, the Total row.
  tr <- 5L
  for (by in c(FALSE, TRUE)) {
    typ <- tinytable::save_tt(build(by, "tinytable"), output = "typst")
    expect_match(
      typ,
      sprintf("table.hline(y: %d, ", tr + by),
      fixed = TRUE,
      info = by
    )
    ft <- build(by, "flextable")
    bw <- ft$body$styles$cells$border.width.bottom$data[, 1L]
    expect_identical(unname(bw[tr - 1L]), 0.5, info = by)
    g <- build(by, "gt")
    st <- g[["_styles"]]
    above <- st$styles[st$locname == "data" & st$rownum == tr - 1L]
    widths <- vapply(above, function(s) s$cell_border_bottom$width, "")
    expect_true(all(widths == "0.5px"), info = by)
    xl <- tempfile(fileext = ".xlsx")
    build(by, "excel", excel_path = xl)
    wb <- openxlsx2::wb_load(xl)
    cc <- wb$worksheets[[1L]]$sheet_data$cc
    first_body <- if (by) 5L else 4L
    ref <- paste0("A", first_body + tr - 2L)
    xf <- wb$styles_mgr$styles$cellXfs[[as.integer(cc$c_s[cc$r == ref]) + 1L]]
    id <- as.integer(sub('.*borderId="([0-9]+)".*', "\\1", xf))
    expect_match(
      wb$styles_mgr$styles$borders[[id + 1L]],
      '<bottom style="hair">',
      fixed = TRUE,
      info = by
    )
    unlink(xl)
  }
})

# ---- factor_levels and empty declared levels (issue #12) -----------------

test_that("factor_levels = 'all' and levels_keep show an empty declared level", {
  skip_on_cran()
  d <- data.frame(x = factor(c("a", "a", "b", NA), levels = c("a", "b", "c")))
  # Oracles independent of the table: counts on the declared levels, and
  # percentages on the observed values (the default `percent_base`).
  tab <- table(d$x, useNA = "no")
  pct <- 100 * as.numeric(prop.table(tab))
  # The default is unchanged: the empty level is not shown.
  out <- table_categorical(d, select = x, output = "data.frame")
  expect_identical(out$level, c(NA, "a", "b", "(Missing)"))
  all_lv <- table_categorical(
    d,
    select = x,
    factor_levels = "all",
    output = "data.frame"
  )
  expect_identical(all_lv$level, c(NA, "a", "b", "c", "(Missing)"))
  expect_equal(all_lv$n[2:4], as.numeric(tab))
  expect_equal(all_lv[["%"]][2:4], pct)
  # Named in `levels_keep`, the level is shown whatever `factor_levels`
  # says, as a vector or per variable.
  for (keep in list(c("a", "b", "c"), list(x = c("a", "b", "c")))) {
    kept <- table_categorical(
      d,
      select = x,
      levels_keep = keep,
      output = "data.frame"
    )
    expect_identical(kept$level, c(NA, "a", "b", "c"))
    expect_equal(kept$n[-1L], as.numeric(tab))
    expect_equal(kept[["%"]][-1L], pct)
  }
  # A level that is not declared stays an error, and so does a bad value.
  expect_error(
    table_categorical(d, select = x, levels_keep = list(x = c("a", "z"))),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical(d, select = x, factor_levels = "none"),
    class = "spicy_invalid_input"
  )
})

test_that("factor_levels = 'all' agrees with freq() on the same data", {
  skip_on_cran()
  d <- data.frame(
    x = factor(c("a", "a", "b", NA, "a"), levels = c("a", "b", "c", "d"))
  )
  fq <- freq(d$x, factor_levels = "all", output = "data.frame")
  fq <- fq[!is.na(fq$value), ]
  for (drop_na in c(FALSE, TRUE)) {
    out <- table_categorical(
      d,
      select = x,
      factor_levels = "all",
      drop_na = drop_na,
      output = "data.frame"
    )
    lv <- out$.row_role == "level"
    expect_identical(out$level[lv], fq$value, info = drop_na)
    expect_equal(out$n[lv], fq$n, info = drop_na)
    expect_equal(out[["%"]][lv], 100 * fq$valid_prop, info = drop_na)
    expect_identical("(Missing)" %in% out$level, !drop_na, info = drop_na)
  }
})

test_that("under by, an empty level is 0 in every column and moves no test", {
  skip_on_cran()
  # `b` is empty in group v, `c` everywhere, and `x` has a missing value.
  d <- data.frame(
    x = factor(
      c("a", "b", "b", "a", "a", "a", NA),
      levels = c("a", "b", "c")
    ),
    g = c("u", "u", "u", "v", "v", "v", "v")
  )
  tab <- table(d$x, d$g, useNA = "no")
  out <- table_categorical(
    d,
    select = x,
    by = g,
    factor_levels = "all",
    output = "data.frame"
  )
  expect_identical(out$level, c(NA, "a", "b", "c", "(Missing)"))
  for (gr in c("u", "v")) {
    expect_equal(out[[paste(gr, "n")]][2:4], as.numeric(tab[, gr]))
    expect_equal(
      out[[paste(gr, "%")]][2:4],
      100 * as.numeric(prop.table(tab, 2L)[, gr])
    )
  }
  expect_equal(out[["Total n"]][2:4], as.numeric(rowSums(tab)))
  expect_equal(
    out[["Total %"]][2:4],
    100 * as.numeric(prop.table(rowSums(tab)))
  )
  # The rows of the observed levels are those of the default table.
  obs <- table_categorical(d, select = x, by = g, output = "data.frame")
  shared <- c("a", "b", "(Missing)")
  expect_equal(
    out[out$level %in% shared, names(obs)[-(1:4)]],
    obs[obs$level %in% shared, names(obs)[-(1:4)]],
    ignore_attr = TRUE
  )
  expect_identical(out$p[[1L]], obs$p[[1L]])
  # The long output carries the zero rows too.
  long <- table_categorical(
    d,
    select = x,
    by = g,
    factor_levels = "all",
    output = "long"
  )
  cc <- long[long$level == "c", ]
  expect_setequal(cc$group, c("u", "v", "Total"))
  expect_true(all(cc$n == 0 & cc$pct == 0))
})

test_that("the test and the measure read the observed levels only", {
  skip_on_cran()
  d <- sochealth
  d$edu <- factor(
    d$education,
    levels = c(levels(d$education), "Doctorate")
  )
  tab_obs <- table(droplevels(d$edu), d$sex)
  chi <- suppressWarnings(stats::chisq.test(tab_obs, correct = FALSE))
  run <- function(...) {
    table_categorical(
      d,
      select = edu,
      by = sex,
      test = "chisq",
      output = "data.frame",
      ...
    )
  }
  obs <- run()
  all_lv <- run(factor_levels = "all")
  expect_identical(all_lv$level, c(NA, levels(d$education), "Doctorate"))
  expect_equal(all_lv$p[[1L]], chi$p.value, tolerance = 1e-12)
  expect_identical(all_lv$p[[1L]], obs$p[[1L]])
  expect_equal(
    all_lv$V[[1L]],
    sqrt(unname(chi$statistic) / (sum(tab_obs) * (min(dim(tab_obs)) - 1L))),
    tolerance = 1e-12
  )
  expect_identical(all_lv$V[[1L]], obs$V[[1L]])
  # The gt and Excel routes show the same rows.
  skip_if_not_installed("gt")
  skip_if_not_installed("openxlsx2")
  gtd <- table_categorical(
    d,
    select = edu,
    by = sex,
    factor_levels = "all",
    output = "gt"
  )[["_data"]]
  expect_identical(nrow(gtd), 5L)
  expect_match(gtd[[1L]][[5L]], "Doctorate", fixed = TRUE)
  expect_identical(
    unname(trimws(
      spicy:::.cell_marks_flat(unlist(gtd[5L, 2:7])),
      whitespace = "\\h"
    )),
    rep(c("0", "0.0"), 3L)
  )
  xl <- tempfile(fileext = ".xlsx")
  on.exit(unlink(xl), add = TRUE)
  table_categorical(
    d,
    select = edu,
    by = sex,
    factor_levels = "all",
    output = "excel",
    excel_path = xl
  )
  sheet <- openxlsx2::read_xlsx(xl, col_names = FALSE)
  at <- grep("Doctorate", sheet[[1L]], fixed = TRUE)
  expect_length(at, 1L)
  expect_equal(unname(as.numeric(unlist(sheet[at, 2:7]))), rep(0, 6L))
})

test_that("factor_levels follows freq() for character and labelled columns", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- data.frame(ch = c("a", "a", "b"), lg = c(TRUE, TRUE, TRUE))
  # No declared level: `"all"` changes nothing.
  expect_identical(
    table_categorical(d, factor_levels = "all", output = "data.frame"),
    table_categorical(d, output = "data.frame")
  )
  # A labelled column declares its value labels, those of a declared
  # missing code aside: the rows are freq()'s valid values.
  d <- data.frame(id = 1:5)
  d$x <- haven::labelled_spss(
    c(1, 1, 2, 99, NA),
    labels = c(Low = 1, Mid = 2, High = 3, Refused = 99),
    na_values = 99
  )
  fq <- freq(d$x, factor_levels = "all", output = "data.frame")
  fq <- fq[!is.na(fq$valid_prop), ]
  out <- table_categorical(
    d,
    select = x,
    factor_levels = "all",
    output = "data.frame"
  )
  lv <- out$.row_role == "level"
  expect_identical(out$level[lv], fq$value)
  expect_identical(out$level[lv], c("[1] Low", "[2] Mid", "[3] High"))
  expect_equal(out$n[lv], fq$n)
  expect_equal(out[["%"]][lv], 100 * fq$valid_prop)
  default <- table_categorical(d, select = x, output = "data.frame")
  expect_false("[3] High" %in% default$level)
})

test_that("the Word header merges the spanners and no empty cell", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    output = "word",
    word_path = path
  )
  s <- officer::docx_summary(officer::read_docx(path))
  hd <- s[s$content_type == "table cell" & s$is_header, ]
  # The group label spans its n and % columns.
  top <- hd[hd$row_id == 1L, ]
  expect_identical(
    as.integer(top$col_span[top$text %in% c("Female", "Male", "Total")]),
    c(2L, 2L, 2L)
  )
  # Under the p-value and the measure, one cell each: an empty cell
  # never spans (no `gridSpan`).
  bot <- hd[hd$row_id == 2L, ]
  expect_identical(nrow(bot), 9L)
  expect_true(all(bot$col_span[bot$text == ""] == 1L))
})

test_that("a level whose rows all have a missing weight is not observed", {
  skip_on_cran()
  # `c` occurs only where the weight is missing: freq() removes those rows
  # before counting, so the default table does not show `c`.
  d <- data.frame(
    x = factor(c("a", "a", "b", "c"), levels = c("a", "b", "c", "d")),
    w = c(1, 2, 1, NA)
  )
  fq <- suppressWarnings(freq(d$x, weights = d$w, output = "data.frame"))
  out <- table_categorical(d, select = x, weights = w, output = "data.frame")
  expect_identical(out$level, c(NA, "a", "b"))
  expect_identical(out$level[-1L], fq$value[!is.na(fq$value)])
  all_lv <- table_categorical(
    d,
    select = x,
    weights = w,
    factor_levels = "all",
    output = "data.frame"
  )
  expect_identical(all_lv$level, c(NA, "a", "b", "c", "d"))
  expect_equal(all_lv$n[-1L], c(3, 1, 0, 0))
})

test_that("under by, a levels_keep list shows an empty declared level at 0", {
  skip_on_cran()
  d <- data.frame(
    x = factor(c("a", "b", "a", "b"), levels = c("a", "b", "c", "d")),
    g = c("u", "u", "v", "v")
  )
  tab <- table(d$x, d$g)
  out <- table_categorical(
    d,
    select = x,
    by = g,
    levels_keep = list(x = c("a", "d")),
    output = "data.frame"
  )
  expect_identical(out$level, c(NA, "a", "d"))
  expect_equal(out[["u n"]][-1L], as.numeric(tab[c("a", "d"), "u"]))
  expect_equal(out[["v n"]][-1L], as.numeric(tab[c("a", "d"), "v"]))
  expect_equal(out[["Total n"]][-1L], c(2, 0))
  expect_equal(out[["u %"]][[3L]], 0)
  expect_equal(out[["Total %"]][[3L]], 0)
})

test_that("a declared empty level labelled as the missing row is refused under 'all'", {
  skip_on_cran()
  d <- data.frame(x = factor(c("a", "a", NA), levels = c("a", "(Missing)")))
  # Not displayed by default: the missing row takes the label alone.
  out <- table_categorical(d, select = x, output = "data.frame")
  expect_identical(out$level, c(NA, "a", "(Missing)"))
  expect_identical(out$n[[3L]], 1)
  # Displayed under "all", it would sit beside that row.
  expect_error(
    table_categorical(d, select = x, factor_levels = "all"),
    class = "spicy_label_collision"
  )
})

test_that("the levels_keep error lists the levels the variable can display", {
  skip_on_cran()
  d <- data.frame(
    x = factor(c("a", "b", NA), levels = c("a", "b", "c")),
    g = c("u", "v", "v")
  )
  for (by in list(NULL, "g")) {
    cnd <- expect_error(
      table_categorical(
        d,
        select = x,
        by = !!by,
        levels_keep = list(x = "z")
      ),
      class = "spicy_invalid_input"
    )
    expect_match(
      conditionMessage(cnd),
      'Levels: "a", "b", "c", "(Missing)".',
      fixed = TRUE
    )
  }
})

# ---- the groups of `by` in the console header ------------------------------

# The lines of a printed table: its spanner row, the rule under it and the
# header row, for each panel.
.cat_header_rows <- function(out) {
  at <- grep("^ Variable ", out)
  list(spanner = out[at - 2L], rule = out[at - 1L], header = out[at])
}

test_that("the console heads the groups of `by` above their columns", {
  skip_on_cran()
  x <- table_categorical(sochealth, select = smoking, by = sex)
  out <- withr::with_options(list(width = 120), capture.output(print(x)))
  h <- .cat_header_rows(out)
  expect_match(h$spanner, "^ +Female +Male +Total +$")
  expect_match(h$rule, "^ +(─+ +){3}$")
  expect_match(h$header, "Variable +│ +n +% +n +% +n +% +p +φ +$")
  expect_false(any(grepl("Female n", out, fixed = TRUE)))
  # The machine outputs keep their names: only the console changed.
  expect_identical(
    names(as.data.frame(x)),
    c(
      "variable",
      "label",
      "level",
      ".row_role",
      "Female n",
      "Female %",
      "Male n",
      "Male %",
      "Total n",
      "Total %",
      "p",
      "φ"
    )
  )
  st <- as_structured(x)
  expect_identical(
    unname(vapply(st$col_meta, `[[`, "", "display_label")),
    c(
      "Female n",
      "Female %",
      "Male n",
      "Male %",
      "Total n",
      "Total %",
      "p",
      "φ"
    )
  )
  expect_identical(names(st$spanners), c("Female", "Male", "Total"))
  skip_if_not_installed("tinytable")
  tt <- table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    output = "tinytable"
  )
  # The labels of one line sit on the bottom row, with "n" and "%".
  expect_identical(
    names(tt@data),
    c("Variable", "n", "%", "n", "%", "n", "%", "p", "\u03c6")
  )
})

test_that("a narrow console never splits a group of `by` across panels", {
  skip_on_cran()
  x <- table_categorical(sochealth, select = smoking, by = age_group)
  out <- withr::with_options(list(width = 60), capture.output(print(x)))
  table_lines <- out[nzchar(out) & !startsWith(out, "Note")][-1L]
  expect_true(all(nchar(table_lines, type = "width") <= 60L))
  h <- .cat_header_rows(out)
  expect_gt(length(h$header), 1L)
  # In every panel, one label over each pair of n and %.
  labels <- strsplit(trimws(h$spanner), " {2,}")
  n_cols <- lengths(regmatches(h$header, gregexpr(" n ", h$header)))
  expect_identical(lengths(labels), n_cols)
  expect_identical(
    unlist(labels),
    c(levels(sochealth$age_group), "Total")
  )
})

test_that("long, accented and wide group labels keep the console aligned", {
  skip_on_cran()
  d <- sochealth
  long <- "Femmes âgées de plus de cinquante ans"
  wide <- "東京都の男性"
  d$grp <- factor(ifelse(d$sex == "Female", long, wide), levels = c(long, wide))
  for (width in c(120L, 60L)) {
    out <- withr::with_options(
      list(width = width),
      capture.output(print(table_categorical(d, select = smoking, by = grp)))
    )
    h <- .cat_header_rows(out)
    expect_true(any(grepl(long, h$spanner, fixed = TRUE)))
    expect_true(any(grepl(wide, h$spanner, fixed = TRUE)))
    # Every line of a panel is as wide as its rules.
    starts <- grep("^ Variable ", out) - 2L
    ends <- c(starts[-1L] - 2L, grep("^Note", out) - 2L)
    for (i in seq_along(starts)) {
      expect_length(
        unique(nchar(out[starts[[i]]:ends[[i]]], type = "width")),
        1L
      )
    }
  }
})

test_that("the console groups of `by` follow the display language", {
  skip_on_cran()
  withr::local_options(spicy.language = "fr")
  x <- table_categorical(sochealth, select = smoking, by = sex)
  out <- withr::with_options(list(width = 120), capture.output(print(x)))
  h <- .cat_header_rows(out)
  expect_match(h$spanner, "^ +Female +Male +Total +$")
  expect_match(h$header, "│ +n +% +n +% +n +% +p ")
  expect_true(any(grepl("(Manquant)", out, fixed = TRUE)))
  expect_identical(names(as.data.frame(x))[5:6], c("Female n", "Female %"))
})

test_that("a `by` level that is the empty string is refused", {
  skip_on_cran()
  # It showed n = 0 for a group of 620 rows, under no header, and a note
  # "N = 1200:  (n = 620)": cross_tab() renames the column of an empty
  # level, so its counts were never found.
  d <- sochealth
  d$g <- ifelse(d$sex == "Female", "", "x")
  expect_error(
    table_categorical(d, select = smoking, by = g),
    class = "spicy_invalid_input"
  )
  # A declared level counts, used or not: it would head a column.
  d$f <- factor(d$g, levels = c("x", "", "y"))
  expect_error(
    table_categorical(d, select = smoking, by = f),
    class = "spicy_invalid_input"
  )
  # The levels of a variable are rows, shown as they are, counts included.
  d$s <- ifelse(d$smoking %in% "Yes", "", as.character(d$smoking))
  x <- table_categorical(d, select = s, by = sex, output = "long")
  expect_equal(sum(x$n[x$level %in% "" & !x$total]), 249)
})

test_that("the missing values removed of a variable are counted among the rows of N", {
  skip_on_cran()
  # A row missing `by` leaves N before the variable's own missing values
  # are counted: counted again, N less the count fell short of the Total.
  set.seed(101)
  d <- data.frame(
    g = sample(c("a", "b"), 60, TRUE),
    x = sample(c("u", "v", "w"), 60, TRUE)
  )
  d$g[1:3] <- NA
  d$x[c(1, 2, 10, 11)] <- NA
  x <- table_categorical(d, x, by = g, drop_na = TRUE, total_row = TRUE)
  note <- attr(x, "note")
  n_all <- as.integer(sub(nb("^Note\\. N = ([0-9]+):.*$"), "\\1", note))
  n_out <- as.integer(sub("^.*removed: ([0-9]+) for x.*$", "\\1", note))
  df <- as.data.frame(x)
  expect_identical(n_all, 57L)
  expect_identical(n_out, 2L)
  expect_equal(n_all - n_out, df[["Total n"]][df$.row_role == "total"])
  # The entry of `by` itself is unchanged.
  expect_match(note, "2 for x, 3 for g.", fixed = TRUE)
})
