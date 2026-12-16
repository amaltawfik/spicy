# Coverage of table_stack() over descriptive tables (R/table_stack.R,
# R/stack_descriptive.R): the branches the rest of the suite leaves
# unexercised, each tested on what it does for the user.

.cov15_data <- function() as.data.frame(sochealth)

# The horizontal alignment of a cell of the first sheet of a workbook.
.cov15_halign <- function(path, ref) {
  wb <- openxlsx2::wb_load(path)
  cc <- wb$worksheets[[1L]]$sheet_data$cc
  s <- cc$c_s[cc$r == ref]
  if (length(s) == 0L || is.na(s[1L]) || !nzchar(s[1L])) {
    return(NA_character_)
  }
  xf <- wb$styles_mgr$styles$cellXfs[[as.integer(s[1L]) + 1L]]
  if (!grepl("horizontal=", xf, fixed = TRUE)) {
    return(NA_character_)
  }
  sub(".*horizontal=\"([a-z]+)\".*", "\\1", xf)
}

# The sheet reference of the first cell holding `value` in column `col`.
.cov15_find <- function(path, value, col) {
  m <- as.matrix(openxlsx2::wb_to_df(
    openxlsx2::wb_load(path),
    col_names = FALSE,
    skip_empty_rows = FALSE,
    skip_empty_cols = FALSE
  ))
  # The levels are indented with no-break spaces in a sheet.
  lab <- trimws(gsub(intToUtf8(0xA0), " ", m[, 1L], fixed = TRUE))
  row <- which(lab == value)[1L]
  paste0(col, row)
}

test_that("a table without rows cannot be a panel", {
  skip_on_cran()
  d <- .cov15_data()
  t0 <- table_categorical(d, smoking)
  expect_error(
    table_stack(t0[0, ], t0),
    "Table 1 has no rows to show.",
    fixed = TRUE,
    class = "spicy_empty_table"
  )
})

test_that("a spicy object of another kind is named by its class", {
  skip_on_cran()
  d <- .cov15_data()
  a <- assoc_measures(table(d$smoking, d$sex))
  expect_error(
    table_stack(a, table_categorical(d, smoking)),
    "Table 1 is a spicy object of class `spicy_assoc_table`, which cannot be a panel.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("`panel_labels` of the wrong length says how many labels it needs", {
  skip_on_cran()
  d <- .cov15_data()
  expect_error(
    table_stack(table_categorical(d, smoking), panel_labels = c("a", "b")),
    "a character vector of 1 non-empty label, one per table.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_stack(
      table_categorical(d, smoking),
      table_categorical(d, sex),
      panel_labels = "a"
    ),
    "a character vector of 2 non-empty labels, one per table.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("p-values adjusted for one test in every panel say so once", {
  skip_on_cran()
  d <- .cov15_data()
  st <- table_stack(
    table_categorical(d, smoking, by = sex, p_adjust = "holm"),
    table_categorical(d, physical_activity, by = sex, p_adjust = "holm")
  )
  expect_match(
    attr(st, "note"),
    "P-values adjusted within each panel for 1 test (Holm method).",
    fixed = TRUE
  )
})

test_that("an undefined cell of a panel keeps its status in the stack", {
  skip_on_cran()
  # Group `b` holds one observation: its SD and its interval are
  # undefined, which the stack's typed view says cell by cell.
  du <- data.frame(y = c(1, 2, 3, 4, 5), g = c("a", "a", "a", "a", "b"))
  st <- table_stack(table_continuous(du, y, by = g), table_continuous(du, y))
  status <- as_structured(st)[[1L]]$cell_status
  expect_identical(status[["SD"]], c("", "undefined"))
  expect_identical(status[["95% CI LL"]], c("", "undefined"))
})

test_that("the long output of a stack keeps the group of missing `by` values", {
  skip_on_cran()
  d <- .cov15_data()
  dm <- d
  dm$sex[1:20] <- NA
  lg <- table_stack(
    table_continuous(dm, age, by = sex, drop_na = FALSE),
    table_continuous(d, bmi, by = sex),
    output = "long"
  )
  p1 <- lg[lg$panel == "Panel 1", ]
  expect_identical(p1$.group_role, c("group", "group", "missing"))
  expect_identical(p1$n[p1$.group_role == "missing"], 20L)
  p2 <- lg[lg$panel == "Panel 2", ]
  expect_identical(p2$.group_role, c("group", "group"))
})

test_that("a panel note opened by the lead-in loses it in the stack", {
  skip_on_cran()
  expect_identical(spicy:::.stack_strip_lead("Note. Custom."), "Custom.")
  expect_identical(spicy:::.stack_strip_lead("Custom."), "Custom.")
  # A note opened by the other lead-in ("Note:") loses it too.
  expect_identical(spicy:::.stack_strip_lead("Note: Custom."), "Custom.")
  d <- .cov15_data()
  st <- table_stack(
    table_categorical(d, smoking, note = "Note: Custom."),
    table_categorical(d, sex)
  )
  note <- attr(st, "note")
  expect_true(startsWith(note, "Note. "))
  expect_match(note, "Custom.", fixed = TRUE)
  expect_no_match(note, "Note:", fixed = TRUE)
  # Under a style without lead-in, the stack has none: the note keeps it.
  spicy:::.style_push(list(note_label = ""))
  withr::defer(spicy:::.style_pop())
  expect_identical(spicy:::.stack_strip_lead("Note: Custom."), "Note: Custom.")
})

test_that("Excel aligns each panel as its table aligns it, under `align = \"center\"`", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  d <- .cov15_data()
  p <- withr::local_tempfile(fileext = ".xlsx")
  table_stack(
    table_categorical(d, smoking, align = "center"),
    table_continuous(d, age, align = "center"),
    output = "excel",
    excel_path = p
  )
  # The counts of the categorical panel and the mean of the continuous
  # one: centered, as each table centers them in its own sheet.
  expect_identical(.cov15_halign(p, .cov15_find(p, "No", "B")), "center")
  expect_identical(.cov15_halign(p, .cov15_find(p, "age", "B")), "center")
  pr <- withr::local_tempfile(fileext = ".xlsx")
  table_stack(
    table_categorical(d, smoking, align = "right"),
    table_continuous(d, age, align = "right"),
    output = "excel",
    excel_path = pr
  )
  expect_identical(.cov15_halign(pr, .cov15_find(pr, "No", "B")), "right")
  expect_identical(.cov15_halign(pr, .cov15_find(pr, "age", "B")), "right")
})

test_that("a lead-in that splits on neither form leaves the typed note whole", {
  skip_on_cran()
  local_mocked_bindings(.note_prefix_split = function(...) NULL)
  expect_identical(
    .stack_strip_lead("Note. Data from 2024."),
    "Note. Data from 2024."
  )
})
