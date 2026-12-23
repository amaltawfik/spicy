# The text Excel shows for a number under a format, read on Excel 16.0
# for Windows (build 20527, decimal separator ".") on 2026-11-14 through
# the `Text` property of each cell of a sheet written by openxlsx2. Excel
# rounds the value read at 15 significant digits half away from zero,
# where R's `formatC()` rounds the binary value: 2.675 shows "2.68" in
# Excel, "2.67" in R.

test_that("the emulator shows what Excel showed, cell by cell", {
  values <- c(
    6.25,
    2.675,
    0.125,
    2.5,
    3.5,
    7.5,
    36.5,
    0.15,
    1.005,
    0.285,
    0.0233,
    0.0005,
    0.9995,
    -6.25,
    -0.125,
    -2.5,
    1 / 3,
    2 / 3,
    1234.5,
    -0.04,
    -0.0004
  )
  excel <- list(
    "0" = c(
      "6",
      "3",
      "0",
      "3",
      "4",
      "8",
      "37",
      "0",
      "1",
      "0",
      "0",
      "0",
      "1",
      "-6",
      "0",
      "-3",
      "0",
      "1",
      "1235",
      "0",
      "0"
    ),
    "0.0" = c(
      "6.3",
      "2.7",
      "0.1",
      "2.5",
      "3.5",
      "7.5",
      "36.5",
      "0.2",
      "1.0",
      "0.3",
      "0.0",
      "0.0",
      "1.0",
      "-6.3",
      "-0.1",
      "-2.5",
      "0.3",
      "0.7",
      "1234.5",
      "0.0",
      "0.0"
    ),
    "0.00" = c(
      "6.25",
      "2.68",
      "0.13",
      "2.50",
      "3.50",
      "7.50",
      "36.50",
      "0.15",
      "1.01",
      "0.29",
      "0.02",
      "0.00",
      "1.00",
      "-6.25",
      "-0.13",
      "-2.50",
      "0.33",
      "0.67",
      "1234.50",
      "-0.04",
      "0.00"
    ),
    "0.000" = c(
      "6.250",
      "2.675",
      "0.125",
      "2.500",
      "3.500",
      "7.500",
      "36.500",
      "0.150",
      "1.005",
      "0.285",
      "0.023",
      "0.001",
      "1.000",
      "-6.250",
      "-0.125",
      "-2.500",
      "0.333",
      "0.667",
      "1234.500",
      "-0.040",
      "0.000"
    ),
    "#.00" = c(
      "6.25",
      "2.68",
      ".13",
      "2.50",
      "3.50",
      "7.50",
      "36.50",
      ".15",
      "1.01",
      ".29",
      ".02",
      ".00",
      "1.00",
      "-6.25",
      "-.13",
      "-2.50",
      ".33",
      ".67",
      "1234.50",
      "-.04",
      ".00"
    ),
    "#.000" = c(
      "6.250",
      "2.675",
      ".125",
      "2.500",
      "3.500",
      "7.500",
      "36.500",
      ".150",
      "1.005",
      ".285",
      ".023",
      ".001",
      "1.000",
      "-6.250",
      "-.125",
      "-2.500",
      ".333",
      ".667",
      "1234.500",
      "-.040",
      ".000"
    )
  )
  specs <- list(
    "0" = spicy:::.xl_spec(0),
    "0.0" = spicy:::.xl_spec(1),
    "0.00" = spicy:::.xl_spec(2),
    "0.000" = spicy:::.xl_spec(3),
    "#.00" = spicy:::.xl_spec(2, lead_zero = FALSE),
    "#.000" = spicy:::.xl_spec(3, lead_zero = FALSE)
  )
  for (code in names(excel)) {
    expect_identical(spicy:::.xl_numfmt(specs[[code]]), code)
    shown <- vapply(values, spicy:::.xl_shown, "", spec = specs[[code]])
    expect_identical(shown, excel[[code]], label = code)
  }
  # The sections of a signed format, and a literal suffix.
  values <- c(
    0.001,
    -0.001,
    0,
    0.005,
    -0.005,
    12.375,
    -12.375,
    0.5,
    -0.5,
    2.675
  )
  excel <- list(
    "+0.00;-0.00;0.00" = c(
      "+0.00",
      "-0.00",
      "0.00",
      "+0.01",
      "-0.01",
      "+12.38",
      "-12.38",
      "+0.50",
      "-0.50",
      "+2.68"
    ),
    "0.00\" (1, 29)\"" = c(
      "0.00 (1, 29)",
      "0.00 (1, 29)",
      "0.00 (1, 29)",
      "0.01 (1, 29)",
      "-0.01 (1, 29)",
      "12.38 (1, 29)",
      "-12.38 (1, 29)",
      "0.50 (1, 29)",
      "-0.50 (1, 29)",
      "2.68 (1, 29)"
    ),
    "+0;-0;0" = c("+0", "-0", "0", "+0", "-0", "+12", "-12", "+1", "-1", "+3")
  )
  specs <- list(
    spicy:::.xl_spec(2, signed = TRUE),
    spicy:::.xl_spec(2, suffix = " (1, 29)"),
    spicy:::.xl_spec(0, signed = TRUE)
  )
  for (k in seq_along(excel)) {
    expect_identical(spicy:::.xl_numfmt(specs[[k]]), names(excel)[[k]])
    shown <- vapply(values, spicy:::.xl_shown, "", spec = specs[[k]])
    expect_identical(shown, excel[[k]], label = names(excel)[[k]])
  }
})

# Read on the same Excel 16.0 (build 20527) on 2026-11-14: a format with a
# section for the negative values keeps the minus of a value that rounds
# to zero, and changes nothing else.
test_that("the emulator shows the negative section as Excel showed it", {
  values <- c(
    -0.004,
    -0.04,
    -0.0004,
    -0.4,
    -0.0049,
    -0.005,
    -1.234,
    -12.5,
    -0.125,
    -6.25,
    -2.675,
    0,
    0.004,
    1.234,
    2.675,
    0.5,
    -0.5
  )
  excel <- list(
    "0.00;-0.00" = c(
      "-0.00",
      "-0.04",
      "-0.00",
      "-0.40",
      "-0.00",
      "-0.01",
      "-1.23",
      "-12.50",
      "-0.13",
      "-6.25",
      "-2.68",
      "0.00",
      "0.00",
      "1.23",
      "2.68",
      "0.50",
      "-0.50"
    ),
    "0.0;-0.0" = c(
      "-0.0",
      "-0.0",
      "-0.0",
      "-0.4",
      "-0.0",
      "-0.0",
      "-1.2",
      "-12.5",
      "-0.1",
      "-6.3",
      "-2.7",
      "0.0",
      "0.0",
      "1.2",
      "2.7",
      "0.5",
      "-0.5"
    ),
    "0.000;-0.000" = c(
      "-0.004",
      "-0.040",
      "-0.000",
      "-0.400",
      "-0.005",
      "-0.005",
      "-1.234",
      "-12.500",
      "-0.125",
      "-6.250",
      "-2.675",
      "0.000",
      "0.004",
      "1.234",
      "2.675",
      "0.500",
      "-0.500"
    ),
    "#.00;-#.00" = c(
      "-.00",
      "-.04",
      "-.00",
      "-.40",
      "-.00",
      "-.01",
      "-1.23",
      "-12.50",
      "-.13",
      "-6.25",
      "-2.68",
      ".00",
      ".00",
      "1.23",
      "2.68",
      ".50",
      "-.50"
    ),
    "#.000;-#.000" = c(
      "-.004",
      "-.040",
      "-.000",
      "-.400",
      "-.005",
      "-.005",
      "-1.234",
      "-12.500",
      "-.125",
      "-6.250",
      "-2.675",
      ".000",
      ".004",
      "1.234",
      "2.675",
      ".500",
      "-.500"
    ),
    "0;-0" = c(
      "-0",
      "-0",
      "-0",
      "-0",
      "-0",
      "-0",
      "-1",
      "-13",
      "-0",
      "-6",
      "-3",
      "0",
      "0",
      "1",
      "3",
      "1",
      "-1"
    ),
    "0.00\" (1, 29)\";-0.00\" (1, 29)\"" = c(
      "-0.00 (1, 29)",
      "-0.04 (1, 29)",
      "-0.00 (1, 29)",
      "-0.40 (1, 29)",
      "-0.00 (1, 29)",
      "-0.01 (1, 29)",
      "-1.23 (1, 29)",
      "-12.50 (1, 29)",
      "-0.13 (1, 29)",
      "-6.25 (1, 29)",
      "-2.68 (1, 29)",
      "0.00 (1, 29)",
      "0.00 (1, 29)",
      "1.23 (1, 29)",
      "2.68 (1, 29)",
      "0.50 (1, 29)",
      "-0.50 (1, 29)"
    )
  )
  specs <- list(
    spicy:::.xl_spec(2),
    spicy:::.xl_spec(1),
    spicy:::.xl_spec(3),
    spicy:::.xl_spec(2, lead_zero = FALSE),
    spicy:::.xl_spec(3, lead_zero = FALSE),
    spicy:::.xl_spec(0),
    spicy:::.xl_spec(2, suffix = " (1, 29)")
  )
  for (k in seq_along(excel)) {
    s <- specs[[k]]
    s$neg <- TRUE
    expect_identical(spicy:::.xl_numfmt(s), names(excel)[[k]])
    shown <- vapply(values, spicy:::.xl_shown, "", spec = s)
    expect_identical(shown, excel[[k]], label = names(excel)[[k]])
  }
})

# Past 15 significant digits Excel shows zeros: it keeps no more digits
# of a number (Microsoft, "Excel specifications and limits": number
# precision, 15 digits).
test_that("the emulator shows zeros past the 15th significant digit", {
  expect_identical(
    spicy:::.xl_shown(123456789012345678, spicy:::.xl_spec(0)),
    "123456789012346000"
  )
  expect_identical(
    spicy:::.xl_shown(1234567.891234567, spicy:::.xl_spec(8)),
    "1234567.89123457"
  )
  expect_identical(
    spicy:::.xl_shown(-1e15, spicy:::.xl_spec(2)),
    "-1000000000000000.00"
  )
  # A number of decimals that is not one is read as none.
  for (d in list(NA, "x", -1L, 1:2)) {
    expect_identical(spicy:::.xl_spec(d)$decimals, 0L)
  }
})

test_that(".xl_cell() writes a number Excel shows as the console does, or text", {
  cell <- spicy:::.xl_cell
  spec2 <- spicy:::.xl_spec(2)
  # The typed value at full precision, under the column's format.
  expect_identical(
    cell("65.07", 65.0712, spec2),
    list(value = 65.0712, numfmt = "0.00")
  )
  # Half way: Excel would show 6.3, the console shows 6.2.
  expect_identical(
    cell("6.2", 6.25, spicy:::.xl_spec(1)),
    list(value = 6.2, numfmt = "0.0")
  )
  # A p-value shortened by the style takes the format its text shows.
  expect_identical(
    cell(".02", 0.0233, spicy:::.xl_spec(3, lead_zero = FALSE)),
    list(value = 0.0233, numfmt = "#.00")
  )
  # No typed value: the value shown.
  expect_identical(cell("12.5", NA, NULL), list(value = 12.5, numfmt = "0.0"))
  # The reader's mark: a comma is the point of a number cell.
  expect_identical(
    cell("65,07", 65.0712, spec2, ","),
    list(value = 65.0712, numfmt = "0.00")
  )
  expect_identical(cell("1·5", 1.5, spicy:::.xl_spec(1), "·")$value, 1.5)
  # Signs and suffixes of the regression's codes.
  expect_identical(
    cell("+0.07", 0.0712, spicy:::.xl_spec(2, signed = TRUE))$numfmt,
    "+0.00;-0.00;0.00"
  )
  expect_identical(
    cell("12.38 (1, 29)", 12.3812, spicy:::.xl_spec(2, suffix = " (1, 29)")),
    list(value = 12.3812, numfmt = "0.00\" (1, 29)\"")
  )
  # A negative estimate the console prints "0.00": the typed value under
  # the column's format, which Excel shows "0.00" too.
  expect_identical(
    cell("0.00", -0.0038, spec2),
    list(value = -0.0038, numfmt = "0.00")
  )
  # A negative bound printed "-0.00": a section for the negative values,
  # in that cell only; the other cells keep the column's format.
  expect_identical(
    cell("-0.00", -0.0038, spec2),
    list(value = -0.0038, numfmt = "0.00;-0.00")
  )
  expect_identical(
    cell("-.00", -0.0038, spicy:::.xl_spec(2, lead_zero = FALSE))$numfmt,
    "#.00;-#.00"
  )
  expect_identical(cell("-0.004", -0.0038, spicy:::.xl_spec(3))$numfmt, "0.000")
  # With no typed value, its sign is not known: the console's text.
  expect_identical(cell("-0.00", NA, spec2), list(text = "-0.00"))
  # Text: what no number shows.
  for (x in c(
    "<.001",
    "<0,001",
    "3.40e+07",
    "12.3 (4.5)",
    "[1.20, 3.40]",
    "–",
    "64.63***",
    "Yes",
    "249/1175"
  )) {
    expect_identical(cell(x, 1, spec2, ","), list(text = x), label = x)
  }
  expect_null(cell("", 1, spec2))
  expect_null(cell(NA_character_, 1, spec2))
})

# ---- excel_append: several tables in one workbook ---------------------------

.xa_sheets <- function(path) {
  unname(openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(path)))
}
.xa_read <- function(path, sheet) {
  openxlsx2::read_xlsx(path, sheet = sheet, col_names = FALSE)
}
.xa_cat <- function(...) {
  suppressMessages(table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    output = "excel",
    ...
  ))
}
.xa_cont <- function(...) {
  suppressMessages(table_continuous(
    sochealth,
    select = c(bmi, age),
    by = sex,
    output = "excel",
    ...
  ))
}
.xa_reg <- function(...) {
  table_regression(
    lm(bmi ~ age + sex, data = sochealth),
    output = "excel",
    ...
  )
}

test_that("excel_append adds tables of three families to one workbook", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "tables.xlsx")
  solo_cat <- file.path(dir, "cat.xlsx")
  solo_reg <- file.path(dir, "reg.xlsx")
  .xa_cat(excel_path = solo_cat)
  .xa_reg(excel_path = solo_reg)
  .xa_cat(excel_path = p)
  res <- withVisible(.xa_reg(excel_path = p, excel_append = TRUE))
  expect_false(res$visible)
  expect_identical(res$value, p)
  expect_identical(.xa_cont(excel_path = p, excel_append = TRUE), p)
  expect_identical(
    .xa_sheets(p),
    c("Categorical", "Regression", "Descriptives")
  )
  # The sheet already there is read back as it was written, and the sheet
  # added holds what a file of its own holds.
  expect_identical(.xa_read(p, 1L), .xa_read(solo_cat, 1L))
  expect_identical(.xa_read(p, 2L), .xa_read(solo_reg, 1L))
})

test_that("excel_append = FALSE replaces the file, TRUE creates a missing one", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.xlsx")
  .xa_cont(excel_path = p)
  .xa_cat(excel_path = p, excel_append = TRUE)
  .xa_cat(excel_path = p)
  expect_identical(.xa_sheets(p), "Categorical")

  q <- file.path(dir, "new.xlsx")
  r <- file.path(dir, "ref.xlsx")
  expect_no_condition(.xa_cat(excel_path = q, excel_append = TRUE))
  .xa_cat(excel_path = r)
  expect_identical(.xa_sheets(q), "Categorical")
  expect_identical(.xa_read(q, 1L), .xa_read(r, 1L))
})

test_that("a sheet name already in the workbook takes a suffix", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.xlsx")
  .xa_reg(excel_path = p)
  # The default name is renamed silently: appending the same table twice.
  expect_no_warning(.xa_reg(excel_path = p, excel_append = TRUE))
  # A name typed is renamed under a warning that names the sheet written.
  # Case is ignored, as Excel compares names: "REGRESSION" is taken.
  w <- expect_warning(
    .xa_reg(excel_path = p, excel_sheet = "REGRESSION", excel_append = TRUE),
    class = "spicy_renamed_sheet"
  )
  expect_identical(w$sheet, "REGRESSION (3)")
  expect_match(conditionMessage(w), "REGRESSION (3)", fixed = TRUE)
  expect_no_warning(
    .xa_cat(excel_path = p, excel_sheet = "Models", excel_append = TRUE)
  )
  # The default name of each family carries the same silence.
  expect_no_warning(.xa_cat(excel_path = p, excel_append = TRUE))
  expect_no_warning(.xa_cat(excel_path = p, excel_append = TRUE))
  expect_identical(
    .xa_sheets(p),
    c(
      "Regression",
      "Regression (2)",
      "REGRESSION (3)",
      "Models",
      "Categorical",
      "Categorical (2)"
    )
  )
  # The name is cut so that the whole stays within 31 characters, and a
  # space left at the cut is dropped.
  free <- spicy:::.excel_free_sheet
  long <- strrep("y", 31)
  expect_identical(free(long, toupper(long)), paste0(strrep("y", 27), " (2)"))
  taken <- c(long, paste0(strrep("y", 27), " (", 2:9, ")"))
  expect_identical(free(long, taken), paste0(strrep("y", 26), " (10)"))
  spaced <- paste0(strrep("y", 26), " zzzz")
  expect_identical(free(spaced, spaced), paste0(strrep("y", 26), " (2)"))
  expect_identical(free("Models", "Regression"), "Models")
})

test_that("excel_append reaches the stacked and side-by-side regression routes", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.xlsx")
  m1 <- lm(bmi ~ age, data = sochealth)
  m2 <- lm(bmi ~ age + sex, data = sochealth)
  .xa_cat(excel_path = p)
  table_regression(
    list(m1, m2),
    layout = "stacked",
    output = "excel",
    excel_path = p,
    excel_append = TRUE
  )
  table_stack(
    table_regression(m1),
    table_regression(m2),
    output = "excel",
    excel_path = p,
    excel_append = TRUE
  )
  table_regression_outcomes(
    sochealth,
    outcomes = c(wellbeing_score, bmi),
    exposure = age,
    covariates = sex,
    output = "excel",
    excel_path = p,
    excel_append = TRUE
  )
  expect_length(.xa_sheets(p), 4L)
  expect_identical(.xa_sheets(p)[[1L]], "Categorical")
})

test_that("a sheet name Excel does not accept is an error, appended or not", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.xlsx")
  bad <- c(
    "",
    "   ",
    "\u00A0",
    strrep("a", 32),
    "a/b",
    "a\\b",
    "[a]",
    "a:b",
    "a*",
    "a?",
    "'a",
    "a'",
    "History",
    "HISTORY",
    "tab\there",
    "line\nbreak",
    "a\rb"
  )
  for (s in bad) {
    for (append in c(FALSE, TRUE)) {
      expect_error(
        .xa_reg(excel_path = p, excel_sheet = s, excel_append = append),
        class = "spicy_invalid_sheet_name",
        label = s
      )
      expect_error(
        .xa_cat(excel_path = p, excel_sheet = s, excel_append = append),
        class = "spicy_invalid_sheet_name",
        label = s
      )
    }
  }
  expect_error(
    .xa_cont(excel_path = p, excel_sheet = NA_character_),
    class = "spicy_invalid_input"
  )
  expect_false(file.exists(p))
  # 31 characters and a name with spaces and punctuation Excel accepts.
  .xa_cont(excel_path = p, excel_sheet = strrep("a", 31))
  .xa_cont(
    excel_path = p,
    excel_sheet = "Table 2 (n = 1,200)",
    excel_append = TRUE
  )
  expect_identical(.xa_sheets(p), c(strrep("a", 31), "Table 2 (n = 1,200)"))
})

test_that("a tab in a sheet name never gives two sheets of one name", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.xlsx")
  # openxlsx2 writes a tab or a line break as a space: "tab\there" twice,
  # or "tab\nhere" next to "tab here", would give two sheets "tab here".
  expect_error(
    .xa_reg(excel_path = p, excel_sheet = "tab\there", excel_append = TRUE),
    class = "spicy_invalid_sheet_name"
  )
  expect_false(file.exists(p))
  .xa_reg(excel_path = p, excel_sheet = "tab here")
  expect_error(
    .xa_reg(excel_path = p, excel_sheet = "tab\nhere", excel_append = TRUE),
    class = "spicy_invalid_sheet_name"
  )
  expect_error(
    .xa_cont(excel_path = p, excel_sheet = "tab\there", excel_append = TRUE),
    class = "spicy_invalid_sheet_name"
  )
  expect_identical(.xa_sheets(p), "tab here")
})

test_that("excel_append must be TRUE or FALSE", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.xlsx")
  for (bad in list("yes", NA, c(TRUE, TRUE), 1)) {
    expect_error(
      .xa_cont(excel_path = p, excel_append = bad),
      class = "spicy_invalid_input"
    )
    expect_error(
      .xa_cat(excel_path = p, excel_append = bad),
      class = "spicy_invalid_input"
    )
    expect_error(
      suppressMessages(table_categorical(
        sochealth,
        select = smoking,
        output = "excel",
        excel_path = p,
        excel_append = bad
      )),
      class = "spicy_invalid_input"
    )
    expect_error(
      suppressMessages(table_continuous_lm(
        sochealth,
        select = bmi,
        by = sex,
        output = "excel",
        excel_path = p,
        excel_append = bad
      )),
      class = "spicy_invalid_input"
    )
    expect_error(
      .xa_reg(excel_path = p, excel_append = bad),
      class = "spicy_invalid_input"
    )
  }
  expect_false(file.exists(p))
})

test_that("excel_append refuses a file that is not a workbook", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.xlsx")
  writeLines("not a workbook", p)
  expect_error(
    .xa_reg(excel_path = p, excel_append = TRUE),
    class = "spicy_invalid_input"
  )
  expect_identical(readLines(p), "not a workbook")
  # Without excel_append the file is replaced, as before.
  .xa_reg(excel_path = p)
  expect_identical(.xa_sheets(p), "Regression")
})

test_that("a file that cannot be written is refused with an actionable error", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.xlsx")
  .xa_reg(excel_path = p)
  Sys.chmod(p, "0444")
  withr::defer(Sys.chmod(p, "0666"))
  # A superuser writes a read-only file: nothing to refuse there.
  skip_if(file.access(p, 2L) == 0L, "the read-only file is writable")
  for (append in c(FALSE, TRUE)) {
    expect_error(
      .xa_reg(excel_path = p, excel_append = append),
      class = "spicy_file_locked"
    )
    expect_error(
      .xa_cont(excel_path = p, excel_append = append),
      class = "spicy_file_locked"
    )
  }
  expect_identical(.xa_sheets(p), "Regression")
  # The error names the function called, not the engine that raised it.
  m <- lm(bmi ~ age, data = sochealth)
  called <- function(expr) {
    as.character(tryCatch(expr, error = function(e) e$call)[[1L]])
  }
  expect_identical(.xa_reg(excel_path = p) |> called(), "table_regression")
  expect_identical(
    table_stack(
      table_regression(m),
      table_regression(m),
      output = "excel",
      excel_path = p
    ) |>
      called(),
    "table_stack"
  )
  expect_identical(
    table_regression(
      list(m, m),
      layout = "stacked",
      output = "excel",
      excel_path = p
    ) |>
      called(),
    "table_regression"
  )
  expect_identical(.xa_cont(excel_path = p) |> called(), "table_continuous")
  expect_identical(.xa_cat(excel_path = p) |> called(), "table_categorical")
  expect_identical(
    suppressMessages(table_battery(
      sochealth,
      select = tidyselect::starts_with("info_"),
      output = "excel",
      excel_path = p
    )) |>
      called(),
    "table_battery"
  )
  # A workbook is the one file whose error names Excel.
  err <- expect_error(.xa_reg(excel_path = p), class = "spicy_file_locked")
  expect_match(conditionMessage(err), "Close it in Excel", fixed = TRUE)
})

test_that("a Word file that cannot be written is refused, appended or not", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.docx")
  m <- lm(bmi ~ age, data = sochealth)
  table_regression(m, output = "word", word_path = p)
  size <- file.size(p)
  Sys.chmod(p, "0444")
  withr::defer(Sys.chmod(p, "0666"))
  skip_if(file.access(p, 2L) == 0L, "the read-only file is writable")
  for (append in c(FALSE, TRUE)) {
    err <- expect_error(
      table_regression(m, output = "word", word_path = p, word_append = append),
      class = "spicy_file_locked"
    )
    expect_identical(as.character(err$call[[1L]]), "table_regression")
    expect_false(grepl("Excel", conditionMessage(err), fixed = TRUE))
    expect_error(
      suppressMessages(table_continuous(
        sochealth,
        select = bmi,
        output = "word",
        word_path = p,
        word_append = append
      )),
      class = "spicy_file_locked"
    )
    expect_error(
      table_stack(
        table_regression(m),
        table_regression(m),
        output = "word",
        word_path = p,
        word_append = append
      ),
      class = "spicy_file_locked"
    )
  }
  # The writer checks too, for a caller that skipped the early check.
  expect_error(
    spicy:::.spicy_save_docx(flextable::flextable(mtcars[1:2, 1:2]), p),
    class = "spicy_file_locked"
  )
  expect_identical(file.size(p), size)
})

test_that("the descriptive tables refuse an output file before any work", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  ro <- file.path(dir, "ro.xlsx")
  .xa_reg(excel_path = ro)
  Sys.chmod(ro, "0444")
  withr::defer(Sys.chmod(ro, "0666"))
  # `select` names no column: a table that got to its computation would
  # fail on it, with another class.
  calls <- list(
    table_categorical = function(...) {
      table_categorical(sochealth, select = no_such_column, ...)
    },
    table_continuous = function(...) {
      table_continuous(sochealth, select = no_such_column, ...)
    },
    table_continuous_lm = function(...) {
      table_continuous_lm(sochealth, select = no_such_column, by = sex, ...)
    },
    table_outcome = function(...) {
      table_outcome(sochealth, bmi, select = no_such_column, ...)
    },
    table_multiresponse = function(...) {
      table_multiresponse(sochealth, select = no_such_column, ...)
    },
    table_battery = function(...) {
      table_battery(sochealth, select = no_such_column, ...)
    }
  )
  if (
    requireNamespace("survey", quietly = TRUE) &&
      utils::packageVersion("survey") >= "4.5"
  ) {
    des <- survey::svydesign(ids = ~1, weights = ~weight, data = sochealth)
    calls$table_categorical_svy <- function(...) {
      table_categorical_svy(des, select = no_such_column, ...)
    }
    calls$table_continuous_svy <- function(...) {
      table_continuous_svy(des, select = no_such_column, ...)
    }
    calls$table_outcome_svy <- function(...) {
      table_outcome_svy(des, bmi, select = no_such_column, ...)
    }
    calls$table_battery_svy <- function(...) {
      table_battery_svy(des, select = no_such_column, ...)
    }
  }
  p <- file.path(dir, "t.xlsx")
  q <- function(e) suppressMessages(e)
  for (fn in names(calls)) {
    f <- calls[[fn]]
    # The control: with good output arguments, the computation fails.
    err <- expect_error(q(f(output = "excel", excel_path = p)), label = fn)
    expect_false(
      inherits(err, c("spicy_invalid_sheet_name", "spicy_file_locked")),
      label = fn
    )
    expect_error(
      q(f(output = "excel", excel_path = p, excel_sheet = "a:b")),
      class = "spicy_invalid_sheet_name",
      label = fn
    )
    expect_error(
      q(f(output = "excel", excel_path = p, excel_append = NA)),
      "`excel_append` must be TRUE or FALSE",
      fixed = TRUE,
      label = fn
    )
    expect_error(
      q(f(output = "word", word_path = p)),
      "`word_path` must be a path ending in \".docx\"",
      fixed = TRUE,
      label = fn
    )
    if (file.access(ro, 2L) != 0L) {
      err <- expect_error(
        q(f(output = "excel", excel_path = ro)),
        class = "spicy_file_locked",
        label = fn
      )
      expect_identical(as.character(err$call[[1L]]), fn, label = fn)
    }
  }
  expect_false(file.exists(p))
})

test_that("a Word template that is not there is refused in the name of the call", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.docx")
  tpl <- file.path(dir, "none.docx")
  called <- function(expr) {
    as.character(tryCatch(expr, error = function(e) e$call)[[1L]])
  }
  m <- lm(bmi ~ age, data = sochealth)
  expect_identical(
    table_regression(m, output = "word", word_path = p, word_template = tpl) |>
      called(),
    "table_regression"
  )
  expect_identical(
    suppressMessages(table_continuous(
      sochealth,
      select = bmi,
      output = "word",
      word_path = p,
      word_template = tpl
    )) |>
      called(),
    "table_continuous"
  )
  expect_identical(
    suppressMessages(table_continuous_lm(
      sochealth,
      select = bmi,
      by = sex,
      output = "word",
      word_path = p,
      word_template = tpl
    )) |>
      called(),
    "table_continuous_lm"
  )
})

test_that("excel_append keeps the sheets already in the workbook", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "own.xlsx")
  # A workbook of the user's: a pivot table on its source data, a formula,
  # a styled cell, set column widths.
  wb <- openxlsx2::wb_workbook()
  wb <- openxlsx2::wb_add_worksheet(wb, "Src")
  wb <- openxlsx2::wb_add_data(
    wb,
    x = data.frame(g = c("a", "b", "a", "b"), x = 1:4)
  )
  wb <- openxlsx2::wb_add_worksheet(wb, "Pivot")
  wb <- openxlsx2::wb_add_pivot_table(
    wb,
    x = openxlsx2::wb_data(wb, sheet = "Src"),
    sheet = "Pivot",
    dims = "A3",
    rows = "g",
    data = "x"
  )
  wb <- openxlsx2::wb_add_worksheet(wb, "Calc")
  wb <- openxlsx2::wb_add_data(wb, x = 1:3, dims = "A1")
  wb <- openxlsx2::wb_add_formula(wb, x = "SUM(A1:A3)", dims = "B1")
  wb <- openxlsx2::wb_add_fill(
    wb,
    dims = "A1",
    color = openxlsx2::wb_color("FFFFFF00")
  )
  wb <- openxlsx2::wb_add_font(wb, dims = "A1", bold = TRUE)
  wb <- openxlsx2::wb_set_col_widths(wb, cols = 1:2, widths = c(20, 7))
  openxlsx2::wb_save(wb, p)
  parts <- function(path) {
    out <- tempfile("xlsx")
    on.exit(unlink(out, recursive = TRUE), add = TRUE)
    utils::unzip(path, exdir = out)
    files <- list.files(out, recursive = TRUE)
    stats::setNames(
      lapply(file.path(out, files), function(f) {
        paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      }),
      files
    )
  }
  before <- parts(p)
  style_before <- openxlsx2::wb_load(p)$get_cell_style(
    sheet = "Calc",
    dims = "A1"
  )
  .xa_reg(excel_path = p, excel_append = TRUE)
  after <- parts(p)
  expect_identical(.xa_sheets(p), c("Src", "Pivot", "Calc", "Regression"))
  # The XML of each sheet already there comes back byte for byte: cells,
  # formula, style ids, column widths.
  sheets <- grep(
    "^xl/worksheets/sheet[0-9]+\\.xml$",
    names(before),
    value = TRUE
  )
  expect_length(sheets, 3L)
  for (s in sheets) {
    expect_identical(after[[s]], before[[s]], label = s)
  }
  # The pivot table keeps its definition (openxlsx2 rewrites only the
  # whitespace between its tags).
  pv <- grep("^xl/pivotTables/", names(before), value = TRUE)
  expect_gt(length(pv), 0L)
  for (s in pv) {
    expect_identical(
      gsub(">\\s+<", "><", after[[s]]),
      gsub(">\\s+<", "><", before[[s]]),
      label = s
    )
  }
  # The style a cell points to is the same style.
  w <- openxlsx2::wb_load(p)
  expect_identical(w$get_cell_style(sheet = "Calc", dims = "A1"), style_before)
  expect_identical(
    as.character(openxlsx2::read_xlsx(
      p,
      sheet = "Calc",
      dims = "B1",
      col_names = FALSE,
      show_formula = TRUE
    )[[1L]]),
    "SUM(A1:A3)"
  )
})

test_that("a sheet name is counted as Excel counts it, an emoji for two", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.xlsx")
  emoji <- "\U0001F600"
  # 31 characters, 32 UTF-16 units: Excel 16 does not open the workbook.
  for (s in paste0(c(emoji, ""), strrep("b", 30), c("", emoji))) {
    expect_error(
      .xa_cont(excel_path = p, excel_sheet = s),
      "it has 32 characters as Excel counts them, an emoji for two",
      class = "spicy_invalid_sheet_name",
      fixed = TRUE
    )
  }
  expect_false(file.exists(p))
  # 30 characters, 31 units: Excel opens it. The numbered copy of an
  # appended sheet stays within 31 units too: 25 characters, 27 units.
  full <- paste0(emoji, emoji, strrep("c", 27))
  .xa_cont(excel_path = p, excel_sheet = full)
  expect_warning(
    .xa_cont(excel_path = p, excel_sheet = full, excel_append = TRUE),
    class = "spicy_renamed_sheet"
  )
  expect_identical(
    .xa_sheets(p),
    c(full, paste0(emoji, emoji, strrep("c", 23), " (2)"))
  )
  # An emoji the cut would split is dropped whole.
  split <- paste0(strrep("d", 26), emoji, "ddd")
  expect_identical(
    spicy:::.excel_free_sheet(split, split),
    paste0(strrep("d", 26), " (2)")
  )
})
