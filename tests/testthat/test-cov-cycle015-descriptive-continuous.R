# Coverage of table_continuous(), table_continuous_lm() and the writer
# they share with the other descriptive families (export_desc_table()):
# the branches the rest of the suite leaves unexercised, each tested on
# what it does for the user.

.cov15_con <- function() as.data.frame(sochealth)

test_that("rows of a group with no data leave the ledger, declared or not", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- data.frame(g = rep(c("a", "b"), each = 4))
  d$y <- haven::labelled_spss(
    c(1, 2, 99, NA, NA, NA, NA, NA),
    labels = c(Missing = 99),
    na_values = 99
  )
  # Group b has rows and no observed value: no data, not missing values.
  # Under `user_na = TRUE` the 99 is a declared missing value of group a.
  on <- attr(table_continuous(d, y, by = g), "note")
  expect_match(on, "Missing values removed: 1 for y.", fixed = TRUE)
  expect_match(on, "Declared missing values removed: 1 for y.", fixed = TRUE)
  expect_match(on, "No data for y in b.", fixed = TRUE)
  # Under `user_na = FALSE` the 99 is a value: only the NA of group a is
  # a missing value.
  off <- attr(table_continuous(d, y, by = g, user_na = FALSE), "note")
  expect_match(off, "Missing values removed: 1 for y.", fixed = TRUE)
  expect_no_match(off, "Declared missing", fixed = TRUE)
  expect_match(off, "No data for y in b.", fixed = TRUE)
})

test_that("glance() of a table without `weighted_n` reports it as NA", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .cov15_con()
  tb <- table_continuous(d, age)
  expect_true("weighted_n" %in% names(tb))
  tb$weighted_n <- NULL
  gl <- broom::glance(tb)
  expect_true(is.na(gl$weighted_nobs))
  expect_identical(gl$nobs, sum(!is.na(d$age)))
})

test_that("an untitled table writes its header on the first row of the sheet", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  mr <- data.frame(a = c(1, 0, 1, 1, 0), b = c(0, 0, 1, 1, 1))
  p <- withr::local_tempfile(fileext = ".xlsx")
  table_multiresponse(
    mr,
    c(a, b),
    title = FALSE,
    output = "excel",
    excel_path = p
  )
  m <- as.matrix(openxlsx2::read_xlsx(p, col_names = FALSE))
  expect_identical(unname(m[1L, 1:3]), c("Variable", "n", "%"))
})

test_that("a `by` with no observed level is refused, in the plural", {
  skip_on_cran()
  d <- .cov15_con()
  d$sex <- factor(NA, levels = c("Female", "Male"))
  expect_error(
    table_continuous_lm(d, select = bmi, by = sex),
    "`by` (`sex`) has 0 observed non-missing levels",
    fixed = TRUE,
    class = "spicy_invalid_data"
  )
})

test_that("a weighted outcome with data in one level keeps its weighted mean", {
  skip_on_cran()
  d <- .cov15_con()
  d$wellbeing_score[d$sex == "Male"] <- NA
  lg <- table_continuous_lm(
    d,
    select = wellbeing_score,
    by = sex,
    weights = weight,
    output = "long"
  )
  fem <- d[d$sex == "Female" & !is.na(d$wellbeing_score), ]
  expect_equal(
    lg$emmean[[1L]],
    stats::weighted.mean(fem$wellbeing_score, fem$weight),
    tolerance = 1e-12
  )
  expect_true(is.na(lg$emmean[[2L]]))
  expect_equal(lg$weighted_nobs[[1L]], sum(fem$weight), tolerance = 1e-12)
})

test_that("outcomes tested differently are named by the labels the table gives", {
  skip_on_cran()
  x <- data.frame(
    variable = c("a", "a", "b", "b"),
    label = c("Alpha", "Alpha", "Beta", "Beta"),
    predictor_type = "categorical",
    level = c("l1", "l2", "l1", "l2"),
    estimate = c(NA, 1, NA, NA),
    test_type = c("F", "t", "F", NA),
    p.value = c(NA, 0.01, 0.2, NA)
  )
  expect_identical(
    spicy:::.tclm_test_note(
      x,
      outcome_labels = c(a = "A (score)", b = "B (index)")
    ),
    paste(
      "P-values: t-test from the linear model (A (score));",
      "F-test from the linear model (B (index))."
    )
  )
})

test_that("the clipboard of a table without spanners has one header row", {
  skip_on_cran()
  skip_if_not_installed("clipr")
  d <- .cov15_con()
  cap <- new.env()
  # A numeric `by` and no interval: no mean columns, no CI pair, so no
  # spanner and no sub-label row. The clipboard is mocked, never touched.
  with_mocked_bindings(
    expect_message(
      table_continuous_lm(
        d,
        select = bmi,
        by = age,
        ci = FALSE,
        output = "clipboard"
      ),
      "copied to clipboard"
    ),
    clipr_available = function(...) TRUE,
    write_clip = function(content, ...) {
      cap$text <- content
      invisible(content)
    },
    .package = "clipr"
  )
  lines <- strsplit(paste(cap$text, collapse = "\n"), "\n", fixed = TRUE)[[1L]]
  header <- grep("^Variable\t", lines)
  expect_length(header, 1L)
  # The row after the header is the outcome, not an empty sub-label row.
  expect_match(lines[[header + 1L]], "^bmi\t")
})
