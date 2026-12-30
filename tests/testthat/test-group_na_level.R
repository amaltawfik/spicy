# A factor may hold its missing values as a level, NA (`addNA(g)`,
# `factor(g, exclude = NULL)`): the analyst made them a category. The
# descriptive tables show it as the same factor whose level is named "NA".

na_group_data <- function(na) {
  lv <- c("low", "high", na)
  d <- data.frame(
    y = c(4.1, 5.2, 3.3, 6.4, 5.5, 7.6, 2.7, 3.8, 4.9, 6.1, 5.3, 2.2),
    w = rep(c(1, 2, 1.5), 4L),
    a = factor(rep(c("no", "yes", "yes"), 4L)),
    chosen = rep(c(1, 0), 6L),
    other = rep(c(0, 1, 1), 4L)
  )
  d$g <- factor(rep(lv, each = 4L), levels = lv, exclude = NULL)
  d$q <- factor(rep(lv, 4L), levels = lv, exclude = NULL)
  d
}

# The printed table that `f` gives of these data.
expect_na_named <- function(f) {
  shown <- lapply(c(NA, "NA"), function(na) {
    utils::capture.output(print(f(na_group_data(na))))
  })
  expect_equal(shown[[1L]], shown[[2L]])
  body <- shown[[1L]][!startsWith(shown[[1L]], "Note.")]
  expect_true(any(grepl("\\bNA\\b", body)))
}

test_that("a table by a factor with the level NA shows it as a group", {
  skip_on_cran()
  expect_na_named(function(d) table_continuous(d, select = y, by = g))
  expect_na_named(function(d) table_continuous_lm(d, select = y, by = g))
  expect_na_named(function(d) table_categorical(d, select = a, by = g))
  expect_na_named(function(d) table_battery(d, select = a, by = g))
  expect_na_named(function(d) {
    table_multiresponse(d, select = c(chosen, other), by = g)
  })
})

test_that("a design-based table by a factor with the level NA shows it", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  design <- function(d) survey::svydesign(ids = ~1, weights = ~w, data = d)
  expect_na_named(function(d) {
    table_continuous_svy(design(d), select = y, by = g)
  })
  expect_na_named(function(d) {
    suppressWarnings(table_categorical_svy(design(d), select = a, by = g))
  })
  expect_na_named(function(d) {
    suppressWarnings(table_battery_svy(design(d), select = a, by = g))
  })
})

test_that("a variable with the level NA has its row or column", {
  skip_on_cran()
  expect_na_named(function(d) table_categorical(d, select = g))
  expect_na_named(function(d) table_categorical(d, select = g, by = a))
  expect_na_named(function(d) table_battery(d, select = c(g, q)))
  expect_na_named(function(d) table_outcome(d, outcome = y, select = g))
  long <- table_categorical(na_group_data(NA), select = g, output = "long")
  expect_equal(long$n, c(4, 4, 4))
  skip_if_not_installed("survey", "4.5")
  design <- function(d) survey::svydesign(ids = ~1, weights = ~w, data = d)
  expect_na_named(function(d) {
    suppressWarnings(table_categorical_svy(design(d), select = g, by = a))
  })
  expect_na_named(function(d) {
    suppressWarnings(table_battery_svy(design(d), select = c(g, q)))
  })
})

test_that("a level named NA beside the level NA keeps its name", {
  skip_on_cran()
  lv <- c("NA", "high", NA)
  d <- na_group_data(NA)
  d$g <- factor(rep(lv, each = 4L), levels = lv, exclude = NULL)
  shown <- utils::capture.output(print(table_categorical(d, a, by = g)))
  expect_true(any(grepl("NA +high +NA_1 +Total", shown)))
})
