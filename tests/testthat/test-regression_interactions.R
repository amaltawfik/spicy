# Interaction rows of table_regression(): named from their parts, the rows
# of an interaction with a factor grouped under a header. Only the display
# changes: keep, drop, order, inline(), tidy() and the long output read the
# coefficient names.

.ix_data <- function() {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$gear <- factor(d$gear)
  d$am <- factor(d$am, labels = c("auto", "manual"))
  attr(d$hp, "label") <- "Horsepower"
  attr(d$cyl, "label") <- "Cylinders"
  attr(d$gear, "label") <- "Gears"
  d
}

.ix <- function(...) paste(..., sep = " \u00D7 ")

.ix_rows <- function(x) trimws(x$Variable)

test_that("an interaction row is named from its parts, its factor rows under a header", {
  skip_on_cran()
  fit <- lm(mpg ~ hp * cyl + wt * am, data = .ix_data())
  # The engine's names.
  expect_true(all(
    c("hp:cyl6", "hp:cyl8", "wt:ammanual") %in% names(stats::coef(fit))
  ))
  out <- .ix_rows(table_regression(fit))
  # Two rows: a header, then each level as on its own level row.
  at <- match(paste0(.ix("hp", "cyl"), ":"), out)
  expect_false(is.na(at))
  expect_identical(out[at + 1:2], c(.ix("hp", "6"), .ix("hp", "8")))
  # One row: no header.
  expect_true(.ix("wt", "manual") %in% out)
  expect_false(paste0(.ix("wt", "am"), ":") %in% out)
  expect_false(any(grepl("hp:cyl", out, fixed = TRUE)))

  # labels = TRUE: each part takes its label, the level its name.
  lab <- .ix_rows(table_regression(fit, labels = TRUE))
  expect_true(all(
    c(
      paste0(.ix("Horsepower", "Cylinders"), ":"),
      .ix("Horsepower", "6"),
      .ix("Horsepower", "8"),
      .ix("wt", "manual")
    ) %in%
      lab
  ))

  # Flat: no header, the coefficient names of the parts.
  flat <- .ix_rows(table_regression(fit, factor_layout = "flat"))
  expect_true(all(
    c(.ix("hp", "cyl6"), .ix("hp", "cyl8"), .ix("wt", "ammanual")) %in% flat
  ))
  expect_false(any(grepl(":$", flat)))
})

test_that("a label the user gives to the term or the row wins", {
  skip_on_cran()
  fit <- lm(mpg ~ hp * cyl + wt * am, data = .ix_data())
  out <- .ix_rows(table_regression(
    fit,
    labels = c(
      "hp:cyl" = "HP by cyl",
      "hp:cyl8" = "Eight",
      "wt:ammanual" = "Weight, manual"
    )
  ))
  expect_true(all(
    c("HP by cyl:", .ix("hp", "6"), "Eight", "Weight, manual") %in% out
  ))
  # A label of a part flows into the interaction.
  part <- .ix_rows(table_regression(fit, labels = c(hp = "HP")))
  expect_true(all(
    c("HP", paste0(.ix("HP", "cyl"), ":"), .ix("HP", "6")) %in% part
  ))
})

test_that("the header carries the term's test, the rows their coefficients", {
  skip_on_cran()
  fit <- lm(mpg ~ hp * cyl + wt * am, data = .ix_data())
  body <- as_structured(
    table_regression(fit, show_columns = c("b", "partial_f"))
  )$body
  blk <- body[body$.variable %in% "hp:cyl", ]
  expect_identical(blk$.row_role, c("factor_header", "level", "level"))
  expect_identical(blk$.level, c(NA, "hp:cyl6", "hp:cyl8"))
  ref <- stats::anova(
    lm(mpg ~ hp + cyl + wt * am, data = .ix_data()),
    fit
  )
  expect_equal(blk$F[[1L]], ref$F[[2L]], tolerance = 1e-8)
  expect_true(all(is.na(blk$F[-1L])))
  expect_equal(
    blk$B[-1L],
    unname(stats::coef(fit)[c("hp:cyl6", "hp:cyl8")]),
    tolerance = 1e-10
  )
  # The AME column has no value on interaction rows, as before.
  ame <- table_regression(fit, show_columns = c("b", "ame"))
  rows <- .ix_rows(ame) %in%
    c(.ix("hp", "6"), .ix("hp", "8"), .ix("wt", "manual"))
  expect_identical(sum(rows), 3L)
  cells <- ame$AME[rows]
  expect_true(all(is.na(cells) | !nzchar(trimws(cells))))
})

test_that("keep, drop, order and add_rows read the coefficient names", {
  skip_on_cran()
  fit <- lm(mpg ~ hp * cyl + wt * am, data = .ix_data())
  # order moves the block as one unit.
  out <- .ix_rows(table_regression(fit, order = "hp:cyl8"))
  expect_identical(
    out[2:4],
    c(paste0(.ix("hp", "cyl"), ":"), .ix("hp", "6"), .ix("hp", "8"))
  )
  # drop takes one row, the header stays over the other.
  out <- .ix_rows(table_regression(fit, drop = "hp:cyl6"))
  expect_true(all(c(paste0(.ix("hp", "cyl"), ":"), .ix("hp", "8")) %in% out))
  expect_false(.ix("hp", "6") %in% out)
  # keep matches the coefficient names.
  out <- .ix_rows(table_regression(fit, keep = "cyl"))
  expect_true(all(
    c("cyl:", paste0(.ix("hp", "cyl"), ":"), .ix("hp", "6")) %in% out
  ))
  expect_false(.ix("wt", "manual") %in% out)
  # A row added under a name with a colon is text, never an interaction.
  out <- .ix_rows(table_regression(
    fit,
    add_rows = data.frame(term = "hp:cyl8", B = "yes")
  ))
  expect_identical(sum(out == "hp:cyl8"), 1L)
  expect_identical(sum(out == .ix("hp", "8")), 1L)
})

test_that("tidy(), the long output and inline() keep the coefficient names", {
  skip_on_cran()
  skip_if_not_installed("broom")
  fit <- lm(mpg ~ hp * cyl + wt * am, data = .ix_data())
  tb <- table_regression(fit)
  td <- broom::tidy(tb)
  expect_true(all(c("hp:cyl6", "hp:cyl8", "wt:ammanual") %in% td$term))
  lg <- table_regression(fit, output = "long")
  ix <- lg[lg$term %in% c("hp:cyl6", "hp:cyl8", "wt:ammanual"), ]
  expect_gt(nrow(ix), 0L)
  expect_true(all(is.na(ix$factor_term)))
  expect_true(all(is.na(ix$factor_level)))
  expect_identical(
    inline(tb, "hp:cyl8"),
    format(round(stats::coef(fit)[["hp:cyl8"]], 2), nsmall = 2)
  )
  expect_identical(
    inline(tb, "wt:ammanual"),
    format(round(stats::coef(fit)[["wt:ammanual"]], 2), nsmall = 2)
  )
})

test_that("the separator is a key of its own: French and spicy.labels", {
  skip_on_cran()
  fit <- lm(mpg ~ hp * cyl, data = .ix_data())
  fr <- withr::with_options(
    list(spicy.language = "fr"),
    list(
      rows = .ix_rows(table_regression(fit)),
      header = trimws(spicy_fmt("label_block_header", .ix("hp", "cyl")))
    )
  )
  expect_true(grepl(":$", fr$header))
  expect_true(all(c(fr$header, .ix("hp", "6"), .ix("hp", "8")) %in% fr$rows))
  ascii <- withr::with_options(
    list(spicy.labels = list(label_interaction_sep = " x ")),
    .ix_rows(table_regression(fit))
  )
  expect_true(all(c("hp x cyl:", "hp x 6", "hp x 8") %in% ascii))
})

test_that("higher orders, two factors, contrasts and odd levels", {
  skip_on_cran()
  d <- .ix_data()
  out <- .ix_rows(table_regression(
    lm(mpg ~ cyl * gear + hp * wt * qsec, data = d),
    labels = TRUE
  ))
  at <- match(paste0(.ix("Cylinders", "Gears"), ":"), out)
  expect_false(is.na(at))
  expect_identical(
    out[at + 1:4],
    c(.ix("6", "4"), .ix("8", "4"), .ix("6", "5"), .ix("8", "5"))
  )
  expect_true(.ix("Horsepower", "wt", "qsec") %in% out)
  # No main effect: the factor is coded in full, its rows under a header.
  out <- .ix_rows(table_regression(lm(mpg ~ hp:am, data = d)))
  expect_identical(
    out[2:4],
    c(paste0(.ix("hp", "am"), ":"), .ix("hp", "auto"), .ix("hp", "manual"))
  )
  # Sum contrasts: the level is the column suffix, as on the main effect.
  out <- .ix_rows(table_regression(
    lm(mpg ~ hp * cyl, data = d, contrasts = list(cyl = "contr.sum"))
  ))
  expect_true(all(c(.ix("hp", "1"), .ix("hp", "2")) %in% out))
  # A matrix term: the column name stands for the part.
  out <- .ix_rows(table_regression(lm(mpg ~ poly(hp, 2) * am, data = d)))
  expect_true(all(
    c(.ix("poly(hp, 2)1", "manual"), .ix("poly(hp, 2)2", "manual")) %in% out
  ))
  # Levels holding a colon or a space are read from the model, never split.
  d$k <- factor(ifelse(d$vs == 1, "a:b", "c d"))
  out <- .ix_rows(table_regression(lm(mpg ~ hp * k, data = d)))
  expect_true(.ix("hp", "c d") %in% out)
  expect_false(any(grepl("hp:k", out, fixed = TRUE)))
})

test_that("glmmTMB components and multinom columns name their interactions", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("nnet")
  set.seed(3)
  d <- data.frame(
    x = stats::rnorm(300),
    g = factor(sample(c("a", "b"), 300, TRUE))
  )
  d$y <- stats::rpois(300, exp(0.3 * d$x)) * stats::rbinom(300, 1, 0.7)
  fz <- glmmTMB::glmmTMB(
    y ~ x * g,
    ziformula = ~ x * g,
    family = stats::poisson,
    data = d
  )
  out <- .ix_rows(table_regression(fz))
  expect_true(all(c(.ix("x", "b"), .ix("x", "g: b")) %in% out))
  expect_false(any(grepl("x:g", out, fixed = TRUE)))
  set.seed(4)
  d$m <- factor(sample(c("p", "q", "r"), 300, TRUE))
  fm <- nnet::multinom(m ~ x * g, data = d, trace = FALSE)
  out <- .ix_rows(table_regression(fm))
  expect_true(.ix("x", "b") %in% out)
})

test_that("fixest i() interactions stay as the engine names them", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  d <- .ix_data()
  ff <- fixest::feols(mpg ~ i(cyl, hp) + wt, data = d)
  out <- .ix_rows(table_regression(ff))
  expect_true(all(c("cyl::4:hp", "cyl::6:hp", "cyl::8:hp") %in% out))
  expect_false(any(grepl("\u00D7", out, fixed = TRUE)))
})

test_that("ci_layout = \"joined\" keeps the interaction rows and header", {
  skip_on_cran()
  fit <- lm(mpg ~ hp * cyl + wt * am, data = .ix_data())
  tb <- function(layout) {
    table_regression(
      fit,
      ci_layout = layout,
      show_columns = c("b", "ci", "partial_f")
    )
  }
  split <- tb("split")
  joined <- tb("joined")
  expect_true(paste0(.ix("hp", "cyl"), ":") %in% .ix_rows(joined))
  expect_identical(.ix_rows(joined), .ix_rows(split))
  keys <- c("variable", "label", "level", ".row_role")
  dj <- as.data.frame(joined)
  expect_identical(dj[keys], as.data.frame(split)[keys])
  blk <- dj[dj$variable %in% "hp:cyl", ]
  expect_identical(blk$level, c(NA, "hp:cyl6", "hp:cyl8"))
  expect_false(is.na(blk$F[[1L]]))
})
