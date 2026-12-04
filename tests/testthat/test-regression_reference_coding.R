# A factor under an indicator coding whose reference is not its first
# level: the reference is read off the contrast matrix of the fit, not
# off the coefficient names. The table names the levels (A, C), not the
# columns of the matrix ("1", "3"), and its reference row sits on the
# true reference.

.coding_data <- function() {
  set.seed(2)
  data.frame(
    y = rnorm(240),
    yb = rbinom(240, 1, 0.4),
    x = rnorm(240),
    id = factor(rep(seq_len(24), each = 10)),
    g = factor(sample(c("A", "B", "C"), 240, TRUE))
  )
}

.coding_unnamed <- function(d) {
  stats::contrasts(d$g) <- stats::contr.treatment(3, base = 2)
  d
}

.coding_named <- function(d) {
  stats::contrasts(d$g) <- stats::contr.treatment(levels(d$g), base = 2)
  d
}

# The rows of factor g in the typed body: level, role.
.coding_rows <- function(fit) {
  s <- as_structured(table_regression(fit))
  b <- s$body[s$body$.variable %in% "g" & !is.na(s$body$.level), ]
  list(level = b$.level, role = b$.row_role)
}

.expect_coding <- function(fit, ref, others) {
  r <- .coding_rows(fit)
  expect_setequal(r$level, c(ref, others))
  expect_identical(r$level[r$role == "reference"], ref)
  expect_setequal(r$level[r$role == "level"], others)
  expect_false(any(r$level %in% c("1", "2", "3")))
}

test_that("contr.treatment(3, base = 2), unnamed: reference B, levels A and C", {
  d <- .coding_unnamed(.coding_data())
  fit <- lm(y ~ g + x, d)
  expect_identical(names(coef(fit))[2:3], c("g1", "g3"))
  .expect_coding(fit, "B", c("A", "C"))
  # The rows follow the levels, the reference at its place.
  expect_identical(.coding_rows(fit)$level, c("A", "B", "C"))
  expect_identical(
    .coding_rows(fit)$role,
    c("level", "reference", "level")
  )
  td <- broom::tidy(table_regression(fit))
  expect_identical(td$factor_level[match(c("g1", "g3"), td$term)], c("A", "C"))
  .expect_coding(glm(yb ~ g + x, binomial, d), "B", c("A", "C"))
})

test_that("contr.treatment(levels, base = 2): reference B", {
  d <- .coding_named(.coding_data())
  fit <- lm(y ~ g + x, d)
  expect_identical(names(coef(fit))[2:3], c("gA", "gC"))
  .expect_coding(fit, "B", c("A", "C"))
  .expect_coding(glm(yb ~ g + x, binomial, d), "B", c("A", "C"))
})

test_that("contr.SAS: the last level is the reference", {
  d <- .coding_data()
  withr::local_options(contrasts = c("contr.SAS", "contr.poly"))
  fit <- lm(y ~ g + x, d)
  expect_identical(names(coef(fit))[2:3], c("gA", "gB"))
  .expect_coding(fit, "C", c("A", "B"))
  expect_identical(.coding_rows(fit)$level, c("A", "B", "C"))
  expect_identical(
    .coding_rows(fit)$role,
    c("level", "level", "reference")
  )
  .expect_coding(glm(yb ~ g + x, binomial, d), "C", c("A", "B"))
})

test_that("the default coding and a fit without an intercept are unchanged", {
  d <- .coding_data()
  .expect_coding(lm(y ~ g + x, d), "A", c("B", "C"))
  expect_identical(.coding_rows(lm(y ~ g + x, d))$level, c("A", "B", "C"))
  # relevel(): the reference is the first level, and leads.
  d2 <- transform(d, g = stats::relevel(g, ref = "B"))
  expect_identical(.coding_rows(lm(y ~ g + x, d2))$level, c("B", "A", "C"))
  r <- .coding_rows(lm(y ~ 0 + g + x, d))
  expect_false(any(r$role == "reference"))
  d <- .coding_unnamed(d)
  r <- .coding_rows(lm(y ~ 0 + g + x, d))
  expect_false(any(r$role == "reference"))
})

test_that("a mixed model reads the matrix from its design (lmer)", {
  skip_if_not_installed("lme4")
  d <- .coding_unnamed(.coding_data())
  # A real between-cluster variance, so that the fit is not singular.
  d$y <- d$y + rep(stats::rnorm(24L), each = 10L)
  fit <- lme4::lmer(y ~ g + x + (1 | id), d)
  .expect_coding(fit, "B", c("A", "C"))
})

test_that("indicator codings are read off the matrix, others are not", {
  lv <- c("A", "B", "C")
  specs <- list(
    a = stats::contr.treatment(3, base = 2),
    b = "contr.SAS",
    c = "contr.sum",
    d = "contr.helmert",
    e = "contr.poly",
    f = "contr.treatment"
  )
  xl <- stats::setNames(rep(list(lv), 6L), names(specs))
  ind <- .spicy_indicator_codings(xl, specs)
  expect_setequal(names(ind), c("a", "b", "f"))
  expect_identical(ind$a$reference, "B")
  expect_identical(ind$a$suffix, c("1", "3"))
  expect_identical(ind$a$level, c("A", "C"))
  expect_identical(ind$b$reference, "C")
  expect_identical(ind$f$reference, "A")
  expect_identical(ind$f$suffix, c("B", "C"))
})

# The AME is taken against the first level (A) whatever the coding; the
# coefficients here against B. Until the AME follows the coefficients'
# reference, each column marks its own reference, on one row per level.
test_that("B and AME each mark their own reference, one row per level", {
  withr::local_options(spicy.language = "en")
  for (d in list(
    .coding_unnamed(.coding_data()),
    .coding_named(.coding_data())
  )) {
    for (fit in list(lm(y ~ g + x, d), glm(yb ~ g + x, binomial, d))) {
      s <- as_structured(table_regression(fit, show_columns = c("b", "ame")))
      tok <- vapply(s$col_meta, function(m) m$token %||% "", character(1))
      b_col <- names(tok)[tok == "b"][1L]
      a_col <- names(tok)[tok == "ame"][1L]
      body <- s$body
      rows <- which(body$.variable %in% "g" & !is.na(body$.level))
      expect_identical(body$.level[rows], c("A", "B", "C"))
      ia <- rows[body$.level[rows] == "A"]
      ib <- rows[body$.level[rows] == "B"]
      ic <- rows[body$.level[rows] == "C"]
      # A: a coefficient, the AME's reference.
      expect_false(is.na(body[[b_col]][[ia]]))
      expect_identical(.struct_cell_status(s, a_col)[[ia]], "reference")
      expect_identical(s$col_meta[[a_col]]$display_cells[[ia]], "(ref.)")
      # B: the coefficients' reference, an AME.
      expect_identical(.struct_cell_status(s, b_col)[[ib]], "reference")
      expect_false(is.na(body[[a_col]][[ib]]))
      # C: both.
      expect_false(is.na(body[[b_col]][[ic]]))
      expect_false(is.na(body[[a_col]][[ic]]))
      # No row is marked as a whole: the references differ by column.
      expect_false(any(body$.row_role[rows] == "reference"))
    }
  }
})
