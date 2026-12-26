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
  # One row with a factor: a header too, as a factor of two levels.
  at <- match(paste0(.ix("wt", "am"), ":"), out)
  expect_false(is.na(at))
  expect_identical(out[at + 1L], .ix("wt", "manual"))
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

test_that("fixest i() interactions head their rows, and a label names them", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("broom")
  d <- .ix_data()
  # i(f, x): one slope per level, as hp:cyl in lm.
  ff <- fixest::feols(mpg ~ i(cyl, hp) + wt, data = d)
  out <- .ix_rows(table_regression(ff))
  at <- match(paste0(.ix("cyl", "hp"), ":"), out)
  expect_false(is.na(at))
  expect_identical(
    out[at + 1:3],
    c(.ix("4", "hp"), .ix("6", "hp"), .ix("8", "hp"))
  )
  out <- .ix_rows(table_regression(
    ff,
    labels = c("i(cyl, hp)" = "Slope by cylinders")
  ))
  expect_true("Slope by cylinders:" %in% out)
  # The machine outputs keep the engine's names.
  expect_true(all(
    c("cyl::4:hp", "cyl::6:hp", "cyl::8:hp") %in%
      broom::tidy(table_regression(ff))$term
  ))
  # With a reference level, and x:i(f) and i(f):x, terms of order 2.
  fr <- fixest::feols(mpg ~ i(cyl, hp, ref = "4") + wt, data = d)
  out <- .ix_rows(table_regression(
    fr,
    labels = c('i(cyl, hp, ref = "4")' = "By cyl")
  ))
  at <- match("By cyl:", out)
  expect_identical(out[at + 1:2], c(.ix("6", "hp"), .ix("8", "hp")))
  for (f in list(mpg ~ hp:i(am) + wt, mpg ~ i(am):hp + wt)) {
    fx <- fixest::feols(f, data = d)
    key <- attr(stats::terms(fx), "term.labels")[[2L]]
    expect_no_warning(
      tab <- table_regression(
        fx,
        labels = stats::setNames("Slope by gearbox", key)
      )
    )
    out <- .ix_rows(tab)
    at <- match("Slope by gearbox:", out)
    expect_false(is.na(at))
    expect_length(grep("\u00D7", out[at + 1:2], fixed = TRUE), 2L)
    expect_length(.reg_interaction_rows(list(fx), key)[[key]], 2L)
  }
  # i(f, i.z) keeps the engine's names.
  fz <- fixest::feols(mpg ~ i(cyl, i.am) + wt, data = d)
  expect_true("cyl::4:am::manual" %in% .ix_rows(table_regression(fz)))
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

.ix_two <- function() {
  set.seed(2)
  n <- 200
  d <- data.frame(
    age = stats::rnorm(n, 40, 10),
    x = stats::rnorm(n),
    z = stats::rnorm(n),
    smoker = factor(sample(c("No", "Yes"), n, TRUE)),
    diabetic = factor(sample(c("No", "Yes"), n, TRUE)),
    flag = sample(c(TRUE, FALSE), n, TRUE)
  )
  d$y <- d$age / 10 + d$x + stats::rnorm(n)
  d
}

test_that("an interaction of one row heads it when a factor enters it", {
  skip_on_cran()
  d <- .ix_two()
  # Factor by factor, 2 x 2: one coefficient, under the term.
  fit <- lm(y ~ smoker * diabetic, data = d)
  expect_identical(
    grep(":", names(stats::coef(fit)), fixed = TRUE, value = TRUE),
    "smokerYes:diabeticYes"
  )
  out <- .ix_rows(table_regression(fit))
  at <- match(paste0(.ix("smoker", "diabetic"), ":"), out)
  expect_false(is.na(at))
  expect_identical(out[at + 1L], .ix("Yes", "Yes"))
  # A numeric variable by a factor of two levels, and by a logical.
  out <- .ix_rows(table_regression(lm(y ~ age * smoker, data = d)))
  at <- match(paste0(.ix("age", "smoker"), ":"), out)
  expect_false(is.na(at))
  expect_identical(out[at + 1L], .ix("age", "Yes"))
  out <- .ix_rows(table_regression(lm(y ~ x * flag, data = d)))
  at <- match(paste0(.ix("x", "flag"), ":"), out)
  expect_false(is.na(at))
  expect_identical(out[at + 1L], .ix("x", "TRUE"))
  # Three ways: each term with a factor heads its row.
  out <- .ix_rows(table_regression(lm(y ~ age * smoker * diabetic, data = d)))
  at <- match(paste0(.ix("age", "smoker", "diabetic"), ":"), out)
  expect_false(is.na(at))
  expect_identical(out[at + 1L], .ix("age", "Yes", "Yes"))
  # Numeric by numeric: one row, no header.
  out <- .ix_rows(table_regression(lm(y ~ x * z, data = d)))
  expect_true(.ix("x", "z") %in% out)
  expect_false(paste0(.ix("x", "z"), ":") %in% out)
  # Flat: no header, the coefficient names of the parts.
  out <- .ix_rows(table_regression(
    lm(y ~ smoker * diabetic, data = d),
    factor_layout = "flat"
  ))
  expect_true(.ix("smokerYes", "diabeticYes") %in% out)
  expect_false(any(grepl(":$", out)))
})

test_that("a one-row interaction block: labels, inline() and the keys", {
  skip_on_cran()
  d <- .ix_two()
  fit <- lm(y ~ age * smoker + x * z, data = d)
  head <- paste0(.ix("age", "smoker"), ":")
  expect_no_warning(
    out <- .ix_rows(table_regression(
      fit,
      labels = c("age:smoker" = "Age by smoking")
    ))
  )
  at <- match("Age by smoking:", out)
  expect_false(is.na(at))
  expect_identical(out[at + 1L], .ix("age", "Yes"))
  out <- .ix_rows(table_regression(
    fit,
    labels = c("age:smoker" = "Age by smoking", "age:smokerYes" = "Row")
  ))
  expect_identical(out[match("Age by smoking:", out) + 1L], "Row")
  tb <- table_regression(fit)
  b <- format(round(stats::coef(fit)[["age:smokerYes"]], 2), nsmall = 2)
  expect_identical(inline(tb, "age:smokerYes"), b)
  expect_identical(inline(tb, "age:smoker", "age:smokerYes"), b)
  keys <- c("variable", "level", ".row_role")
  df <- as.data.frame(tb)
  blk <- df[df$variable %in% "age:smoker", keys]
  expect_identical(blk$level, c(NA, "age:smokerYes"))
  expect_identical(blk$.row_role, c("factor_header", "level"))
  num <- df[df$variable %in% "x:z", keys]
  expect_identical(nrow(num), 1L)
  expect_true(is.na(num$level))
  # Flat: the same keys, without the header row.
  fl <- as.data.frame(table_regression(fit, factor_layout = "flat"))
  blk <- fl[fl$variable %in% "age:smoker", keys]
  expect_identical(blk$level, "age:smokerYes")
  body <- as_structured(tb)$body
  expect_identical(
    body$.level[body$.variable %in% "age:smoker"],
    c(NA, "age:smokerYes")
  )
})

test_that("order moves an interaction block whole, and tidy() follows", {
  skip_on_cran()
  skip_if_not_installed("broom")
  set.seed(5)
  d <- data.frame(
    age = stats::rnorm(150, 40, 10),
    x = stats::rnorm(150),
    g3 = factor(sample(c("a", "b", "c"), 150, TRUE))
  )
  d$y <- d$age / 10 + stats::rnorm(150)
  fit <- lm(y ~ age * g3 + x, data = d)
  tb <- table_regression(fit, order = c("x", "age:g3c"))
  out <- .ix_rows(tb)
  expect_identical(
    out[1:5],
    c(
      "(Intercept)",
      "x",
      paste0(.ix("age", "g3"), ":"),
      .ix("age", "b"),
      .ix("age", "c")
    )
  )
  expect_identical(
    broom::tidy(tb)$term,
    c("(Intercept)", "x", "age:g3b", "age:g3c", "age", "g3b", "g3c")
  )
  lg <- table_regression(fit, order = c("x", "age:g3c"), output = "long")
  expect_identical(
    unique(lg$term),
    c("(Intercept)", "x", "age:g3b", "age:g3c", "age", "g3a", "g3b", "g3c")
  )
})

test_that("the header's test matches car::Anova() and drop1()", {
  skip_on_cran()
  skip_if_not_installed("car")
  fit <- lm(mpg ~ hp * cyl + wt, data = .ix_data())
  head_of <- function(x, col) {
    df <- as.data.frame(x)
    v <- df[[col]][df$variable %in% "hp:cyl" & df$.row_role == "factor_header"]
    expect_length(v, 1L)
    v
  }
  for (type in c("II", "III")) {
    ref <- car::Anova(fit, type = if (type == "II") 2 else 3)
    make <- function() {
      table_regression(
        fit,
        show_columns = c("b", "partial_f"),
        partial_type = type
      )
    }
    if (type == "III") {
      # Type III: spicy warns that `cyl` is tested where `hp` is 0.
      expect_warning(tab <- make(), class = "spicy_caveat")
    } else {
      tab <- make()
    }
    got <- head_of(tab, "F")
    expect_equal(got, ref["hp:cyl", "F value"], tolerance = 1e-8, label = type)
  }
  set.seed(4)
  d <- data.frame(
    x = stats::rnorm(300),
    f = factor(sample(c("u", "v", "w"), 300, TRUE))
  )
  d$yb <- stats::rbinom(300, 1, stats::plogis(0.5 * d$x))
  gl <- stats::glm(yb ~ x * f, family = stats::binomial, data = d)
  df <- as.data.frame(table_regression(
    gl,
    show_columns = c("b", "partial_chi2")
  ))
  chi <- names(df)[startsWith(names(df), "χ²")][[1L]]
  got <- df[[chi]][df$variable %in% "x:f" & df$.row_role == "factor_header"]
  expect_length(got, 1L)
  ref <- stats::drop1(gl, test = "Chisq")
  expect_equal(got, ref["x:f", "LRT"], tolerance = 1e-6)
})

test_that("each class heads its interaction with a factor", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("MASS")
  skip_if_not_installed("pscl")
  skip_if_not_installed("betareg")
  skip_if_not_installed("survey")
  set.seed(4)
  n <- 300
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(sample(c("a", "b"), n, TRUE)),
    st = factor(sample(c("s1", "s2"), n, TRUE))
  )
  d$yb <- stats::rbinom(n, 1, stats::plogis(0.5 * d$x))
  d$t <- stats::rexp(n, exp(0.3 * d$x))
  d$ev <- stats::rbinom(n, 1, 0.8)
  d$yo <- cut(d$x + stats::rnorm(n), 4, ordered_result = TRUE)
  d$yc <- stats::rpois(n, exp(0.3 * d$x)) * stats::rbinom(n, 1, 0.7)
  d$p <- stats::plogis(0.3 * d$x + stats::rnorm(n, 0, 0.5))
  has_block <- function(fit, head, row) {
    out <- .ix_rows(table_regression(fit))
    at <- match(paste0(head, ":"), out)
    expect_false(is.na(at), label = head)
    expect_identical(out[at + 1L], row)
    out
  }
  has_block(
    survival::coxph(survival::Surv(t, ev) ~ x * g + strata(st), data = d),
    .ix("x", "g"),
    .ix("x", "b")
  )
  has_block(
    survival::coxph(survival::Surv(t, ev) ~ x + x:strata(st), data = d),
    .ix("x", "strata(st)"),
    .ix("x", "s2")
  )
  has_block(
    MASS::polr(yo ~ x * g, data = d, Hess = TRUE),
    .ix("x", "g"),
    .ix("x", "b")
  )
  out <- has_block(
    pscl::zeroinfl(yc ~ x * g | x * g, data = d),
    .ix("x", "g"),
    .ix("x", "b")
  )
  expect_true(.ix("x", "g: b") %in% out)
  out <- has_block(
    betareg::betareg(p ~ x * g | x * g, data = d),
    .ix("x", "g"),
    .ix("x", "b")
  )
  expect_true(.ix("x", "g: b") %in% out)
  des <- suppressWarnings(survey::svydesign(ids = ~1, data = d))
  has_block(
    survey::svyglm(yb ~ x * g, design = des, family = stats::quasibinomial()),
    .ix("x", "g"),
    .ix("x", "b")
  )
})

test_that("haven labels name the parts; rms splines and selection have their block", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rms")
  skip_if_not_installed("sampleSelection")
  set.seed(4)
  n <- 300
  d <- data.frame(
    x = stats::rnorm(n),
    z = stats::rnorm(n),
    g = factor(sample(c("a", "b"), n, TRUE))
  )
  d$p <- stats::plogis(0.3 * d$x + stats::rnorm(n, 0, 0.5))
  d$h <- haven::as_factor(haven::labelled(
    sample(1:2, n, TRUE),
    c(Low = 1, High = 2),
    label = "Level"
  ))
  attr(d$x, "label") <- "Exposure"
  out <- .ix_rows(table_regression(lm(p ~ x * h, data = d), labels = TRUE))
  at <- match(paste0(.ix("Exposure", "Level"), ":"), out)
  expect_false(is.na(at))
  expect_identical(out[at + 1L], .ix("Exposure", "High"))
  # An rms spline in an interaction heads its rows as ns() does in lm,
  # and the label given to the term names the header.
  fo <- rms::ols(p ~ rms::rcs(x, 4) * g, data = d)
  out <- .ix_rows(table_regression(fo))
  at <- grep(paste0("^rms::rcs\\(x, 4\\) ", "\u00D7", " g:$"), out)
  expect_length(at, 1L)
  expect_identical(
    out[at + 1:3],
    c(.ix("x", "b"), .ix("x'", "b"), .ix("x''", "b"))
  )
  tt <- stats::terms(fo)
  key <- attr(tt, "term.labels")[attr(tt, "order") >= 2L]
  expect_no_warning(
    tab <- table_regression(
      fo,
      labels = stats::setNames("Spline by group", key)
    )
  )
  expect_true("Spline by group:" %in% .ix_rows(tab))
  expect_identical(
    .reg_interaction_rows(list(fo), key)[[key]],
    c("x:gb", "x':gb", "x'':gb")
  )
  d$sel <- stats::rbinom(n, 1, stats::plogis(0.5 + d$x)) == 1
  d$ys <- d$x + stats::rnorm(n)
  ss <- sampleSelection::selection(sel ~ z * g, ys ~ x * g, data = d)
  # The fit stops on maxLik's code 3, which the table discloses.
  expect_warning(
    tab <- table_regression(ss),
    class = "spicy_nonconvergence"
  )
  out <- .ix_rows(tab)
  at <- match(paste0(.ix("x", "g"), ":"), out)
  expect_false(is.na(at))
  expect_identical(out[at + 1L], .ix("x", "b"))
  expect_false("x:gb" %in% out)
})

test_that("the block terms do not depend on the names of the list of models", {
  skip_on_cran()
  num <- list(
    A = lm(mpg ~ hp * wt, data = mtcars),
    B = lm(mpg ~ hp * wt + qsec, data = mtcars)
  )
  expect_identical(.reg_interaction_block_terms(num), character(0))
  expect_identical(.reg_interaction_block_terms(unname(num)), character(0))
  d <- .ix_data()
  fac <- list(
    A = lm(mpg ~ wt * am, data = d),
    B = lm(mpg ~ wt * am + qsec, data = d)
  )
  expect_identical(.reg_interaction_block_terms(fac), "wt:am")
  expect_identical(.reg_interaction_block_terms(unname(fac)), "wt:am")
})

test_that("fixest i() parts skip the forms they do not decompose", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  d <- .ix_data()
  # A main-effect i(am) before i(cyl, hp): the slopes of cyl are found
  # past the entry of am, and i(am) stays a factor block.
  ff <- fixest::feols(mpg ~ i(am) + i(cyl, hp) + wt, data = d)
  parts <- .reg_interaction_parts(ff)
  expect_true(all(grepl("^cyl::[0-9]:hp$", names(parts))))
  expect_length(parts, 3L)
  # A two-argument i() and a factor absent from the fit have no columns
  # of their own.
  expect_null(.reg_interaction_engine_columns(ff, "i(cyl, hp)"))
  expect_null(.reg_interaction_engine_columns(ff, "i(gear)"))
})

test_that("glance() groups need a fit-statistics frame", {
  skip_on_cran()
  expect_null(.fit_stats_with_groups(NULL, list(m1 = c(g = 3L))))
  fs <- data.frame(model_id = "m1", nobs = 10)
  expect_identical(.fit_stats_with_groups(fs, list()), fs)
})
