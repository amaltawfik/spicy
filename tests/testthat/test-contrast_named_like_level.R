# A coefficient row takes the identity of a level only when the coding of the
# factor says that it compares this level with one reference. The columns of a
# sum or Helmert coding, named 1, 2, ... as the levels of a factor coded 0, 1,
# 2, are contrasts on rows of their own.

cn_data <- function(n = 150) {
  withr::local_seed(23)
  d <- data.frame(
    k = rep(0:2, length.out = n),
    age = stats::runif(n, 20, 80),
    id = factor(rep(1:10, each = n / 10))
  )
  eta <- c(0, 0.8, 1.5)[d$k + 1] + d$age / 60
  d$g <- factor(d$k)
  d$y <- eta + stats::rnorm(n) + seq(-1, 1, length.out = 10)[d$id]
  d$b <- stats::rbinom(n, 1, stats::plogis(eta - 1.5))
  d$cnt <- stats::rpois(n, exp(eta / 2)) * stats::rbinom(n, 1, 0.7)
  d$o <- factor(findInterval(d$y, c(1, 2.5)), ordered = TRUE)
  d$time <- stats::rexp(n, exp(eta - 1))
  d$ev <- stats::rbinom(n, 1, 0.8)
  d
}

# The rows of `g`.
cn_rows <- function(fit, columns = "b", ...) {
  x <- as.data.frame(table_regression(
    fit,
    show_columns = columns,
    output = "long",
    ...
  ))
  x <- x[x$factor_term %in% c("g", "`my g`"), ]
  x$role <- ifelse(x$is_reference, "reference", "estimate")
  x
}

# The labels of the rows of the body under the header of `g`.
cn_labels <- function(fit, columns = c("b", "ame"), ...) {
  b <- as_structured(table_regression(fit, show_columns = columns, ...))$body
  b$.level[b$.variable %in% "g" & !is.na(b$.level)]
}

test_that("a factor 0, 1, 2 has its contrasts and its levels apart", {
  skip_on_cran()
  withr::local_options(contrasts = c("contr.helmert", "contr.poly"))
  d <- cn_data()
  fits <- list(
    stats::lm(y ~ g + age, d),
    stats::glm(b ~ g + age, stats::binomial, d),
    survival::coxph(survival::Surv(time, ev) ~ g + age, d)
  )
  if (requireNamespace("lme4", quietly = TRUE)) {
    fits <- c(fits, lme4::lmer(y ~ g + age + (1 | id), d))
  }
  for (fit in fits) {
    expect_no_warning(got <- cn_rows(fit), class = "spicy_caveat")
    b <- if (isS4(fit)) lme4::fixef(fit) else stats::coef(fit)
    expect_equal(got$estimate, unname(b[c("g1", "g2")]))
    expect_equal(got$factor_level, c("g1", "g2"))
    expect_equal(got$role, c("estimate", "estimate"))
  }
  skip_if_not_installed("marginaleffects")
  level <- stats::coef(stats::lm(y ~ 0 + g + age, d))[1:3]
  got <- cn_rows(fits[[1]], c("b", "ame"))
  ame <- got[got$estimate_type == "ame", ]
  expect_equal(ame$factor_level, c("0", "1", "2"))
  expect_equal(ame$role, c("reference", "estimate", "estimate"))
  expect_equal(ame$estimate, unname(c(NA, level[2:3] - level[1])))
  labels <- c("g1", "g2", "0", "1", "2")
  expect_equal(cn_labels(fits[[1]]), labels)
  expect_equal(
    cn_labels(fits[[3]], c("b", "rmst"), tau = 1, boot_n = 2),
    labels
  )
  # `keep` and the user's labels go by the name of the coefficient.
  kept <- cn_rows(fits[[1]], keep = "^g1$")
  expect_equal(kept$estimate, unname(stats::coef(fits[[1]])["g1"]))
  body <- as_structured(table_regression(
    fits[[1]],
    show_columns = c("b", "ame"),
    labels = c(g1 = "First contrast")
  ))$body
  expect_equal(
    trimws(body$Variable[body$.variable %in% "g"])[-1L],
    c("First contrast", "g2", "0 (ref.)", "1", "2")
  )
})

# What a sum-to-zero coefficient is, from the twin under treatment coding:
# the prediction at each level minus their unweighted mean.
cn_deviations <- function(twin, d) {
  at <- vapply(
    levels(d$g),
    function(l) {
      new <- transform(d[1L, ], g = factor(l, levels(d$g)), age = 50)
      stats::predict(twin, new)
    },
    numeric(1)
  )
  at - mean(at)
}

test_that("a sum-to-zero coding is read off its matrix", {
  skip_on_cran()
  expect_equal(
    .sum_coding_levels(stats::contr.sum(4)),
    list(left_out = 4L, level = 1:3)
  )
  # Any level can be left out, the columns in any order.
  own <- rbind(c(-1, -1), c(0, 1), c(1, 0))
  expect_equal(.sum_coding_levels(own), list(left_out = 1L, level = 3:2))
  expect_equal(.sum_coding_levels(stats::contr.sum(2))$left_out, 2L)
  for (m in list(
    stats::contr.helmert(3),
    stats::contr.poly(3),
    stats::contr.treatment(3),
    stats::contr.sum(3) / 2,
    stats::contr.sum(3)[, 1L, drop = FALSE],
    cbind(c(1, 0, -1), c(1, 0, -1))
  )) {
    expect_null(.sum_coding_levels(m))
  }
})

test_that("a sum-to-zero coefficient takes the name of its level", {
  skip_on_cran()
  for (levels in list(c("a", "b", "c"), c("0", "1", "2"))) {
    d <- cn_data()
    levels(d$g) <- levels
    summed <- list(g = "contr.sum")
    lm_fit <- stats::lm(y ~ g + age, d, contrasts = summed)
    glm_fit <- stats::glm(
      b ~ g + age,
      stats::binomial,
      d,
      contrasts = summed
    )
    twins <- list(
      stats::lm(y ~ g + age, d),
      stats::glm(b ~ g + age, stats::binomial, d)
    )
    for (i in 1:2) {
      want <- cn_deviations(twins[[i]], d)
      got <- cn_rows(list(lm_fit, glm_fit)[[i]])
      expect_equal(got$term, c("g1", "g2"))
      expect_equal(got$factor_level, levels[1:2])
      expect_equal(got$factor_level_pos, 1:2)
      expect_equal(got$role, c("estimate", "estimate"))
      expect_equal(got$estimate, unname(want[1:2]), tolerance = 1e-6)
    }
    # `keep` reads the name of the coefficient.
    kept <- cn_rows(lm_fit, keep = "^g1$")
    expect_equal(kept$factor_level, levels[1])
    expect_equal(kept$estimate, unname(stats::coef(lm_fit)["g1"]))
    # So does `labels`, "g1" being a level as well under 0, 1, 2.
    named <- table_regression(lm_fit, labels = c(g1 = "First"))
    expect_equal(sum(trimws(named$Variable) == "First"), 1L)
    expect_false(levels[1] %in% trimws(named$Variable))
  }
  # Another level left out by the user's matrix.
  d <- cn_data()
  levels(d$g) <- c("a", "b", "c")
  own <- rbind(c(-1, -1), diag(2))
  fit <- stats::lm(y ~ g + age, d, contrasts = list(g = own))
  got <- cn_rows(fit)
  want <- cn_deviations(stats::lm(y ~ g + age, d), d)
  expect_equal(got$factor_level, c("b", "c"))
  expect_equal(got$estimate, unname(want[2:3]), tolerance = 1e-6)
  note <- attr(table_regression(fit), "note")
  expect_match(note, "The level a has no coefficient.", fixed = TRUE)
  # Said in the formula.
  fit <- stats::lm(y ~ C(g, contr.sum) + age, d)
  got <- table_regression(fit, show_columns = c("b", "ame"), output = "long")
  got <- got[got$factor_term %in% "C(g, contr.sum)", ]
  want <- cn_deviations(stats::lm(y ~ g + age, d), d)
  b <- got[got$estimate_type == "B", ]
  expect_equal(b$factor_level, c("a", "b"))
  expect_equal(b$estimate, unname(want[1:2]), tolerance = 1e-6)
  expect_match(
    attr(table_regression(fit), "note"),
    paste0(
      "C(g, contr.sum): each coefficient compares its level with the mean of ",
      "the levels (sum-to-zero coding). The level c has no coefficient."
    ),
    fixed = TRUE
  )
  # On two levels `contr.helmert()` is that coding, the first one left out.
  d$h <- factor(rep_len(c("u", "v"), nrow(d)))
  fit <- stats::lm(y ~ h + age, d, contrasts = list(h = "contr.helmert"))
  x <- table_regression(fit)
  expect_true("v" %in% trimws(x$Variable))
  expect_false(any(grepl("ref.", x$Variable, fixed = TRUE)))
  expect_match(
    attr(x, "note"),
    "h: each coefficient compares its level with the mean of the levels",
    fixed = TRUE
  )
  # The rows of an interaction, and `labels` by the level.
  fit <- stats::lm(y ~ g * age, d, contrasts = list(g = "contr.sum"))
  body <- as_structured(table_regression(fit, labels = c(ga = "Alpha")))$body
  text <- trimws(body$Variable)
  expect_true(all(c("Alpha", "b") %in% text))
  crossed <- text[body$.variable %in% "g:age"][-1L]
  expect_equal(sub(" . age$", "", crossed), c("Alpha", "b"))
})

test_that("the AME of a sum-to-zero coding share the rows of its levels", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  levels(d$g) <- c("a", "b", "c")
  fit <- stats::lm(y ~ g + age, d, contrasts = list(g = "contr.sum"))
  cells <- function(...) {
    x <- table_regression(fit, digits = 2, ...)
    x[trimws(x$Variable) %in% c("a", "b", "c", "a (ref.)"), ]
  }
  long <- cn_rows(fit, c("b", "ame"))
  ame <- long[long$estimate_type == "ame", ]
  at <- stats::coef(stats::lm(y ~ 0 + g + age, d))[1:3]
  expect_equal(ame$term, c("ga", "gb", "gc"))
  expect_equal(ame$role, c("reference", "estimate", "estimate"))
  expect_equal(ame$estimate, unname(c(NA, at[2:3] - at[1])))
  got <- cells(show_columns = c("b", "ame"))
  expect_equal(trimws(got$Variable), c("a", "b", "c"))
  two <- function(x) unname(formatC(x, format = "f", digits = 2))
  expect_equal(trimws(got$B), c(two(stats::coef(fit)[c("g1", "g2")]), ""))
  expect_equal(trimws(got$AME), c("\u2013", two(at[2:3] - at[1])))
  # No style names a reference for the coefficients.
  for (style in c("annotation", "footer", "none")) {
    styled <- table_regression(
      fit,
      show_columns = c("b", "ame"),
      reference_style = style
    )
    expect_equal(
      styled$AME[trimws(styled$Variable) %in% c("a", "b", "c")],
      got$AME
    )
    expect_false(any(grepl("ref", styled$Variable)))
    expect_no_match(attr(styled, "note"), "Reference categories")
  }
  # Without coefficients, the AME have their reference row.
  only <- cells(show_columns = "ame")
  expect_equal(trimws(only$Variable), c("a (ref.)", "b", "c"))
  only <- attr(table_regression(fit, show_columns = "ame"), "note")
  expect_no_match(only, "sum-to-zero")
  # Beside a treatment coding: one row per level.
  plain <- stats::lm(y ~ g + age, d)
  expect_equal(cn_labels(list(plain, fit)), c("a", "b", "c"))
  # The typed view: undefined, not blank.
  s <- as_structured(table_regression(fit, show_columns = c("b", "ame")))
  token <- vapply(s$col_meta, function(m) m$token %||% "", "")
  status <- .struct_cell_status(s, names(token)[token %in% "ame"])
  expect_equal(s$body$.level[which(status %in% "reference")], "a")
  expect_equal(
    s$body$.row_role[s$body$.level %in% c("a", "b", "c")],
    rep("level", 3L)
  )
})

test_that("the note of a sum-to-zero coding says what each column compares", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  levels(d$g) <- c("a", "b", "c")
  d$h <- factor(rep(c("x", "y", "z"), length.out = nrow(d)))
  note <- function(x, ...) attr(table_regression(x, ...), "note")
  # Each sentence once.
  says <- function(note, ...) {
    at <- gregexpr(paste0(...), note, fixed = TRUE)
    expect_equal(lengths(regmatches(note, at)), 1L)
  }
  sum_g <- list(g = "contr.sum")
  one <- stats::lm(y ~ g + age, d, contrasts = sum_g)
  got <- note(one)
  says(
    got,
    "g: each coefficient compares its level with the mean of the levels ",
    "(sum-to-zero coding). The level c has no coefficient."
  )
  expect_no_match(got, "AME of g")
  says(note(one, show_columns = c("b", "ame")), "AME of g: against a.")
  says(
    note(
      one,
      show_columns = c("b", "ame"),
      labels = c(g = "Group", ga = "Alpha"),
      column_labels = c(ame = "Effect")
    ),
    "Effect of Group: against Alpha."
  )
  # The label of another column.
  says(
    note(
      one,
      show_columns = c("b", "se", "ame"),
      column_labels = c(se = "SE*")
    ),
    "AME of g: against a."
  )
  expect_no_match(note(one, drop = "^g"), "sum-to-zero")
  logit <- stats::glm(b ~ g + age, stats::binomial, d, contrasts = sum_g)
  says(
    note(logit, exponentiate = TRUE),
    "g: each coefficient compares its level with the geometric mean of the levels"
  )
  # Each model on its own scale.
  scales <- list(stats::lm(y ~ g + age, d, contrasts = sum_g), logit)
  got <- note(scales, exponentiate = TRUE)
  says(got, "Model 1: g: each coefficient compares its level with the mean of")
  says(
    got,
    "Model 2: g: each coefficient compares its level with the geometric"
  )
  both <- list(g = "contr.sum", h = "contr.sum")
  two <- stats::lm(y ~ g + h + age, d, contrasts = both)
  got <- note(two, show_columns = c("b", "ame"))
  says(
    got,
    "g, h: each coefficient compares its level with the mean of the levels of its ",
    "factor (sum-to-zero coding). Levels without a coefficient: c (g), z (h). ",
    "AME of g, h: against a (g), x (h)."
  )
  # A factor its models code alike is said for the table, whatever the
  # models without it. One they code otherwise is said by model.
  says(note(list(stats::lm(y ~ age, d), one)), ". g: each coefficient")
  says(note(list(stats::lm(y ~ g, d), one)), "Model 2: g: each coefficient")
  # Univariable models, whose rows are those of several fits.
  options <- list(contrasts = c("contr.sum", "contr.poly"))
  uv <- withr::with_options(
    options,
    table_regression_uv(
      d,
      outcome = y,
      predictors = c(g, h),
      show_columns = c("b", "ame")
    )
  )
  expect_equal(
    trimws(uv$Variable)[1:8],
    c("g:", "a", "b", "c", "h:", "x", "y", "z")
  )
  says(attr(uv, "note"), "g, h: each coefficient compares")
  # A factor that only an interaction shows.
  crossed <- stats::lm(y ~ g * age, d, contrasts = sum_g)
  says(note(crossed, keep = ":"), "g: each coefficient compares")
  coded <- d
  stats::contrasts(coded$g) <- stats::contr.sum(3)
  cox <- survival::coxph(survival::Surv(time, ev) ~ g + age, coded)
  got <- note(
    cox,
    show_columns = c("b", "rmst", "risk_diff"),
    tau = 1,
    at_time = 1,
    boot_n = 2
  )
  says(got, "dRMST and dRisk of g: against a.")
  withr::local_options(spicy.language = "fr")
  got <- gsub("\u00A0", " ", note(two, show_columns = c("b", "ame")))
  says(
    got,
    "g, h : chaque coefficient compare sa modalit\u00E9 \u00E0 la moyenne des ",
    "modalit\u00E9s de son facteur (codage \u00E0 somme nulle). ",
    "Modalit\u00E9s sans coefficient : c (g), z (h). ",
    "AME pour g, h : par rapport \u00E0 a (g), x (h)."
  )
})

test_that("the outcomes and the components of a sum-to-zero coding", {
  skip_on_cran()
  d <- cn_data()
  levels(d$g) <- c("a", "b", "c")
  stats::contrasts(d$g) <- stats::contr.sum(3)
  note <- "g: each coefficient compares its level with the mean of the levels"
  # The outcome that has AME without coefficients.
  if (
    requireNamespace("nnet", quietly = TRUE) &&
      requireNamespace("marginaleffects", quietly = TRUE)
  ) {
    fit <- nnet::multinom(o ~ g + age, d, trace = FALSE)
    x <- table_regression(fit, show_columns = c("b", "ame"))
    row <- unlist(x[trimws(x$Variable) == "a", -1L])
    expect_equal(sum(trimws(row) == "\u2013"), nlevels(d$o))
    expect_match(attr(x, "note"), note, fixed = TRUE)
  }
  # The models of a table of outcomes: once when they agree, by outcome when
  # one is exponentiated.
  outcomes <- function(...) {
    attr(table_regression_outcomes(..., exposure = g), "note")
  }
  got <- outcomes(d, outcomes = c(y, cnt))
  expect_match(got, note, fixed = TRUE)
  expect_equal(lengths(gregexpr("each coefficient", got, fixed = TRUE)), 1L)
  fits <- list(
    One = stats::lm(y ~ g, d),
    Two = stats::glm(b ~ g, stats::binomial, d)
  )
  got <- outcomes(outcomes = fits, exponentiate = TRUE)
  expect_match(got, paste0("One: ", note), fixed = TRUE)
  expect_match(got, "Two: g: each coefficient compares its level with the geom")
  helmert <- d
  stats::contrasts(helmert$g) <- stats::contr.helmert(3)
  expect_match(
    outcomes(helmert, outcomes = c(y, cnt)),
    "g: each coefficient is a contrast of the coding set on this factor",
    fixed = TRUE
  )
  # A factor of the zero-inflation alone.
  fits <- list(
    pscl = function() pscl::zeroinfl(cnt ~ age | g * age, d),
    glmmTMB = function() {
      glmmTMB::glmmTMB(cnt ~ age, d, stats::poisson, ziformula = ~ g * age)
    }
  )
  for (pkg in names(fits)) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      next
    }
    fit <- suppressWarnings(fits[[pkg]]())
    expect_equal(.sum_left_out(fit), c(g = "c"), info = pkg)
    x <- table_regression(fit)
    expect_true(all(c("g: a", "g: b") %in% trimws(x$Variable)), info = pkg)
    expect_match(attr(x, "note"), note, fixed = TRUE)
    flat <- trimws(table_regression(fit, factor_layout = "flat")$Variable)
    expect_length(grep("Zero-inflation: g[ab]( . age)?$", flat), 4L)
  }
})

test_that("the note says the rows of the other codings are contrasts", {
  skip_on_cran()
  d <- cn_data()
  levels(d$g) <- c("a", "b", "c")
  d$h <- factor(rep(c("x", "y", "z"), length.out = nrow(d)))
  own <- matrix(c(1, -1, 0, 1, 1, -2), 3)
  note <- function(...) {
    gsub("\u00A0", " ", attr(table_regression(...), "note"))
  }
  is <- ": each coefficient is a contrast of the coding set on this factor"
  helmert <- paste0("g", is, " (contr.helmert).")
  set <- function(coding) {
    stats::contrasts(d$g) <- coding
    d
  }
  # By name, by a matrix set on the data, by `C()`; a matrix of the user has
  # no name.
  fits <- list(
    lm = function(...) stats::lm(y ~ g + age, ...),
    glm = function(...) stats::glm(b ~ g + age, stats::binomial, ...),
    lme4 = function(...) lme4::lmer(y ~ g + age + (1 | id), ...)
  )
  for (pkg in names(fits)) {
    if (pkg == "lme4" && !requireNamespace(pkg, quietly = TRUE)) {
      next
    }
    fit <- function(...) suppressMessages(fits[[pkg]](...))
    says <- function(x, text) {
      expect_match(note(x), text, fixed = TRUE, info = pkg)
    }
    says(fit(data = d, contrasts = list(g = "contr.helmert")), helmert)
    says(fit(data = set(stats::contr.helmert(3))), helmert)
    says(fit(data = set(own)), paste0("g", is, "."))
    # Neither a reference, nor the mean, nor a trend.
    for (coding in list(
      "contr.treatment",
      stats::contr.treatment(3, base = 2),
      "contr.sum",
      "contr.poly"
    )) {
      expect_no_match(note(fit(data = set(coding))), is, fixed = TRUE)
    }
    says(fit(data = set("contr.poly")), "Ordered factor g: polynomial trends")
  }
  for (term in c("C(g, contr.helmert)", 'C(g, "contr.helmert")')) {
    fit <- stats::lm(stats::reformulate(c(term, "age"), "y"), d)
    expect_match(
      note(fit),
      paste0(term, is, " (contr.helmert)."),
      fixed = TRUE
    )
  }
  # Two factors of one coding share a sentence, one of another has its own.
  both <- list(g = "contr.helmert", h = "contr.helmert")
  two <- stats::lm(y ~ g + h + age, d, contrasts = both)
  many <- ": each coefficient is a contrast of the coding set on its factor"
  expect_match(
    note(two, labels = c(g = "Group")),
    paste0("Group, h", many, " (contr.helmert)."),
    fixed = TRUE
  )
  mixed <- stats::lm(y ~ g + h, set(own), contrasts = both["h"])
  expect_match(
    note(mixed),
    paste0("g", is, ". h", is, " (contr.helmert)."),
    fixed = TRUE
  )
  unnamed <- set(own)
  stats::contrasts(unnamed$h) <- own
  expect_match(
    note(stats::lm(y ~ g + h, unnamed)),
    paste0("g, h", many, "."),
    fixed = TRUE
  )
  # By model when another codes the factor otherwise, and only for the rows
  # shown.
  one <- stats::lm(y ~ g + age, d, contrasts = both["g"])
  expect_match(
    note(list(stats::lm(y ~ g, d), one)),
    paste0("Model 2: ", helmert),
    fixed = TRUE
  )
  expect_no_match(note(one, drop = "^g"), is, fixed = TRUE)
  crossed <- stats::lm(y ~ g * age, d, contrasts = both["g"])
  expect_match(note(crossed, keep = ":"), helmert, fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  row <- " : chaque coefficient est un contraste du codage pos\u00E9 sur "
  expect_match(
    note(one),
    paste0("g", row, "ce facteur (contr.helmert)."),
    fixed = TRUE
  )
  expect_match(
    note(stats::lm(y ~ g, set(own))),
    paste0("g", row, "ce facteur."),
    fixed = TRUE
  )
  expect_match(
    note(two),
    paste0("g, h", row, "son facteur (contr.helmert)."),
    fixed = TRUE
  )
})

test_that("a factor with one coefficient per level has no coding to note", {
  skip_on_cran()
  d <- cn_data()
  levels(d$g) <- c("a", "b", "c")
  for (coding in c("contr.sum", "contr.helmert")) {
    withr::local_options(contrasts = c(coding, "contr.poly"))
    for (f in c(y ~ 0 + g, y ~ age:g)) {
      x <- table_regression(stats::lm(f, d))
      expect_no_match(attr(x, "note"), "each coefficient", info = deparse1(f))
    }
  }
})

test_that("the reference row of the AME stands with their levels", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  levels(d$g) <- c("a", "b", "c")
  fit <- stats::lm(y ~ g + age, d, contrasts = list(g = "contr.helmert"))
  expect_equal(cn_labels(fit), c("1", "2", "a", "b", "c"))
  # The styles that drop this row say its level where a header can: it is
  # that of the AME, not of the contrasts beside them.
  for (o in list(fit, stats::lm(y ~ factor(g, ordered = TRUE), d))) {
    for (style in c("annotation", "footer", "none")) {
      x <- table_regression(
        o,
        show_columns = c("b", "ame"),
        reference_style = style
      )
      level <- as_structured(x)$body$.level
      expect_false("a" %in% level, info = style)
      expect_true(all(c("b", "c") %in% level), info = style)
      said <- grepl("[ref: a]", paste(x$Variable, collapse = " "), fixed = TRUE)
      expect_equal(said, style == "annotation")
      said <- grepl(" = a[.]", gsub("\u00A0", " ", attr(x, "note")))
      expect_equal(said, style == "footer", info = style)
    }
  }
  # The standardized coefficients are on the rows of the contrasts.
  expect_equal(
    cn_labels(fit, c("b", "beta", "ame"), standardized = "refit"),
    c("1", "2", "a", "b", "c")
  )
  d$g <- factor(d$g, ordered = TRUE)
  fit <- stats::lm(y ~ g + age, d)
  expect_equal(cn_labels(fit), c(".L", ".Q", "a", "b", "c"))
})

test_that("a coding is read off what its coefficients measure", {
  skip_on_cran()
  d <- cn_data()
  d[["my g"]] <- d$g
  coded <- function(m, names = colnames(m)) {
    dimnames(m) <- list(levels(d$g), names)
    m
  }
  # The levels against the first one, whatever the intercept.
  simple <- coded(stats::contr.treatment(3) - 1 / 3, c("1", "2"))
  got <- cn_rows(stats::lm(y ~ g + age, d, contrasts = list(g = simple)))
  expect_equal(got$role, c("reference", "estimate", "estimate"))
  expect_equal(got$factor_level, c("0", "1", "2"))
  # Contrasts: Helmert, a matrix of the user, a spaced name.
  own <- coded(cbind(c(-1, 0.5, 0.5), c(0, -1, 1)), c("1", "2"))
  for (m in list(stats::contr.helmert(3), own, "contr.helmert")) {
    got <- cn_rows(stats::lm(y ~ `my g` + age, d, contrasts = list(`my g` = m)))
    expect_equal(got$factor_level, c("`my g`1", "`my g`2"))
    expect_equal(got$role, c("estimate", "estimate"))
  }
  # Without an intercept each level has its own mean.
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  got <- cn_rows(stats::lm(y ~ 0 + g + age, d))
  expect_equal(got$factor_level, c("0", "1", "2"))
  # A matrix without an inverse codes no level.
  expect_null(.coding_levels(matrix(1, 3, 2)))
})

test_that("the AME take the reference of the coding, in every class", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  d$p <- stats::plogis(d$y / 3)
  fits <- list(
    stats = function(d) stats::lm(y ~ g * age, d),
    stats = function(d) stats::glm(b ~ g + age, stats::binomial, d),
    MASS = function(d) MASS::polr(o ~ g + age, d, Hess = TRUE),
    ordinal = function(d) ordinal::clm(o ~ g + age, data = d),
    nnet = function(d) nnet::multinom(o ~ g + age, d, trace = FALSE),
    lme4 = function(d) lme4::lmer(y ~ g + age + (1 | id), d),
    glmmTMB = function(d) glmmTMB::glmmTMB(cnt ~ g + age, d, stats::poisson),
    nlme = function(d) nlme::gls(y ~ g + age, d),
    nlme = function(d) nlme::lme(y ~ g + age, random = ~ 1 | id, data = d),
    pscl = function(d) pscl::zeroinfl(cnt ~ g + age | g, d),
    # gam() does not keep the environment of its formula.
    mgcv = function(d) {
      marginaleffects::set_modeldata(mgcv::gam(y ~ g + s(age), data = d), d)
    },
    VGAM = function(d) VGAM::vglm(cnt ~ g + age, VGAM::poissonff, d),
    survival = function(d) {
      survival::survreg(survival::Surv(time, ev) ~ g + age, d)
    },
    survey = function(d) {
      survey::svyglm(y ~ g + age, survey::svydesign(~1, weights = ~1, data = d))
    },
    survey = function(d) {
      survey::svyolr(o ~ g + age, survey::svydesign(~1, weights = ~1, data = d))
    },
    estimatr = function(d) estimatr::lm_robust(y ~ g + age, d),
    robustbase = function(d) robustbase::lmrob(y ~ g + age, d),
    quantreg = function(d) quantreg::rq(y ~ g + age, 0.45, data = d),
    geepack = function(d) geepack::geeglm(y ~ g + age, id = id, data = d),
    ivreg = function(d) ivreg::ivreg(y ~ g + age | g + cnt, data = d),
    AER = function(d) AER::tobit(y ~ g + age, data = d),
    brglm2 = function(d) {
      stats::glm(b ~ g + age, stats::binomial, d, method = brglm2::brglmFit)
    },
    MASS = function(d) MASS::glm.nb(cnt ~ g + age, d),
    pscl = function(d) pscl::hurdle(cnt ~ g + age | g, d),
    betareg = function(d) betareg::betareg(p ~ g + age | g, d)
  )
  ame <- function(fit) {
    x <- cn_rows(fit, c("b", "ame"))
    x <- x[x$estimate_type == "ame" & !is.na(x$estimate), ]
    level <- sub("^.*: ", "", x$factor_level)
    x[order(paste(x$outcome_level, level)), ]
  }
  installed <- vapply(names(fits), requireNamespace, NA, quietly = TRUE)
  fits <- fits[installed]
  seen <- 0L
  for (coding in list(
    list(stats::contr.treatment(3, base = 2), "1"),
    list(stats::contr.SAS(levels(d$g)), "2"),
    list(stats::contr.sum(3), "0")
  )) {
    coded <- twin <- d
    stats::contrasts(coded$g) <- coding[[1]]
    twin$g <- stats::relevel(twin$g, coding[[2]])
    for (i in seq_along(fits)) {
      info <- paste(names(fits)[i], i, coding[[2]])
      expect_no_warning(
        fit <- fits[[i]](coded),
        message = "contrasts dropped"
      )
      expect_no_warning(got <- ame(fit), message = "contrasts dropped")
      want <- ame(fits[[i]](twin))
      expect_gte(nrow(want), 2L)
      expect_equal(got$factor_level, want$factor_level, info = info)
      expect_equal(got$estimate, want$estimate, tolerance = 1e-3, info = info)
      expect_equal(got$std.error, want$std.error, tolerance = 1e-3, info = info)
      seen <- seen + 1L
    }
  }
  expect_equal(seen, 3L * length(fits))
  # The cluster-robust route of lm.
  skip_if_not_installed("clubSandwich")
  coded <- twin <- d
  stats::contrasts(coded$g) <- stats::contr.treatment(3, base = 2)
  twin$g <- stats::relevel(twin$g, "1")
  cr <- function(d, f = y ~ g + age) {
    x <- cn_rows(stats::lm(f, d), c("b", "ame"), vcov = "CR2", cluster = ~id)
    x[x$estimate_type == "ame" & !is.na(x$estimate), ]
  }
  expect_equal(cr(coded)$factor_level, c("0", "2"))
  expect_equal(cr(coded)$estimate, cr(twin)$estimate)
  expect_equal(cr(coded)$std.error, cr(twin)$std.error)
})

test_that("the AME of contrasts have a reference row in every class", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  d$g <- factor(c("low", "mid", "high")[d$k + 1], c("low", "mid", "high"))
  d$t <- factor(rep(1:15, 10))
  fits <- list(
    stats = function(d) stats::lm(y ~ g + age, d),
    stats = function(d) stats::glm(b ~ g + age, stats::binomial, d),
    lme4 = function(d) lme4::lmer(y ~ g + age + (1 | id), d),
    glmmTMB = function(d) glmmTMB::glmmTMB(cnt ~ g + age, d, stats::poisson),
    mmrm = function(d) mmrm::mmrm(y ~ g + age + ar1(t | id), d),
    mgcv = function(d) {
      marginaleffects::set_modeldata(mgcv::gam(y ~ g + age, data = d), d)
    }
  )
  summed <- helmert <- ordered <- d
  stats::contrasts(summed$g) <- stats::contr.sum(3)
  stats::contrasts(helmert$g) <- stats::contr.helmert(3)
  ordered$g <- factor(d$g, ordered = TRUE)
  for (i in seq_along(fits)) {
    if (!requireNamespace(names(fits)[i], quietly = TRUE)) {
      next
    }
    for (coded in list(summed, helmert, ordered)) {
      s <- as_structured(table_regression(
        fits[[i]](coded),
        show_columns = c("b", "ame")
      ))
      level <- s$body$.level
      token <- vapply(s$col_meta, function(m) m$token %||% "", "")
      status <- function(token_of) {
        .struct_cell_status(s, names(token)[token %in% token_of])
      }
      info <- names(fits)[i]
      expect_equal(
        level[which(
          s$body$.variable %in% "g" & status("ame") %in% "reference"
        )],
        "low",
        info = info
      )
      expect_false("reference" %in% status("b"), info = info)
      expect_equal(sum(level %in% c("low", "mid", "high")), 3L, info = info)
    }
  }
})

test_that("data found with their levels in another order keep the reference", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  other <- d
  other$g <- stats::relevel(d$g, "1")
  fit <- stats::glm(b ~ g + age, stats::binomial, other)
  # Where the AME read the data, the levels are those before relevel().
  expect_length(.terms_on_own_levels(fit, other), 0L)
  own <- .terms_on_own_levels(fit, d)
  expect_equal(names(own), "g")
  expect_equal(levels(own$g$values), c("1", "0", "2"))
  # Levels under other names are not those of the fit.
  levels(d$g) <- c("x", "y", "z")
  expect_length(.terms_on_own_levels(fit, d), 0L)
})

test_that("the AME of a recoded factor have a block and a reference", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  d$g <- factor(c("a", "b", "c")[d$k + 1])
  d$h <- factor(rep_len(c("u", "v"), nrow(d)))
  two <- function(g) factor(ifelse(g == "a", "a", "bc"))
  blocks <- function(fit, columns = c("b", "ame"), ...) {
    s <- as_structured(table_regression(fit, show_columns = columns, ...))
    token <- vapply(s$col_meta, function(m) m$token %||% "", "")
    marked <- function(token_of) {
      col <- names(token)[token %in% token_of][1L]
      .struct_cell_status(s, col) %in% "reference"
    }
    b <- s$body
    rows <- function(on) paste(b$.variable, b$.level)[on]
    list(
      g = b$.level[b$.variable %in% "g" & !is.na(b$.level)],
      b = rows(marked("b")),
      other = rows(marked(columns[2L]))
    )
  }
  fits <- list(
    list(lm(y ~ age + two(g), d)),
    list(glm(b ~ age + two(g), binomial, d))
  )
  if (requireNamespace("clubSandwich", quietly = TRUE)) {
    fits <- c(
      fits,
      list(list(lm(y ~ age + two(g), d), vcov = "CR2", cluster = ~id))
    )
  }
  if (requireNamespace("MASS", quietly = TRUE)) {
    fits <- c(fits, list(list(MASS::polr(o ~ age + two(g), d, Hess = TRUE))))
  }
  if (requireNamespace("lme4", quietly = TRUE)) {
    fits <- c(fits, list(list(lme4::lmer(y ~ age + two(g) + (1 | id), d))))
  }
  estimand <- list(
    survival::coxph(survival::Surv(time, ev) ~ age + two(g), d),
    columns = c("b", "rmst"),
    tau = 1,
    boot_n = 4
  )
  for (args in c(fits, list(estimand))) {
    got <- do.call(blocks, args)
    info <- class(args[[1L]])[1L]
    expect_equal(got$g, c("a", "b", "c"), info = info)
    expect_equal(got$b, "two(g) a", info = info)
    expect_equal(got$other, "g a", info = info)
  }
  got <- blocks(lm(y ~ interaction(g, h), d))
  expect_equal(got$other, c("g a", "h u"))
  # The first level without rows is not the reference.
  d$g <- factor(d$g, c("none", "a", "b", "c"))
  expect_equal(blocks(lm(y ~ two(g), d))$other, "g a")
})

test_that("the survival differences take the reference of the coding", {
  skip_on_cran()
  Surv <- survival::Surv
  d <- cn_data()
  coded <- twin <- d
  stats::contrasts(coded$g) <- stats::contr.treatment(3, base = 2)
  twin$g <- stats::relevel(twin$g, "1")
  fits <- list(
    survival = function(d) survival::coxph(Surv(time, ev) ~ g + age, d),
    survival = function(d) survival::survreg(Surv(time, ev) ~ g + age, d),
    flexsurv = function(d) {
      flexsurv::flexsurvreg(Surv(time, ev) ~ g + age, data = d, dist = "exp")
    }
  )
  for (i in seq_along(fits)) {
    if (!requireNamespace(names(fits)[i], quietly = TRUE)) {
      next
    }
    rows <- function(d) {
      withr::local_seed(4)
      x <- cn_rows(
        fits[[i]](d),
        c("b", "rmst", "risk_diff"),
        tau = 1,
        at_time = 1,
        boot_n = 4
      )
      expect_equal(unique(x$factor_level[x$is_reference]), "1")
      x[x$estimate_type != "B" & !is.na(x$estimate), ]
    }
    got <- rows(coded)
    want <- rows(twin)
    expect_equal(nrow(want), 4L)
    expect_equal(got$factor_level, want$factor_level)
    expect_equal(got$estimate, want$estimate, tolerance = 1e-5)
    expect_equal(got$std.error, want$std.error, tolerance = 1e-3)
  }
})

test_that("a prediction that codes a factor as the data do keeps the fit", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  d$t <- rep(1:15, 10)
  d$time <- NULL
  first <- d$g
  coded <- first
  stats::contrasts(coded) <- stats::contr.sum(3)
  fits <- list(
    plm = function(f, d) {
      plm::plm(f("y"), d, model = "pooling", index = c("id", "t"))
    },
    logistf = function(f, d) logistf::logistf(f("b"), d)
  )
  bare <- function(y) stats::reformulate(c("g", "age"), y, env = parent.frame())
  said <- function(y) {
    stats::reformulate(c("C(g, contr.sum)", "age"), y, env = parent.frame())
  }
  ame <- function(fit) {
    x <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long"
    ))
    x$estimate[x$estimate_type == "ame" & !is.na(x$estimate)]
  }
  for (pkg in names(fits)) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      next
    }
    d$g <- first
    want <- ame(fits[[pkg]](bare, d))
    expect_length(want, 3L)
    d$g <- coded
    fit <- fits[[pkg]](bare, d)
    environment(fit$formula) <- environment()
    expect_equal(ame(fit), want, tolerance = 1e-5)
    # The contrasts taken off the data since: a plm predicts with those of
    # its model frame, a logistf no longer finds its fitted values.
    d$g <- first
    if (pkg == "plm") {
      expect_equal(ame(fit), want, tolerance = 1e-5)
    } else {
      expect_warning(
        none <- ame(fit),
        "no longer match",
        class = "spicy_fallback"
      )
      expect_length(none, 0L)
    }
    expect_equal(ame(fits[[pkg]](said, d)), want, tolerance = 1e-5)
  }
})

test_that("the rows of an interaction and of a component follow the coding", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  level_rows <- function(fit, ...) {
    b <- as_structured(table_regression(
      fit,
      show_columns = c("b", "ame"),
      ...
    ))$body
    b$Variable
  }
  base2 <- list(g = stats::contr.treatment(3, base = 2))
  got <- level_rows(stats::lm(y ~ g * age, d, contrasts = base2))
  expect_equal(sum(grepl("0", got, fixed = TRUE)), 2L)
  expect_equal(anyDuplicated(grep("^ *[012]", got, value = TRUE)), 0L)
  helmert <- list(g = "contr.helmert")
  helmert_fit <- stats::lm(y ~ g * age, d, contrasts = helmert)
  got <- trimws(level_rows(helmert_fit))
  expect_true(all(c("g1", "g2", "1", "2") %in% got))
  # Two codings side by side: one row per level, one per contrast.
  got <- cn_labels(list(
    helmert_fit,
    stats::lm(y ~ g * age, d, contrasts = base2),
    stats::lm(y ~ g * age, d)
  ))
  expect_setequal(got, c("0", "g1", "g2", "1", "2"))
  expect_equal(anyDuplicated(got), 0L)
  # Flat, a level is told from the contrast of its name.
  got <- trimws(level_rows(
    stats::lm(y ~ g, d, contrasts = helmert),
    factor_layout = "flat"
  ))
  expect_equal(
    grep("g", got, value = TRUE),
    c("g1", "g2", "g: 0 (ref.)", "g: 1", "g: 2")
  )
  skip_if_not_installed("pscl")
  zero <- function(m) {
    stats::contrasts(d$g) <- m
    fit <- pscl::zeroinfl(cnt ~ g + age | g, d)
    x <- as.data.frame(table_regression(fit, output = "long"))
    x <- x[grepl("^Zero-inflation::g", x$term), ]
    list(x = x, coef = stats::coef(fit, "zero"))
  }
  got <- zero(stats::contr.treatment(3, base = 2))
  expect_equal(got$x$factor_level[!got$x$is_reference], c("g: 0", "g: 2"))
  expect_equal(got$x$factor_level[got$x$is_reference], "g: 1")
  expect_equal(
    got$x$estimate[!got$x$is_reference],
    unname(got$coef[c("g1", "g3")])
  )
  got <- zero(stats::contr.helmert(3))
  expect_false(any(got$x$is_reference))
  expect_equal(got$x$factor_level, c("g: g1", "g: g2"))
  got <- zero(stats::contr.sum(3))
  expect_false(any(got$x$is_reference))
  expect_equal(got$x$factor_level, c("g: 0", "g: 1"))
  # An interaction of the component, by the levels its rows measure.
  stats::contrasts(d$g) <- stats::contr.treatment(3, base = 2)
  fit <- pscl::zeroinfl(cnt ~ g + age | g * age, d)
  x <- as.data.frame(table_regression(fit, output = "long"))
  x <- x[grepl("^Zero-inflation::.*:", x$term), ]
  expect_equal(x$factor_level, c("g0:age", "g2:age"))
})

test_that("the rows of a sum-coded rms fit are those of its lm or glm", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  ols <- rms::ols(y ~ g + age, d, x = TRUE, y = TRUE)
  lrm <- rms::lrm(b ~ g + age, d, x = TRUE, y = TRUE)
  Glm <- rms::Glm(b ~ g + offset(age / 90), family = stats::binomial, data = d)
  catg <- rms::catg
  ols_k <- rms::ols(y ~ catg(k) + age, d)
  twin_lm <- stats::lm(y ~ g + age, d)
  twin_glm <- stats::glm(b ~ g + age, stats::binomial, d)
  twin_Glm <- stats::glm(b ~ g + offset(age / 90), stats::binomial, d)
  # The coding is that of the fit, not of the option in force.
  withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
  for (p in list(
    list(ols, twin_lm),
    list(lrm, twin_glm),
    list(Glm, twin_Glm)
  )) {
    got <- cn_rows(p[[1]])
    want <- cn_rows(p[[2]])
    expect_equal(got$term, c("g1", "g2"))
    expect_equal(got$factor_level, want$factor_level)
    expect_equal(got$estimate, want$estimate, tolerance = 1e-4)
  }
  long <- as.data.frame(table_regression(ols_k, output = "long"))
  long <- long[long$factor_term %in% "k", ]
  expect_equal(long$factor_level, c("0", "1"))
  expect_equal(long$is_reference, c(FALSE, FALSE))
  expect_equal(
    long$estimate,
    unname(stats::coef(twin_lm)[c("g1", "g2")]),
    tolerance = 1e-6
  )
  # predict() of ols and lrm go by another coding; a Glm is its glm.
  for (fit in list(ols, lrm)) {
    expect_warning(
      got <- cn_rows(fit, c("b", "ame")),
      "its `predict()` codes `g` by `contr.treatment`",
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_false(any(got$estimate_type == "ame" & !is.na(got$estimate)))
  }
  ame <- function(fit) {
    x <- cn_rows(fit, c("b", "ame"))
    x$estimate[x$estimate_type == "ame" & !is.na(x$estimate)]
  }
  expect_length(ame(Glm), 2L)
  expect_equal(ame(Glm), ame(twin_Glm), tolerance = 1e-5)
  # Under the default coding, and without the data of the fit.
  fit <- rms::ols(y ~ g + age, d)
  got <- cn_rows(fit)
  expect_equal(got$role, c("reference", "estimate", "estimate"))
  # Data changed since: no design gives the fitted values back.
  d$l <- factor(letters[d$k + 1])
  fit_l <- rms::ols(y ~ l + age, d)
  d$age <- rev(d$age)
  expect_null(.rms_contrast_specs(fit_l))
  d <- d[1:20, ]
  expect_null(.rms_contrast_specs(fit))
  # The design a fit keeps still tells its coding.
  expect_equal(.rms_contrast_specs(ols)$g, "contr.sum")
  expect_equal(cn_rows(ols)$factor_level, c("0", "1"))
  ols$x[1, 1] <- 7
  expect_null(.rms_contrast_specs(ols))
  # On two levels that of `contr.sum()` is that of `contr.helmert()` with the
  # other sign: the option says which.
  two <- cn_data()
  two$g <- factor(as.integer(two$k == 2))
  for (coding in c("contr.helmert", "contr.sum")) {
    withr::local_options(contrasts = c(coding, "contr.poly"))
    fit <- rms::ols(y ~ g + age, two, x = TRUE, y = TRUE)
    with_data <- cn_rows(fit)
    fit$call$data <- quote(no_such_data)
    expect_equal(.rms_contrast_specs(fit)$g, coding)
    expect_equal(cn_rows(fit)$factor_level, with_data$factor_level)
  }
})

test_that("a sum-coded cph has the survival differences of its coxph", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- cn_data()
  Surv <- survival::Surv
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  cph <- rms::cph(Surv(time, ev) ~ g + age, d, x = TRUE, y = TRUE, eps = 1e-8)
  cox <- survival::coxph(Surv(time, ev) ~ g + age, d)
  rows <- function(fit) {
    withr::local_seed(4)
    x <- cn_rows(fit, c("b", "rmst"), tau = 1, boot_n = 4)
    x[x$estimate_type != "B" & !is.na(x$estimate), ]
  }
  for (option in c("contr.sum", "contr.treatment")) {
    withr::local_options(contrasts = c(option, "contr.poly"))
    got <- rows(cph)
    want <- rows(cox)
    expect_equal(want$factor_level, c("1", "2"))
    expect_equal(got$factor_level, want$factor_level)
    expect_equal(got$estimate, want$estimate, tolerance = 1e-5)
    expect_equal(got$std.error, want$std.error, tolerance = 1e-3)
  }
})

# The rows of one kind of a factor, by level: what they are and measure.
cn_effects <- function(fit, type = "ame", variable = "g", ...) {
  x <- as.data.frame(table_regression(
    fit,
    show_columns = union("b", tolower(type)),
    output = "long",
    ...
  ))
  x <- x[x$factor_term %in% variable & x$estimate_type %in% type, ]
  key <- paste(x$estimate_type, x$outcome_level, x$factor_level)
  x[order(key), c("factor_level", "is_reference", "estimate", "std.error")]
}

expect_same_effects <- function(got, want, info = NULL) {
  expect_true(any(!is.na(want$estimate)), info = info)
  expect_equal(got$factor_level, want$factor_level, info = info)
  expect_equal(got$is_reference, want$is_reference, info = info)
  expect_equal(got$estimate, want$estimate, tolerance = 1e-3, info = info)
  expect_equal(got$std.error, want$std.error, tolerance = 1e-3, info = info)
}

test_that("a logical predictor takes the reference of the coding in force", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  d$s <- rep(c(TRUE, FALSE, FALSE), length.out = nrow(d))
  # The twin: the same levels as a factor, TRUE first.
  twin <- transform(d, s = factor(s, c("TRUE", "FALSE")))
  surv <- list(type = c("rmst", "risk_diff"), tau = 1, at_time = 1, boot_n = 4)
  cases <- list(
    stats = list(function(d) stats::lm(y ~ s + age, d)),
    stats = list(function(d) stats::glm(b ~ s + age, stats::binomial, d)),
    clubSandwich = list(
      function(d) stats::lm(y ~ s + age, d),
      vcov = "CR2",
      cluster = ~id
    ),
    nlme = list(function(d) nlme::gls(y ~ s + age, d)),
    MASS = list(function(d) MASS::polr(o ~ s + age, d, Hess = TRUE)),
    nnet = list(function(d) nnet::multinom(o ~ s + age, d, trace = FALSE)),
    survival = c(
      function(d) survival::coxph(survival::Surv(time, ev) ~ s + age, d),
      surv
    ),
    survival = c(
      function(d) survival::survreg(survival::Surv(time, ev) ~ s + age, d),
      surv
    )
  )
  effects <- function(case, d) {
    withr::local_seed(4)
    fit <- case[[1L]](d)
    do.call(cn_effects, c(list(fit, variable = "s"), case[-1L]))
  }
  for (i in seq_along(cases)) {
    if (!requireNamespace(names(cases)[i], quietly = TRUE)) {
      next
    }
    want <- effects(cases[[i]], twin)
    got <- withr::with_options(
      list(contrasts = c("contr.SAS", "contr.poly")),
      effects(cases[[i]], d)
    )
    # An ordinal or a multinomial fit has one per outcome category.
    reference <- sub("^.*: ", "", got$factor_level[got$is_reference])
    info <- paste(names(cases)[i], i)
    expect_equal(unique(reference), "TRUE", info = info)
    expect_same_effects(got, want, info)
  }
})

test_that("a second term reading the variable keeps the reference", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  coded <- twin <- d
  stats::contrasts(coded$g) <- stats::contr.treatment(3, base = 2)
  twin$g <- stats::relevel(twin$g, "1")
  second <- y ~ g + I(g == "2"):age
  fits <- list(
    stats = function(d) stats::lm(second, d),
    stats = function(d) {
      stats::glm(stats::update(second, b ~ .), stats::binomial, d)
    },
    nlme = function(d) {
      nlme::gls(y ~ g + I((g == "2") * age), d)
    }
  )
  for (i in seq_along(fits)) {
    if (!requireNamespace(names(fits)[i], quietly = TRUE)) {
      next
    }
    got <- cn_effects(fits[[i]](coded))
    expect_equal(got$is_reference, c(FALSE, TRUE, FALSE))
    expect_same_effects(got, cn_effects(fits[[i]](twin)), names(fits)[i])
  }
  # A term that reads the rank of the levels holds them where they are: no
  # AME rather than one against another reference.
  rank <- function(y) {
    f <- paste(y, "~ g + I(age * as.integer(g))")
    stats::as.formula(f, env = parent.frame())
  }
  refused <- function(fit, says, ...) {
    expect_warning(
      got <- cn_effects(fit, ...),
      says,
      fixed = TRUE,
      class = "spicy_undefined_stat"
    )
    expect_false(any(!is.na(got$estimate)))
  }
  same <- "for `g`: another term reads the order of its levels"
  refused(stats::lm(rank("y"), coded), paste("No AME", same))
  refused(
    survival::coxph(rank("survival::Surv(time, ev)"), coded),
    paste("No RMST or risk difference", same),
    type = "rmst",
    tau = 1,
    boot_n = 4
  )
  # In its order the variable keeps its AME.
  expect_equal(sum(!is.na(cn_effects(stats::lm(rank("y"), d))$estimate)), 2L)
})

test_that("a factor of an interaction alone has one reference row", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  levels(d$g) <- c("a", "b", "c")
  last <- d
  stats::contrasts(last$g) <- stats::contr.SAS(levels(d$g))
  twin <- d
  twin$g <- stats::relevel(d$g, "c")
  cases <- list(
    list(function(d) stats::lm(y ~ age + age:g, d)),
    list(function(d) stats::glm(b ~ age + age:g, stats::binomial, d))
  )
  if (requireNamespace("clubSandwich", quietly = TRUE)) {
    cases <- c(cases, list(c(cases[[1L]], vcov = "CR2", cluster = ~id)))
  }
  for (case in cases) {
    effects <- function(d) {
      do.call(cn_effects, c(list(case[[1L]](d)), case[-1L]))
    }
    got <- effects(last)
    expect_equal(got$factor_level, c("a", "b", "c"))
    expect_equal(got$is_reference, c(FALSE, FALSE, TRUE))
    expect_same_effects(got, effects(twin))
  }
  # So has one the interaction puts on levels of its own.
  fit <- stats::lm(y ~ age + age:relevel(g, "c"), d)
  got <- cn_effects(fit, variable = 'relevel(g, "c")')
  expect_same_effects(got, cn_effects(cases[[1L]][[1L]](twin)))
})

test_that("a feols fit has the rows of its lm under every coding", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("marginaleffects")
  # The levels 1 and 2 bear the names of the columns of `contr.sum()`. The
  # coefficients alone: feols() predicts without contrasts set on the data.
  for (levels in list(c("1", "2", "3"), c("a", "b", "c"))) {
    d <- cn_data()
    levels(d$g) <- levels
    for (coding in list(
      stats::contr.sum(3),
      stats::contr.treatment(3, base = 2),
      stats::contr.SAS(3),
      stats::contr.SAS(levels)
    )) {
      stats::contrasts(d$g) <- coding
      got <- cn_effects(fixest::feols(y ~ g + age, d), "B")
      want <- cn_effects(stats::lm(y ~ g + age, d), "B")
      expect_same_effects(got, want)
    }
  }
  # The coding of the option, by which it predicts.
  d <- cn_data()
  d$s <- d$k == 1
  withr::local_options(contrasts = c("contr.SAS", "contr.poly"))
  fit <- fixest::feols(y ~ g + age, d)
  got <- cn_effects(fit)
  expect_equal(got$is_reference, c(FALSE, FALSE, TRUE))
  expect_same_effects(got, cn_effects(stats::lm(y ~ g + age, d)))
  # The levels reordered since: another one is now the last.
  d$g <- stats::relevel(d$g, "2")
  expect_same_effects(cn_effects(fit), got)
  got <- cn_effects(
    fixest::feols(y ~ s + age, d),
    variable = "s"
  )
  want <- cn_effects(stats::lm(y ~ s + age, d), variable = "s")
  expect_same_effects(got, want)
})

test_that("a level named by an empty string keeps its row and its AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  levels(d$g) <- c("a", "", "c")
  coded <- twin <- d
  stats::contrasts(coded$g) <- stats::contr.treatment(3, base = 2)
  twin$g <- stats::relevel(d$g, "")
  fit <- stats::lm(y ~ g + age, coded)
  expect_same_effects(cn_effects(fit), cn_effects(stats::lm(y ~ g + age, twin)))
  got <- cn_rows(fit)
  expect_equal(got$factor_level[got$is_reference], "")
  # Not the reference, its coefficient "g" is a row of the block all the same.
  got <- cn_rows(stats::lm(y ~ g + age, d))
  expect_equal(got$factor_level, c("a", "", "c"))
  expect_equal(got$estimate[2L], stats::coef(stats::lm(y ~ g + age, d))[["g"]])
})

test_that("a component takes the reference of its coding, in every class", {
  skip_on_cran()
  d <- cn_data()
  d$p <- stats::plogis(d$y / 3)
  coded <- twin <- d
  stats::contrasts(coded$g) <- stats::contr.treatment(3, base = 2)
  twin$g <- stats::relevel(twin$g, "1")
  fits <- list(
    betareg = function(d) betareg::betareg(p ~ age | g, d),
    glmmTMB = function(d) glmmTMB::glmmTMB(y ~ age, d, dispformula = ~g),
    ordinal = function(d) ordinal::clm(o ~ age, scale = ~g, data = d),
    ordinal = function(d) ordinal::clmm(o ~ g + age + (1 | id), data = d)
  )
  rows <- function(fit) {
    x <- as.data.frame(table_regression(fit, output = "long"))
    x <- x[grepl("^(g: )?[012]$", x$factor_level), ]
    x[order(x$factor_level), ]
  }
  for (i in seq_along(fits)) {
    if (!requireNamespace(names(fits)[i], quietly = TRUE)) {
      next
    }
    got <- rows(fits[[i]](coded))
    expect_equal(got$is_reference, c(FALSE, TRUE, FALSE), info = names(fits)[i])
    expect_same_effects(got, rows(fits[[i]](twin)), names(fits)[i])
  }
})

test_that("pooled fits keep the reference apart from the coefficient it names", {
  skip_on_cran()
  skip_if_not_installed("mice")
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  d$age[1:9] <- NA
  pooled <- function(d) {
    imp <- mice::mice(
      d[c("y", "g", "age")],
      m = 2,
      maxit = 1,
      printFlag = FALSE,
      seed = 1
    )
    cn_effects(with(imp, stats::lm(y ~ g + age)), c("B", "ame"))
  }
  coded <- twin <- d
  # The coefficient of the level "0" is named "g1", as the reference "1" is.
  stats::contrasts(coded$g) <- stats::contr.treatment(3, base = 2)
  twin$g <- stats::relevel(twin$g, "1")
  got <- pooled(coded)
  expect_equal(got$factor_level, rep(c("0", "1", "2"), 2L))
  expect_equal(got$is_reference, rep(c(FALSE, TRUE, FALSE), 2L))
  expect_same_effects(got, pooled(twin))
})
