# The note sentence that names an exponentiated intercept: exp(B0) sits
# under the ratio header without being a ratio (ADR
# dev/decisions/2026-09-05-exp-intercept-under-ratio-header.md).

exp_note <- function(models, ...) {
  out <- suppressWarnings(suppressMessages(table_regression(
    models,
    exponentiate = TRUE,
    ...
  )))
  paste(attr(out, "note"), collapse = "\n")
}

make_exp_d <- function(seed = 5, n = 300) {
  set.seed(seed)
  d <- data.frame(
    x = rnorm(n),
    g = factor(sample(1:12, n, TRUE)),
    time = rexp(n, 0.2) + 0.1,
    status = rbinom(n, 1, 0.7)
  )
  d$yb <- rbinom(n, 1, plogis(-0.4 + 0.6 * d$x))
  d$yr <- rbinom(n, 1, 0.2 * exp(0.2 * d$x) / max(exp(0.2 * d$x)) + 0.05)
  d$yp <- rpois(n, exp(0.5 + 0.3 * d$x))
  d$yz <- ifelse(runif(n) < 0.3, 0L, d$yp)
  d$yg <- rgamma(n, shape = 2, rate = 2 / exp(1 + 0.3 * d$x))
  d$yc <- d$x + rnorm(n)
  d
}

test_that("the exponentiated intercept is named by family and link", {
  d <- make_exp_d()
  expect_match(
    exp_note(glm(yb ~ x, binomial, d)),
    "The (Intercept) row estimates the baseline odds.",
    fixed = TRUE
  )
  expect_match(
    exp_note(glm(yp ~ x, poisson, d)),
    "The (Intercept) row estimates the baseline rate.",
    fixed = TRUE
  )
  expect_match(
    exp_note(glm(yr ~ x, binomial(link = "log"), d, start = c(-1.5, 0))),
    "The (Intercept) row estimates the baseline risk.",
    fixed = TRUE
  )
  expect_match(
    exp_note(glm(yg ~ x, Gamma(link = "log"), d)),
    "The (Intercept) row estimates the baseline mean.",
    fixed = TRUE
  )
  expect_match(
    exp_note(glm(yb ~ x, binomial(link = "cloglog"), d)),
    "The (Intercept) row estimates the baseline cumulative hazard.",
    fixed = TRUE
  )
})

test_that("no intercept shown, no sentence", {
  d <- make_exp_d()
  m <- glm(yb ~ x, binomial, d)
  expect_no_match(
    exp_note(m, show_intercept = FALSE),
    "baseline",
    fixed = TRUE
  )
  expect_no_match(exp_note(m, show_columns = "p"), "baseline", fixed = TRUE)
  skip_if_not_installed("MASS")
  d$yo <- cut(d$yc, 3, ordered_result = TRUE)
  expect_no_match(
    exp_note(MASS::polr(yo ~ x, data = d, Hess = TRUE)),
    "baseline",
    fixed = TRUE
  )
})

test_that("side-by-side models name the models whose intercept is meant", {
  d <- make_exp_d()
  ml <- lm(yc ~ x, d)
  mb <- glm(yb ~ x, binomial, d)
  mp <- glm(yp ~ x, poisson, d)
  expect_match(
    exp_note(list(ml, mb)),
    "The (Intercept) row estimates the baseline odds (Model 2).",
    fixed = TRUE
  )
  expect_match(
    exp_note(list(mb, mp)),
    "The (Intercept) row estimates the baseline odds (Model 1), the baseline rate (Model 2).",
    fixed = TRUE
  )
  expect_match(
    exp_note(list(mb, glm(yb ~ x + yc, binomial, d))),
    "The (Intercept) row estimates the baseline odds.",
    fixed = TRUE
  )
  expect_match(
    exp_note(list(A = mb, B = mp)),
    "the baseline odds (A), the baseline rate (B)",
    fixed = TRUE
  )
  # A semicolon only when an estimand names two models.
  expect_match(
    exp_note(list(mb, mp, glm(yb ~ x + yc, binomial, d))),
    "the baseline odds (Model 1, Model 3); the baseline rate (Model 2).",
    fixed = TRUE
  )
})

test_that("mixed, zero-inflated, survreg and multinomial fits are named", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("survival")
  skip_if_not_installed("nnet")
  d <- make_exp_d()
  expect_match(
    exp_note(lme4::glmer(yb ~ x + (1 | g), data = d, family = binomial)),
    "The (Intercept) row estimates the baseline odds.",
    fixed = TRUE
  )
  zi <- glmmTMB::glmmTMB(yz ~ x, ziformula = ~1, family = poisson, data = d)
  nz <- exp_note(zi)
  expect_match(
    nz,
    "The (Intercept) row estimates the baseline rate.",
    fixed = TRUE
  )
  expect_match(
    nz,
    "displayed as odds ratios. The (Intercept) row estimates the baseline odds.",
    fixed = TRUE
  )
  wb <- survival::survreg(
    survival::Surv(time, status) ~ x,
    data = d,
    dist = "weibull"
  )
  expect_match(exp_note(wb), "63.2nd percentile", fixed = TRUE)
  ln <- survival::survreg(
    survival::Surv(time, status) ~ x,
    data = d,
    dist = "lognormal"
  )
  expect_match(
    exp_note(ln),
    "The (Intercept) row estimates the baseline median survival time.",
    fixed = TRUE
  )
  d$yo <- cut(d$yc, 3)
  mn <- nnet::multinom(yo ~ x, data = d, trace = FALSE)
  expect_match(
    exp_note(mn),
    "The (Intercept) row estimates the baseline odds.",
    fixed = TRUE
  )
})

test_that("the sentence is translated", {
  d <- make_exp_d()
  old <- options(spicy.language = "fr")
  on.exit(options(old))
  expect_match(
    exp_note(glm(yb ~ x, binomial, d)),
    "La ligne \u00ab\u00a0(Intercept)\u00a0\u00bb donne la cote de base.",
    fixed = TRUE
  )
  mp <- glm(yp ~ x, poisson, d)
  expect_match(
    exp_note(mp),
    "La ligne \u00ab\u00a0(Intercept)\u00a0\u00bb donne le taux de base.",
    fixed = TRUE
  )
  expect_match(
    exp_note(list(glm(yb ~ x, binomial, d), mp, glm(yg ~ x, Gamma("log"), d))),
    paste0(
      "La ligne \u00ab\u00a0(Intercept)\u00a0\u00bb donne la cote de base (Mod\u00e8le 1), ",
      "le taux de base (Mod\u00e8le 2), la moyenne de base (Mod\u00e8le 3)."
    ),
    fixed = TRUE
  )
  skip_if_not_installed("survival")
  ln <- survival::survreg(
    survival::Surv(time, status) ~ x,
    data = d,
    dist = "lognormal"
  )
  expect_match(
    exp_note(ln),
    "La ligne \u00ab\u00a0(Intercept)\u00a0\u00bb donne le temps de survie m\u00e9dian de base.",
    fixed = TRUE
  )
})

test_that("a stacked panel goes on in lower case after its label", {
  d <- make_exp_d()
  s <- suppressWarnings(table_stack(
    A = table_regression(lm(yc ~ x, d)),
    B = table_regression(glm(yb ~ x, binomial, d), exponentiate = TRUE)
  ))
  # The first sentence of B's line goes on in lower case; the next ones
  # start a sentence.
  expect_match(
    paste(attr(s, "note"), collapse = "\n"),
    "\nB: logistic regression. Coefficients exponentiated",
    fixed = TRUE
  )
  expect_match(
    paste(attr(s, "note"), collapse = "\n"),
    "(asymmetric). The (Intercept) row estimates the baseline odds.",
    fixed = TRUE
  )
  # In French too, with its guillemets around the label.
  withr::local_options(spicy.language = "fr")
  s <- suppressWarnings(table_stack(
    A = table_regression(lm(yc ~ x, d)),
    B = table_regression(glm(yb ~ x, binomial, d), exponentiate = TRUE)
  ))
  expect_match(
    paste(attr(s, "note"), collapse = "\n"),
    "\nB\u00a0: r\u00e9gression logistique. Coefficients exponenti\u00e9s",
    fixed = TRUE
  )
})

test_that("a family and link with no single estimand get no sentence", {
  key <- function(family, link, class = "glm") {
    .exp_intercept_key(list(
      family = list(family = family, link = link),
      class = class
    ))
  }
  expect_identical(
    key("exponential", "log", "survreg"),
    "note_exp_intercept_survival_mean"
  )
  expect_identical(key("gaussian", "identity", "survreg"), NA_character_)
  expect_identical(key("cumulative", "logit"), NA_character_)
  expect_identical(key("poisson", "sqrt"), NA_character_)
  expect_identical(key("beta", "cloglog"), NA_character_)
  expect_identical(key("someFamily", "log"), NA_character_)
  expect_identical(key(NULL, "log"), NA_character_)
  expect_null(build_exp_intercept_footer_block_from_frames(list(), "b"))
  expect_identical(
    .frame_intercept_label(list(coefs = NULL)),
    NA_character_
  )
})

test_that("the sentence names the row by the label `labels` gives it", {
  d <- make_exp_d()
  mb <- glm(yb ~ x, binomial, d)
  mp <- glm(yp ~ x, poisson, d)
  lab <- c("(Intercept)" = "Constant")
  expect_match(
    exp_note(mb, labels = lab),
    "The Constant row estimates the baseline odds.",
    fixed = TRUE
  )
  expect_match(
    exp_note(list(mb, mp), labels = lab),
    "The Constant row estimates the baseline odds (Model 1), the baseline rate (Model 2).",
    fixed = TRUE
  )
  odd <- "Base (x = 0), 50% [a-z]+ %s \\d «réf.»"
  expect_match(
    exp_note(mb, labels = c("(Intercept)" = odd)),
    paste0("The ", odd, " row estimates the baseline odds."),
    fixed = TRUE
  )
  # A blank label leaves the row to its coefficient name.
  for (blank in c("", "  ")) {
    expect_match(
      exp_note(mb, labels = c("(Intercept)" = blank)),
      "The (Intercept) row estimates the baseline odds.",
      fixed = TRUE
    )
  }
  uv <- suppressWarnings(table_regression_uv(
    d,
    outcome = "yb",
    predictors = c("x", "yc"),
    family = binomial,
    exponentiate = TRUE,
    show_intercept = TRUE,
    labels = lab
  ))
  expect_match(
    paste(attr(uv, "note"), collapse = "\n"),
    "The Constant row estimates the baseline odds.",
    fixed = TRUE
  )
  old <- options(spicy.language = "fr")
  on.exit(options(old))
  expect_match(
    exp_note(mb, labels = c("(Intercept)" = "Constante")),
    "La ligne \u00ab\u00a0Constante\u00a0\u00bb donne la cote de base.",
    fixed = TRUE
  )
})

test_that("the sentences of the exp note follow the labels of the intercept rows", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("mlogit")
  d <- make_exp_d()
  lab <- c("(Intercept)" = "Constant")
  # The label reaches the intercept of a zero-inflation block too.
  zi <- glmmTMB::glmmTMB(yz ~ x, ziformula = ~1, family = poisson, data = d)
  nz <- exp_note(zi, labels = lab)
  expect_match(
    nz,
    "The Constant row estimates the baseline rate.",
    fixed = TRUE
  )
  expect_match(
    nz,
    "odds ratios. The Constant row estimates the baseline odds.",
    fixed = TRUE
  )
  # It does not reach the alternative-specific constants of mlogit: beside
  # a glm whose intercept is relabeled, one sentence per label.
  data("Fishing", package = "mlogit", envir = environment())
  fish <- mlogit::dfidx(
    Fishing,
    varying = 2:9,
    choice = "mode",
    shape = "wide"
  )
  ml <- mlogit::mlogit(mode ~ price | income, data = fish)
  two <- exp_note(list(glm(yb ~ x, binomial, d), ml), labels = lab)
  expect_match(
    two,
    paste(
      "The Constant row estimates the baseline odds.",
      "The (Intercept) row estimates the baseline odds."
    ),
    fixed = TRUE
  )
})

test_that("a stacked panel names its own label, in lower case after it", {
  d <- make_exp_d()
  mb <- glm(yb ~ x, binomial, d)
  s <- suppressWarnings(table_stack(
    A = table_regression(
      mb,
      exponentiate = TRUE,
      labels = c("(Intercept)" = "Constant A")
    ),
    B = table_regression(
      mb,
      exponentiate = TRUE,
      labels = c("(Intercept)" = "Constant B")
    )
  ))
  txt <- paste(attr(s, "note"), collapse = "\n")
  expect_match(
    txt,
    "A: The Constant A row estimates the baseline odds.",
    fixed = TRUE
  )
  expect_match(
    txt,
    "B: The Constant B row estimates the baseline odds.",
    fixed = TRUE
  )
})

test_that("a zero-inflation block without an intercept gets no sentence", {
  skip_if_not_installed("glmmTMB")
  d <- make_exp_d()
  zi <- glmmTMB::glmmTMB(
    yz ~ x,
    ziformula = ~ 0 + x,
    family = poisson,
    data = d
  )
  expect_no_match(
    exp_note(zi),
    "odds ratios. The (Intercept)",
    fixed = TRUE
  )
})

test_that("the note gives the rows a model removed for a missing value", {
  d <- mtcars
  d$hp[1:3] <- NA
  d$mpg[4:5] <- NA
  note <- function(...) {
    attr(table_regression(..., show_fit_stats = "nobs"), "note")
  }
  sentence <- "Rows with missing values removed: 5."
  expect_match(note(lm(mpg ~ hp + wt, data = d)), sentence, fixed = TRUE)
  # None removed, no sentence.
  expect_no_match(
    note(lm(mpg ~ wt, data = mtcars)),
    "missing values removed",
    fixed = TRUE
  )
  # Counts that differ: one sentence per model that removed rows.
  two <- note(list(lm(mpg ~ wt, data = d), lm(mpg ~ hp + wt, data = d)))
  expect_match(
    two,
    "Model 1: rows with missing values removed: 2.",
    fixed = TRUE
  )
  expect_match(
    two,
    "Model 2: rows with missing values removed: 5.",
    fixed = TRUE
  )
  withr::with_options(list(spicy.language = "fr"), {
    expect_match(
      note(lm(mpg ~ hp + wt, data = d)),
      "Lignes retir\u00e9es pour valeur manquante\u00a0: 5.",
      fixed = TRUE
    )
  })
  # The fit's own record, in the classes that keep it elsewhere.
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  expect_match(
    note(glmmTMB::glmmTMB(mpg ~ hp + wt, data = d)),
    sentence,
    fixed = TRUE
  )
})

test_that(".n_rows_missing() reads the record of rms and fixest fits", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- mtcars
  d$hp[1:3] <- NA
  d$mpg[4:5] <- NA
  expect_identical(.n_rows_missing(rms::ols(mpg ~ hp + wt, data = d)), 5L)
  expect_identical(.n_rows_missing(NULL), 0)
  skip_if_not_installed("fixest")
  expect_identical(
    .n_rows_missing(fixest::feols(mpg ~ hp + wt, data = d, notes = FALSE)),
    5L
  )
  # A fixed effect that removed observations too: the count is unknown.
  d$g <- rep(1:8, 4)
  d$g[6] <- 99L
  expect_true(is.na(
    .n_rows_missing(fixest::feols(mpg ~ hp | g, data = d, notes = FALSE))
  ))
})
